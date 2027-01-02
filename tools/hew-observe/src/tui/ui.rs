//! Drawing: dense tables whose rows open in place.

use ratatui::layout::{Constraint, Layout, Rect};
use ratatui::style::{Color, Modifier, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::{Clear, Paragraph};
use ratatui::Frame;

use hew_observe_protocol::{actor_serial, ConnectionInfo};

use super::format::{bytes, count, duration, rate, spark};
use super::theme;
use super::view::{holds, App, Cursor, Listed, RowKey, Sort, Tab};
use crate::engine::client::{ActorIdentity, ConnectionStatus, CrashEntry, TraceEvent};
use crate::engine::events::{trace_event_matches_actor, trace_event_meta};
use crate::engine::map::{Durations, Flow, Path, Sender, Step};
use crate::engine::program::{End, Program, Stream};
use crate::engine::session::Snapshot;
use crate::engine::system::{actor_name, Actor, Node, Phase, System, WaitPlace};
use crate::engine::trace::ObservedTraceEvent;

/// A turn that has taken this long is worth a look.
const LONG_TURN_NS: u64 = 5_000_000_000;
/// Events an open actor shows.
const OPEN_EVENTS: usize = 8;
/// Events the list holds, newest first.
const LISTED_EVENTS: usize = 1_000;

/// Between columns.
const GAP: &str = "  ";

/// One row and the lines it shows below itself while open.
struct Row {
    key: RowKey,
    line: Line<'static>,
    opens: bool,
    open: Vec<Line<'static>>,
}

#[derive(Clone, Copy)]
enum Align {
    Left,
    Right,
}

struct Column {
    title: &'static str,
    width: usize,
    align: Align,
}

/// Cut or pad `text` to `width` characters, with an ellipsis where it is cut.
fn fit(text: &str, width: usize, align: Align) -> String {
    let length = text.chars().count();
    if length > width {
        let mut cut: String = text.chars().take(width.saturating_sub(1)).collect();
        if width > 0 {
            cut.push('…');
        }
        return cut;
    }
    match align {
        Align::Left => format!("{text:<width$}"),
        Align::Right => format!("{text:>width$}"),
    }
}

fn dim(text: impl Into<String>) -> Span<'static> {
    Span::styled(text.into(), theme::dim_style())
}

fn coloured(text: impl Into<String>, colour: Color) -> Span<'static> {
    Span::styled(text.into(), Style::default().fg(colour))
}

fn header(columns: &[Column], sorted: &str) -> Line<'static> {
    let mut spans = vec![Span::raw("  ")];
    for column in columns {
        let title = if column.title == sorted {
            format!("{}▾", column.title)
        } else {
            column.title.to_owned()
        };
        spans.push(dim(fit(&title, column.width, column.align)));
        spans.push(Span::raw(GAP));
    }
    Line::from(spans)
}

/// Lay out `cells` under `columns`. A row that opens carries a marker.
fn row(marker: &str, columns: &[Column], cells: Vec<(String, Style)>) -> Line<'static> {
    let mut spans = vec![dim(format!("{marker:<2}"))];
    for (column, (text, style)) in columns.iter().zip(cells) {
        spans.push(Span::styled(fit(&text, column.width, column.align), style));
        spans.push(Span::raw(GAP));
    }
    Line::from(spans)
}

/// A labelled line below an open row.
fn detail(label: &'static str, spans: Vec<Span<'static>>) -> Line<'static> {
    let mut line = vec![dim(format!("      {label:<11}"))];
    line.extend(spans);
    Line::from(line)
}

pub fn draw(f: &mut Frame, app: &mut App) {
    let [top, tabs, body, keys] = Layout::vertical([
        Constraint::Length(1),
        Constraint::Length(1),
        Constraint::Min(0),
        Constraint::Length(1),
    ])
    .areas(f.area());
    f.render_widget(Paragraph::new(summary(app, usize::from(top.width))), top);
    f.render_widget(Paragraph::new(tab_line(app)), tabs);
    f.render_widget(Paragraph::new(key_line(app)), keys);
    if app.session.is_waiting() {
        draw_waiting(f, body);
    } else {
        draw_view(f, app, body);
    }
    if app.help {
        draw_help(f, body);
    }
}

fn status(app: &App) -> (&'static str, String, Color) {
    match app.session.program().map(|program| program.end) {
        Some(Some(End::Exit(0))) => return ("○", " exit 0".to_owned(), theme::CONN_CONNECTED),
        Some(Some(End::Exit(code))) => {
            return ("○", format!(" exit {code}"), theme::STATE_ERROR);
        }
        Some(Some(End::Signal(signal))) => {
            return ("○", format!(" signal {signal}"), theme::STATE_ERROR);
        }
        Some(None) => return ("●", " started".to_owned(), theme::CONN_CONNECTED),
        None => {}
    }
    match app.session.status {
        ConnectionStatus::Connected if app.session.is_attached() => {
            ("●", " attached".to_owned(), theme::CONN_CONNECTED)
        }
        ConnectionStatus::Connected => ("●", String::new(), theme::CONN_CONNECTED),
        ConnectionStatus::Connecting => ("◌", " connecting".to_owned(), theme::CONN_CONNECTING),
        ConnectionStatus::Disconnected if app.session.has_state() => {
            ("○", " ended".to_owned(), theme::CONN_DISCONNECTED)
        }
        ConnectionStatus::Disconnected => {
            let error = app
                .session
                .last_error()
                .map_or_else(String::new, |error| format!(" {error}"));
            ("○", error, theme::CONN_DISCONNECTED)
        }
    }
}

/// The state of the program and as many of its numbers as fit.
fn summary(app: &App, width: usize) -> Line<'static> {
    let (glyph, text, colour) = status(app);
    let name = if app.session.is_waiting() {
        "no program".to_owned()
    } else {
        app.session.active_node().to_owned()
    };
    let mut spans = vec![
        Span::styled(
            format!(" {name} "),
            Style::default().add_modifier(Modifier::BOLD),
        ),
        coloured(format!("{glyph}{text}"), colour),
    ];
    if app.session.is_multi_node() {
        spans.push(dim(format!(
            " {}/{} {}",
            app.session.connected_nodes(),
            app.session.configured_nodes(),
            if app.session.is_multi_process() {
                "processes"
            } else {
                "nodes"
            },
        )));
    }
    // Nothing was read of a program that never answered, or that started no
    // actor runtime.
    if app.session.status != ConnectionStatus::Connected && !app.session.has_state() {
        return Line::from(spans);
    }
    let mut numbers = numbers(app.shown());
    let used = spans.iter().map(Span::width).sum::<usize>();
    let length = |numbers: &[Number]| {
        let cells = numbers.iter();
        cells
            .map(|number| 3 + number.label.chars().count() + number.value.chars().count())
            .sum::<usize>()
    };
    while used + length(&numbers) > width {
        let Some(last) = numbers.iter().map(|number| number.rank).max() else {
            break;
        };
        numbers.retain(|number| number.rank != last);
    }
    for number in numbers {
        spans.push(dim(format!("  {} ", number.label)));
        spans.push(coloured(number.value, number.colour));
    }
    Line::from(spans)
}

/// A number of the header. The highest rank goes first where room is short.
struct Number {
    rank: u8,
    label: &'static str,
    value: String,
    colour: Color,
}

fn numbers(shown: &Snapshot) -> Vec<Number> {
    let system = &shown.system;
    let crashes = crashes(system).count();
    let queued = system.actors.iter().map(Actor::queued).sum();
    // A supervisor's own actor is not listed as one.
    let listed = system.tree.iter();
    let actors = listed
        .filter(|node| matches!(node, Node::Actor { .. }))
        .count();
    let mut numbers = vec![
        (4, "up", duration(shown.uptime_ns)),
        (5, "actors", count(actors as u64)),
    ];
    for (rank, phase) in [
        (8, Phase::Running),
        (3, Phase::Waiting),
        (9, Phase::Sleeping),
    ] {
        numbers.push((rank, phase.label(), system.count(phase).to_string()));
    }
    numbers.push((0, "crashes", crashes.to_string()));
    if !system.cycles.is_empty() {
        numbers.push((1, "cycles", system.cycles.len().to_string()));
    }
    let rate = shown.message_rate.map_or_else(|| "–".to_owned(), rate);
    numbers.extend([
        (2, "queued", count(queued)),
        (6, "msg/s", rate),
        (7, "mem", bytes(shown.metrics.bytes_live)),
    ]);
    numbers
        .into_iter()
        .map(|(rank, label, value)| Number {
            colour: match label {
                "cycles" => theme::STATE_ERROR,
                "crashes" if crashes > 0 => theme::STATE_ERROR,
                _ => theme::TEXT_PRIMARY,
            },
            rank,
            label,
            value,
        })
        .collect()
}

fn crashes(system: &System) -> impl Iterator<Item = &CrashEntry> {
    let vacant = system.tree.iter().flat_map(|node| match node {
        Node::Vacant { crashes, .. } => crashes.as_slice(),
        Node::Supervisor { .. } | Node::Actor { .. } => &[],
    });
    system
        .actors
        .iter()
        .flat_map(|actor| &actor.crashes)
        .chain(vacant)
}

fn tab_line(app: &App) -> Line<'static> {
    let mut spans = Vec::new();
    for (at, tab) in app.tabs().iter().enumerate() {
        let style = if *tab == app.tab {
            Style::default()
                .fg(theme::ACCENT)
                .add_modifier(Modifier::BOLD | Modifier::UNDERLINED)
        } else {
            theme::muted_style()
        };
        spans.push(Span::raw(" "));
        spans.push(Span::styled(format!("{} {}", at + 1, tab.title()), style));
        spans.push(Span::raw(" "));
    }
    if app.frozen.is_some() {
        spans.push(coloured("  ‖ frozen", theme::STATE_WARNING));
    }
    if app.filter_active || !app.filter().is_empty() {
        let cursor = if app.filter_active { "▏" } else { "" };
        spans.push(coloured(
            format!("  /{}{cursor}", app.filter()),
            theme::ACCENT,
        ));
    }
    if let (Tab::Events, Some(key)) = (app.tab, &app.events_of) {
        spans.push(coloured(
            format!("  actor #{}", actor_serial(key.actor_id)),
            theme::ACCENT,
        ));
    }
    Line::from(spans)
}

fn key_line(app: &App) -> Line<'static> {
    let mut keys = match app.tab {
        _ if app.filter_active => vec![("⏎", "keep"), ("esc", "clear")],
        Tab::Actors => vec![
            ("⏎", "open"),
            ("e", "events"),
            ("s", "sort"),
            ("/", "filter"),
        ],
        Tab::Map => vec![("⏎", "open")],
        Tab::Waits => vec![("⏎", "open"), ("e", "events")],
        Tab::Events if app.events_of.is_some() => {
            vec![("⏎", "open"), ("/", "filter"), ("e", "all actors")]
        }
        Tab::Events => vec![("⏎", "open"), ("/", "filter")],
        Tab::Node => vec![],
        Tab::Output => vec![("/", "filter")],
    };
    if !app.filter_active {
        keys.push(("space", "freeze"));
        if app.session.is_multi_node() {
            keys.push(("[ ]", "node"));
        }
        let quit = match app.session.program() {
            Some(program) if program.end.is_none() => "end program",
            None if app.session.is_attached() => "detach",
            _ => "quit",
        };
        keys.extend([("?", "keys"), ("q", quit)]);
    }
    let mut spans = Vec::new();
    for (key, text) in keys {
        spans.push(Span::styled(format!(" {key} "), theme::key_style()));
        spans.push(dim(format!("{text} ")));
    }
    Line::from(spans)
}

fn draw_view(f: &mut Frame, app: &mut App, area: Rect) {
    let width = usize::from(area.width);
    let (head, rows) = match app.tab {
        Tab::Actors => actors_view(app, width),
        Tab::Map => map_view(app, width),
        Tab::Waits => waits_view(app, width),
        Tab::Events => events_view(app, width),
        Tab::Node => node_view(app.shown(), width),
        Tab::Output => output_view(app),
    };
    app.rows = rows.iter().map(|row| row.key.clone()).collect();
    let keys = std::mem::take(&mut app.rows);
    let follow = app.tab == Tab::Output;
    let cursor = app.cursor();
    if cursor.key.is_none() {
        cursor.row = if follow {
            keys.len().saturating_sub(1)
        } else {
            rows.iter().position(|row| row.opens).unwrap_or(0)
        };
    }
    cursor.settle(&keys);
    app.rows = keys;
    let height = usize::from(area.height).saturating_sub(1);
    app.page = height.max(1);
    let lines = window(app.cursor(), rows, height, width);
    let mut all = vec![head];
    all.extend(lines);
    f.render_widget(Paragraph::new(all), area);
}

/// The lines of `rows` that fit in `height`, moved only as far as it takes to
/// show the selected row and what it opened.
fn window(cursor: &mut Cursor, rows: Vec<Row>, height: usize, width: usize) -> Vec<Line<'static>> {
    let mut lines = Vec::new();
    let mut selected = 0..0;
    for (at, row) in rows.into_iter().enumerate() {
        let start = lines.len();
        let mut line = row.line;
        if at == cursor.row {
            let used = line.width();
            line.push_span(" ".repeat(width.saturating_sub(used)));
            line = line.style(theme::selected_style());
        }
        lines.push(line);
        lines.extend(row.open);
        if at == cursor.row {
            selected = start..lines.len();
        }
    }
    if selected.end > cursor.top + height {
        cursor.top = selected.end - height;
    }
    cursor.top = cursor
        .top
        .min(selected.start)
        .min(lines.len().saturating_sub(height));
    lines.into_iter().skip(cursor.top).take(height).collect()
}

fn marker(app: &App, key: &RowKey) -> &'static str {
    if app.expanded.contains(key) {
        "▾"
    } else {
        "▸"
    }
}

// ---------------------------------------------------------------------------
// Actors
// ---------------------------------------------------------------------------

/// The actor columns that fit `width`, with room for names of `longest`
/// characters where there is any.
fn actor_columns(width: usize, longest: usize) -> Vec<Column> {
    use Align::{Left, Right};
    let mut columns = vec![
        ("ACTOR", 0, Left),
        ("STATE", 9, Left),
        ("HANDLER", 14, Left),
        ("FOR", 7, Right),
        ("WAITS FOR", 20, Left),
        ("QUEUE", 7, Right),
        ("", 10, Left),
        ("MSG/S", 7, Right),
        ("TURN", 7, Right),
        ("CRASH", 5, Right),
    ];
    let left = |columns: &[(&str, usize, Align)]| {
        let used: usize = columns.iter().map(|(_, width, _)| width + GAP.len()).sum();
        width.saturating_sub(used + 2)
    };
    for title in ["", "TURN", "MSG/S", "CRASH", "FOR"] {
        if left(&columns) >= longest.min(24) {
            break;
        }
        columns.retain(|(other, _, _)| *other != title);
    }
    columns[0].1 = left(&columns).min(longest).max(12);
    columns
        .into_iter()
        .map(|(title, width, align)| Column {
            title,
            width,
            align,
        })
        .collect()
}

fn actors_view(app: &App, width: usize) -> (Line<'static>, Vec<Row>) {
    let system = &app.shown().system;
    let longest = system
        .tree
        .iter()
        .map(|node| match node {
            Node::Actor { depth, index } => depth * 2 + actor_label(&system.actors[*index]).len(),
            Node::Supervisor { .. } | Node::Vacant { .. } => 0,
        })
        .max()
        .unwrap_or(0);
    let columns = actor_columns(width, longest.max(16));
    let sorted = match app.sort {
        Sort::Tree => "ACTOR",
        Sort::State => "STATE",
        Sort::Queue => "QUEUE",
        Sort::Rate => "MSG/S",
        Sort::Turn => "TURN",
    };
    let rows = app
        .listed()
        .into_iter()
        .map(|listed| match listed {
            Listed::Actor(actor) => actor_row(app, &columns, actor, 0),
            Listed::Node(Node::Actor { depth, index }) => {
                actor_row(app, &columns, &app.shown().system.actors[*index], *depth)
            }
            Listed::Node(Node::Supervisor {
                depth,
                name,
                strategy,
                actor,
            }) => Row {
                key: actor.map_or_else(|| RowKey::Role(name.clone()), RowKey::Actor),
                line: Line::from(vec![
                    Span::raw(format!("{:width$}", "", width = 2 + depth * 2)),
                    Span::styled(name.clone(), theme::muted_style()),
                    dim(format!(" {strategy}")),
                ]),
                opens: false,
                open: Vec::new(),
            },
            Listed::Node(Node::Vacant {
                depth,
                role,
                state,
                restarts,
                crashes,
            }) => vacant_row(app, *depth, role, state, *restarts, crashes),
        })
        .collect();
    (header(&columns, sorted), rows)
}

fn vacant_row(
    app: &App,
    depth: usize,
    role: &str,
    state: &str,
    restarts: Option<u64>,
    crashes: &[CrashEntry],
) -> Row {
    let key = RowKey::Role(role.to_owned());
    let open = if app.expanded.contains(&key) {
        crash_details(app, crashes)
    } else {
        Vec::new()
    };
    Row {
        line: Line::from(vec![
            dim(marker(app, &key)),
            Span::raw(format!("{:width$}", "", width = 1 + depth * 2)),
            coloured(format!("{role} "), theme::STATE_ERROR),
            dim(format!("{state}  restarts {}", restarts.unwrap_or(0))),
        ]),
        key,
        opens: true,
        open,
    }
}

fn actor_row(app: &App, columns: &[Column], actor: &Actor, depth: usize) -> Row {
    let key = RowKey::Actor(actor.key);
    let cells = columns
        .iter()
        .map(|column| actor_cell(app, column.title, actor, depth))
        .collect();
    let open = if app.expanded.contains(&key) {
        actor_details(app, actor)
    } else {
        Vec::new()
    };
    Row {
        line: row(marker(app, &key), columns, cells),
        key,
        opens: true,
        open,
    }
}

fn actor_cell(app: &App, title: &str, actor: &Actor, depth: usize) -> (String, Style) {
    let plain = Style::default();
    match title {
        "ACTOR" => {
            let indent = "  ".repeat(depth);
            (format!("{indent}{}", actor_label(actor)), plain)
        }
        "STATE" => (
            actor.phase.label().to_owned(),
            Style::default().fg(theme::phase_colour(actor.phase)),
        ),
        "HANDLER" => (actor.handler().unwrap_or("").to_owned(), plain),
        "FOR" => elapsed_cell(actor),
        "WAITS FOR" => (waits_for(&app.shown().system, actor), plain),
        "QUEUE" if actor.is_gone() => ("–".to_owned(), plain),
        "QUEUE" => (count(actor.queued()), queue_style(actor)),
        "MSG/S" => (actor.rate.map_or_else(|| "–".to_owned(), rate), plain),
        "TURN" => (
            actor.turn_ns.map_or_else(|| "–".to_owned(), duration),
            plain,
        ),
        "CRASH" if !actor.crashes.is_empty() => (
            actor.crashes.len().to_string(),
            Style::default().fg(theme::STATE_ERROR),
        ),
        "" if actor.queue.iter().any(|queued| *queued > 0) => {
            (spark(actor.queue.iter().copied(), 10), queue_style(actor))
        }
        _ => (String::new(), plain),
    }
}

/// The actor's name, and its role where that says more than its type.
fn actor_label(actor: &Actor) -> String {
    match &actor.role {
        Some(role) if !actor.info.actor_type.eq_ignore_ascii_case(role) => {
            format!("{} {role}", actor.name)
        }
        _ => actor.name.clone(),
    }
}

fn elapsed_cell(actor: &Actor) -> (String, Style) {
    let Some(elapsed) = actor.activity().and_then(|activity| activity.elapsed_ns) else {
        return (String::new(), Style::default());
    };
    let long = elapsed >= LONG_TURN_NS && actor.phase != Phase::Sleeping;
    let style = if long {
        Style::default().fg(theme::STATE_WARNING)
    } else {
        Style::default()
    };
    (duration(elapsed), style)
}

/// Yellow from four fifths of its room, red once it is full.
fn queue_style(actor: &Actor) -> Style {
    let (queued, room) = (actor.queued(), actor.capacity().unwrap_or(u64::MAX));
    if queued >= room {
        Style::default().fg(theme::STATE_ERROR)
    } else if queued >= room / 5 * 4 {
        Style::default().fg(theme::STATE_WARNING)
    } else {
        Style::default()
    }
}

/// `reply Db#2`, `stream`, or the time a sleep has left.
fn waits_for(system: &System, actor: &Actor) -> String {
    if let Some(left) = actor.activity().and_then(|activity| activity.wakes_in_ns) {
        return format!("{} left", duration(left));
    }
    let mut parts: Vec<&str> = actor.wait().into_iter().collect();
    parts.extend(
        actor
            .waits_for
            .iter()
            .map(|&index| system.actors[index].name.as_str()),
    );
    parts.join(" ")
}

fn actor_details(app: &App, actor: &Actor) -> Vec<Line<'static>> {
    let shown = app.shown();
    if actor.is_gone() {
        let mut lines = crash_details(app, &actor.crashes);
        lines.extend(event_details(app, actor));
        return lines;
    }
    let mut lines = vec![detail("mailbox", mailbox_spans(actor))];
    let info = &actor.info;
    let mut turns = vec![Span::raw(count(info.msgs))];
    if info.time_ns > 0 {
        turns.push(dim("  total "));
        turns.push(Span::raw(duration(info.time_ns)));
    }
    if let Some(mean) = info.time_ns.checked_div(info.msgs) {
        turns.push(dim("  mean "));
        turns.push(Span::raw(duration(mean)));
    }
    if let Some(restarts) = actor.restarts.filter(|restarts| *restarts > 0) {
        turns.push(dim("  restarts "));
        turns.push(Span::raw(restarts.to_string()));
    }
    lines.push(detail("turns", turns));
    if !actor.waits_for.is_empty() {
        lines.push(detail("waits", chain_spans(&shown.system, actor)));
    }
    if !actor.waited_by.is_empty() {
        let names: Vec<&str> = actor
            .waited_by
            .iter()
            .map(|&index| shown.system.actors[index].name.as_str())
            .collect();
        lines.push(detail("waited by", vec![Span::raw(names.join("  "))]));
    }
    lines.extend(crash_details(app, &actor.crashes));
    lines.extend(event_details(app, actor));
    lines
}

fn mailbox_spans(actor: &Actor) -> Vec<Span<'static>> {
    let mut spans = vec![Span::styled(count(actor.queued()), queue_style(actor))];
    let mut number = |label: &str, value: String| {
        spans.push(dim(format!("  {label} ")));
        spans.push(Span::raw(value));
    };
    if let Some(mailbox) = &actor.info.mailbox {
        let room = actor
            .capacity()
            .map_or_else(|| "unbounded".to_owned(), count);
        number("of", room);
        number("overflow", mailbox.policy.clone());
        for (label, lost) in [
            ("dropped new", mailbox.dropped_new),
            ("dropped old", mailbox.dropped_old),
            ("coalesced", mailbox.coalesced),
            ("dropped at stop", mailbox.dropped_on_stop),
        ] {
            if lost > 0 {
                number(label, count(lost));
            }
        }
    }
    number("peak", count(actor.info.mbox_hwm.max(0).cast_unsigned()));
    if let Some(growth) = actor.queue_rate.filter(|growth| *growth != 0.0) {
        number(
            "change/s",
            format!("{}{}", if growth > 0.0 { "+" } else { "" }, rate(growth)),
        );
        if let (true, Some(room)) = (growth > 0.0, actor.capacity()) {
            #[expect(
                clippy::cast_precision_loss,
                clippy::cast_possible_truncation,
                clippy::cast_sign_loss,
                reason = "an estimate, and the cast saturates"
            )]
            let left = (room.saturating_sub(actor.queued()) as f64 / growth * 1e9) as u64;
            number("full in", duration(left));
        }
    }
    spans
}

/// `Web#7 get → Orders#1 place → Payments#12 charge running`.
fn chain_spans(system: &System, from: &Actor) -> Vec<Span<'static>> {
    let mut spans = Vec::new();
    let mut at = from;
    let mut seen = vec![from.key];
    while let Some(&next) = at.waits_for.first() {
        at = &system.actors[next];
        spans.push(dim(if spans.is_empty() { "→ " } else { " → " }));
        spans.push(Span::raw(format!(
            "{} {}",
            at.name,
            at.handler().unwrap_or("")
        )));
        if seen.contains(&at.key) {
            spans.push(coloured(" ↺", theme::STATE_ERROR));
            return spans;
        }
        seen.push(at.key);
    }
    spans.push(coloured(
        format!(" {}", at.phase.label()),
        theme::phase_colour(at.phase),
    ));
    spans.push(dim(format!(" {}", waits_for(system, at))));
    spans
}

/// Crashes before the latest that an open row lists.
const EARLIER_CRASHES: usize = 4;

/// The latest crash in full, then one line for each before it.
fn crash_details(app: &App, crashes: &[CrashEntry]) -> Vec<Line<'static>> {
    let Some(crash) = crashes.last() else {
        return Vec::new();
    };
    let uptime = std::time::Duration::from_nanos(app.shown().uptime_ns).as_secs_f64();
    let ended = app.session.status == ConnectionStatus::Disconnected;
    // Once the program has ended, a time counts from its start.
    let since = |crash: &CrashEntry| {
        let since = std::time::Duration::try_from_secs_f64(crash.time_s).unwrap_or_default();
        duration(u64::try_from(since.as_nanos()).unwrap_or(u64::MAX))
    };
    let ago = |crash: &CrashEntry| {
        let ago = std::time::Duration::try_from_secs_f64(uptime - crash.time_s).unwrap_or_default();
        duration(u64::try_from(ago.as_nanos()).unwrap_or(u64::MAX))
    };
    let mut spans = vec![coloured(crash.trap_kind.clone(), theme::STATE_ERROR)];
    if let Some(place) = crash_place(crash) {
        spans.push(Span::raw(format!("  {place}")));
    }
    if let Some(handler) = &crash.handler {
        spans.push(Span::raw(format!("  {handler}")));
    }
    if crash.trap_kind == "Signal" {
        spans.push(Span::raw(format!(
            "  signal {} at {:#x}",
            crash.signal, crash.fault_addr
        )));
    }
    spans.push(dim(if ended {
        format!("  at +{}", since(crash))
    } else {
        format!("  {} ago", ago(crash))
    }));
    let mut lines = vec![detail("crash", spans)];
    for text in crash.message.iter().flat_map(|message| message.lines()) {
        lines.push(detail("", vec![Span::raw(text.to_owned())]));
    }
    lines.extend(source_lines(app, crash));
    let earlier = &crashes[..crashes.len() - 1];
    for crash in earlier.iter().rev().take(EARLIER_CRASHES) {
        let mut spans = vec![dim(format!(
            "{:>8}  ",
            if ended {
                format!("+{}", since(crash))
            } else {
                format!("-{}", ago(crash))
            }
        ))];
        spans.push(Span::raw(crash.trap_kind.clone()));
        if let Some(place) = crash_place(crash) {
            spans.push(dim(format!("  {place}")));
        }
        let message = crash
            .message
            .as_deref()
            .and_then(|text| text.lines().next());
        if let Some(message) = message {
            spans.push(dim(format!("  {message}")));
        }
        lines.push(detail("", spans));
    }
    if earlier.len() > EARLIER_CRASHES {
        let more = earlier.len() - EARLIER_CRASHES;
        lines.push(detail("", vec![dim(format!("{:>8}", format!("+{more}")))]));
    }
    lines
}

/// The source around a crash of a program that this observer started, whose
/// files are the ones on disk.
fn source_lines(app: &App, crash: &CrashEntry) -> Vec<Line<'static>> {
    const AROUND: usize = 1;
    let (Some(_), Some(file), Some(line)) = (app.session.program(), &crash.file, crash.line) else {
        return Vec::new();
    };
    let (Ok(source), Ok(line)) = (std::fs::read_to_string(file), usize::try_from(line)) else {
        return Vec::new();
    };
    let first = line.saturating_sub(AROUND).max(1);
    let mut lines = Vec::new();
    for (number, text) in source.lines().enumerate().map(|(at, text)| (at + 1, text)) {
        if number < first || number > line + AROUND {
            continue;
        }
        let gutter = dim(format!("{number:>4} │ "));
        if number != line {
            lines.push(detail("", vec![gutter, dim(text.replace('\t', " "))]));
            continue;
        }
        lines.push(detail("", vec![gutter, Span::raw(text.replace('\t', " "))]));
        if let Some(col) = crash.col.and_then(|col| usize::try_from(col).ok()) {
            let caret = format!("{}^", " ".repeat(col.saturating_sub(1)));
            lines.push(detail(
                "",
                vec![dim("     │ "), coloured(caret, theme::STATE_ERROR)],
            ));
        }
    }
    lines
}

fn crash_place(crash: &CrashEntry) -> Option<String> {
    let file = crash.file.as_deref()?;
    let here = std::env::current_dir().ok();
    let file = here
        .and_then(|here| std::path::Path::new(file).strip_prefix(here).ok()?.to_str())
        .unwrap_or(file);
    let file = file.strip_prefix("./").unwrap_or(file);
    Some(match (crash.line, crash.col) {
        (Some(line), Some(col)) => format!("{file}:{line}:{col}"),
        (Some(line), None) => format!("{file}:{line}"),
        _ => file.to_owned(),
    })
}

fn event_details(app: &App, actor: &Actor) -> Vec<Line<'static>> {
    let Some(key) = app.trace_key(actor) else {
        return Vec::new();
    };
    let log = &app.shown().trace;
    let mut lines: Vec<Line<'static>> = log
        .events
        .iter()
        .rev()
        .filter(|event| trace_event_matches_actor(&event.producer_instance_id, event, &key))
        .take(OPEN_EVENTS)
        .map(|event| {
            let mut spans = vec![dim(format!(
                "{:>8}  ",
                format!("-{}", duration(log.age_ns(event)))
            ))];
            spans.extend(event_spans(event));
            detail("", spans)
        })
        .collect();
    if let Some(first) = lines.first_mut().and_then(|line| line.spans.first_mut()) {
        *first = dim(format!("      {:<11}", "events"));
    }
    lines
}

fn event_spans(event: &TraceEvent) -> Vec<Span<'static>> {
    let meta = trace_event_meta(&event.event_type);
    let colour = theme::trace_event_tone_colour(meta.tone);
    let mut spans = vec![coloured(format!("{} ", meta.glyph), colour)];
    if event.event_type == "send" {
        spans.push(Span::raw(end_name(
            event.source_actor.as_ref(),
            &event.source_attribution,
        )));
        spans.push(dim(" → "));
        spans.push(Span::raw(end_name(
            event.destination_actor.as_ref(),
            &event.destination_attribution,
        )));
        spans.push(Span::raw(format!(" {}", handler_of(event))));
    } else {
        spans.push(coloured(event.event_type.clone(), colour));
        let text = event_text(event);
        if !text.is_empty() {
            spans.push(Span::raw(format!(" {text}")));
        }
    }
    spans
}

/// One end of a message. Outside an actor there is only an attribution.
fn end_name(actor: Option<&ActorIdentity>, attribution: &str) -> String {
    match (actor, attribution) {
        (Some(actor), _) => actor_name(actor),
        (None, "external") => Sender::Main.name().to_owned(),
        (None, "remote_unknown") => "remote".to_owned(),
        (None, _) => "–".to_owned(),
    }
}

fn handler_of(event: &TraceEvent) -> String {
    event.handler_name.as_deref().map_or_else(
        || format!("#{}", event.msg_type),
        |name| name.rsplit('.').next().unwrap_or(name).to_owned(),
    )
}

fn event_text(event: &TraceEvent) -> String {
    if let Some(sweep) = &event.rc_sweep {
        let kinds: Vec<String> = sweep
            .by_type
            .iter()
            .map(|kind| format!("{} {}", kind.count, kind.type_name))
            .collect();
        return kinds.join("  ");
    }
    let mut parts: Vec<&str> = Vec::new();
    parts.extend(event.handler_name.as_deref());
    parts.extend(event.reason.as_deref());
    if let Some(live) = &event.live_execution {
        parts.extend([live.phase.as_str(), live.mode.as_str()]);
    }
    parts.join("  ")
}

// ---------------------------------------------------------------------------
// Map
// ---------------------------------------------------------------------------

/// Actor types below the senders that reach them, with what each path
/// carries and how full the receivers' mailboxes are.
fn map_view(app: &App, width: usize) -> (Line<'static>, Vec<Row>) {
    let map = &app.shown().map;
    let steps = map.tree();
    let longest = steps
        .iter()
        .map(|step| match step {
            Step::Source(end) => end.name().chars().count(),
            Step::Path { index, more, .. } => {
                more.len() * 2 + receiver_label(app, &map.paths[*index]).chars().count() + 2
            }
        })
        .max()
        .unwrap_or(0);
    let columns = map_columns(width, longest.max(12));
    let rows = steps
        .into_iter()
        .map(|step| match step {
            Step::Source(end) => Row {
                line: Line::from(vec![
                    Span::raw("  "),
                    Span::styled(end.name().to_owned(), theme::muted_style()),
                ]),
                key: RowKey::Source(end),
                opens: false,
                open: Vec::new(),
            },
            Step::Path { index, more, again } => {
                path_row(app, &columns, &map.paths[index], &more, again)
            }
        })
        .collect();
    (header(&columns, ""), rows)
}

fn map_columns(width: usize, longest: usize) -> Vec<Column> {
    use Align::{Left, Right};
    let mut columns = vec![
        ("TO", 0, Left),
        ("HANDLER", 14, Left),
        ("MSG/S", 7, Right),
        ("TOTAL", 7, Right),
        ("NOW", 4, Right),
        ("FAILED", 6, Right),
        ("WAIT p50", 8, Right),
        ("p99 ", 7, Right),
        ("TURN p50", 8, Right),
        ("p99", 7, Right),
        ("QUEUE", 11, Right),
    ];
    let left = |columns: &[(&str, usize, Align)]| {
        let used: usize = columns.iter().map(|(_, width, _)| width + GAP.len()).sum();
        width.saturating_sub(used + 2)
    };
    for title in ["TOTAL", "NOW", "WAIT p50", "TURN p50", "FAILED", "HANDLER"] {
        if left(&columns) >= longest.min(28) {
            break;
        }
        columns.retain(|(other, _, _)| *other != title);
    }
    // Without its median beside it, a percentile names what it measures.
    for (alone, beside, title) in [
        ("p99 ", "WAIT p50", "WAIT99"),
        ("p99", "TURN p50", "TURN99"),
    ] {
        if !columns.iter().any(|(other, _, _)| *other == beside) {
            for column in &mut columns {
                if column.0 == alone {
                    column.0 = title;
                }
            }
        }
    }
    columns[0].1 = left(&columns).min(longest).max(12);
    columns
        .into_iter()
        .map(|(title, width, align)| Column {
            title,
            width,
            align,
        })
        .collect()
}

/// The live actors of a type.
fn of_type<'a>(app: &'a App, name: &'a str) -> impl Iterator<Item = &'a Actor> {
    let actors = &app.shown().system.actors;
    actors
        .iter()
        .filter(move |actor| !actor.is_gone() && actor.info.actor_type == name)
}

/// `Worker ×8`.
fn receiver_label(app: &App, path: &Path) -> String {
    match of_type(app, &path.to).count() {
        0 | 1 => path.to.clone(),
        many => format!("{} ×{many}", path.to),
    }
}

/// The lines that lead to a row of a tree, from whether more siblings follow
/// it at each level.
fn branch(more: &[bool]) -> String {
    let Some((follows, above)) = more.split_last() else {
        return String::new();
    };
    let mut lead: String = above
        .iter()
        .map(|more| if *more { "│ " } else { "  " })
        .collect();
    lead.push_str(if *follows { "├ " } else { "└ " });
    lead
}

fn path_row(app: &App, columns: &[Column], path: &Path, more: &[bool], again: bool) -> Row {
    let key = RowKey::Path(path.from.clone(), path.to.clone());
    let mark = if again { " ↑" } else { "" };
    let label = format!("{}{}{mark}", branch(more), receiver_label(app, path));
    let cells = columns
        .iter()
        .map(|column| match column.title {
            "TO" => (label.clone(), Style::default()),
            "HANDLER" => (handlers_cell(path), Style::default()),
            "QUEUE" => fullest_cell(app, &path.to),
            title => flow_cell(&path.flow, title),
        })
        .collect();
    let open = if app.expanded.contains(&key) {
        path_details(path)
    } else {
        Vec::new()
    };
    Row {
        line: row(marker(app, &key), columns, cells),
        key,
        opens: true,
        open,
    }
}

fn handlers_cell(path: &Path) -> String {
    let first = path.handlers.first().map_or("", |(name, _)| name.as_str());
    match path.handlers.len() {
        0 | 1 => first.to_owned(),
        many => format!(
            "{} +{}",
            fit(first, first.len().min(10), Align::Left),
            many - 1
        ),
    }
}

fn flow_cell(flow: &Flow, title: &str) -> (String, Style) {
    let plain = Style::default();
    let or_none = |value: Option<u64>| value.map_or_else(|| "–".to_owned(), duration);
    // Durations of the whole run stand back behind those of the last seconds.
    let timed = if flow.recent || flow.rate.is_none() {
        plain
    } else {
        theme::dim_style()
    };
    match title {
        "MSG/S" => (flow.rate.map_or_else(|| "–".to_owned(), rate), plain),
        "TOTAL" => (count(flow.started), plain),
        "NOW" if flow.in_progress() > 0 => (count(flow.in_progress()), plain),
        "FAILED" if flow.failed > 0 => {
            (count(flow.failed), Style::default().fg(theme::STATE_ERROR))
        }
        "WAIT p50" => (or_none(flow.queued.percentile(50)), timed),
        "p99 " | "WAIT99" => (or_none(flow.queued.percentile(99)), timed),
        "TURN p50" => (or_none(flow.handling.percentile(50)), timed),
        "p99" | "TURN99" => (or_none(flow.handling.percentile(99)), timed),
        _ => (String::new(), plain),
    }
}

/// The fullest mailbox among the actors of a type, against its room.
fn fullest_cell(app: &App, name: &str) -> (String, Style) {
    let fullest = of_type(app, name).max_by(|left, right| {
        let fill = |actor: &Actor| {
            let room = u128::from(actor.capacity().unwrap_or(u64::MAX).max(1));
            (u128::from(actor.queued()) << 32) / room
        };
        fill(left)
            .cmp(&fill(right))
            .then(left.queued().cmp(&right.queued()))
    });
    let Some(actor) = fullest else {
        return ("–".to_owned(), Style::default());
    };
    let room = actor.capacity().map_or_else(|| "∞".to_owned(), count);
    (
        format!("{}/{room}", count(actor.queued())),
        queue_style(actor),
    )
}

/// Each handler of a path: what it carried, then both of its distributions.
fn path_details(path: &Path) -> Vec<Line<'static>> {
    let mut lines = Vec::new();
    for (name, flow) in &path.handlers {
        let mut spans = vec![dim("      "), Span::raw(name.clone())];
        let mut number = |label: &str, value: String, colour: Color| {
            spans.push(dim(format!("  {label} ")));
            spans.push(coloured(value, colour));
        };
        let plain = theme::TEXT_PRIMARY;
        if let Some(per_second) = flow.rate {
            number("msg/s", rate(per_second), plain);
        }
        number("started", count(flow.started), plain);
        number("in progress", count(flow.in_progress()), plain);
        if flow.failed > 0 {
            number("failed", count(flow.failed), theme::STATE_ERROR);
        }
        lines.push(Line::from(spans));
        for (label, durations) in [("  queued", &flow.queued), ("  handling", &flow.handling)] {
            if durations.count() > 0 {
                lines.push(detail(label, distribution(durations)));
            }
        }
    }
    lines
}

/// `p50 3.2µs  p90 7.1µs  p99 95µs  max 2.1ms  ▁▅█▂▁`, a bar for each power
/// of two.
fn distribution(durations: &Durations) -> Vec<Span<'static>> {
    let mut spans = Vec::new();
    let values = [
        ("p50", durations.percentile(50)),
        ("p90", durations.percentile(90)),
        ("p99", durations.percentile(99)),
        ("max", durations.max_ns()),
    ];
    for (label, value) in values {
        spans.push(dim(format!("{label} ")));
        let value = value.map_or_else(|| "–".to_owned(), duration);
        spans.push(Span::raw(fit(&value, 8, Align::Left)));
    }
    let shape = durations.shape();
    let width = shape.len();
    spans.push(coloured(spark(shape.into_iter(), width), theme::ACCENT));
    spans
}

// ---------------------------------------------------------------------------
// Waits
// ---------------------------------------------------------------------------

/// Each actor that others wait for, with those behind it below. Rings first.
fn waits_view(app: &App, width: usize) -> (Line<'static>, Vec<Row>) {
    use Align::{Left, Right};
    let system = &app.shown().system;
    let name = width
        .saturating_sub(2 + 11 + 18 + 10 + 24 + 10)
        .clamp(16, 32);
    let columns = [
        ("WAITED FOR", name, Left),
        ("STATE", 9, Left),
        ("HANDLER", 16, Left),
        ("FOR", 8, Right),
        ("WAITS FOR", 22, Left),
        ("BEHIND", 6, Right),
    ]
    .map(|(title, width, align)| Column {
        title,
        width,
        align,
    });
    let mut rows = Vec::new();
    let mut push = |index: usize, lead: String, style: Style| {
        let actor = &system.actors[index];
        let key = RowKey::Actor(actor.key);
        let behind = system.behind(index).len();
        let cells = vec![
            (format!("{lead}{}", actor.name), style),
            actor_cell(app, "STATE", actor, 0),
            actor_cell(app, "HANDLER", actor, 0),
            actor_cell(app, "FOR", actor, 0),
            actor_cell(app, "WAITS FOR", actor, 0),
            (
                if behind > 0 {
                    behind.to_string()
                } else {
                    String::new()
                },
                Style::default(),
            ),
        ];
        let open = if app.expanded.contains(&key) {
            actor_details(app, actor)
        } else {
            Vec::new()
        };
        rows.push(Row {
            line: row(marker(app, &key), &columns, cells),
            key,
            opens: true,
            open,
        });
    };
    for step in system.waits() {
        match step.place {
            WaitPlace::Ring { at, of } => {
                let lead = match at {
                    _ if of == 1 => "↺ ",
                    0 => "┌ ",
                    _ if at + 1 == of => "└ ",
                    _ => "│ ",
                };
                let error = Style::default().fg(theme::STATE_ERROR);
                push(step.index, lead.to_owned(), error);
            }
            WaitPlace::Tree { behind_ring, more } => {
                let margin = if behind_ring { "  " } else { "" };
                let lead = format!("{margin}{}", branch(&more));
                push(step.index, lead, Style::default());
            }
        }
    }
    (header(&columns, ""), rows)
}

// ---------------------------------------------------------------------------
// Events
// ---------------------------------------------------------------------------

fn event_columns(width: usize) -> [Column; 5] {
    use Align::{Left, Right};
    let left = width.saturating_sub(2 + 11 + 26);
    let end = (left / 4).clamp(12, 28);
    [
        ("AGO", 9, Right),
        ("EVENT", 24, Left),
        ("FROM", end, Left),
        ("TO", end, Left),
        ("HANDLER", left.saturating_sub(2 * end + 6).max(10), Left),
    ]
    .map(|(title, width, align)| Column {
        title,
        width,
        align,
    })
}

fn output_view(app: &App) -> (Line<'static>, Vec<Row>) {
    let lines = app.session.program().map_or_else(Vec::new, Program::output);
    let head = Line::from(dim(format!("  {:>6}  OUTPUT", "LINE")));
    let rows = lines
        .into_iter()
        .filter(|line| holds([line.text.as_str()], app.filter()))
        .map(|line| {
            let colour = match line.stream {
                Stream::Out => theme::TEXT_PRIMARY,
                Stream::Err => theme::STATE_WARNING,
            };
            Row {
                key: RowKey::Line(line.number),
                line: Line::from(vec![
                    dim(format!("  {:>6}  ", line.number + 1)),
                    coloured(line.text, colour),
                ]),
                opens: false,
                open: Vec::new(),
            }
        })
        .collect();
    (head, rows)
}

fn events_view(app: &App, width: usize) -> (Line<'static>, Vec<Row>) {
    let log = &app.shown().trace;
    let columns = event_columns(width);
    let rows = log
        .events
        .iter()
        .rev()
        .filter(|event| {
            app.events_of.as_ref().is_none_or(|key| {
                trace_event_matches_actor(&event.producer_instance_id, event, key)
            })
        })
        .map(|event| (event, event_texts(event)))
        .filter(|(event, (from, to, text))| {
            holds([event.event_type.as_str(), from, to, text], app.filter())
        })
        .take(LISTED_EVENTS)
        .map(|(event, texts)| event_row(app, &columns, event, texts))
        .collect();
    let mut head = header(&columns, "");
    let lost = log.overrun.saturating_add(log.discarded);
    if lost > 0 || log.has_more {
        head.push_span(coloured(
            format!(" {} not shown", count(lost)),
            theme::STATE_WARNING,
        ));
    }
    (head, rows)
}

/// The sender, the receiver and what `event` is about.
fn event_texts(event: &TraceEvent) -> (String, String, String) {
    if event.event_type == "send" {
        return (
            end_name(event.source_actor.as_ref(), &event.source_attribution),
            end_name(
                event.destination_actor.as_ref(),
                &event.destination_attribution,
            ),
            handler_of(event),
        );
    }
    let subject = event
        .subject
        .as_ref()
        .and_then(|subject| subject.actor.as_ref());
    let name = |actor: Option<&ActorIdentity>| actor.map_or_else(String::new, actor_name);
    (
        name(subject.or(event.source_actor.as_ref())),
        name(event.destination_actor.as_ref()),
        event_text(event),
    )
}

fn event_row(
    app: &App,
    columns: &[Column],
    event: &ObservedTraceEvent,
    (from, to, text): (String, String, String),
) -> Row {
    let meta = trace_event_meta(&event.event_type);
    let colour = Style::default().fg(theme::trace_event_tone_colour(meta.tone));
    let plain = Style::default();
    let ago = app.shown().trace.age_ns(event);
    let cells = vec![
        (duration(ago), theme::dim_style()),
        (format!("{} {}", meta.glyph, event.event_type), colour),
        (from, plain),
        (to, plain),
        (text, plain),
    ];
    let key = RowKey::Event(event.producer_instance_id.clone(), event.sequence);
    let open = if app.expanded.contains(&key) {
        event_fields(event)
    } else {
        Vec::new()
    };
    Row {
        line: row(marker(app, &key), columns, cells),
        key,
        opens: true,
        open,
    }
}

fn event_fields(event: &ObservedTraceEvent) -> Vec<Line<'static>> {
    let mut lines = vec![
        detail("trace", vec![Span::raw(event.trace_id.clone())]),
        detail(
            "span",
            vec![
                Span::raw(event.span_id.to_string()),
                dim("  parent "),
                Span::raw(event.parent_span_id.to_string()),
                dim("  sequence "),
                Span::raw(event.sequence.to_string()),
                dim("  message type "),
                Span::raw(event.msg_type.to_string()),
            ],
        ),
        detail(
            "producer",
            vec![
                Span::raw(event.endpoint.clone()),
                dim("  clock ±"),
                Span::raw(duration(event.clock_uncertainty_ns)),
            ],
        ),
    ];
    if let Some(live) = &event.live_execution {
        lines.push(detail(
            "live",
            vec![Span::raw(format!(
                "deployment {}  epoch {}  code {}  coverage {}",
                live.deployment_id, live.activation_epoch, live.code_id, live.coverage
            ))],
        ));
    }
    lines
}

// ---------------------------------------------------------------------------
// Node
// ---------------------------------------------------------------------------

/// The cluster as this node sees it, then its runtime counters by group.
fn node_view(shown: &Snapshot, width: usize) -> (Line<'static>, Vec<Row>) {
    let mut lines = member_lines(shown);
    lines.extend(counter_lines(shown, width));
    let rows = lines
        .into_iter()
        .enumerate()
        .map(|(at, line)| Row {
            key: RowKey::Line(at),
            line,
            opens: false,
            open: Vec::new(),
        })
        .collect();
    let routing = &shown.routing;
    let head = if routing.local_route_slot == 0 && shown.members.is_empty() {
        dim("  no cluster")
    } else {
        dim(format!(
            "  {}  slot {}  incarnation {}",
            routing.local_node_id, routing.local_route_slot, routing.session_incarnation
        ))
    };
    (Line::from(head), rows)
}

fn member_lines(shown: &Snapshot) -> Vec<Line<'static>> {
    use Align::{Left, Right};
    if shown.members.is_empty() {
        return Vec::new();
    }
    let columns = [
        ("SLOT", 5, Right),
        ("MEMBER", 9, Left),
        ("ADDRESS", 24, Left),
        ("SEEN", 7, Right),
        ("LINK", 10, Left),
        ("ACTIVE", 7, Right),
        ("NODE", 40, Left),
    ]
    .map(|(title, width, align)| Column {
        title,
        width,
        align,
    });
    let ms = |ms: u64| duration(ms.saturating_mul(1_000_000));
    // A link gives the program's clock at its last activity, not an age as a
    // member does, and the program's uptime is read in whole seconds.
    let idle = |link: &ConnectionInfo| {
        let ns = shown
            .uptime_ns
            .saturating_sub(link.last_activity_ms.saturating_mul(1_000_000));
        match ns / 1_000_000_000 {
            0 => "<1s".to_owned(),
            secs => duration(secs * 1_000_000_000),
        }
    };
    let plain = Style::default();
    let mut lines = vec![header(&columns, "")];
    for member in &shown.members {
        let link = shown
            .connections
            .iter()
            .find(|link| link.peer_route_slot == member.route_slot);
        let route = shown
            .routing
            .routes
            .iter()
            .find(|route| route.route_slot == member.route_slot);
        let link_colour = link.map_or(theme::TEXT_DIM, |link| {
            theme::connection_state_colour(&link.state)
        });
        let cells = vec![
            (member.route_slot.to_string(), plain),
            (
                member.state.clone(),
                Style::default().fg(theme::member_state_colour(&member.state)),
            ),
            (member.addr.clone(), plain),
            (ms(member.last_seen_ms), plain),
            (
                link.map_or_else(|| "–".to_owned(), |link| link.state.clone()),
                Style::default().fg(link_colour),
            ),
            (link.map_or_else(String::new, idle), plain),
            (
                route.map_or_else(String::new, |route| route.node_id.clone()),
                theme::dim_style(),
            ),
        ];
        lines.push(row("", &columns, cells));
    }
    lines.push(Line::default());
    lines
}

fn counter_lines(shown: &Snapshot, width: usize) -> Vec<Line<'static>> {
    const VALUE: usize = 9;
    /// The groups that say most about a program, before the rest.
    const FIRST: [&str; 5] = ["app", "actors", "supervisor", "mailbox", "scheduler"];
    let series = shown.metrics.runtime_series.as_deref().unwrap_or_default();
    let mut lines = Vec::new();
    let mut groups: Vec<(&str, Vec<(&str, String)>)> = Vec::new();
    for metric in series {
        let (group, name) = metric.name.split_once('.').unwrap_or(("", &metric.name));
        let value = if name.contains("bytes") {
            bytes(metric.value)
        } else if name.contains("_ns") {
            duration(metric.value)
        } else {
            count(metric.value)
        };
        match groups.iter_mut().find(|(other, _)| *other == group) {
            Some((_, cells)) => cells.push((name, value)),
            None => groups.push((group, vec![(name, value)])),
        }
    }
    groups.sort_by_key(|(group, _)| {
        let first = FIRST.iter().position(|name| name == group);
        first.unwrap_or(FIRST.len() + usize::from(*group == "observe"))
    });
    let names = groups.iter().flat_map(|(_, cells)| cells);
    let label = names.map(|(name, _)| name.len()).max().unwrap_or(0) + GAP.len();
    let across = (width / (label + VALUE + 3)).max(1);
    for (group, cells) in groups {
        lines.push(Line::from(vec![
            Span::raw("  "),
            Span::styled(group.to_owned(), theme::muted_style()),
        ]));
        for chunk in cells.chunks(across) {
            let mut spans = vec![Span::raw("  ")];
            for (name, value) in chunk {
                spans.push(dim(fit(name, label, Align::Left)));
                spans.push(Span::raw(fit(value, VALUE, Align::Right)));
                spans.push(Span::raw("   "));
            }
            lines.push(Line::from(spans));
        }
    }
    lines
}

// ---------------------------------------------------------------------------
// Waiting and keys
// ---------------------------------------------------------------------------

fn draw_waiting(f: &mut Frame, area: Rect) {
    let lines = [
        ("hew observe app.hew", "build, start and follow"),
        ("HEW_PPROF=auto ./app", "a built program"),
        ("hew observe --list", "programs found"),
        ("hew observe --addr host:6060", "a program elsewhere"),
    ]
    .map(|(command, text)| Line::from(vec![Span::raw(format!("  {command:<32}")), dim(text)]));
    let mut all = vec![Line::default()];
    all.extend(lines);
    f.render_widget(Paragraph::new(all), area);
}

fn draw_help(f: &mut Frame, area: Rect) {
    const KEYS: [(&str, &str); 15] = [
        ("1-6  tab", "view"),
        ("↑ ↓  j k", "row"),
        ("PgUp PgDn", "page"),
        ("⏎  → ←", "open, close"),
        ("e", "events of this actor, or of all"),
        ("s", "sort"),
        ("/", "filter by words"),
        ("space", "freeze"),
        ("[ ]", "node"),
        ("r", "read now"),
        ("?", "keys"),
        ("q", "quit"),
        ("FOR", "time on this message"),
        ("WAIT", "from send to turn"),
        ("TURN", "from turn to its end"),
    ];
    let [_, side] = Layout::horizontal([Constraint::Min(0), Constraint::Length(50)]).areas(area);
    let height = u16::try_from(KEYS.len())
        .unwrap_or(u16::MAX)
        .min(side.height);
    let popup = Rect { height, ..side };
    let lines: Vec<Line<'_>> = KEYS
        .iter()
        .map(|(key, text)| {
            Line::from(vec![
                Span::styled(format!(" {key:<11}"), theme::key_style()),
                Span::raw(*text),
            ])
        })
        .collect();
    f.render_widget(Clear, popup);
    f.render_widget(
        Paragraph::new(lines).style(Style::default().bg(theme::HEADER_BG)),
        popup,
    );
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::engine::session::Session;
    use crate::tui::demo;
    use hew_observe_protocol::RuntimeSeries;
    use ratatui::backend::TestBackend;
    use ratatui::Terminal;

    fn render(app: &mut App, width: u16, height: u16) -> Vec<String> {
        let mut terminal = Terminal::new(TestBackend::new(width, height)).expect("terminal");
        terminal.draw(|frame| draw(frame, app)).expect("draw");
        let buffer = terminal.backend().buffer().clone();
        (0..height)
            .map(|y| {
                let line: String = (0..width).map(|x| buffer[(x, y)].symbol()).collect();
                line.trim_end().to_owned()
            })
            .collect()
    }

    fn line<'a>(screen: &'a [String], part: &str) -> &'a str {
        screen
            .iter()
            .find(|line| line.contains(part))
            .unwrap_or_else(|| panic!("no {part:?} in\n{}", screen.join("\n")))
    }

    fn open(app: &mut App, name: &str) {
        let actors = &app.session.now.system.actors;
        let actor = actors.iter().find(|actor| actor.name == name).expect(name);
        app.expanded.insert(RowKey::Actor(actor.key));
    }

    #[test]
    fn an_actor_row_shows_its_handler_its_wait_and_for_how_long() {
        let mut app = App::new(demo::session());
        let screen = render(&mut app, 140, 30);
        let orders = line(&screen, "Orders#1");
        for part in ["waiting", "place", "reply Payments#12"] {
            assert!(orders.contains(part), "{part}: {orders}");
        }
        assert!(line(&screen, "Mailer#3").contains("506"));
    }

    #[test]
    fn an_open_actor_shows_its_chain_its_crash_and_its_events() {
        let mut app = App::new(demo::session());
        open(&mut app, "Web#7");
        open(&mut app, "Payments#12");
        let screen = render(&mut app, 140, 40);
        assert!(line(&screen, "waits ").contains("→ Orders#1 place → Payments#12 charge running"));
        assert!(line(&screen, "crash ").contains("UserPanic  shop.hew:10:39  Payments.charge"));
        line(&screen, "card declined twice for order 210");
        assert!(line(&screen, "waited by").contains("Orders#1"));
        assert!(line(&screen, "events").contains("Orders#1 → Payments#12 charge"));
    }

    #[test]
    fn the_header_gives_up_its_least_telling_numbers_first() {
        let shown = |width| {
            let mut app = App::new(demo::session());
            render(&mut app, width, 12).swap_remove(0)
        };
        let full = shown(160);
        for label in [
            "up", "actors", "running", "sleeping", "crashes", "queued", "mem",
        ] {
            assert!(full.contains(&format!("  {label} ")), "{label}: {full}");
        }
        for width in [40, 60, 80, 100] {
            let line = shown(width);
            assert!(line.contains("  crashes "), "{width}: {line}");
            assert!(!line.contains("  sleeping "), "{width}: {line}");
            // Every number is whole: its end is the end of the full header's.
            let last = line.split_whitespace().last().expect("a number");
            assert!(
                full.split_whitespace().any(|word| word == last),
                "{width}: {line}"
            );
        }
    }

    #[test]
    fn a_filter_finds_the_crash_among_the_events() {
        let mut app = App::new(demo::session());
        app.open(Tab::Events);
        let all = render(&mut app, 120, 40).len();
        "crash payments".clone_into(app.filter_mut());
        let screen = render(&mut app, 120, 40);
        assert!(all > 0 && !app.rows.is_empty());
        assert!(line(&screen, "✕ crash").contains("Payments#"));
        assert!(!screen.iter().any(|line| line.contains("● send")));
        line(&screen, "/crash payments");
    }

    #[test]
    fn the_first_selected_row_is_one_that_opens() {
        let mut app = App::new(demo::session());
        for tab in [Tab::Map, Tab::Actors] {
            app.open(tab);
            render(&mut app, 120, 40);
            app.toggle();
            assert_eq!(app.expanded.len(), 1, "{tab:?}");
            render(&mut app, 120, 40);
            app.toggle();
            assert!(app.expanded.is_empty(), "{tab:?}");
        }
        app.open(Tab::Map);
        render(&mut app, 120, 40);
        let selected = app.cursor().row;
        assert!(!matches!(app.rows[selected], RowKey::Source(_)));
    }

    #[test]
    fn a_metric_keeps_its_whole_name() {
        let mut app = App::new(demo::session());
        app.open(Tab::Node);
        let name = "attributed_turn_duration_ns_total";
        app.session.now.metrics.runtime_series = Some(vec![
            RuntimeSeries {
                name: "observe.hot_enabled".to_owned(),
                value: 1,
                ..RuntimeSeries::default()
            },
            RuntimeSeries {
                name: format!("actors.{name}"),
                value: 5,
                ..RuntimeSeries::default()
            },
        ]);
        let screen = render(&mut app, 80, 40);
        line(&screen, name);
        let at = |part: &str| screen.iter().position(|line| line.contains(part));
        assert!(at(name) < at("hot_enabled"));
    }

    #[test]
    fn a_program_that_was_never_read_shows_no_numbers() {
        let mut app = App::new(Session::tcp(&["localhost:1".to_owned()]).expect("session"));
        app.session.status = ConnectionStatus::Disconnected;
        assert_eq!(render(&mut app, 100, 12)[0], " localhost:1 ○");
    }

    #[test]
    fn the_waits_view_hangs_each_waiter_below_what_it_waits_for() {
        let mut app = App::new(demo::session());
        app.open(Tab::Waits);
        let screen = render(&mut app, 120, 30);
        assert!(line(&screen, "┌ Ledger#10").contains("reply Audit#11"));
        line(&screen, "└ Audit#11");
        let at = |part: &str| screen.iter().position(|line| line.contains(part));
        assert!(at("Payments#12 ") < at("└ Orders#1"));
        assert!(at("└ Orders#1") < at("  └ Web#7"));
    }

    #[test]
    fn the_map_hangs_each_receiver_below_its_sender() {
        let mut app = App::new(demo::session());
        app.open(Tab::Map);
        let screen = render(&mut app, 140, 30);
        let at = |part: &str| screen.iter().position(|line| line.contains(part));
        assert!(at("main") < at("└ Web"));
        assert!(at("└ Web") < at("  └ Orders"));
        let mailer = line(&screen, "Mailer");
        for part in ["send", "10", "506/1024"] {
            assert!(mailer.contains(part), "{part}: {mailer}");
        }
    }

    #[test]
    fn an_open_path_shows_each_handler_and_its_percentiles() {
        let mut app = App::new(demo::session());
        app.open(Tab::Map);
        app.expanded.insert(RowKey::Path(
            Sender::Actor("Orders".to_owned()),
            "Payments".to_owned(),
        ));
        let screen = render(&mut app, 140, 40);
        let charge = screen
            .iter()
            .position(|line| line.contains("charge") && line.contains("started"))
            .expect("the handler's line");
        for (offset, part) in [(1, "queued"), (2, "handling")] {
            let line = &screen[charge + offset];
            assert!(line.contains(part) && line.contains("p99"), "{line}");
        }
    }

    #[test]
    fn narrow_terminals_keep_the_name_state_and_wait() {
        for width in [40, 60, 80, 100] {
            for &tab in App::new(demo::session()).tabs() {
                let mut app = App::new(demo::session());
                app.open(tab);
                app.help = width == 40;
                render(&mut app, width, 12);
            }
        }
        let mut app = App::new(demo::session());
        let screen = render(&mut app, 80, 30);
        let orders = line(&screen, "Orders#1");
        assert!(
            orders.contains("waiting") && orders.contains("reply Paym"),
            "{orders}"
        );
    }

    #[test]
    fn the_selection_scrolls_an_open_row_into_view() {
        let mut app = App::new(demo::session());
        render(&mut app, 140, 9);
        for _ in 0..app.rows.len() {
            app.step(1);
        }
        app.toggle();
        let screen = render(&mut app, 140, 9);
        line(&screen, "crash ");
    }

    #[cfg(unix)]
    #[test]
    fn without_a_program_the_commands_that_start_one_are_listed() {
        let mut app = App::new(Session::waiting());
        let screen = render(&mut app, 100, 12);
        line(&screen, "no program");
        line(&screen, "hew observe app.hew");
    }

    #[test]
    fn several_nodes_show_which_one_answers() {
        let nodes = ["alpha:6060".to_owned(), "beta:6061".to_owned()];
        let mut app = App::new(Session::tcp(&nodes).expect("session"));
        let screen = render(&mut app, 100, 12);
        assert!(screen[0].contains("alpha:6060") && screen[0].contains("0/2 nodes"));
        line(&screen, "[ ]");
    }

    #[test]
    fn a_link_shows_for_how_long_it_has_been_quiet() {
        let mut app = App::new(demo::session());
        app.tab = Tab::Node;
        let now = &mut app.session.now;
        now.uptime_ns = 90_000_000_000;
        now.connections = [(2, 90_400), (3, 85_000)]
            .map(|(peer_route_slot, last_activity_ms)| ConnectionInfo {
                peer_route_slot,
                last_activity_ms,
                state: "active".to_owned(),
                ..ConnectionInfo::default()
            })
            .into();
        let screen = render(&mut app, 140, 30);
        assert!(line(&screen, "10.0.0.2:7000").ends_with("<1s"));
        assert!(line(&screen, "10.0.0.3:7000").ends_with("5.0s"));
    }
}
