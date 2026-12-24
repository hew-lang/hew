//! What the terminal shows: the view, its selection and its order.

use std::collections::BTreeSet;

use crate::engine::events::TraceActorKey;
use crate::engine::map::Sender;
use crate::engine::session::{Session, Snapshot};
use crate::engine::system::{Actor, ActorKey, Node};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tab {
    Actors,
    Map,
    Waits,
    Events,
    Node,
    /// What a program that this observer started has written.
    Output,
}

const TABS: [Tab; 6] = [
    Tab::Actors,
    Tab::Map,
    Tab::Waits,
    Tab::Events,
    Tab::Node,
    Tab::Output,
];

impl Tab {
    pub const fn title(self) -> &'static str {
        match self {
            Self::Actors => "Actors",
            Self::Map => "Map",
            Self::Waits => "Waits",
            Self::Events => "Events",
            Self::Node => "Node",
            Self::Output => "Output",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Sort {
    Tree,
    State,
    Queue,
    Rate,
    Turn,
}

const SORTS: [Sort; 5] = [Sort::Tree, Sort::State, Sort::Queue, Sort::Rate, Sort::Turn];

/// What a row stands for, so a selection survives new data and new orders.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum RowKey {
    Actor(ActorKey),
    Role(String),
    Event(String, u64),
    Path(Sender, String),
    Source(Sender),
    Line(usize),
}

/// The selected row of a view and the first line it shows.
#[derive(Debug, Clone, Default)]
pub struct Cursor {
    pub key: Option<RowKey>,
    pub row: usize,
    pub top: usize,
}

impl Cursor {
    /// Follow the selected row to its place among `keys`, or stay at the same
    /// place once it is gone.
    pub fn settle(&mut self, keys: &[RowKey]) {
        self.row = self
            .key
            .as_ref()
            .and_then(|key| keys.iter().position(|other| other == key))
            .unwrap_or(self.row)
            .min(keys.len().saturating_sub(1));
        if self.key.is_some() {
            self.key = keys.get(self.row).cloned();
        }
    }

    pub fn step(&mut self, keys: &[RowKey], by: isize) {
        self.settle(keys);
        self.row = self
            .row
            .saturating_add_signed(by)
            .min(keys.len().saturating_sub(1));
        self.key = keys.get(self.row).cloned();
    }
}

/// An actor of the list and its depth in the tree.
#[derive(Debug, Clone, Copy)]
pub enum Listed<'a> {
    Node(&'a Node),
    Actor(&'a Actor),
}

#[derive(Debug)]
pub struct App {
    pub session: Session,
    /// The state shown while the display is frozen. Reading goes on.
    pub frozen: Option<Snapshot>,
    pub tab: Tab,
    pub cursors: [Cursor; TABS.len()],
    pub expanded: BTreeSet<RowKey>,
    pub sort: Sort,
    /// What each view is filtered by.
    pub filters: [String; TABS.len()],
    pub filter_active: bool,
    /// Show only the events of this actor.
    pub events_of: Option<TraceActorKey>,
    pub help: bool,
    /// The rows of the last frame, in order.
    pub rows: Vec<RowKey>,
    /// Lines the last frame had room for.
    pub page: usize,
}

impl App {
    pub fn new(session: Session) -> Self {
        Self {
            session,
            frozen: None,
            tab: Tab::Actors,
            cursors: Default::default(),
            expanded: BTreeSet::new(),
            sort: Sort::Tree,
            filters: Default::default(),
            filter_active: false,
            events_of: None,
            help: false,
            rows: Vec::new(),
            page: 1,
        }
    }

    pub fn filter(&self) -> &str {
        &self.filters[self.tab as usize]
    }

    pub fn filter_mut(&mut self) -> &mut String {
        &mut self.filters[self.tab as usize]
    }

    /// Whether the open view is a list that a filter can shorten.
    pub fn can_filter(&self) -> bool {
        matches!(self.tab, Tab::Actors | Tab::Events | Tab::Output)
    }

    pub fn shown(&self) -> &Snapshot {
        self.frozen.as_ref().unwrap_or(&self.session.now)
    }

    /// The views of this session. Only a program that the observer started
    /// has output to show.
    pub fn tabs(&self) -> &'static [Tab] {
        let output = usize::from(self.session.program().is_none());
        &TABS[..TABS.len() - output]
    }

    /// Look at the started program. A program that ends without any actor has
    /// only its output to show.
    pub fn poll_program(&mut self) -> bool {
        let running = |app: &Self| app.session.program().is_some_and(|p| p.end.is_none());
        let was_running = running(self);
        let news = self.session.poll_program();
        if was_running
            && !running(self)
            && self.tab == Tab::Actors
            && self.session.now.system.actors.is_empty()
        {
            self.open(Tab::Output);
        }
        news
    }

    pub fn cursor(&mut self) -> &mut Cursor {
        &mut self.cursors[self.tab as usize]
    }

    pub fn step(&mut self, by: isize) {
        let rows = std::mem::take(&mut self.rows);
        let output = self.tab == Tab::Output;
        let cursor = self.cursor();
        cursor.step(&rows, by);
        // On the last line the view follows the output again.
        if output && cursor.row + 1 >= rows.len() {
            cursor.key = None;
        }
        self.rows = rows;
    }

    pub fn open(&mut self, tab: Tab) {
        self.tab = tab;
        self.rows.clear();
    }

    pub fn next_tab(&mut self, forward: bool) {
        let tabs = self.tabs();
        let by = if forward { 1 } else { tabs.len() - 1 };
        self.open(tabs[(self.tab as usize + by) % tabs.len()]);
    }

    pub fn toggle_freeze(&mut self) {
        self.frozen = match self.frozen {
            Some(_) => None,
            None => Some(self.session.now.clone()),
        };
    }

    pub fn cycle_sort(&mut self) {
        let at = SORTS
            .iter()
            .position(|sort| *sort == self.sort)
            .unwrap_or(0);
        self.sort = SORTS[(at + 1) % SORTS.len()];
    }

    fn selected(&self) -> Option<&RowKey> {
        self.rows.get(self.cursors[self.tab as usize].row)
    }

    /// Open or close the selected row.
    pub fn toggle(&mut self) {
        let Some(key) = self.selected().cloned() else {
            return;
        };
        self.cursor().key = Some(key.clone());
        if !self.expanded.remove(&key) {
            self.expanded.insert(key);
        }
    }

    pub fn set_expanded(&mut self, open: bool) {
        let Some(key) = self.selected().cloned() else {
            return;
        };
        self.cursor().key = Some(key.clone());
        if open {
            self.expanded.insert(key);
        } else {
            self.expanded.remove(&key);
        }
    }

    /// How trace events name `actor`.
    pub fn trace_key(&self, actor: &Actor) -> Option<TraceActorKey> {
        let origin = actor.info.origin.as_ref()?;
        // A crash does not name its producer: take the one that traces now.
        let producer_instance_id = if actor.is_gone() {
            let latest = self.shown().trace.events.last()?;
            latest.producer_instance_id.clone()
        } else {
            origin.producer_instance_id.clone()
        };
        Some(TraceActorKey {
            producer_instance_id,
            actor_id: origin.identity.actor_id,
            spawn_serial: origin.identity.spawn_serial,
        })
    }

    /// Show the events of the selected actor, or of every actor again.
    pub fn follow_events(&mut self) {
        let actor = match self.selected() {
            Some(RowKey::Actor(key)) => {
                let actors = &self.shown().system.actors;
                actors.iter().find(|actor| actor.key == *key)
            }
            _ => None,
        };
        self.events_of = actor.and_then(|actor| self.trace_key(actor));
        if self.events_of.is_some() {
            self.open(Tab::Events);
        }
    }

    /// The actors to list: the tree, or a flat order by the sorted column.
    pub fn listed(&self) -> Vec<Listed<'_>> {
        let system = &self.shown().system;
        let filter = &self.filters[Tab::Actors as usize];
        if self.sort == Sort::Tree && filter.is_empty() {
            return system.tree.iter().map(Listed::Node).collect();
        }
        let mut actors: Vec<&Actor> = system
            .tree
            .iter()
            .filter_map(|node| match node {
                Node::Actor { index, .. } => Some(&system.actors[*index]),
                Node::Supervisor { .. } | Node::Vacant { .. } => None,
            })
            .filter(|actor| matches(actor, filter))
            .collect();
        let descending = |left: f64, right: f64| right.total_cmp(&left);
        match self.sort {
            Sort::Tree => {}
            Sort::State => actors.sort_by_key(|actor| actor.phase),
            Sort::Queue => actors.sort_by_key(|actor| std::cmp::Reverse(actor.queued())),
            Sort::Rate => actors.sort_by(|left, right| {
                descending(left.rate.unwrap_or(0.0), right.rate.unwrap_or(0.0))
            }),
            Sort::Turn => actors.sort_by_key(|actor| std::cmp::Reverse(actor.turn_ns)),
        }
        actors.into_iter().map(Listed::Actor).collect()
    }
}

/// Whether the name, role, state, handler or wait of `actor` holds `filter`.
fn matches(actor: &Actor, filter: &str) -> bool {
    let texts = [
        Some(actor.name.as_str()),
        actor.role.as_deref(),
        Some(actor.phase.label()),
        actor.handler(),
        actor.wait(),
    ];
    holds(texts.into_iter().flatten(), filter)
}

/// Whether each word of `filter` is in one of `texts`, in any case.
pub fn holds<'a>(texts: impl IntoIterator<Item = &'a str>, filter: &str) -> bool {
    if filter.is_empty() {
        return true;
    }
    let texts: Vec<String> = texts.into_iter().map(str::to_lowercase).collect();
    filter
        .to_lowercase()
        .split_whitespace()
        .all(|word| texts.iter().any(|text| text.contains(word)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tui::demo;

    fn app() -> App {
        App::new(demo::session())
    }

    fn names(app: &App) -> Vec<String> {
        app.listed()
            .into_iter()
            .map(|listed| match listed {
                Listed::Actor(actor) => actor.name.clone(),
                Listed::Node(node) => format!("{node:?}"),
            })
            .collect()
    }

    #[test]
    fn the_filter_matches_names_states_handlers_and_waits() {
        let mut app = app();
        for (filter, expected) in [
            ("mailer", vec!["Mailer#3"]),
            ("reply", vec!["Orders#1", "Web#7", "Ledger#10", "Audit#11"]),
            ("charge", vec!["Payments#12"]),
            ("WAITING ledger", vec!["Ledger#10"]),
        ] {
            filter.clone_into(app.filter_mut());
            assert_eq!(names(&app), expected, "{filter}");
        }
    }

    #[test]
    fn each_sort_orders_by_its_column() {
        let mut app = app();
        app.sort = Sort::Queue;
        assert_eq!(names(&app)[0], "Mailer#3");
        app.sort = Sort::Turn;
        assert_eq!(names(&app)[0], "Mailer#3");
        app.sort = Sort::State;
        assert_eq!(names(&app)[0], "Import#9");
        for _ in SORTS {
            app.cycle_sort();
        }
        assert_eq!(app.sort, Sort::State);
    }

    #[test]
    fn a_selection_follows_its_row_and_stays_near_when_the_row_ends() {
        let line = |at| RowKey::Line(at);
        let mut cursor = Cursor::default();
        cursor.step(&[line(1), line(2), line(3)], 1);
        assert_eq!(cursor.key, Some(line(2)));
        cursor.settle(&[line(9), line(1), line(2)]);
        assert_eq!(cursor.row, 2);
        cursor.settle(&[line(9), line(1)]);
        assert_eq!((cursor.row, cursor.key), (1, Some(line(1))));
    }

    #[test]
    fn a_frozen_display_keeps_its_state_while_the_session_reads_on() {
        let mut app = app();
        app.toggle_freeze();
        app.session.now.metrics.timestamp_secs += 10;
        let at = app.session.now.metrics.timestamp_secs;
        assert_eq!(app.shown().metrics.timestamp_secs, at - 10);
        app.toggle_freeze();
        assert_eq!(app.shown().metrics.timestamp_secs, at);
    }
}
