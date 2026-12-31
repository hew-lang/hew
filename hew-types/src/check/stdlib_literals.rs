//! Compile-time validation of constant arguments to standard-library APIs.
//!
//! Runs after type inference and constant evaluation have settled so every
//! call site carries its resolved declaration (`selected_callable_declaration_at`)
//! and every `const` binding has its evaluated [`ConstantValue`].
//!
//! Severity follows runtime behaviour:
//! - Unconditionally panicking preconditions (such as `protobuf.Message` field
//!   numbers outside `1..=536870911`) emit a hard compile error
//!   ([`TypeErrorKind::InvalidStdlibArgument`], `E_INVALID_STDLIB_ARG`).
//! - Fallible `Result`/`fails` parsers and constructors called with provably
//!   invalid constant arguments emit [`LintId::InvalidStdlibLiteral`] (default
//!   `Warn`, suppressible with `// hew:allow(invalid_stdlib_literal)` and
//!   promotable with `--deny invalid_stdlib_literal`) so runtime error-path
//!   tests continue to compile while developers receive immediate feedback.

use hew_parser::ast::{CallArg, Expr, Program, Span, Spanned};

use crate::error::TypeErrorKind;
use crate::ty::Ty;

use super::compile_time_checks::walk_item_bodies;
use super::lints::LintId;
use super::types::SpanKey;
use super::{Checker, NodeVisitor};

/// Built-in rendered Prometheus series names owned by `hew-runtime/src/observe.rs`.
/// Any user metric whose rendered name (`.` -> `_`) matches one of these is
/// rejected at registration time.
const RESERVED_RENDERED_METRIC_NAMES: &[&str] = &[
    "observe_hot_enabled",
    "heap_live_bytes",
    "heap_allocated_total",
    "heap_freed_total",
    "heap_allocations_total",
    "collection_retains_total",
    "collection_detaches_total",
    "collection_copied_elements_total",
    "collection_copied_bytes_total",
    "collection_traversed_slots_total",
    "string_copied_bytes_total",
    "string_retains_total",
    "heap_frees_total",
    "scheduler_workers",
    "scheduler_runnable_actors",
    "scheduler_runnable_coroutines",
    "scheduler_queue_depth",
    "scheduler_steals_total",
    "scheduler_parks_total",
    "scheduler_unparks_total",
    "actors_live",
    "actors_turns_total",
    "actors_turn_duration_ns_total",
    "actors_attributed_turns_total",
    "actors_attributed_turn_duration_ns_total",
    "actors_crashes_total",
    "actors_restarts_total",
    "supervisor_giveups_total",
    "mailbox_depth",
    "mailbox_depth_max",
    "mailbox_depth_p99",
    "coroutines_live",
    "coroutines_suspended",
    "coroutines_resumes_total",
    "coroutines_suspends_total",
    "coroutines_frame_bytes_live",
    "threads_blocking_count",
    "reactor_registrations_live",
    "reactor_ready_events_total",
    "io_handles_live",
    "pool_threads",
    "pool_saturations_total",
    "node_peers",
    "node_routes",
    "node_gossip_in_total",
    "node_gossip_out_total",
    "node_pending_asks",
    "swim_alive",
    "swim_suspect",
    "swim_dead",
    "swim_quarantined",
    "registry_names",
    "registry_conflicts_total",
    // Per-handler / per-child / mailbox-loss / self-metric series:
    "actors_attributed_turns_by_handler_total",
    "actors_attributed_turn_duration_ns_by_handler_total",
    "supervisor_restarts_by_child_total",
    "mailbox_dropped_new_total",
    "mailbox_dropped_old_total",
    "mailbox_coalesced_total",
    "mailbox_dropped_on_stop_total",
    "mailbox_dropped_on_stop_by_type_total",
    "hew_metrics_names_dropped_total",
    "hew_metrics_series_dropped_total",
    "hew_metrics_invalid_ops_total",
    "hew_metrics_collision_rejected_total",
];

const METRICS_MAX_NAME_LEN: usize = 255;
const PROTOBUF_MAX_FIELD_NUMBER: i128 = 536_870_911;
const PASSWORD_MAX_COST: i128 = 2_147_483_647;

struct StdlibLiteralVisitor<'a> {
    checker: &'a mut Checker,
}

impl NodeVisitor for StdlibLiteralVisitor<'_> {
    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        match expr {
            Expr::Call { args, .. } => {
                self.checker.check_stdlib_call(span, None, args);
            }
            Expr::MethodCall { receiver, args, .. } => {
                self.checker.check_stdlib_call(span, Some(receiver), args);
            }
            _ => {}
        }
    }
}

impl Checker {
    /// Validate provably invalid constant arguments to standard-library calls
    /// across all non-stdlib items after types and constants have settled.
    pub(super) fn check_stdlib_literals(&mut self, program: &Program) {
        let saved_idx = self.current_module_idx;
        let saved_module = self.current_module.take();

        self.current_module_idx = 0;
        self.current_module = None;
        for (item, _) in &program.items {
            let mut visitor = StdlibLiteralVisitor { checker: self };
            walk_item_bodies(item, &mut visitor);
        }

        let (module_order, span_indices) = match &program.module_graph {
            Some(mg) => (
                mg.topo_order
                    .iter()
                    .filter(|mod_id| **mod_id != mg.root)
                    .cloned()
                    .collect::<Vec<_>>(),
                Some(std::sync::Arc::clone(&self.file_span_indices)),
            ),
            None => (Vec::new(), None),
        };

        for mod_id in &module_order {
            if mod_id.segments.len() >= 2
                && matches!(
                    mod_id.segments.first().map(|segment| segment.as_str()),
                    Some("std" | "hew" | "ecosystem")
                )
            {
                continue;
            }
            let Some(module) = program
                .module_graph
                .as_ref()
                .and_then(|mg| mg.modules.get(mod_id))
            else {
                continue;
            };
            let module_name = mod_id.dotted();
            let module_base = span_indices
                .as_ref()
                .and_then(|indices| indices.module_base(mod_id))
                .unwrap_or_default();
            for (item_idx, (item, _)) in module.items.iter().enumerate() {
                let module_idx = span_indices
                    .as_ref()
                    .and_then(|indices| indices.item_index(mod_id, item_idx))
                    .unwrap_or(module_base);
                let item_source = program
                    .module_graph
                    .as_ref()
                    .and_then(|mg| mg.item_source(mod_id, item_idx))
                    .or_else(|| module.source_paths.first());
                let source_module = self
                    .item_file_routing_token(Some(&module_name), item_source)
                    .unwrap_or_else(|| module_name.clone());
                self.current_module_idx = module_idx;
                self.current_module = Some(source_module);
                let mut visitor = StdlibLiteralVisitor { checker: self };
                walk_item_bodies(item, &mut visitor);
            }
        }

        self.current_module_idx = saved_idx;
        self.current_module = saved_module;
    }

    // ── Call-site dispatch ───────────────────────────────────────────────

    fn emit_stdlib_warning(&mut self, span: &Span, message: String, suggestion: String) {
        let module = self.current_diagnostic_source_module();
        self.emit_main_pass_lint(
            LintId::InvalidStdlibLiteral,
            span,
            module.as_deref(),
            message,
            suggestion,
        );
    }

    #[expect(
        clippy::too_many_lines,
        reason = "single authoritative dispatch table mapping stdlib module/function to literal validator"
    )]
    fn check_stdlib_call(
        &mut self,
        call_span: &Span,
        receiver: Option<&Spanned<Expr>>,
        args: &[CallArg],
    ) {
        let key = SpanKey::in_module(call_span, self.current_module_idx);
        let Some(def_id) = self.selected_callable_declaration_at(&key) else {
            return;
        };
        let Some(module_id) = self.defs.module(def_id) else {
            return;
        };
        let module_path = self.defs.module_path(module_id).to_owned();
        let fn_name = self.defs.name(def_id).as_str().to_owned();
        let owner_name = self
            .defs
            .owner(def_id)
            .map(|owner| self.defs.name(owner).as_str().to_owned());
        let receiver_key = receiver.and_then(|r| match self.settled_ty_at(&r.1) {
            Some(Ty::Named { head, .. }) => Some(head.registry_key()),
            _ => None,
        });

        match (
            module_path.as_str(),
            owner_name.as_deref(),
            fn_name.as_str(),
        ) {
            // ── String-literal patterns, formats and identifiers ───
            ("std.text.regex", None, "new") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "pattern") {
                    if let Some(pattern) = self.eval_const_string(arg) {
                        if let Err(err) = regex::Regex::new(&pattern) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!("invalid regular expression in `regex.new`: {err}"),
                                "fix the regex pattern syntax before calling `regex.new`".into(),
                            );
                        }
                    }
                }
            }
            ("std.metrics", None, "counter" | "gauge" | "histogram" | "histogram_with_buckets") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "name") {
                    if let Some(name) = self.eval_const_string(arg) {
                        if let Some(reason) = validate_metric_name(&name) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid metric name `{name}` in `metrics.{fn_name}`: {reason}"
                                ),
                                "use `[a-zA-Z_:][a-zA-Z0-9_:.]*` (at most 255 bytes) without colliding with runtime built-in metrics".into(),
                            );
                        }
                    }
                }
            }
            ("std.os", None, "set_env") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "name") {
                    if let Some(name) = self.eval_const_string(arg) {
                        if let Some(reason) = validate_env_name(&name) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid environment variable name in `os.set_env`: {reason}"
                                ),
                                "provide a non-empty variable name containing neither `=` nor NUL"
                                    .into(),
                            );
                        }
                    }
                }
                if let Some(arg) = arg_by_pos_or_name(args, 1, "value") {
                    if let Some(value) = self.eval_const_string(arg) {
                        if value.contains('\0') {
                            self.emit_stdlib_warning(
                                &arg.1,
                                "invalid environment variable value in `os.set_env`: value contains a NUL byte".into(),
                                "remove NUL bytes from the environment variable value".into(),
                            );
                        }
                    }
                }
            }
            ("std.os", None, "remove_env") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "name") {
                    if let Some(name) = self.eval_const_string(arg) {
                        if let Some(reason) = validate_env_name(&name) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid environment variable name in `os.remove_env`: {reason}"
                                ),
                                "provide a non-empty variable name containing neither `=` nor NUL"
                                    .into(),
                            );
                        }
                    }
                }
            }
            ("std.time.cron", None, "parse") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "text") {
                    if let Some(text) = self.eval_const_string(arg) {
                        if let Some(reason) = validate_cron_expr(&text) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid cron expression `{text}` in `cron.parse`: {reason}"
                                ),
                                "use a valid 5-, 6-, or 7-field cron expression or a standard macro (@yearly, @monthly, @weekly, @daily, @hourly)".into(),
                            );
                        }
                    }
                }
            }
            ("std.net.url", None, "parse") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "s") {
                    if let Some(url_text) = self.eval_const_string(arg) {
                        if let Err(reason) = url::Url::parse(&url_text) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!("invalid URL `{url_text}` in `url.parse`: {reason}"),
                                "provide an absolute URL with a valid scheme and authority".into(),
                            );
                        }
                    }
                }
            }
            (
                "std.net.ipnet",
                None,
                "cidr_contains" | "cidr_network" | "cidr_broadcast" | "cidr_hosts",
            ) => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "cidr") {
                    if let Some(cidr) = self.eval_const_string(arg) {
                        if let Some(reason) = validate_cidr(&cidr) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!("invalid CIDR `{cidr}` in `ipnet.{fn_name}`: {reason}"),
                                "use `<ipv4>/<0..=32>` or `<ipv6>/<0..=128>` notation".into(),
                            );
                        }
                    }
                }
                if fn_name == "cidr_contains" {
                    if let Some(arg) = arg_by_pos_or_name(args, 1, "ip") {
                        if let Some(ip) = self.eval_const_string(arg) {
                            if !is_valid_ipnet_ip(&ip) {
                                self.emit_stdlib_warning(
                                    &arg.1,
                                    format!("invalid IP address `{ip}` in `ipnet.cidr_contains`"),
                                    "provide a valid IPv4 or IPv6 address without a zone identifier"
                                        .into(),
                                );
                            }
                        }
                    }
                }
            }
            ("std.text.semver", None, "parse") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "s") {
                    if let Some(version) = self.eval_const_string(arg) {
                        if let Some(reason) = validate_semver(&version) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid semantic version `{version}` in `semver.parse`: {reason}"
                                ),
                                "use `major.minor.patch` with optional `-prerelease` and `+build` metadata".into(),
                            );
                        }
                    }
                }
            }
            ("std.time.datetime", None, "format" | "parse") => {
                if let Some(arg) = arg_by_pos_or_name(args, 1, "pattern") {
                    if let Some(pattern) = self.eval_const_string(arg) {
                        if let Some(reason) = validate_strftime(&pattern) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid datetime format `{pattern}` in `datetime.{fn_name}`: {reason}"
                                ),
                                "use strftime directives supported by `std.time.datetime` (for example `%Y-%m-%dT%H:%M:%S`)"
                                    .into(),
                            );
                        }
                    }
                }
            }

            // ── Constant numeric / duration bounds ─────────────────
            ("std.stream", None, "pipe") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "capacity") {
                    if let Some(cap) = self.eval_const_int(arg) {
                        if cap < 0 {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid capacity {cap} in `stream.pipe`: capacity must be >= 0"
                                ),
                                "pass a non-negative pipe capacity".into(),
                            );
                        }
                    }
                }
            }
            ("std.stream", Some("FixedWidth"), "new") => {
                if let Some(arg) = arg_by_pos_or_name(args, 0, "width") {
                    if let Some(width) = self.eval_const_int(arg) {
                        if width <= 0 {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid width {width} in `FixedWidth.new`: width must be positive"
                                ),
                                "pass a record width >= 1".into(),
                            );
                        }
                    }
                }
            }
            ("std.cache", None, "new") => {
                self.check_cache_limits(args, "cache.new");
            }
            ("std.cache", Some("Cache"), "set_limits") => {
                self.check_cache_limits(args, "Cache.set_limits");
            }
            ("std.net.tls", None, "connect") => {
                self.check_port_arg(args, 1, "tls.connect");
            }
            ("std.net.smtp", None, "connect" | "connect_tls" | "send" | "send_html") => {
                self.check_port_arg(args, 1, &format!("smtp.{fn_name}"));
            }
            ("std.random", None, "randint") => {
                self.check_random_range(args, "random.randint");
            }
            ("std.random", Some("Rng"), "range") => {
                self.check_random_range(args, "Rng.range");
            }
            ("std.crypto.password", None, "hash_custom") => {
                if let Some(arg) = arg_by_pos_or_name(args, 1, "cost") {
                    if let Some(cost) = self.eval_const_int(arg) {
                        if !(1..=PASSWORD_MAX_COST).contains(&cost) {
                            self.emit_stdlib_warning(
                                &arg.1,
                                format!(
                                    "invalid cost {cost} in `password.hash_custom`: cost must be in 1..={PASSWORD_MAX_COST}"
                                ),
                                "pass a positive Argon2 cost parameter in 1..=2147483647".into(),
                            );
                        }
                    }
                }
            }
            _ => {
                // Trait-dispatched receiver methods whose declaring owner may
                // be the trait (`MessageMethods`, `RequestMethods`) or impl.
                self.check_receiver_stdlib_method(
                    module_path.as_str(),
                    owner_name.as_deref(),
                    receiver_key,
                    fn_name.as_str(),
                    args,
                );
            }
        }
    }

    fn check_receiver_stdlib_method(
        &mut self,
        module_path: &str,
        owner_name: Option<&str>,
        receiver_key: Option<&str>,
        fn_name: &str,
        args: &[CallArg],
    ) {
        let is_protobuf_message = module_path == "std.encoding.protobuf"
            && (matches!(owner_name, Some("Message" | "MessageMethods"))
                || receiver_key == Some("std.encoding.protobuf.Message"));
        if is_protobuf_message
            && matches!(
                fn_name,
                "set_string" | "get_string" | "set_varint" | "get_varint" | "has_field"
            )
        {
            if let Some(arg) = arg_by_pos_or_name(args, 0, "field_number") {
                if let Some(field_number) = self.eval_const_int(arg) {
                    if !(1..=PROTOBUF_MAX_FIELD_NUMBER).contains(&field_number) {
                        self.report_error(
                            TypeErrorKind::InvalidStdlibArgument,
                            &arg.1,
                            format!(
                                "protobuf field number {field_number} in `Message.{fn_name}` is outside 1..={PROTOBUF_MAX_FIELD_NUMBER} and will panic at run time"
                            ),
                        );
                    }
                }
            }
            return;
        }

        let is_http_request = module_path == "std.net.http.server"
            && (matches!(owner_name, Some("Request" | "RequestMethods"))
                || receiver_key == Some("std.net.http.server.Request"));
        if is_http_request
            && matches!(
                fn_name,
                "respond" | "respond_text" | "respond_json" | "respond_stream"
            )
        {
            if let Some(arg) = arg_by_pos_or_name(args, 0, "status") {
                if let Some(status) = self.eval_const_int(arg) {
                    if !(100..=599).contains(&status) {
                        self.emit_stdlib_warning(
                            &arg.1,
                            format!(
                                "invalid HTTP status code {status} in `Request.{fn_name}`: status must be in 100..=599"
                            ),
                            "use a valid HTTP status code in 100..=599".into(),
                        );
                    }
                }
            }
        }
    }

    fn check_cache_limits(&mut self, args: &[CallArg], callee: &str) {
        if let Some(cap_arg) = arg_by_pos_or_name(args, 0, "capacity") {
            if let Some(inner) = unwrap_option_some(cap_arg) {
                if let Some(cap) = self.eval_const_int(inner) {
                    if cap < 0 {
                        self.emit_stdlib_warning(
                            &inner.1,
                            format!(
                                "invalid capacity {cap} in `{callee}`: capacity must be non-negative"
                            ),
                            "pass `.Some(n)` with `n >= 0` or `.None` for an unbounded cache"
                                .into(),
                        );
                    }
                }
            }
        }
        if let Some(ttl_arg) = arg_by_pos_or_name(args, 1, "ttl") {
            if let Some(inner) = unwrap_option_some(ttl_arg) {
                if let Some(ns) = self.eval_const_duration(inner) {
                    if ns < 0 {
                        self.emit_stdlib_warning(
                            &inner.1,
                            format!("invalid TTL in `{callee}`: TTL must be non-negative"),
                            "pass `.Some(d)` with `d >= 0ns` or `.None` for no expiry".into(),
                        );
                    }
                }
            }
        }
    }

    fn check_port_arg(&mut self, args: &[CallArg], pos: usize, callee: &str) {
        if let Some(arg) = arg_by_pos_or_name(args, pos, "port") {
            if let Some(port) = self.eval_const_int(arg) {
                if !(0..=65_535).contains(&port) {
                    self.emit_stdlib_warning(
                        &arg.1,
                        format!("invalid port {port} in `{callee}`: port must be in 0..=65535"),
                        "use a TCP/UDP port number in 0..=65535".into(),
                    );
                }
            }
        }
    }

    fn check_random_range(&mut self, args: &[CallArg], callee: &str) {
        let Some(lo_arg) = arg_by_pos_or_name(args, 0, "lo") else {
            return;
        };
        let Some(hi_arg) = arg_by_pos_or_name(args, 1, "hi") else {
            return;
        };
        if let (Some(lo), Some(hi)) = (self.eval_const_int(lo_arg), self.eval_const_int(hi_arg)) {
            if lo >= hi {
                self.emit_stdlib_warning(
                    &lo_arg.1,
                    format!(
                        "empty random range [{lo}, {hi}) in `{callee}`: lower bound must be strictly less than upper bound"
                    ),
                    "ensure `lo < hi` for half-open range `[lo, hi)`".into(),
                );
            }
        }
    }
}

// ── Argument extraction helpers ──────────────────────────────────────────

fn arg_by_pos_or_name<'a>(
    args: &'a [CallArg],
    pos: usize,
    name: &str,
) -> Option<&'a Spanned<Expr>> {
    for arg in args {
        if let CallArg::Named {
            name: (ident, _),
            value,
        } = arg
        {
            if ident.name.as_str() == name {
                return Some(value);
            }
        }
    }
    match args.get(pos) {
        Some(CallArg::Positional(expr)) => Some(expr),
        _ => None,
    }
}

fn unwrap_option_some(expr: &Spanned<Expr>) -> Option<&Spanned<Expr>> {
    match &expr.0 {
        Expr::Call { function, args, .. } if args.len() == 1 => {
            let is_some = match &function.0 {
                Expr::ContextVariant(cv) => cv.name.name.as_str() == "Some",
                Expr::FieldAccess { field, .. } => field.0.name.as_str() == "Some",
                Expr::Ident(ident) => ident.name.as_str() == "Some",
                _ => false,
            };
            is_some.then(|| args[0].expr())
        }
        Expr::MethodCall { method, args, .. }
            if method.0.name.as_str() == "Some" && args.len() == 1 =>
        {
            Some(args[0].expr())
        }
        _ => None,
    }
}

// ── Pure validators matching runtime semantics ───────────────────────────

fn validate_metric_name(name: &str) -> Option<&'static str> {
    if name.is_empty() {
        return Some("metric name must not be empty");
    }
    if name.len() > METRICS_MAX_NAME_LEN {
        return Some("metric name exceeds 255-byte limit");
    }
    let mut chars = name.chars();
    let first = chars.next()?;
    if !(first.is_ascii_alphabetic() || first == '_' || first == ':') {
        return Some("metric name must start with an ASCII letter, `_` or `:`");
    }
    if !chars.all(|c| c.is_ascii_alphanumeric() || c == '_' || c == ':' || c == '.') {
        return Some("metric name may contain only ASCII letters, digits, `_`, `:` and `.`");
    }
    let rendered = name.replace('.', "_");
    if RESERVED_RENDERED_METRIC_NAMES.contains(&rendered.as_str()) {
        return Some("metric name collides with a built-in runtime metric");
    }
    None
}

fn validate_env_name(name: &str) -> Option<&'static str> {
    if name.is_empty() {
        return Some("environment variable name must not be empty");
    }
    if name.contains('=') {
        return Some("environment variable name cannot contain `=`");
    }
    if name.contains('\0') {
        return Some("environment variable name cannot contain a NUL byte");
    }
    None
}

/// Mirror `read_number` in `std/net/ipnet/ipnet.hew`.
fn ipnet_read_number(
    data: &[u8],
    start: usize,
    radix: u32,
    max_digits: usize,
    upto: u32,
    allow_leading_zero: bool,
) -> Option<(u32, usize)> {
    let mut pos = start;
    let mut count = 0usize;
    let mut val = 0u32;
    let mut has_leading_zero = false;
    while pos < data.len() {
        let ch = data[pos];
        let digit = if ch.is_ascii_digit() {
            u32::from(ch - b'0')
        } else if radix > 10 && (b'A'..=b'F').contains(&ch) {
            u32::from(ch - b'A') + 10
        } else if radix > 10 && (b'a'..=b'f').contains(&ch) {
            u32::from(ch - b'a') + 10
        } else {
            break;
        };
        if count == 0 && ch == b'0' {
            has_leading_zero = true;
        }
        val = val * radix + digit;
        count += 1;
        pos += 1;
        if count > max_digits || val >= upto {
            return None;
        }
    }
    if count == 0 || (!allow_leading_zero && has_leading_zero && count > 1) {
        return None;
    }
    Some((val, pos))
}

/// Mirror `parse_v4_at` in `std/net/ipnet/ipnet.hew`.
fn ipnet_parse_v4_at(data: &[u8], start: usize, allow_leading_zero: bool) -> Option<usize> {
    let mut pos = start;
    for i in 0..4 {
        if i > 0 {
            if pos >= data.len() || data[pos] != b'.' {
                return None;
            }
            pos += 1;
        }
        let (_, next) = ipnet_read_number(data, pos, 10, 3, 256, allow_leading_zero)?;
        pos = next;
    }
    Some(pos)
}

/// Mirror `read_v6_groups` in `std/net/ipnet/ipnet.hew`.
fn ipnet_read_v6_groups(
    data: &[u8],
    start: usize,
    limit: usize,
    allow_v4_leading_zero: bool,
) -> (usize, bool, usize) {
    let mut segs = 0usize;
    let mut pos = start;
    let mut i = 0usize;
    while i < limit {
        let sep_pos = if i > 0 {
            if pos >= data.len() || data[pos] != b':' {
                return (segs, false, pos);
            }
            pos + 1
        } else {
            pos
        };
        if i + 1 < limit {
            if let Some(next) = ipnet_parse_v4_at(data, sep_pos, allow_v4_leading_zero) {
                return (segs + 2, true, next);
            }
        }
        if let Some((_, next)) = ipnet_read_number(data, sep_pos, 16, 4, 65_536, true) {
            segs += 1;
            pos = next;
            i += 1;
        } else {
            return (segs, false, pos);
        }
    }
    (segs, false, pos)
}

/// Mirror `parse_v6_at` in `std/net/ipnet/ipnet.hew`.
fn ipnet_parse_v6_at(data: &[u8], start: usize, cidr_quirks: bool) -> Option<usize> {
    let (head_len, has_v4, head_next) = ipnet_read_v6_groups(data, start, 8, cidr_quirks);
    if head_len == 8 {
        return Some(head_next);
    }
    if has_v4 {
        return None;
    }
    if head_next + 1 >= data.len() || data[head_next] != b':' || data[head_next + 1] != b':' {
        return None;
    }
    let after_ellipsis = head_next + 2;
    let tail_limit = if cidr_quirks {
        8 - head_len
    } else {
        7 - head_len
    };
    let (_, _, tail_next) = ipnet_read_v6_groups(data, after_ellipsis, tail_limit, cidr_quirks);
    Some(tail_next)
}

/// Mirror `parse_ip` in `std/net/ipnet/ipnet.hew`.
fn is_valid_ipnet_ip(addr: &str) -> bool {
    let data = addr.as_bytes();
    let n = data.len();
    if !(2..=45).contains(&n) {
        return false;
    }
    if n <= 15 && ipnet_parse_v4_at(data, 0, false) == Some(n) {
        return true;
    }
    ipnet_parse_v6_at(data, 0, false) == Some(n)
}

/// Mirror `parse_cidr` in `std/net/ipnet/ipnet.hew`.
fn validate_cidr(cidr: &str) -> Option<&'static str> {
    if !cidr.contains('/') {
        return Some("CIDR must contain `/` separating address and prefix length");
    }
    let data = cidr.as_bytes();
    let n = data.len();
    if !(4..=49).contains(&n) {
        return Some("CIDR length is out of range");
    }
    if let Some(v4_next) = ipnet_parse_v4_at(data, 0, true) {
        if v4_next < n && data[v4_next] == b'/' {
            if let Some((_, prefix_next)) = ipnet_read_number(data, v4_next + 1, 10, 2, 33, true) {
                if prefix_next == n {
                    return None;
                }
            }
            return Some("IPv4 CIDR prefix length must be 1 to 2 digits in `0..=32`");
        }
    }
    if let Some(v6_next) = ipnet_parse_v6_at(data, 0, true) {
        if v6_next < n && data[v6_next] == b'/' {
            if let Some((_, prefix_next)) = ipnet_read_number(data, v6_next + 1, 10, 3, 129, true) {
                if prefix_next == n {
                    return None;
                }
            }
            return Some("IPv6 CIDR prefix length must be 1 to 3 digits in `0..=128`");
        }
    }
    Some("invalid IP address in CIDR")
}

fn validate_semver(input: &str) -> Option<&'static str> {
    let (main_part, build) = match input.split_once('+') {
        Some((m, b)) => (m, Some(b)),
        None => (input, None),
    };
    if let Some(b) = build {
        if !semver_dotted_ids_valid(b, false) {
            return Some("invalid build metadata");
        }
    }
    let (core, pre) = match main_part.split_once('-') {
        Some((c, p)) => (c, Some(p)),
        None => (main_part, None),
    };
    if let Some(p) = pre {
        if !semver_dotted_ids_valid(p, true) {
            return Some("invalid pre-release identifier");
        }
    }
    let mut parts = core.split('.');
    let (Some(major), Some(minor), Some(patch), None) =
        (parts.next(), parts.next(), parts.next(), parts.next())
    else {
        return Some("core version must have exactly `major.minor.patch` components");
    };
    if !semver_numeric_id(major) || !semver_numeric_id(minor) || !semver_numeric_id(patch) {
        return Some("major, minor and patch must be numeric identifiers without leading zeros");
    }
    None
}

fn semver_numeric_id(s: &str) -> bool {
    !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()) && (s.len() == 1 || !s.starts_with('0'))
}

fn semver_dotted_ids_valid(s: &str, reject_numeric_leading_zero: bool) -> bool {
    if s.is_empty() {
        return false;
    }
    for part in s.split('.') {
        if part.is_empty() || !part.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-') {
            return false;
        }
        if reject_numeric_leading_zero
            && part.bytes().all(|b| b.is_ascii_digit())
            && part.len() > 1
            && part.starts_with('0')
        {
            return false;
        }
    }
    true
}

fn validate_strftime(pattern: &str) -> Option<String> {
    let bytes = pattern.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] != b'%' {
            i += 1;
            continue;
        }
        i += 1;
        if i >= bytes.len() {
            return Some("trailing `%` without a directive".into());
        }
        // Optional padding flags `_`, `-`, `0` (matching `time::format_description::parse_strftime_borrowed`).
        if matches!(bytes[i], b'_' | b'-' | b'0') {
            i += 1;
            if i >= bytes.len() {
                return Some("incomplete format directive after padding flag".into());
            }
        }
        let directive = bytes[i];
        i += 1;
        let supported = matches!(
            directive,
            b'%' | b'a'
                | b'A'
                | b'b'
                | b'h'
                | b'B'
                | b'c'
                | b'C'
                | b'd'
                | b'D'
                | b'e'
                | b'F'
                | b'g'
                | b'G'
                | b'H'
                | b'I'
                | b'j'
                | b'k'
                | b'l'
                | b'm'
                | b'M'
                | b'n'
                | b'p'
                | b'P'
                | b'r'
                | b'R'
                | b's'
                | b'S'
                | b't'
                | b'T'
                | b'u'
                | b'U'
                | b'V'
                | b'w'
                | b'W'
                | b'x'
                | b'X'
                | b'y'
                | b'Y'
                | b'z'
        );
        if !supported {
            let ch = char::from(directive);
            return Some(format!("unsupported strftime directive `%{ch}`"));
        }
    }
    None
}

// ── Cron expression validator (mirrors `std/time/cron/cron.hew:parse`) ───

fn validate_cron_expr(text: &str) -> Option<&'static str> {
    let trimmed = text.trim();
    let expanded = match trimmed {
        "@yearly" => "0 0 0 1 1 * *",
        "@monthly" => "0 0 0 1 * * *",
        "@weekly" => "0 0 0 * * 1 *",
        "@daily" => "0 0 0 * * * *",
        "@hourly" => "0 0 * * * * *",
        _ => trimmed,
    };
    let five_fields = text.split_whitespace().count() == 5;
    let normalized = if five_fields {
        format!("0 {expanded} *")
    } else {
        expanded.to_string()
    };
    let mut columns = match cron_fields(&normalized) {
        Ok(cols) => cols,
        Err(reason) => return Some(reason),
    };
    if columns.len() == 6 {
        columns.push("*".to_string());
    }
    if columns.len() != 7 {
        return Some("cron requires five, six or seven fields");
    }
    let bounds: [(usize, i64, i64); 7] = [
        (0, 0, 59),
        (1, 0, 59),
        (2, 0, 23),
        (3, 1, 31),
        (4, 1, 12),
        (5, 1, 7),
        (6, 0, i64::MAX),
    ];
    for (field_idx, lower, upper) in bounds {
        if let Err(reason) = cron_validate_field(&columns[field_idx], field_idx, lower, upper) {
            return Some(reason);
        }
    }
    None
}

fn cron_skip_space(bytes: &[u8], mut at: usize) -> usize {
    while at < bytes.len() && matches!(bytes[at], b' ' | b'\t' | b'\r' | b'\n') {
        at += 1;
    }
    at
}

fn cron_token(text: &str, start: usize) -> Result<(&str, u8, usize), &'static str> {
    let bytes = text.as_bytes();
    let begin = cron_skip_space(bytes, start);
    if begin == bytes.len() {
        return Err("incomplete cron field");
    }
    let first = bytes[begin];
    if first == b'*' || first == b'?' {
        if begin != start {
            return Err("whitespace before a cron wildcard");
        }
        return Ok((&text[begin..=begin], 0, begin + 1));
    }
    let kind = if first.is_ascii_digit() {
        1
    } else if first.is_ascii_alphabetic() {
        2
    } else {
        return Err("invalid cron field character");
    };
    let mut end = begin + 1;
    while end < bytes.len() {
        let ch = bytes[end];
        if (kind == 1 && !ch.is_ascii_digit()) || (kind == 2 && !ch.is_ascii_alphabetic()) {
            break;
        }
        end += 1;
    }
    Ok((&text[begin..end], kind, cron_skip_space(bytes, end)))
}

fn cron_specifier(text: &str, start: usize) -> Result<(String, usize), &'static str> {
    let bytes = text.as_bytes();
    let (first_text, first_kind, mut at) = cron_token(text, start)?;
    let mut result = first_text.to_string();
    let mut ranged = false;
    if at < bytes.len() && bytes[at] == b'-' && first_kind != 0 {
        let (last_text, last_kind, next_at) = cron_token(text, at + 1)?;
        if first_kind != last_kind {
            return Err("cron range endpoints must both be numbers or names");
        }
        result.push('-');
        result.push_str(last_text);
        at = next_at;
        ranged = true;
    }
    if at < bytes.len() && bytes[at] == b'/' {
        if first_kind == 2 && !ranged {
            return Err("a named cron point cannot have a step; use a named range");
        }
        let (step_text, step_kind, next_at) = cron_token(text, at + 1)?;
        if step_kind != 1 {
            return Err("cron step must be a number");
        }
        result.push('/');
        result.push_str(step_text);
        at = next_at;
    }
    Ok((result, at))
}

fn cron_fields(text: &str) -> Result<Vec<String>, &'static str> {
    let bytes = text.as_bytes();
    let mut result = Vec::new();
    let mut at = cron_skip_space(bytes, 0);
    while at < bytes.len() {
        let (mut field, mut next_at) = cron_specifier(text, at)?;
        while next_at < bytes.len() && bytes[next_at] == b',' {
            let (item, after) = cron_specifier(text, next_at + 1)?;
            field.push(',');
            field.push_str(&item);
            next_at = after;
        }
        result.push(field);
        if result.len() > 7 {
            return Err("cron requires five, six or seven fields");
        }
        at = cron_skip_space(bytes, next_at);
    }
    Ok(result)
}

fn cron_validate_field(
    text: &str,
    field: usize,
    lower: i64,
    upper: i64,
) -> Result<(), &'static str> {
    for item in text.split(',') {
        let parts: Vec<&str> = item.split('/').collect();
        if parts.len() > 2 || parts[0].is_empty() {
            return Err("invalid cron step");
        }
        if parts.len() == 2 {
            let step = parts[1].parse::<i64>().map_err(|_| "invalid cron step")?;
            if step == 0 || (field != 6 && step > upper) {
                return Err("invalid cron step");
            }
        }
        let base = parts[0];
        if base == "*" || (base == "?" && (field == 3 || field == 5)) {
            continue;
        }
        let range: Vec<&str> = base.split('-').collect();
        if range.len() > 2 || range[0].is_empty() || (range.len() == 2 && range[1].is_empty()) {
            return Err("invalid cron range");
        }
        let first = cron_endpoint(range[0], field, lower, upper)?;
        if range.len() == 2 {
            let last = cron_endpoint(range[1], field, lower, upper)?;
            if first > last {
                return Err("descending cron range");
            }
        }
    }
    Ok(())
}

fn cron_endpoint(text: &str, field: usize, lower: i64, upper: i64) -> Result<i64, &'static str> {
    let Some(first) = text.bytes().next() else {
        return Err("empty cron endpoint");
    };
    let value = if first.is_ascii_digit() {
        if !text.bytes().all(|b| b.is_ascii_digit()) {
            return Err("invalid cron number");
        }
        text.parse::<i64>()
            .map_err(|_| "cron number is too large")?
    } else {
        let lower_name = text.to_ascii_lowercase();
        if field == 4 {
            match lower_name.as_str() {
                "jan" | "january" => 1,
                "feb" | "february" => 2,
                "mar" | "march" => 3,
                "apr" | "april" => 4,
                "may" => 5,
                "jun" | "june" => 6,
                "jul" | "july" => 7,
                "aug" | "august" => 8,
                "sep" | "september" => 9,
                "oct" | "october" => 10,
                "nov" | "november" => 11,
                "dec" | "december" => 12,
                _ => return Err("invalid cron field name"),
            }
        } else if field == 5 {
            match lower_name.as_str() {
                "sun" | "sunday" => 1,
                "mon" | "monday" => 2,
                "tue" | "tues" | "tuesday" => 3,
                "wed" | "wednesday" => 4,
                "thu" | "thurs" | "thursday" => 5,
                "fri" | "friday" => 6,
                "sat" | "saturday" => 7,
                _ => return Err("invalid cron field name"),
            }
        } else {
            return Err("invalid cron field name");
        }
    };
    if value < lower || value > upper {
        return Err("cron field value is out of range");
    }
    Ok(value)
}

#[cfg(test)]
mod tests {
    use super::*;
    use rustc_hash::FxHashSet as HashSet;

    #[test]
    fn reserved_metric_names_match_runtime_observe_builtins() {
        let mut unique = HashSet::default();
        for &name in RESERVED_RENDERED_METRIC_NAMES {
            assert!(
                unique.insert(name),
                "duplicate entry in RESERVED_RENDERED_METRIC_NAMES: {name}"
            );
            assert!(
                hew_runtime::observe::rendered_name_collides_with_builtin(name),
                "stale false-positive metric name not reserved by hew-runtime::observe: {name}"
            );
        }
        assert_eq!(RESERVED_RENDERED_METRIC_NAMES.len(), 65);
        assert!(validate_metric_name("string.retains_total").is_some());
        assert!(validate_metric_name("string.copied_bytes_total").is_some());
        assert!(validate_metric_name("collection.retains_total").is_some());
        assert!(validate_metric_name("collection.detaches_total").is_some());
        assert!(validate_metric_name("collection.copied_elements_total").is_some());
        assert!(validate_metric_name("collection.copied_bytes_total").is_some());
        assert!(validate_metric_name("collection.traversed_slots_total").is_some());
        assert!(
            !hew_runtime::observe::rendered_name_collides_with_builtin(
                "actor_turns_by_handler_total"
            ),
            "unreserved name must not collide"
        );
        assert!(validate_metric_name("actor_turns_by_handler_total").is_none());
        assert!(validate_metric_name("swim.alive").is_some());
        assert!(validate_metric_name("actors.attributed_turns_by_handler_total").is_some());
        assert!(validate_metric_name("node.gossip_in_total").is_some());
        assert!(validate_metric_name("registry.conflicts_total").is_some());
    }
}
