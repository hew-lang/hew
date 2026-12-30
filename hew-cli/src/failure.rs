//! How commands that compile report failures of their own.
//!
//! The codes and exit statuses are [`hew_pkg::failure`]'s. While a command is
//! collecting JSON diagnostics, its own failure joins that array, so a caller
//! always parses one document.

use std::fmt;

pub(crate) use hew_pkg::failure::{Failure, Kind};

use hew_types::error::DiagChannel;

use crate::{diagnostic, diagnostic_json};

/// Report `failure` and return the status to exit with.
pub(crate) fn report(failure: &Failure) -> i32 {
    if diagnostic_json::json_output_active() {
        let mut diagnostic = diagnostic_json::coded_message_diagnostic(
            failure.kind.code(),
            &failure.message,
            channel(failure),
        );
        diagnostic.help.clone_from(&failure.help);
        diagnostic.file = failure.file.clone().unwrap_or_default();
        diagnostic_json::push_json_diagnostic(diagnostic);
    } else if hew_pkg::failure::json() && !diagnostic::diagnostic_capture_active() {
        failure.report();
    } else {
        diagnostic::emit_plain_diagnostic_line(&failure.to_string());
    }
    failure.kind.exit_code()
}

/// Report `failure` and end the process.
pub(crate) fn exit_with(failure: &Failure) -> ! {
    let code = report(failure);
    // A contained command unwinds, so whoever collects its diagnostics still
    // gets to print them.
    if diagnostic_json::json_output_active() && !hew_compile::command::contained() {
        diagnostic_json::flush_json_diagnostics();
    }
    if !hew_compile::command::contained() {
        crate::owned_temp::remove_for_exit();
    }
    hew_compile::command::exit(code)
}

/// Report a failure without further help and end the process.
pub(crate) fn exit(kind: Kind, message: impl fmt::Display) -> ! {
    exit_with(&Failure::new(kind, message))
}

/// Report `failure` from inside a compilation, whose caller exits with the
/// returned channel's status.
pub(crate) fn report_channel(failure: &Failure) -> DiagChannel {
    report(failure);
    channel(failure)
}

/// Report a failure to build a package's native code. A message that opens
/// with its own `error[CODE]:` heading keeps it.
pub(crate) fn report_native(message: &str) -> DiagChannel {
    let coded = message
        .strip_prefix("error[")
        .and_then(|rest| rest.split_once("]: "));
    let Some((code, text)) = coded else {
        return report_channel(&Failure::new(Kind::Link, message));
    };
    if diagnostic_json::json_output_active() {
        diagnostic_json::push_json_diagnostic(diagnostic_json::coded_message_diagnostic(
            code,
            text,
            DiagChannel::User,
        ));
    } else {
        diagnostic::emit_plain_diagnostic_line(message);
    }
    DiagChannel::User
}

/// Report why the frontend stopped on `input` when it left no diagnostics.
pub(crate) fn report_frontend(input: &str, message: &str) -> DiagChannel {
    let message = message.strip_prefix("Error: ").unwrap_or(message);
    if diagnostic_json::json_output_active() {
        let mut diagnostic = diagnostic_json::message_diagnostic(message);
        input.clone_into(&mut diagnostic.file);
        diagnostic_json::push_json_diagnostic(diagnostic);
        return DiagChannel::User;
    }
    report_channel(&Failure::new(Kind::Command, message))
}

fn channel(failure: &Failure) -> DiagChannel {
    if failure.kind.exit_code() == DiagChannel::Environment.exit_code() {
        DiagChannel::Environment
    } else {
        DiagChannel::User
    }
}
