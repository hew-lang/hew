//! Centralized colour palette and reusable styles for the observer TUI.
//!
//! Every colour literal lives here. UI code references named constants and
//! style helper functions so the palette can be adjusted in one place
//! without touching rendering logic.

use ratatui::style::{Color, Modifier, Style};

use crate::engine::events::TraceEventTone;
use crate::engine::system::Phase;

// ---------------------------------------------------------------------------
// Named colour constants
// ---------------------------------------------------------------------------

/// Accent colour used for highlighted values, sparklines, bar charts, etc.
pub const ACCENT: Color = Color::Cyan;

/// Healthy / running / connected state.
pub const STATE_HEALTHY: Color = Color::Green;

/// Error / crash / disconnected state.
pub const STATE_ERROR: Color = Color::Red;

/// Warning / suspect / runnable state.
pub const STATE_WARNING: Color = Color::Yellow;

/// Idle / stopped / inactive element.
pub const STATE_IDLE: Color = Color::Gray;

/// Stopping-in-progress state.
pub const STATE_STOPPING: Color = Color::Magenta;

/// Stopped / dead / left — very faint.
pub const STATE_STOPPED: Color = Color::DarkGray;

/// Primary body text.
pub const TEXT_PRIMARY: Color = Color::White;

/// Muted / secondary text (labels, separators).
pub const TEXT_MUTED: Color = Color::Gray;

/// Dim text (empty-state messages, disabled elements).
pub const TEXT_DIM: Color = Color::DarkGray;

/// Table / section header background.
pub const HEADER_BG: Color = Color::Black;

/// Selected-row background.
pub const SELECTED_BG: Color = Color::DarkGray;

/// Keyboard shortcut foreground.
pub const KEY_FG: Color = Color::Cyan;

/// Connection status: connected.
pub const CONN_CONNECTED: Color = Color::Green;

/// Connection status: disconnected.
pub const CONN_DISCONNECTED: Color = Color::Red;

/// Connection status: connecting.
pub const CONN_CONNECTING: Color = Color::Yellow;

// ---------------------------------------------------------------------------
// Reusable style functions
// ---------------------------------------------------------------------------

/// Style for the currently selected row.
pub fn selected_style() -> Style {
    Style::default()
        .bg(SELECTED_BG)
        .add_modifier(Modifier::BOLD)
}

/// Style for keyboard shortcut labels.
pub fn key_style() -> Style {
    Style::default().fg(KEY_FG).add_modifier(Modifier::BOLD)
}

/// Style for muted / secondary text.
pub fn muted_style() -> Style {
    Style::default().fg(TEXT_MUTED)
}

/// Style for dim / empty-state text.
pub fn dim_style() -> Style {
    Style::default().fg(TEXT_DIM)
}

pub const fn phase_colour(phase: Phase) -> Color {
    match phase {
        Phase::Crashed => STATE_ERROR,
        Phase::Stopping => STATE_STOPPING,
        Phase::Waiting => STATE_WARNING,
        Phase::Sleeping => ACCENT,
        Phase::Running | Phase::Ready => STATE_HEALTHY,
        Phase::Idle => STATE_IDLE,
        Phase::Stopped => STATE_STOPPED,
        Phase::Unknown => TEXT_PRIMARY,
    }
}

/// Map a cluster member state string to its display colour.
pub fn member_state_colour(state: &str) -> Color {
    match state {
        "alive" => STATE_HEALTHY,
        "suspect" => STATE_WARNING,
        "dead" => STATE_ERROR,
        "left" => STATE_STOPPED,
        _ => TEXT_PRIMARY,
    }
}

/// Map a connection state string to its display colour.
pub fn connection_state_colour(state: &str) -> Color {
    match state {
        "active" => STATE_HEALTHY,
        "connecting" | "draining" => STATE_WARNING,
        "closed" => STATE_ERROR,
        _ => TEXT_PRIMARY,
    }
}

pub fn trace_event_tone_colour(tone: TraceEventTone) -> Color {
    match tone {
        TraceEventTone::Accent => ACCENT,
        TraceEventTone::Healthy => STATE_HEALTHY,
        TraceEventTone::Warning => STATE_WARNING,
        TraceEventTone::Error => STATE_ERROR,
        TraceEventTone::Stopped => STATE_STOPPED,
        TraceEventTone::Primary => TEXT_PRIMARY,
    }
}
