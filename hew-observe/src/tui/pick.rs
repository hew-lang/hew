//! Choosing a program where several could be shown.

use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
use ratatui::layout::{Constraint, Layout};
use ratatui::style::Modifier;
use ratatui::text::{Line, Span};
use ratatui::widgets::Paragraph;
use ratatui::Frame;

use super::format::duration;
use super::theme;

/// A program to choose.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Choice {
    pub name: String,
    /// The process and its uptime, or `None` for the package that would be
    /// built and started.
    pub running: Option<(u32, u64)>,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Answer {
    Pending,
    Chosen(usize),
    Quit,
}

#[derive(Debug)]
pub struct Picker {
    choices: Vec<Choice>,
    at: usize,
}

impl Picker {
    pub fn new(choices: Vec<Choice>) -> Self {
        Self { choices, at: 0 }
    }

    pub fn handle(&mut self, key: KeyEvent) -> Answer {
        let last = self.choices.len().saturating_sub(1);
        match key.code {
            KeyCode::Char('c') if key.modifiers.contains(KeyModifiers::CONTROL) => {
                return Answer::Quit;
            }
            KeyCode::Char('q') | KeyCode::Esc => return Answer::Quit,
            KeyCode::Enter => return Answer::Chosen(self.at),
            KeyCode::Up | KeyCode::Char('k') => self.at = self.at.saturating_sub(1),
            KeyCode::Down | KeyCode::Char('j') => self.at = (self.at + 1).min(last),
            KeyCode::Home => self.at = 0,
            KeyCode::End => self.at = last,
            _ => {}
        }
        Answer::Pending
    }

    pub fn draw(&self, f: &mut Frame) {
        let [head, body, keys] = Layout::vertical([
            Constraint::Length(1),
            Constraint::Min(0),
            Constraint::Length(1),
        ])
        .areas(f.area());
        let names = self
            .choices
            .iter()
            .map(|choice| choice.name.chars().count());
        let width = names.max().unwrap_or(0).max("PROGRAM".len());
        let head_line = format!("  {:>8}  {:<width$}  {:>8}", "PID", "PROGRAM", "UP");
        f.render_widget(
            Paragraph::new(Line::styled(head_line, theme::dim_style())),
            head,
        );
        // The chosen row stays in view.
        let top = (self.at + 1).saturating_sub(usize::from(body.height));
        let rows: Vec<Line<'_>> = self
            .choices
            .iter()
            .enumerate()
            .skip(top)
            .map(|(at, choice)| {
                let (pid, up) = choice.running.map_or_else(
                    || ("–".to_owned(), "start".to_owned()),
                    |(pid, up)| {
                        let up = duration(up.saturating_mul(1_000_000_000));
                        (pid.to_string(), up)
                    },
                );
                let line = Line::raw(format!("  {pid:>8}  {:<width$}  {up:>8}  ", choice.name));
                if at == self.at {
                    line.style(theme::selected_style())
                } else {
                    line
                }
            })
            .collect();
        f.render_widget(Paragraph::new(rows), body);
        let mut line = Vec::new();
        for (key, text) in [("↑ ↓", "choose"), ("⏎", "open"), ("q", "quit")] {
            line.push(Span::styled(format!(" {key} "), theme::key_style()));
            line.push(Span::styled(
                format!("{text} "),
                theme::dim_style().remove_modifier(Modifier::BOLD),
            ));
        }
        f.render_widget(Paragraph::new(Line::from(line)), keys);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use ratatui::backend::TestBackend;
    use ratatui::Terminal;

    #[test]
    fn a_running_program_and_the_package_can_be_chosen() {
        let mut picker = Picker::new(vec![
            Choice {
                name: "worker".to_owned(),
                running: Some((4_242, 125)),
            },
            Choice {
                name: "shop".to_owned(),
                running: None,
            },
        ]);
        let mut terminal = Terminal::new(TestBackend::new(40, 5)).expect("terminal");
        terminal.draw(|frame| picker.draw(frame)).expect("draw");
        let screen = terminal.backend().to_string();
        for part in ["4242  worker", "2m 05s", "–  shop", "start"] {
            assert!(screen.contains(part), "{part}: {screen}");
        }
        let mut press = |code| picker.handle(KeyEvent::from(code));
        assert_eq!(press(KeyCode::Enter), Answer::Chosen(0));
        assert_eq!(press(KeyCode::Down), Answer::Pending);
        assert_eq!(press(KeyCode::Down), Answer::Pending);
        assert_eq!(press(KeyCode::Enter), Answer::Chosen(1));
        assert_eq!(press(KeyCode::Char('q')), Answer::Quit);
    }
}
