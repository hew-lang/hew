//! Keys.

use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};

use super::view::{App, Tab};

/// Rows a page key moves.
const PAGE: isize = 20;

/// Apply one key. False when it ends the observer.
pub fn handle(app: &mut App, key: KeyEvent) -> bool {
    if key.code == KeyCode::Char('c') && key.modifiers.contains(KeyModifiers::CONTROL) {
        return false;
    }
    if app.filter_active {
        edit_filter(app, key.code);
        return true;
    }
    match key.code {
        KeyCode::Char('q') => return false,
        KeyCode::Tab => app.next_tab(true),
        KeyCode::BackTab => app.next_tab(false),
        KeyCode::Char(digit @ '1'..='5') => {
            if let Some(tab) = app.tabs().get(digit as usize - '1' as usize) {
                app.open(*tab);
            }
        }
        KeyCode::Up | KeyCode::Char('k') => app.step(-1),
        KeyCode::Down | KeyCode::Char('j') => app.step(1),
        KeyCode::PageUp => app.step(-PAGE),
        KeyCode::PageDown => app.step(PAGE),
        KeyCode::Home => app.step(isize::MIN),
        KeyCode::End => app.step(isize::MAX),
        KeyCode::Enter => app.toggle(),
        KeyCode::Right | KeyCode::Char('l') => app.set_expanded(true),
        KeyCode::Left | KeyCode::Char('h') => app.set_expanded(false),
        KeyCode::Char(' ') => app.toggle_freeze(),
        KeyCode::Char('?') => app.help = !app.help,
        KeyCode::Char('r') => app.session.refresh(),
        KeyCode::Char('[') => _ = app.session.switch_node(false),
        KeyCode::Char(']') => _ = app.session.switch_node(true),
        KeyCode::Char('e') => app.follow_events(),
        KeyCode::Char('s') if app.tab == Tab::Actors => app.cycle_sort(),
        KeyCode::Char('g') if app.tab == Tab::Events => app.grouped = !app.grouped,
        KeyCode::Char('/') if app.tab == Tab::Actors => app.filter_active = true,
        KeyCode::Esc => {
            app.help = false;
            app.filter.clear();
        }
        _ => {}
    }
    true
}

fn edit_filter(app: &mut App, key: KeyCode) {
    match key {
        KeyCode::Esc => {
            app.filter_active = false;
            app.filter.clear();
        }
        KeyCode::Enter => app.filter_active = false,
        KeyCode::Backspace => _ = app.filter.pop(),
        KeyCode::Char(typed) => app.filter.push(typed),
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tui::{demo, view::Sort};

    fn press(app: &mut App, keys: &str) -> bool {
        keys.chars()
            .all(|key| handle(app, KeyEvent::from(KeyCode::Char(key))))
    }

    #[test]
    fn a_filter_takes_every_letter_until_it_is_kept_or_cleared() {
        let mut app = App::new(demo::session());
        assert!(press(&mut app, "/quits"));
        assert_eq!(app.filter, "quits");
        handle(&mut app, KeyEvent::from(KeyCode::Enter));
        assert!(press(&mut app, "s/"));
        assert_eq!((app.sort, app.filter.as_str()), (Sort::State, "quits"));
        handle(&mut app, KeyEvent::from(KeyCode::Esc));
        assert_eq!((app.filter.as_str(), app.filter_active), ("", false));
        assert!(!press(&mut app, "q"));
    }

    #[test]
    fn digits_and_tab_choose_the_view() {
        let mut app = App::new(demo::session());
        press(&mut app, "3");
        assert_eq!(app.tab, Tab::Events);
        handle(&mut app, KeyEvent::from(KeyCode::Tab));
        handle(&mut app, KeyEvent::from(KeyCode::Tab));
        assert_eq!(app.tab, Tab::Actors);
        handle(&mut app, KeyEvent::from(KeyCode::BackTab));
        assert_eq!(app.tab, Tab::Node);
    }
}
