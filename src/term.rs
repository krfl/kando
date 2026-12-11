//! Terminal setup for the TUI.

use std::io::{self, Stdout, stdout};

use crossterm::execute;
use crossterm::terminal::{EnterAlternateScreen, enable_raw_mode};
use ratatui::Terminal;
use ratatui::backend::{Backend, ClearType, CrosstermBackend, WindowSize};
use ratatui::buffer::Cell;
use ratatui::layout::{Position, Size};
use unicode_width::UnicodeWidthStr;

pub type KandoTerminal = Terminal<WideSafe<CrosstermBackend<Stdout>>>;

/// Does what `ratatui::try_init` does, with the backend wrapped in [`WideSafe`].
pub fn init() -> io::Result<KandoTerminal> {
    let hook = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        ratatui::restore();
        hook(info);
    }));
    enable_raw_mode()?;
    execute!(stdout(), EnterAlternateScreen)?;
    Terminal::new(WideSafe(CrosstermBackend::new(stdout())))
}

/// Keeps a row from shifting when it holds an emoji like ⚠️ (a symbol followed
/// by U+FE0F).
///
/// When such an emoji is drawn over a cell that held something else, ratatui
/// also sends a blank for the cell after it, and the backend writes that blank
/// straight after the emoji without placing the cursor. Terminals that give
/// the emoji one cell, like Terminal.app, put the blank where ratatui meant
/// it. Terminals that give it two, like Ghostty, put it one cell late and the
/// rest of the row follows.
///
/// This sends the blank first and then the emoji, each to its own position,
/// which keeps the row in place in both kinds of terminal.
pub struct WideSafe<B>(pub B);

impl<B: Backend> WideSafe<B> {
    /// Sends a run through the inner `draw`, which places the cursor before it
    /// writes.
    fn draw_run(&mut self, run: &[(u16, u16, &Cell)]) -> Result<(), B::Error> {
        if run.is_empty() {
            return Ok(());
        }
        self.0.draw(run.iter().copied())
    }
}

impl<B: Backend> Backend for WideSafe<B> {
    type Error = B::Error;

    fn draw<'a, I>(&mut self, content: I) -> Result<(), Self::Error>
    where
        I: Iterator<Item = (u16, u16, &'a Cell)>,
    {
        let cells: Vec<(u16, u16, &Cell)> = content.collect();
        let mut run_start = 0;
        let mut i = 0;
        while i < cells.len() {
            let (x, y, cell) = cells[i];
            let width = cell.symbol().width() as u16;
            if width < 2 {
                i += 1;
                continue;
            }
            // The updates for the cells this symbol covers, if ratatui sent any.
            let covered_end = x.saturating_add(width);
            let mut end = i + 1;
            while end < cells.len() && cells[end].1 == y && cells[end].0 > x && cells[end].0 < covered_end {
                end += 1;
            }
            self.draw_run(&cells[run_start..i])?;
            self.draw_run(&cells[i + 1..end])?;
            self.draw_run(&cells[i..=i])?;
            run_start = end;
            i = end;
        }
        self.draw_run(&cells[run_start..])
    }

    fn append_lines(&mut self, n: u16) -> Result<(), Self::Error> {
        self.0.append_lines(n)
    }

    fn hide_cursor(&mut self) -> Result<(), Self::Error> {
        self.0.hide_cursor()
    }

    fn show_cursor(&mut self) -> Result<(), Self::Error> {
        self.0.show_cursor()
    }

    fn get_cursor_position(&mut self) -> Result<Position, Self::Error> {
        self.0.get_cursor_position()
    }

    fn set_cursor_position<P: Into<Position>>(&mut self, position: P) -> Result<(), Self::Error> {
        self.0.set_cursor_position(position)
    }

    fn clear(&mut self) -> Result<(), Self::Error> {
        self.0.clear()
    }

    fn clear_region(&mut self, clear_type: ClearType) -> Result<(), Self::Error> {
        self.0.clear_region(clear_type)
    }

    fn size(&self) -> Result<Size, Self::Error> {
        self.0.size()
    }

    fn window_size(&mut self) -> Result<WindowSize, Self::Error> {
        self.0.window_size()
    }

    fn flush(&mut self) -> Result<(), Self::Error> {
        self.0.flush()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::RefCell;
    use std::io::Write;
    use std::rc::Rc;

    use ratatui::buffer::Buffer;
    use ratatui::layout::Rect;
    use ratatui::style::Style;
    use unicode_segmentation::UnicodeSegmentation;

    #[derive(Clone, Default)]
    struct Shared(Rc<RefCell<Vec<u8>>>);

    impl Write for Shared {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            self.0.borrow_mut().extend_from_slice(buf);
            Ok(buf.len())
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    /// Just enough of a terminal to see where text lands: it follows cursor
    /// moves and gives an emoji with U+FE0F either one cell or two.
    struct Screen {
        rows: Vec<Vec<String>>,
        x: usize,
        y: usize,
        emoji_cells: usize,
    }

    /// The second cell of a symbol that takes two.
    const SECOND_HALF: &str = "";

    impl Screen {
        fn showing(buffer: &Buffer, emoji_cells: usize) -> Self {
            let area = buffer.area;
            let mut screen = Screen {
                rows: vec![vec![" ".to_string(); area.width as usize]; area.height as usize],
                x: 0,
                y: 0,
                emoji_cells,
            };
            for y in 0..area.height {
                screen.x = 0;
                screen.y = y as usize;
                let mut x = 0;
                while x < area.width {
                    let symbol = buffer[(x, y)].symbol();
                    screen.x = x as usize;
                    screen.put(symbol);
                    x += symbol.width().max(1) as u16;
                }
            }
            screen
        }

        fn put(&mut self, symbol: &str) {
            let cells = if symbol.contains('\u{FE0F}') { self.emoji_cells } else { symbol.width().max(1) };
            let row = &mut self.rows[self.y];
            for offset in 0..cells {
                let at = self.x + offset;
                if at >= row.len() {
                    break;
                }
                // Writing over half of a two cell symbol blanks its other half.
                if row[at] == SECOND_HALF && at > 0 {
                    row[at - 1] = " ".into();
                }
                if at + 1 < row.len() && row[at + 1] == SECOND_HALF {
                    row[at + 1] = " ".into();
                }
                row[at] = if offset == 0 { symbol.to_string() } else { SECOND_HALF.to_string() };
            }
            self.x += cells;
        }

        fn feed(&mut self, bytes: &[u8]) {
            let text = String::from_utf8(bytes.to_vec()).unwrap();
            let mut chars = text.chars().peekable();
            while let Some(c) = chars.next() {
                if c == '\u{1b}' {
                    assert_eq!(chars.next(), Some('['), "only CSI sequences are expected");
                    let mut args = String::new();
                    let last = loop {
                        let c = chars.next().unwrap();
                        if ('\u{40}'..='\u{7e}').contains(&c) {
                            break c;
                        }
                        args.push(c);
                    };
                    if last == 'H' {
                        let (row, col) = args.split_once(';').unwrap();
                        self.y = row.parse::<usize>().unwrap() - 1;
                        self.x = col.parse::<usize>().unwrap() - 1;
                    }
                    continue;
                }
                let mut text = c.to_string();
                while let Some(next) = chars.next_if(|c| *c != '\u{1b}') {
                    text.push(next);
                }
                for symbol in text.graphemes(true) {
                    self.put(symbol);
                }
            }
        }

        fn row(&self, y: usize) -> String {
            self.rows[y].concat()
        }
    }

    /// What a row of `buffer` should look like on a terminal that gives the
    /// emoji `emoji_cells` cells.
    fn expected_row(buffer: &Buffer, y: u16, emoji_cells: usize) -> String {
        let mut out = String::new();
        let mut x = 0;
        while x < buffer.area.width {
            let symbol = buffer[(x, y)].symbol();
            out.push_str(symbol);
            if symbol.contains('\u{FE0F}') && emoji_cells == 1 {
                out.push(' ');
            }
            x += symbol.width().max(1) as u16;
        }
        out
    }

    fn line(text: &str) -> Buffer {
        let mut buffer = Buffer::empty(Rect::new(0, 0, 24, 1));
        buffer.set_string(0, 0, text, Style::default());
        buffer
    }

    /// Draws `after` over a screen showing `before` and returns the row.
    fn redraw(before: &Buffer, after: &Buffer, emoji_cells: usize, wrapped: bool) -> String {
        let out = Shared::default();
        let updates = before.diff(after);
        if wrapped {
            WideSafe(CrosstermBackend::new(out.clone())).draw(updates.into_iter()).unwrap();
        } else {
            CrosstermBackend::new(out.clone()).draw(updates.into_iter()).unwrap();
        }
        let mut screen = Screen::showing(before, emoji_cells);
        screen.feed(&out.0.borrow());
        screen.row(0)
    }

    // What the detail view's border leaves under a card title.
    const BEFORE: &str = "────────────────────────";
    const AFTER: &str = "┃ Fix ⚠️ warning   ┃ │ x";

    #[test]
    fn an_emoji_drawn_over_other_text_keeps_the_row_in_place_with_two_cell_emoji() {
        let (before, after) = (line(BEFORE), line(AFTER));
        assert_eq!(redraw(&before, &after, 2, true), expected_row(&after, 0, 2));
    }

    #[test]
    fn an_emoji_drawn_over_other_text_keeps_the_row_in_place_with_one_cell_emoji() {
        let (before, after) = (line(BEFORE), line(AFTER));
        assert_eq!(redraw(&before, &after, 1, true), expected_row(&after, 0, 1));
    }

    #[test]
    fn an_emoji_replacing_an_emoji_keeps_the_row_in_place() {
        let (before, after) = (line("ab ⚠️ cd ⚠️ ef"), line("⚠️ abcd ⚠️⚠️ ef"));
        for emoji_cells in [1, 2] {
            assert_eq!(redraw(&before, &after, emoji_cells, true), expected_row(&after, 0, emoji_cells));
        }
    }

    #[test]
    fn several_emoji_of_different_kinds_keep_the_row_in_place() {
        // Two warning signs side by side, a heart, a rocket that is wide
        // without U+FE0F, a keycap and a flag built from several code points.
        let after = line("⚠️⚠️ a ❤️ b 🚀 c 1️⃣ 🏳️‍🌈 d");
        for before in [line(BEFORE), line("🚀🚀🚀🚀🚀🚀🚀🚀🚀🚀🚀🚀"), line("x ⚠️ y ❤️ z 1️⃣ 🏳️‍🌈 🚀 w")] {
            for emoji_cells in [1, 2] {
                assert_eq!(redraw(&before, &after, emoji_cells, true), expected_row(&after, 0, emoji_cells));
            }
        }
    }

    #[test]
    fn a_title_cut_short_in_a_run_of_emoji_keeps_the_border_in_place() {
        let after = line("┃⚠️⚠️⚠️⚠️⚠️⚠️⚠️⚠️⚠️⚠️…┃ │");
        for before in [line(BEFORE), line("┃ plain title        ┃ │"), line("┃🚀⚠️❤️1️⃣🚀⚠️❤️1️⃣🚀⚠️…┃ │")] {
            for emoji_cells in [1, 2] {
                assert_eq!(redraw(&before, &after, emoji_cells, true), expected_row(&after, 0, emoji_cells));
            }
        }
    }

    #[test]
    fn rows_without_wide_symbols_are_passed_through_unchanged() {
        let (before, after) = (line("one two three"), line("one 2wo thr33"));
        let (plain, wrapped) = (Shared::default(), Shared::default());
        CrosstermBackend::new(plain.clone()).draw(before.diff(&after).into_iter()).unwrap();
        WideSafe(CrosstermBackend::new(wrapped.clone())).draw(before.diff(&after).into_iter()).unwrap();
        assert_eq!(*plain.0.borrow(), *wrapped.0.borrow());
    }

    /// The reason `WideSafe` exists. If this starts failing, ratatui has fixed
    /// the shift and the wrapper can go.
    #[test]
    fn without_the_wrapper_a_two_cell_emoji_shifts_the_row() {
        let (before, after) = (line(BEFORE), line(AFTER));
        assert_ne!(redraw(&before, &after, 2, false), expected_row(&after, 0, 2));
    }
}
