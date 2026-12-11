use ratatui::layout::Rect;
use ratatui::style::{Modifier, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::{Block, Borders, Clear, Paragraph};
use ratatui::Frame;

use super::theme::Theme;
use crate::app::{self, CompletionHint, Mode};
use kando::board::Board;
use crate::input::keymap;

/// A popup entry: key string and description.
struct PopupEntry {
    key: String,
    desc: String,
}

/// Render the minor-mode hint popup (shown for g, gc, space, c, cm, f modes).
pub fn render_hint_popup(f: &mut Frame, area: Rect, mode: &Mode, board: &Board) {
    // Build entries: for GotoColumn, combine static bindings with dynamic column letters.
    let entries: Vec<PopupEntry> = if matches!(mode, Mode::GotoColumn) {
        let static_bindings = keymap::mode_bindings(mode);
        let mut entries: Vec<PopupEntry> = static_bindings
            .iter()
            .map(|b| PopupEntry { key: b.key.to_string(), desc: b.description.to_string() })
            .collect();
        let letters = app::assign_column_letters(board, true);
        for (col_idx, ch) in letters {
            if let Some(col) = board.columns.get(col_idx) {
                entries.push(PopupEntry {
                    key: ch.to_string(),
                    desc: col.name.clone(),
                });
            }
        }
        entries
    } else {
        let bindings = keymap::mode_bindings(mode);
        if bindings.is_empty() {
            return;
        }
        bindings
            .iter()
            .map(|b| PopupEntry { key: b.key.to_string(), desc: b.description.to_string() })
            .collect()
    };

    if entries.is_empty() {
        return;
    }

    // Calculate popup dimensions
    let max_key_len = entries.iter().map(|e| e.key.len()).max().unwrap_or(0);
    let max_desc_len = entries.iter().map(|e| e.desc.len()).max().unwrap_or(0);
    let popup_width = (max_key_len + max_desc_len + 7).min(area.width as usize) as u16;
    let popup_height = (entries.len() as u16 + 2).min(area.height);

    let x = area.x + area.width.saturating_sub(popup_width);
    let y = area.y + area.height.saturating_sub(popup_height);
    let popup_area = Rect::new(x, y, popup_width, popup_height);

    f.render_widget(Clear, popup_area);

    let mode_name = match mode {
        Mode::Goto => "goto",
        Mode::GotoColumn => "goto column",
        Mode::Space => "commands",
        Mode::Column => "column",
        Mode::ColMove => "move column",
        Mode::FilterMenu => "filter",
        Mode::Template => "template",
        _ => "",
    };

    let block = Block::default()
        .borders(Borders::ALL)
        .border_type(ratatui::widgets::BorderType::Rounded)
        .border_style(Style::default().fg(Theme::FG))
        .title(Span::styled(
            format!(" {mode_name} "),
            Style::default()
                .fg(Theme::FG)
                .add_modifier(Modifier::BOLD),
        ));

    let inner = block.inner(popup_area);
    f.render_widget(block, popup_area);

    for (i, entry) in entries.iter().enumerate() {
        if i >= inner.height as usize {
            break;
        }
        let line = Line::from(vec![
            Span::raw(" "),
            Span::styled(
                format!("{:>width$}", entry.key, width = max_key_len),
                Style::default()
                    .fg(Theme::HINT_KEY)
                    .add_modifier(Modifier::BOLD),
            ),
            Span::raw("  "),
            Span::styled(entry.desc.as_str(), Style::default().fg(Theme::HINT_DESC)),
        ]);
        f.render_widget(
            Paragraph::new(line),
            Rect::new(inner.x, inner.y + i as u16, inner.width, 1),
        );
    }
}

/// Render a generic picker popup.
pub fn render_picker(
    f: &mut Frame,
    area: Rect,
    title: &str,
    items: &[(String, bool)],
    selected: usize,
) {
    let max_label_len = items.iter().map(|(l, _)| l.len()).max().unwrap_or(0);
    let popup_width = ((max_label_len + 6) as u16).max(20).min(area.width - 4);
    let popup_height = (items.len() as u16 + 2).min(area.height - 4).max(3);
    let x = area.x + area.width.saturating_sub(popup_width);
    let y = area.y + area.height.saturating_sub(popup_height);
    let popup_area = Rect::new(x, y, popup_width, popup_height);

    f.render_widget(Clear, popup_area);

    let block = Block::default()
        .borders(Borders::ALL)
        .border_type(ratatui::widgets::BorderType::Rounded)
        .border_style(Style::default().fg(Theme::FG))
        .title(Span::styled(
            format!(" {title} "),
            Style::default()
                .fg(Theme::FG)
                .add_modifier(Modifier::BOLD),
        ));

    let inner = block.inner(popup_area);
    f.render_widget(block, popup_area);

    // Check if any item has is_active=true (used for toggle markers)
    let has_toggles = items.iter().any(|(_, active)| *active);

    for (i, (label, is_active)) in items.iter().enumerate() {
        if i >= inner.height as usize {
            break;
        }
        let is_selected = i == selected;
        let sel_mod = if is_selected {
            Modifier::BOLD | Modifier::REVERSED
        } else {
            Modifier::empty()
        };

        let mut spans = Vec::new();

        // Show toggle marker if this picker uses toggles
        if has_toggles {
            let marker = if *is_active { "x " } else { "  " };
            spans.push(Span::styled(
                marker,
                if *is_active {
                    Style::default().fg(Theme::FG)
                } else {
                    Theme::dim_style()
                },
            ));
        } else {
            spans.push(Span::raw("  "));
        }

        spans.push(Span::styled(
            label.clone(),
            Style::default().fg(Theme::FG).add_modifier(sel_mod),
        ));

        let line = Line::from(spans);
        f.render_widget(
            Paragraph::new(line),
            Rect::new(inner.x, inner.y + i as u16, inner.width, 1),
        );
    }
}

/// Render a completion candidates popup for tag/assignee input.
pub fn render_completion_popup(f: &mut Frame, area: Rect, hint: &CompletionHint) {
    let max_label_len = hint.candidates.iter().map(|c| c.len()).max().unwrap_or(0);
    let popup_width = ((max_label_len + 4) as u16).max(16).min(area.width.saturating_sub(4));
    let popup_height = (hint.candidates.len() as u16 + 2)
        .min(area.height.saturating_sub(4))
        .max(3);
    let x = area.x + area.width.saturating_sub(popup_width);
    let y = area.y + area.height.saturating_sub(popup_height);
    let popup_area = Rect::new(x, y, popup_width, popup_height);

    f.render_widget(Clear, popup_area);

    let block = Block::default()
        .borders(Borders::ALL)
        .border_type(ratatui::widgets::BorderType::Rounded)
        .border_style(Style::default().fg(Theme::FG))
        .title(Span::styled(
            hint.title,
            Style::default()
                .fg(Theme::FG)
                .add_modifier(Modifier::BOLD),
        ));

    let inner = block.inner(popup_area);
    f.render_widget(block, popup_area);

    for (i, candidate) in hint.candidates.iter().enumerate() {
        if i >= inner.height as usize {
            break;
        }
        let is_selected = hint.selected == Some(i);
        let sel_mod = if is_selected {
            Modifier::BOLD | Modifier::REVERSED
        } else {
            Modifier::empty()
        };

        let line = Line::from(vec![
            Span::raw("  "),
            Span::styled(
                candidate.clone(),
                Style::default().fg(Theme::FG).add_modifier(sel_mod),
            ),
        ]);
        f.render_widget(
            Paragraph::new(line),
            Rect::new(inner.x, inner.y + i as u16, inner.width, 1),
        );
    }
}
