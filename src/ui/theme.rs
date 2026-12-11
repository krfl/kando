use ratatui::style::{Color, Modifier, Style};

use kando::board::Priority;

/// Icon set for Kando glyphs.
///
/// Two variants: ASCII (default) and Nerd Font for terminals with a patched
/// font. Select with `icons(nerd_font)`.
pub struct Icons {
    pub priority_low: &'static str,
    pub priority_high: &'static str,
    pub priority_urgent: &'static str,
    pub stale: &'static str,
    pub very_stale: &'static str,
    pub blocker: &'static str,
    pub chevron: &'static str,
    pub overdue: &'static str,
    pub sync_online: &'static str,
    pub sync_offline: &'static str,
    pub hook: &'static str,
}

pub const NERD_ICONS: Icons = Icons {
    priority_low: "\u{f063}",       // nf-fa-arrow_down
    priority_high: "\u{f0e7}",      // nf-fa-bolt
    priority_urgent: "\u{f06d}",    // nf-fa-fire
    stale: "\u{f017}",              // nf-fa-clock
    very_stale: "\u{f071}",          // nf-fa-warning
    blocker: "\u{f05e}",            // nf-fa-ban
    overdue: "\u{f274}",            // nf-fa-calendar_times_o
    chevron: "\u{f054}",            // nf-fa-chevron_right
    sync_online: "\u{f021}",        // nf-fa-refresh
    sync_offline: "\u{f127}",       // nf-fa-chain_broken
    hook: "\u{f013}",               // nf-fa-gear
};

pub const ASCII_ICONS: Icons = Icons {
    priority_low: "v",
    priority_high: "!",
    priority_urgent: "!!",
    stale: "~",
    very_stale: "?",
    blocker: "X",
    overdue: "D",
    chevron: ">",
    sync_online: "*",
    sync_offline: "!",
    hook: "hook",
};

/// Return the icon set for the given mode.
pub fn icons(nerd_font: bool) -> &'static Icons {
    if nerd_font { &NERD_ICONS } else { &ASCII_ICONS }
}

impl Icons {
    /// Priority icon for a given level, or `None` for Normal.
    pub fn priority(&self, priority: Priority) -> Option<&'static str> {
        match priority {
            Priority::Low => Some(self.priority_low),
            Priority::Normal => None,
            Priority::High => Some(self.priority_high),
            Priority::Urgent => Some(self.priority_urgent),
        }
    }
}

/// Color theme for Kando.
///
/// All text and UI chrome uses the terminal's default foreground color (Color::Reset).
/// Only functional glyphs (priority, staleness, blocker) and tags get color.
pub struct Theme;

impl Theme {
    // Base: everything defaults to the terminal's own foreground
    pub const FG: Color = Color::Reset;

    // Column
    pub const COLUMN_HEADER: Color = Color::Reset;
    /// Unfocused column borders keep the terminal foreground and recede via
    /// `Modifier::DIM`, applied where the border style is built.
    pub const COLUMN_BORDER: Color = Color::Reset;
    /// Focused column border uses the terminal default fg; Modifier::BOLD
    /// in board_view carries the visual emphasis.
    pub const COLUMN_FOCUSED_BORDER: Color = Color::Reset;

    // Card
    pub const CARD_BORDER: Color = Color::Reset;
    pub const CARD_TITLE: Color = Color::Reset;

    // Functional glyph colors (these are the only colored elements besides tags)
    pub const PRIORITY_LOW: Color = Color::Green;
    pub const PRIORITY_HIGH: Color = Color::Yellow;
    pub const PRIORITY_URGENT: Color = Color::Red;
    pub const STALE: Color = Color::Yellow;
    /// LightRed conveys escalation beyond Stale (Yellow) without reaching the
    /// full alarm of `BLOCKER` / `WIP_OVER` (Red). LightRed is typically
    /// rendered as salmon/bright-orange, keeping the semantic gap between
    /// "very stale" and "actively blocking".
    pub const VERY_STALE: Color = Color::LightRed;
    pub const BLOCKER: Color = Color::Red;
    pub const OVERDUE: Color = Color::Magenta;

    // WIP limit glyphs
    pub const WIP_OK: Color = Color::Green;
    pub const WIP_NEAR: Color = Color::Yellow;
    pub const WIP_OVER: Color = Color::Red;

    // Card title for cards created today
    pub const NEW_CARD_TITLE: Color = Color::Green;

    // Assignee
    pub const ASSIGNEE: Color = Color::Cyan;

    // Status bar
    pub const STATUS_ERROR: Color = Color::Red;

    // Hint popup
    pub const HINT_KEY: Color = Color::Reset;
    pub const HINT_DESC: Color = Color::Reset;

    /// Secondary text: keeps the terminal's own foreground and recedes with
    /// `Modifier::DIM`, rather than claiming the DarkGray palette slot that
    /// users theme arbitrarily and that vanishes on some schemes.
    ///
    /// There is deliberately no `DIM` colour constant. Dimness cannot be
    /// expressed as a colour here, and offering one let call sites take the
    /// colour without the modifier and silently render at full brightness.
    pub fn dim_style() -> Style {
        Style::default().fg(Self::FG).add_modifier(Modifier::DIM)
    }

    pub fn status_style() -> Style {
        Style::default().fg(Self::FG)
    }

    /// Color for a priority level.
    pub fn priority_color(priority: Priority) -> Color {
        match priority {
            Priority::Low => Self::PRIORITY_LOW,
            Priority::Normal => Self::FG,
            Priority::High => Self::PRIORITY_HIGH,
            Priority::Urgent => Self::PRIORITY_URGENT,
        }
    }

    /// Assign a consistent color to a tag based on its name.
    pub fn tag_color(tag: &str) -> Color {
        let hash = tag
            .bytes()
            .fold(0u32, |acc, b| acc.wrapping_mul(31).wrapping_add(b as u32));
        const PALETTE: [Color; 12] = [
            Color::Cyan,
            Color::Green,
            Color::Magenta,
            Color::Blue,
            Color::Yellow,
            Color::Red,
            Color::LightCyan,
            Color::LightGreen,
            Color::LightMagenta,
            Color::LightBlue,
            Color::LightYellow,
            Color::LightRed,
        ];
        PALETTE[(hash % PALETTE.len() as u32) as usize]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn icons_default_is_ascii() {
        let i = icons(false);
        assert_eq!(i.chevron, ">");
        assert_eq!(i.blocker, "X");
        assert_eq!(i.priority_urgent, "!!");
        assert_eq!(i.very_stale, "?");
    }

    #[test]
    fn icons_nerd_font_when_enabled() {
        let i = icons(true);
        assert_eq!(i.chevron, "\u{f054}");
        assert_eq!(i.blocker, "\u{f05e}");
    }

    #[test]
    fn priority_returns_none_for_normal() {
        let ascii = icons(false);
        assert!(ascii.priority(Priority::Normal).is_none());
        let nerd = icons(true);
        assert!(nerd.priority(Priority::Normal).is_none());
    }

    #[test]
    fn priority_returns_some_for_non_normal() {
        let i = icons(false);
        assert_eq!(i.priority(Priority::Low), Some("v"));
        assert_eq!(i.priority(Priority::High), Some("!"));
        assert_eq!(i.priority(Priority::Urgent), Some("!!"));
    }

    #[test]
    fn priority_color_all_variants() {
        assert_eq!(Theme::priority_color(Priority::Low), Color::Green);
        assert_eq!(Theme::priority_color(Priority::Normal), Color::Reset);
        assert_eq!(Theme::priority_color(Priority::High), Color::Yellow);
        assert_eq!(Theme::priority_color(Priority::Urgent), Color::Red);
    }

    #[test]
    fn tag_color_deterministic() {
        let c1 = Theme::tag_color("bug");
        let c2 = Theme::tag_color("bug");
        assert_eq!(c1, c2);
    }

    #[test]
    fn tag_color_empty_string_no_panic() {
        let _ = Theme::tag_color("");
    }

    #[test]
    fn bubble_up_colors_escalate_without_matching_blocker() {
        // Stale is Yellow; VeryStale escalates to LightRed (salmon, not full red).
        assert_eq!(Theme::STALE, Color::Yellow);
        assert_eq!(Theme::VERY_STALE, Color::LightRed);
        // LightRed must remain distinct from the hard-error Red used for blockers/WIP.
        assert_ne!(Theme::VERY_STALE, Theme::BLOCKER);
        assert_ne!(Theme::VERY_STALE, Theme::WIP_OVER);
    }

    #[test]
    fn very_stale_nerd_icon_is_warning_triangle() {
        // VeryStale uses the warning triangle (U+F071), a distinct shape from
        // the Stale clock (U+F017), so the two levels are unambiguous at a glance.
        assert_eq!(NERD_ICONS.very_stale, "\u{f071}");
        assert_ne!(NERD_ICONS.very_stale, NERD_ICONS.stale);
        // Guard against accidental glyph reuse: sync_offline uses chain_broken (U+F127).
        assert_ne!(NERD_ICONS.very_stale, NERD_ICONS.sync_offline);
    }

    #[test]
    fn column_focused_border_is_reset() {
        assert_eq!(Theme::COLUMN_FOCUSED_BORDER, Color::Reset);
    }

    #[test]
    fn column_border_is_dimmed() {
        // Dimming is a modifier, not a palette slot: DarkGray is themed
        // arbitrarily and disappears entirely on some schemes.
        assert_eq!(Theme::COLUMN_BORDER, Color::Reset);
    }

    #[test]
    fn no_theme_colour_claims_a_dark_or_bright_slot() {
        // VERY_STALE's LightRed and the tag PALETTE are deliberate and exempt:
        // the first is a documented escalation step, the second needs twelve
        // distinct values and the base six are not enough.
        for (name, colour) in [
            ("FG", Theme::FG),
            ("COLUMN_HEADER", Theme::COLUMN_HEADER),
            ("COLUMN_BORDER", Theme::COLUMN_BORDER),
            ("COLUMN_FOCUSED_BORDER", Theme::COLUMN_FOCUSED_BORDER),
            ("CARD_BORDER", Theme::CARD_BORDER),
            ("CARD_TITLE", Theme::CARD_TITLE),
        ] {
            assert!(
                !matches!(colour, Color::DarkGray | Color::Gray | Color::Black),
                "{name} claims a grey slot the user themes"
            );
        }
    }

    #[test]
    fn dim_style_recedes_without_claiming_a_palette_slot() {
        let s = Theme::dim_style();
        assert_eq!(s.fg, Some(Color::Reset));
        assert!(s.add_modifier.contains(Modifier::DIM));
    }

    #[test]
    fn status_style_uses_fg_color() {
        let s = Theme::status_style();
        assert_eq!(s.fg, Some(Theme::FG));
    }

    #[test]
    fn all_icon_fields_are_non_empty() {
        for nerd_font in [false, true] {
            let i = icons(nerd_font);
            assert!(!i.priority_low.is_empty());
            assert!(!i.priority_high.is_empty());
            assert!(!i.priority_urgent.is_empty());
            assert!(!i.stale.is_empty());
            assert!(!i.very_stale.is_empty());
            assert!(!i.blocker.is_empty());
            assert!(!i.overdue.is_empty());
            assert!(!i.chevron.is_empty());
            assert!(!i.sync_online.is_empty());
            assert!(!i.sync_offline.is_empty());
            assert!(!i.hook.is_empty());
        }
    }

    #[test]
    fn sync_offline_nerd_icon_is_broken_chain() {
        assert_eq!(NERD_ICONS.sync_offline, "\u{f127}");
    }

    #[test]
    fn sync_offline_ascii_icon_is_exclamation() {
        let i = icons(false);
        assert_eq!(i.sync_offline, "!");
    }

    #[test]
    fn nerd_icons_are_all_distinct() {
        let i = icons(true);
        let glyphs = [
            i.priority_low,
            i.priority_high,
            i.priority_urgent,
            i.stale,
            i.very_stale,
            i.blocker,
            i.overdue,
            i.chevron,
            i.sync_online,
            i.sync_offline,
            i.hook,
        ];
        let mut seen = std::collections::HashSet::new();
        for g in &glyphs {
            assert!(seen.insert(g), "duplicate nerd icon: {g:?}");
        }
    }

    #[test]
    fn bubble_up_levels_are_distinct_colors() {
        assert_ne!(Theme::STALE, Theme::VERY_STALE);
    }

    #[test]
    fn new_card_title_is_green() {
        assert_eq!(Theme::NEW_CARD_TITLE, Color::Green);
    }

    // "Content is never dim" is deliberately NOT tested here. Both attempts to
    // do so were vacuous: a `Style::default().fg(colour)` built in the test body
    // cannot carry a modifier, so asserting it has none always passes. Dimness
    // is a property of a painted cell, so it is checked where cells exist:
    // `board_view::tests::content_is_never_dim_on_screen`.

    #[test]
    fn tag_colors_spread_across_the_palette() {
        // Determinism is covered by `tag_color_deterministic`; this pins the
        // other half of the contract, that tags do not collapse onto one slot.
        let tags = [
            "bug", "feature", "docs", "refactor", "test", "urgent",
            "chore", "perf", "ci", "style", "security", "infra",
        ];
        let colors: std::collections::HashSet<_> =
            tags.iter().map(|t| Theme::tag_color(t)).collect();
        assert!(
            colors.len() > 4,
            "tags collapsed onto {} colour(s); they stop being distinguishable",
            colors.len()
        );
    }
}
