//! # Line Wrapping Logic
//!
//! The [TextPrinter] handles wrapping stylized text and inserting spaces for padding at the end of
//! lines to make concatenation work right (e.g., combining table cells after wrapping their
//! contents).

use crate::base::RoomInfo;
use crate::message::ProtocolPreview;
use crate::prelude::*;
use crate::util::{
    replace_emojis_in_line,
    replace_emojis_in_span,
    replace_emojis_in_str,
    space_span,
    split_cow,
    take_width,
};

/// Wrap styled text for the current terminal width.
pub struct TextPrinter<'a> {
    text: Text<'a>,
    images: Vec<ProtocolPreview>,
    width: usize,
    base_style: Style,

    alignment: Alignment,
    curr_spans: Vec<Span<'a>>,
    curr_width: usize,
    literal: bool,
    /// Whether the last line was ended because its text filled the whole width.
    filled: bool,

    pub(super) settings: &'a ApplicationSettings,
    pub(super) info: &'a RoomInfo,
    pub(super) previews: Option<&'a PreviewManager>,
}

impl<'a> TextPrinter<'a> {
    /// Create a new printer.
    pub fn new(
        width: usize,
        base_style: Style,
        settings: &'a ApplicationSettings,
        info: &'a RoomInfo,
        previews: Option<&'a PreviewManager>,
    ) -> Self {
        TextPrinter {
            text: Text::default(),
            images: vec![],
            width,
            base_style,

            alignment: Alignment::Left,
            curr_spans: vec![],
            curr_width: 0,
            literal: false,
            filled: false,
            settings,
            info,
            previews,
        }
    }

    /// Configure the alignment for each line.
    pub fn align(mut self, alignment: Alignment) -> Self {
        self.alignment = alignment;
        self
    }

    /// Set whether newlines should be treated literally, or turned into spaces.
    pub fn literal(mut self, literal: bool) -> Self {
        self.literal = literal;
        self
    }

    /// Set the base style and return the old style.
    pub fn replace_base_style(&mut self, style: Style) -> Style {
        std::mem::replace(&mut self.base_style, style)
    }

    /// Indicates whether emojis should be replaced by shortcodes
    pub fn emoji_shortcodes(&self) -> bool {
        self.tunables().message_shortcode_display
    }

    pub fn settings(&self) -> &ApplicationSettings {
        self.settings
    }

    pub fn tunables(&self) -> &TunableValues {
        &self.settings.tunables
    }

    /// Indicates the current printer's width.
    pub fn width(&self) -> usize {
        self.width
    }

    /// Returns the number of lines currently in the printer.
    pub fn lines(&self) -> usize {
        self.text.lines.len()
    }

    /// Create a new printer with a smaller width.
    pub fn sub(&self, indent: usize) -> Self {
        TextPrinter {
            text: Text::default(),
            images: vec![],
            width: self.width.saturating_sub(indent),
            base_style: self.base_style,

            alignment: self.alignment,
            curr_spans: vec![],
            curr_width: 0,
            literal: self.literal,
            filled: false,
            settings: self.settings,
            info: self.info,
            previews: self.previews,
        }
    }

    fn remaining(&self) -> usize {
        self.width.saturating_sub(self.curr_width)
    }

    /// If there is any text on the current line, start a new one.
    pub fn commit(&mut self) {
        if self.curr_width > 0 {
            self.push_break();
        }
    }

    fn push(&mut self) {
        self.curr_width = 0;
        self.filled = false;
        self.text.lines.push(Line::from(std::mem::take(&mut self.curr_spans)));
    }

    /// If the current line has no space left, start a new one.
    fn push_filled(&mut self) {
        if self.curr_width == self.width {
            self.push();
            self.filled = true;
        }
    }

    /// End the current line at a newline in literal text, keeping blank lines.
    fn push_newline(&mut self) {
        if self.curr_width == 0 && std::mem::take(&mut self.filled) {
            // The line that this newline ends was already pushed when it became full.
            return;
        }

        self.push_break();
    }

    /// Start a new line.
    pub fn push_break(&mut self) {
        if self.curr_width == 0 && self.text.lines.is_empty() {
            // Disallow leading breaks.
            return;
        }

        let remaining = self.remaining();

        if remaining > 0 {
            match self.alignment {
                Alignment::Left => {
                    let tspan = space_span(remaining, self.base_style);
                    self.curr_spans.push(tspan);
                },
                Alignment::Center => {
                    let trailing = remaining / 2;
                    let leading = remaining - trailing;

                    let tspan = space_span(trailing, self.base_style);
                    let lspan = space_span(leading, self.base_style);

                    self.curr_spans.push(tspan);
                    self.curr_spans.insert(0, lspan);
                },
                Alignment::Right => {
                    let lspan = space_span(remaining, self.base_style);
                    self.curr_spans.insert(0, lspan);
                },
            }
        }

        self.push();
    }

    fn push_str_wrapped<T>(&mut self, s: T, style: Style)
    where
        T: Into<Cow<'a, str>>,
    {
        let style = self.base_style.patch(style);
        let mut cow = s.into();

        loop {
            let sw = UnicodeWidthStr::width(cow.as_ref());

            if self.curr_width + sw <= self.width {
                // The text fits within the current line.
                self.curr_spans.push(Span::styled(cow, style));
                self.curr_width += sw;
                break;
            }

            // Take a leading portion of the text that fits in the line.
            let ((mut s0, mut w), mut s1) = take_width(cow, self.remaining());

            if s0.is_empty() && self.curr_width == 0 {
                // The line is narrower than the next grapheme. Place it on its own line anyway,
                // since otherwise no progress would ever be made.
                let len = UnicodeSegmentation::graphemes(s1.as_ref(), true)
                    .next()
                    .map_or(0, str::len);
                let (first, rest) = split_cow(s1, len);
                w = UnicodeWidthStr::width(first.as_ref());
                s0 = first;
                s1 = rest;
            }

            cow = s1;

            self.curr_spans.push(Span::styled(s0, style));
            self.curr_width += w;

            self.commit();
        }

        // If the last bit fills the full line, start a new one.
        self.push_filled();
    }

    /// Push a [Span] that isn't allowed to break across lines.
    pub fn push_span_nobreak(&mut self, mut span: Span<'a>) {
        if self.emoji_shortcodes() {
            replace_emojis_in_span(&mut span);
        }
        let sw = UnicodeWidthStr::width(span.content.as_ref());

        if self.curr_width + sw > self.width {
            // Span doesn't fit on this line, so start a new one.
            self.commit();
        }

        self.curr_spans.push(span);
        self.curr_width += sw;
    }

    /// Push text with a [Style].
    pub fn push_str(&mut self, s: &'a str, style: Style) {
        let style = self.base_style.patch(style);

        if self.width == 0 {
            return;
        }

        let tabstop = self.settings().tunables.tabstop;

        for mut word in UnicodeSegmentation::split_word_bounds(s) {
            if let "\n" | "\r\n" = word {
                if self.literal {
                    self.push_newline();
                    continue;
                }

                // Render embedded newlines as spaces.
                word = " ";
            }

            if !self.literal && self.curr_width == 0 && word.chars().all(char::is_whitespace) {
                // Drop leading whitespace.
                continue;
            }

            let mut cow = if self.emoji_shortcodes() {
                Cow::Owned(replace_emojis_in_str(word))
            } else {
                Cow::Borrowed(word)
            };

            if cow == "\t" {
                let tablen = tabstop - (self.curr_width % tabstop);
                cow = Cow::Owned(" ".repeat(tablen));
            }

            let sw = UnicodeWidthStr::width(cow.as_ref());

            if sw > self.width {
                self.push_str_wrapped(cow, style);
                continue;
            }

            if self.curr_width + sw > self.width {
                // Word doesn't fit on this line, so start a new one.
                self.commit();

                if !self.literal && cow.chars().all(char::is_whitespace) {
                    // Drop leading whitespace.
                    continue;
                }
            }

            let span = Span::styled(cow, style);
            self.curr_spans.push(span);
            self.curr_width += sw;
        }

        // If the last bit fills the full line, start a new one.
        self.push_filled();
    }

    /// Push a [Line] into the printer.
    pub fn push_line(&mut self, mut line: Line<'a>) {
        self.commit();
        if self.emoji_shortcodes() {
            replace_emojis_in_line(&mut line);
        }
        self.text.lines.push(line);
    }

    /// Push multiline [Text] into the printer.
    pub fn push_text(&mut self, mut text: Text<'a>) {
        self.commit();
        if self.emoji_shortcodes() {
            for line in &mut text.lines {
                replace_emojis_in_line(line);
            }
        }
        self.text.lines.extend(text.lines);
    }

    /// Push an image that will be forced into an Emoji size (1 row, 2 columns).
    pub fn push_emoji(&mut self, image: &Arc<SlicedProtocol>, style: Style) {
        if self.curr_width + 2 > self.width {
            self.commit();
        }

        self.push_image(image);
        self.curr_spans.push(Span::styled("  ", style));
        self.curr_width += 2;
    }

    /// Push an image without placeholder
    pub fn push_image(&mut self, image: &Arc<SlicedProtocol>) {
        let y = self.text.lines.len() as u16;
        let x = self.curr_width as u16;

        self.images.push((Arc::clone(image), x, y));
    }

    /// Insert an image at a specific location e.g. after consuming a subprinter.
    pub fn insert_image(&mut self, proto: Arc<SlicedProtocol>, x: u16, y: u16) {
        self.images.push((proto, x, y));
    }

    /// Render the contents of this printer as [Text].
    pub fn finish(mut self) -> (Text<'a>, Vec<ProtocolPreview>) {
        self.commit();
        (self.text, self.images)
    }
}

#[cfg(test)]
pub mod tests {
    use super::*;

    use crate::tests::{mock_room, mock_settings};

    #[test]
    fn test_push_nobreak() {
        let settings = mock_settings();
        let info = mock_room();
        let mut printer = TextPrinter::new(5, Style::default(), &settings, &info, None);
        printer.push_span_nobreak("hello world".into());
        let text = printer.finish().0;
        assert_eq!(text.lines.len(), 1);
        assert_eq!(text.lines[0].spans.len(), 1);
        assert_eq!(text.lines[0].spans[0].content, "hello world");
    }

    #[test]
    fn test_push_str_wide_char_wider_than_width() {
        let settings = mock_settings();
        let info = mock_room();
        let mut printer = TextPrinter::new(1, Style::default(), &settings, &info, None);
        printer.push_str("a世b", Style::default());
        let text = printer.finish();
        let lines: Vec<String> = text
            .0
            .lines
            .iter()
            .map(|line| line.spans.iter().map(|span| span.content.as_ref()).collect())
            .collect();
        assert_eq!(lines, vec!["a", "世", "b"]);
    }

    #[test]
    fn test_push_str_literal_blank_lines() {
        let settings = mock_settings();
        let info = mock_room();
        let print = |strs: &[&'static str]| -> Vec<String> {
            let mut printer =
                TextPrinter::new(4, Style::default(), &settings, &info, None).literal(true);
            for s in strs {
                printer.push_str(s, Style::default());
            }
            let text = printer.finish().0;
            text.lines.iter().map(ToString::to_string).collect()
        };

        assert_eq!(print(&["a\n\nb\n"]), vec!["a   ", "    ", "b   "]);
        assert_eq!(print(&["a\r\n\r\n\r\nb"]), vec!["a   ", "    ", "    ", "b   "]);
        assert_eq!(print(&["a\n", "\n", "b"]), vec!["a   ", "    ", "b   "]);

        // A newline after a line that fills the whole width doesn't add a blank line.
        assert_eq!(print(&["abcd\nb"]), vec!["abcd", "b   "]);
        assert_eq!(print(&["abcd", "\nb"]), vec!["abcd", "b   "]);
        assert_eq!(print(&["abcdefgh\nb"]), vec!["abcd", "efgh", "b   "]);

        // But the ones after it do.
        assert_eq!(print(&["abcd\n\nb"]), vec!["abcd", "    ", "b   "]);
        assert_eq!(print(&["abcd", "\n\nb"]), vec!["abcd", "    ", "b   "]);
        assert_eq!(print(&["abcdefgh\n\nb"]), vec!["abcd", "efgh", "    ", "b   "]);
        assert_eq!(print(&["abcd", "e\n\nb"]), vec!["abcd", "e   ", "    ", "b   "]);
    }
}
