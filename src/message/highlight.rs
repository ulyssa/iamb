//! # Syntax highlighting for code blocks
//!
//! Code blocks in formatted messages usually look like `<pre><code class="language-rust">`. When
//! the language is one that we know about, we use [syntect] (with the extra syntax definitions and
//! themes bundled by [two_face]) to colour the tokens.
//!
//! Highlighting happens every time a message gets rendered, so results are cached by the theme,
//! the language and the code itself.
use std::collections::HashMap;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::ops::Range;
use std::sync::{Arc, LazyLock, Mutex};

use two_face::re_exports::syntect;
use two_face::theme::{EmbeddedLazyThemeSet, EmbeddedThemeName};

use syntect::easy::HighlightLines;
use syntect::highlighting::{Color as SynColor, FontStyle, Style as SynStyle, Theme};
use syntect::parsing::{SyntaxReference, SyntaxSet};
use syntect::util::LinesWithEndings;

use crate::prelude::*;

/// The theme used when `code_highlight_theme` isn't set.
pub const DEFAULT_THEME: EmbeddedThemeName = EmbeddedThemeName::MonokaiExtended;

/// Don't keep around more than this many highlighted code blocks.
const CACHE_LIMIT: usize = 256;

static SYNTAXES: LazyLock<SyntaxSet> = LazyLock::new(two_face::syntax::extra_newlines);
static THEMES: LazyLock<EmbeddedLazyThemeSet> = LazyLock::new(two_face::theme::extra);
static CACHE: LazyLock<Mutex<HashMap<u64, CacheEntry>>> = LazyLock::new(Default::default);

type Highlighted = Arc<Vec<(Style, Range<usize>)>>;

struct CacheEntry {
    theme: EmbeddedThemeName,
    syntax: String,
    code: String,
    spans: Highlighted,
}

/// Look up one of the bundled themes by name, ignoring case.
pub fn find_theme(name: &str) -> Option<EmbeddedThemeName> {
    EmbeddedLazyThemeSet::theme_names()
        .iter()
        .find(|theme| theme.as_name().eq_ignore_ascii_case(name))
        .copied()
}

/// The names of all of the bundled themes.
pub fn theme_names() -> impl Iterator<Item = &'static str> {
    EmbeddedLazyThemeSet::theme_names().iter().map(|theme| theme.as_name())
}

/// Find the syntax definition for the language named in a `language-*` class.
fn find_syntax(lang: &str) -> Option<&'static SyntaxReference> {
    let lang = lang.to_ascii_lowercase();

    // Common names that don't match a file extension or syntax name.
    let token = match lang.as_str() {
        "shell" | "console" | "zsh" => "bash",
        "golang" => "go",
        "c#" | "csharp" => "cs",
        "f#" | "fsharp" => "fs",
        "python3" | "py3" => "py",
        "objective-c" | "objc" => "m",
        "dockerfile" => "Dockerfile",
        other => other,
    };

    SYNTAXES.find_syntax_by_token(token)
}

/// Convert a syntect colour into a terminal colour.
///
/// The `ansi`, `base16` and `base16-256` themes encode palette indexes in the alpha channel (the
/// same convention used by `bat`), which lets them follow the terminal's own colour scheme.
fn to_color(color: SynColor) -> Option<Color> {
    match color.a {
        0 => Some(Color::Indexed(color.r)),
        1 => None,
        _ => Some(Color::Rgb(color.r, color.g, color.b)),
    }
}

/// Convert a syntect style into a ratatui style that gets patched on top of the code block style.
///
/// Background colours are ignored so that the code block keeps its configured background, and
/// tokens using the theme's default foreground keep the code block's foreground.
fn to_style(style: SynStyle, theme: &Theme) -> Style {
    let mut res = Style::default();

    if Some(style.foreground) != theme.settings.foreground &&
        let Some(fg) = to_color(style.foreground)
    {
        res = res.fg(fg);
    }

    if style.font_style.contains(FontStyle::BOLD) {
        res = res.add_modifier(StyleModifier::BOLD);
    }

    if style.font_style.contains(FontStyle::ITALIC) {
        res = res.add_modifier(StyleModifier::ITALIC);
    }

    if style.font_style.contains(FontStyle::UNDERLINE) {
        res = res.add_modifier(StyleModifier::UNDERLINED);
    }

    res
}

fn run_highlighter(code: &str, syntax: &SyntaxReference, theme: &Theme) -> Option<Highlighted> {
    let mut highlighter = HighlightLines::new(syntax, theme);
    let mut spans: Vec<(Style, Range<usize>)> = Vec::new();
    let mut pos = 0;

    for line in LinesWithEndings::from(code) {
        for (style, s) in highlighter.highlight_line(line, &SYNTAXES).ok()? {
            let style = to_style(style, theme);
            let end = pos + s.len();

            match spans.last_mut() {
                // Merge adjacent pieces with the same style.
                Some((last, range)) if *last == style => range.end = end,
                _ => spans.push((style, pos..end)),
            }

            pos = end;
        }
    }

    // Each line's regions should exactly cover the line, but be careful not to slice outside of
    // the original text.
    (pos == code.len()).then(|| Arc::new(spans))
}

fn cache_key(theme: EmbeddedThemeName, syntax: &str, code: &str) -> u64 {
    let mut hasher = DefaultHasher::new();
    theme.hash(&mut hasher);
    syntax.hash(&mut hasher);
    code.hash(&mut hasher);
    hasher.finish()
}

fn highlight_cached(
    code: &str,
    syntax: &SyntaxReference,
    theme: EmbeddedThemeName,
) -> Option<Highlighted> {
    let key = cache_key(theme, &syntax.name, code);

    if let Ok(cache) = CACHE.lock() &&
        let Some(entry) = cache.get(&key) &&
        entry.theme == theme &&
        entry.syntax == syntax.name &&
        entry.code == code
    {
        return Some(entry.spans.clone());
    }

    let spans = run_highlighter(code, syntax, THEMES.get(theme))?;

    if let Ok(mut cache) = CACHE.lock() {
        if cache.len() >= CACHE_LIMIT {
            cache.clear();
        }

        cache.insert(key, CacheEntry {
            theme,
            syntax: syntax.name.clone(),
            code: code.to_string(),
            spans: spans.clone(),
        });
    }

    Some(spans)
}

/// Split `code` into styled pieces according to the syntax of `lang`.
///
/// Returns [None] when the language isn't recognized, so that callers can fall back to rendering
/// the code without highlighting. An unknown theme name falls back to [DEFAULT_THEME].
pub fn highlight<'a>(code: &'a str, lang: &str, theme: &str) -> Option<Vec<(Style, &'a str)>> {
    let syntax = find_syntax(lang)?;
    let theme = find_theme(theme).unwrap_or(DEFAULT_THEME);
    let spans = highlight_cached(code, syntax, theme)?;

    let res = spans
        .iter()
        .map(|(style, range)| (*style, &code[range.clone()]))
        .collect();

    Some(res)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_find_syntax() {
        for (lang, name) in [
            ("rust", "Rust"),
            ("rs", "Rust"),
            ("Rust", "Rust"),
            ("cpp", "C++"),
            ("c++", "C++"),
            ("python", "Python"),
            ("py", "Python"),
            ("js", "JavaScript"),
            ("ts", "TypeScript"),
            ("typescript", "TypeScript"),
            ("bash", "Bourne Again Shell (bash)"),
            ("sh", "Bourne Again Shell (bash)"),
            ("shell", "Bourne Again Shell (bash)"),
            ("go", "Go"),
            ("golang", "Go"),
            ("toml", "TOML"),
            ("json", "JSON"),
        ] {
            let syntax = find_syntax(lang).unwrap_or_else(|| panic!("no syntax for {lang:?}"));
            assert_eq!(syntax.name, name, "wrong syntax for {lang:?}");
        }

        assert!(find_syntax("not-a-real-language").is_none());
        assert!(find_syntax("").is_none());
    }

    #[test]
    fn test_find_theme() {
        assert_eq!(find_theme("Monokai Extended"), Some(EmbeddedThemeName::MonokaiExtended));
        assert_eq!(find_theme("monokai extended"), Some(EmbeddedThemeName::MonokaiExtended));
        assert_eq!(find_theme("base16-ocean.dark"), Some(EmbeddedThemeName::Base16OceanDark));
        assert_eq!(find_theme("ansi"), Some(EmbeddedThemeName::Ansi));
        assert_eq!(find_theme("no such theme"), None);
        assert!(theme_names().any(|name| name == DEFAULT_THEME.as_name()));
    }

    #[test]
    fn test_highlight_rust() {
        let code = "fn main() {\n    // hi\n    let s = \"str\";\n}\n";
        let spans = highlight(code, "rust", "Monokai Extended").unwrap();

        // The pieces cover the original text exactly.
        let joined: String = spans.iter().map(|(_, s)| *s).collect();
        assert_eq!(joined, code);

        let style_of = |needle: &str| {
            spans
                .iter()
                .find(|(_, s)| s.contains(needle))
                .map(|(style, _)| *style)
                .unwrap_or_else(|| panic!("no span containing {needle:?}"))
        };

        let keyword = style_of("fn");
        let comment = style_of("// hi");
        let string = style_of("str");

        assert!(keyword.fg.is_some());
        assert!(comment.fg.is_some());
        assert!(string.fg.is_some());
        assert_ne!(keyword.fg, comment.fg);
        assert_ne!(keyword.fg, string.fg);
        assert_ne!(comment.fg, string.fg);

        // Background colours from the theme are never used.
        assert!(spans.iter().all(|(style, _)| style.bg.is_none()));

        // A second call hits the cache and gives the same answer.
        assert_eq!(highlight(code, "rust", "Monokai Extended").unwrap(), spans);
    }

    #[test]
    fn test_highlight_fallbacks() {
        let code = "fn main() {}\n";

        // Unknown languages aren't highlighted.
        assert_eq!(highlight(code, "not-a-real-language", "Monokai Extended"), None);

        // Unknown themes use the default theme.
        assert_eq!(
            highlight(code, "rust", "no such theme"),
            highlight(code, "rust", DEFAULT_THEME.as_name())
        );
    }

    #[test]
    fn test_ansi_theme_colors() {
        assert_eq!(to_color(SynColor { r: 2, g: 0, b: 0, a: 0 }), Some(Color::Indexed(2)));
        assert_eq!(to_color(SynColor { r: 0, g: 0, b: 0, a: 1 }), None);
        assert_eq!(to_color(SynColor { r: 1, g: 2, b: 3, a: 0xff }), Some(Color::Rgb(1, 2, 3)));
    }
}
