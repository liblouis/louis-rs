//! How a character comes out by itself: unchanged in a pass, by its definition, or else as
//! an undefined character

use crate::{
    Direction,
    parser::{BrailleChar, BrailleChars},
    translator::CharacterDefinition,
};

/// What an undefined character comes out as
#[derive(Debug, Clone)]
enum Undefined {
    /// As the table's `undefined` rule says
    Rule(String),
    /// As an escape, `'\x4e2d'` forward, `\1/` backward
    Escaped,
    /// Not at all, with `noUndefined`
    Dropped,
}

/// How a character comes out by itself. The main stage writes a character no rule takes
/// with it, and a `context` rule the characters it translates and the text before its
/// `[`. A pass writes the text before its `[` too, but it does not translate it.
#[derive(Debug, Clone)]
pub struct CharacterWriter(Writer);

#[derive(Debug, Clone)]
enum Writer {
    /// Every character as itself: a pass works within one alphabet, text to text or
    /// cells to cells, so what it consumes comes out unchanged
    Verbatim,
    /// Every character by the table's character definitions: forward a character as its
    /// cells, backward a cell as its character. A character the table does not define
    /// comes out as `undefined` says.
    Translating {
        definitions: CharacterDefinition,
        direction: Direction,
        undefined: Undefined,
    },
}

impl CharacterWriter {
    /// A writer that writes every character as itself, for a pass
    pub fn verbatim() -> Self {
        Self(Writer::Verbatim)
    }

    /// A writer by the table's `definitions` and its `undefined` rule, if any; with
    /// `no_undefined` an undefined character without a rule is dropped
    pub fn new(
        definitions: CharacterDefinition,
        direction: Direction,
        undefined: Option<String>,
        no_undefined: bool,
    ) -> Self {
        let undefined = match undefined {
            Some(rule) => Undefined::Rule(rule),
            None if no_undefined => Undefined::Dropped,
            None => Undefined::Escaped,
        };
        Self(Writer::Translating {
            definitions,
            direction,
            undefined,
        })
    }

    /// What `c` comes out as
    pub fn write(&self, c: char) -> String {
        match &self.0 {
            Writer::Verbatim => c.to_string(),
            Writer::Translating {
                definitions,
                direction,
                ..
            } => match direction {
                Direction::Forward => definitions.get(&c).cloned(),
                Direction::Backward => definitions.character(&c.to_string()).map(String::from),
            }
            .unwrap_or_else(|| self.write_undefined(c)),
        }
    }

    /// What `c` comes out as when the table does not define it
    pub fn write_undefined(&self, c: char) -> String {
        let Writer::Translating {
            definitions,
            direction,
            undefined,
        } = &self.0
        else {
            return c.to_string();
        };
        match undefined {
            Undefined::Rule(rule) => rule.clone(),
            Undefined::Dropped => String::new(),
            Undefined::Escaped => match direction {
                // the output is braille, so the escape is spelled in braille
                Direction::Forward => escape_to_braille(definitions, &unknown_hex(c)),
                // the output is text, so the escape is spelled in text, and a character
                // that is not a cell has no dots to spell out
                Direction::Backward => unknown_dots(c).unwrap_or_else(|| unknown_hex(c)),
            },
        }
    }
}

/// Render the characters of an escape as braille, preferring the table's own
/// `definitions` and falling back to [`fallback`] for what it does not define. As in
/// liblouis, only a definition of one cell counts, so the escape keeps one cell per
/// character: `en-ueb-g1.ctb` writes a backslash as two cells, and the escape uses
/// the fallback's instead.
fn escape_to_braille(definitions: &CharacterDefinition, escape: &str) -> String {
    escape
        .chars()
        .map(|c| {
            definitions
                .get(&c)
                .filter(|t| t.chars().count() == 1)
                .cloned()
                .unwrap_or_else(|| fallback(c).to_string())
        })
        .collect()
}

/// Spell an undefined character as the hex escape liblouis prints for it
///
/// The counterpart of [`unknown_dots`], for the forward direction. Every character
/// has one, so this cannot fail. The result is still text: the caller renders it
/// into braille, since that is the direction's output. Like liblouis' `_lou_showString`,
/// the escape is quoted, and a code point takes `x` and at least four hex digits, `y`
/// and five, or `z` and eight, so "…" is `'\x2026'`.
fn unknown_hex(ch: char) -> String {
    let code = u32::from(ch);
    let escape = match format!("{code:x}").len() {
        0..=4 => format!("x{code:04x}"),
        5 => format!("y{code:x}"),
        _ => format!("z{code:08x}"),
    };
    format!(r"'\{escape}'")
}

/// Spell an undefined braille cell as the dot numbers liblouis prints for it
///
/// The counterpart of [`unknown_hex`], for the backward direction. Back-translation
/// writes text, so an undefined cell cannot be escaped as braille. liblouis spells out
/// the dot numbers between a backslash and a slash, and uses `\\0/` for a cell with no
/// dots. Returns `None` for a character that is not a braille cell.
fn unknown_dots(ch: char) -> Option<String> {
    BrailleChar::from_unicode(ch).map(|cell| format!("\\{}/", cell.dot_numbers()))
}

/// Map a char to dots according to the North American Braille Computer Code (NABCC)
///
/// A fallback mapping for character to braille in case the table does
/// not provide a mapping. This is used as a last resort when printing
/// unicode escapes for undefined characters when the table does not
/// define the character mappings that are needed. Only the characters
/// that [`unknown_hex`] can produce are mapped.
fn fallback(ch: char) -> BrailleChars {
    let dots = match ch {
        '0' => "356",
        '1' => "2",
        '2' => "23",
        '3' => "25",
        '4' => "256",
        '5' => "26",
        '6' => "235",
        '7' => "2356",
        '8' => "236",
        '9' => "35",
        'a' => "1",
        'b' => "12",
        'c' => "14",
        'd' => "145",
        'e' => "15",
        'f' => "124",
        '\'' => "3",
        // NABCC's backslash plus dot 7, as in liblouis' `_lou_charToFallbackDots`
        '\\' => "12567",
        'x' => "1346",
        'y' => "13456",
        'z' => "1356",
        _ => unreachable!("no NABCC fallback for {ch:?}"),
    };
    BrailleChars::try_from(dots).expect("NABCC dot pattern is valid")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fallback_covers_every_escaped_char() {
        // unknown_hex emits a quoted `\x`, `\y` or `\z` plus lowercase hex
        // digits, so fallback must map all of them without hitting the unreachable arm
        for c in r"'\xyz0123456789abcdef".chars() {
            assert_eq!(fallback(c).len(), 1);
        }
        assert_eq!(fallback('a').to_string(), "\u{2801}"); // dot 1
        assert_eq!(fallback('9').to_string(), "\u{2814}"); // dots 35, not 25
    }

    #[test]
    fn test_unknown_hex() {
        assert_eq!(unknown_hex('\u{4e2d}'), r"'\x4e2d'");
        assert_eq!(unknown_hex('a'), r"'\x0061'");
        assert_eq!(unknown_hex('\u{1f402}'), r"'\y1f402'");
        assert_eq!(unknown_hex('\u{10ffff}'), r"'\z0010ffff'");
    }

    #[test]
    fn test_unknown_dots() {
        assert_eq!(unknown_dots('\u{28ff}'), Some(r"\12345678/".into()));
        assert_eq!(unknown_dots('\u{2840}'), Some(r"\7/".into()));
        assert_eq!(unknown_dots('\u{2800}'), Some(r"\0/".into()));
        // virtual dots live in the private use area
        assert_eq!(unknown_dots('\u{f0101}'), Some(r"\19/".into()));
        assert_eq!(unknown_dots('a'), None);
    }
}
