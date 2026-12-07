//! Back-translated number mode, derived from the translations chosen so far (ADR-0032).

use std::collections::{HashMap, HashSet};

use crate::{
    parser::{AnchoredRule, BrailleChars, Rule},
    translator::{ResolvedTranslation, TranslationStage},
};

/// What a table says about numbers when back-translating: the digit each cell is read as
/// in a number, and the characters a number goes on across.
#[derive(Debug)]
pub struct NumberMode {
    nonumsign: Option<ResolvedTranslation>,
    /// The `litdigit` reading of a cell, which it has only in a number: six-dot literary
    /// codes reuse the letter cells a-j for the digits
    digits: HashMap<char, ResolvedTranslation>,
    /// The `numericmodechars` and `midendnumericmodechars`
    numeric_mode_chars: HashSet<char>,
}

impl NumberMode {
    /// An explicit number terminator is still an indicator in numeric mode
    /// when its cells also define a letter (German's apostrophe, for example).
    pub fn terminator(&self, input: &str) -> Option<&ResolvedTranslation> {
        self.nonumsign
            .as_ref()
            .filter(|t| input.starts_with(&t.input()))
    }
    /// The digit `cell` is read as in a number
    pub fn digit(&self, cell: char) -> Option<&ResolvedTranslation> {
        self.digits.get(&cell)
    }

    /// Whether `text` ends in a digit read in a number
    pub fn follows_digit(&self, text: &str) -> bool {
        text.chars().last().is_some_and(|c| self.is_digit(c))
    }

    /// Whether the text is in a number after `translations`: a `numsign`, a `multind`
    /// with one, or a `begnum` started it, and nothing ended it since. A space, `endnum`,
    /// an indicator for letters, capitals or computer braille ends it, and so does any
    /// text after the first digit that doesn't end in a digit or a numeric mode character.
    pub fn in_number(&self, translations: &[ResolvedTranslation]) -> bool {
        let Some(start) = translations
            .iter()
            .rposition(|t| starts_number(t) || ends_number(t))
        else {
            return false;
        };
        starts_number(&translations[start])
            && translations[start + 1..]
                .iter()
                .filter(|t| t.length() > 0)
                .skip_while(|t| !matches!(t.rule(), Some(Rule::Litdigit { .. })))
                .all(|t| {
                    t.output()
                        .chars()
                        .last()
                        .is_some_and(|c| self.is_digit(c) || self.numeric_mode_chars.contains(&c))
                })
    }

    fn is_digit(&self, c: char) -> bool {
        self.digits.values().any(|t| t.output().starts_with(c))
    }
}

/// A builder for [`NumberMode`]
#[derive(Debug, Default)]
pub struct NumberModeBuilder {
    nonumsign: Option<ResolvedTranslation>,
    digits: HashMap<char, ResolvedTranslation>,
    numeric_mode_chars: HashSet<char>,
}

impl NumberModeBuilder {
    pub fn nonumsign(&mut self, dots: &str, rule: &AnchoredRule) {
        self.nonumsign.get_or_insert_with(|| {
            ResolvedTranslation::new(
                dots,
                "",
                dots.chars().count(),
                TranslationStage::Main,
                rule.clone(),
            )
        });
    }
    /// A `litdigit` rule. A digit is always a single cell; a rule where that doesn't hold
    /// is skipped, as `CharacterClasses::insert_dots` does.
    pub fn litdigit(&mut self, character: char, dots: &BrailleChars, rule: &AnchoredRule) {
        if dots.len() != 1 {
            return;
        }
        let cell = dots.iter().next().unwrap().to_unicode();
        // the first definition of a cell wins, as in liblouis: a table defines its own
        // digits (Arabic ١) before it includes the shared ones (`litdigits6Dots.uti`)
        self.digits.entry(cell).or_insert_with(|| {
            ResolvedTranslation::new(
                &dots.to_string(),
                &character.to_string(),
                1,
                TranslationStage::Main,
                rule.clone(),
            )
        });
    }

    /// A `numericmodechars` or `midendnumericmodechars` rule
    pub fn numeric_mode_chars(&mut self, chars: &str) {
        self.numeric_mode_chars.extend(chars.chars());
    }

    pub fn build(self) -> NumberMode {
        NumberMode {
            nonumsign: self.nonumsign,
            digits: self.digits,
            numeric_mode_chars: self.numeric_mode_chars,
        }
    }
}

fn starts_number(t: &ResolvedTranslation) -> bool {
    match t.rule() {
        Some(Rule::Begnum { .. }) => true,
        Some(rule) => rule.is_indicator("numsign"),
        None => false,
    }
}

fn ends_number(t: &ResolvedTranslation) -> bool {
    matches!(
        t.rule(),
        Some(
            Rule::Space { .. }
                | Rule::Endnum { .. }
                | Rule::Nonumsign { .. }
                | Rule::Letsign { .. }
                | Rule::Nocontractsign { .. }
                | Rule::Capsletter { .. }
                | Rule::Begcapsword { .. }
                | Rule::Endcapsword { .. }
                | Rule::Begcaps { .. }
                | Rule::Endcaps { .. }
                | Rule::Begcapsphrase { .. }
                | Rule::Endcapsphrase { .. }
                | Rule::Begcomp { .. }
        )
    )
}
