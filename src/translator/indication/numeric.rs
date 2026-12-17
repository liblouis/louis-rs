//! Number signs (forward)
//!
//! Whether a digit starts a number depends on the rules chosen before it, so
//! [`NumberSigns`] is a rewriter: it puts the signs in after translation, at the
//! positions where a rule starts, rather than precomputing them from the text like the
//! indicators. A character a rule takes along with the one it starts at neither starts
//! nor ends a number.

use crate::{
    collections::HashSet,
    parser::{AnchoredRule, Rule},
    translator::ResolvedTranslation,
};

/// A builder for [`NumberSigns`]
#[derive(Debug, Default)]
pub struct NumberSignsBuilder {
    numeric_chars: HashSet<char>,
    extra_numeric_chars: HashSet<char>,
    starting_numeric_chars: HashSet<char>,
    terminating_chars: HashSet<char>,
    uses_numeric_mode: bool,
    start_translation: Option<ResolvedTranslation>,
    end_translation: Option<ResolvedTranslation>,
}

impl NumberSignsBuilder {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn build(self) -> Option<NumberSigns> {
        if self.numeric_chars.is_empty() {
            return None;
        }
        Some(NumberSigns {
            numeric_chars: self.numeric_chars,
            extra_numeric_chars: self.extra_numeric_chars,
            starting_numeric_chars: self.starting_numeric_chars,
            terminating_chars: self.terminating_chars,
            uses_numeric_mode: self.uses_numeric_mode,
            start_translation: self.start_translation?,
            end_translation: self.end_translation,
        })
    }

    pub fn numsign(&mut self, s: &str, origin: &AnchoredRule) {
        self.start_translation = Some(ResolvedTranslation::indication(s, origin));
    }

    pub fn nonumsign(&mut self, s: &str, origin: &AnchoredRule) {
        self.end_translation = Some(ResolvedTranslation::indication(s, origin));
    }

    pub fn numericnocontchars(&mut self, s: &str) {
        self.uses_numeric_mode = true;
        self.terminating_chars = HashSet::from_iter(s.chars());
    }

    /// Within a number these keep it going, and a run of them followed by a digit
    /// starts one, so the numsign goes before them (liblouis's `checkNumericMode`).
    pub fn numericmodechars(&mut self, s: &str) {
        self.uses_numeric_mode = true;
        self.extra_numeric_chars.extend(s.chars());
        self.starting_numeric_chars.extend(s.chars());
    }

    /// Within a number these keep it going, but unlike `numericmodechars` they don't
    /// start one.
    pub fn midendnumericmodechars(&mut self, s: &str) {
        self.uses_numeric_mode = true;
        self.extra_numeric_chars.extend(s.chars());
    }

    pub fn numeric_characters(&mut self, chars: HashSet<char>) {
        self.numeric_chars = chars;
    }
}

/// Where the number sign and the `nonumsign` go, forward.
///
/// A table without `numericmodechars`, `midendnumericmodechars` or `numericnocontchars`
/// puts the number sign before a digit unless a digit comes before it or a `midnum` or
/// `decpoint` was chosen for the character before it. A table with them keeps a number
/// mode, which changes only at the positions where a rule starts.
#[derive(Debug, Clone)]
pub struct NumberSigns {
    /// Digits, which start a number and keep it going
    numeric_chars: HashSet<char>,
    /// Characters that keep a number going without being digits
    /// (`numericmodechars`, `midendnumericmodechars`)
    extra_numeric_chars: HashSet<char>,
    /// Characters that start a number when a run of them is followed by a digit
    /// (`numericmodechars`)
    starting_numeric_chars: HashSet<char>,
    /// Characters that get the `nonumsign` when a number ends at them
    /// (`numericnocontchars`)
    terminating_chars: HashSet<char>,
    /// Whether the table keeps a number mode
    uses_numeric_mode: bool,
    /// The number sign
    start_translation: ResolvedTranslation,
    /// The `nonumsign`
    end_translation: Option<ResolvedTranslation>,
}

impl NumberSigns {
    /// Put the number signs into the `translations` of the input `chars`, where
    /// `indicate_at` allows an indicator: before the first translation that starts at a
    /// position, after the indications there, as in liblouis, so that en-ueb-g2's pass2
    /// rule `_$D[@6-56]$U` finds the `nonumsign` right before a capital ("1A" ⠠⠰).
    pub fn apply(
        &self,
        translations: Vec<ResolvedTranslation>,
        chars: &[char],
        indicate_at: &dyn Fn(usize) -> bool,
    ) -> Vec<ResolvedTranslation> {
        let mut result = Vec::with_capacity(translations.len());
        let mut pos = 0;
        let mut decided_at = None;
        for t in translations {
            // a rule that consumes something, or inserts something, starts here
            let starts = t.length() > 0
                || matches!(t.rule(), Some(Rule::Context { .. } | Rule::Match { .. }));
            if starts && decided_at != Some(pos) {
                decided_at = Some(pos);
                if indicate_at(pos) {
                    result.extend(self.indication_at(chars, pos, &result));
                }
            }
            pos += t.length();
            result.push(t);
        }
        result
    }

    /// The number sign or `nonumsign` at `pos`, a position where a rule starts, from the
    /// translations `chosen` before it
    fn indication_at(
        &self,
        chars: &[char],
        pos: usize,
        chosen: &[ResolvedTranslation],
    ) -> Option<ResolvedTranslation> {
        let c = *chars.get(pos)?;
        if !self.uses_numeric_mode {
            let is_digit = |at: usize| self.numeric_chars.contains(&chars[at]);
            let after_digit = pos > 0 && is_digit(pos - 1);
            // a `decpoint` only keeps a number going after a digit, as a `midnum`
            let after_midnum = chosen
                .iter()
                .rev()
                .find(|t| t.length() > 0)
                .is_some_and(|t| {
                    let start = pos - t.length();
                    match t.rule() {
                        Some(Rule::Midnum { .. }) => true,
                        Some(Rule::Decpoint { .. }) => start > 0 && is_digit(start - 1),
                        _ => false,
                    }
                });
            return (self.numeric_chars.contains(&c) && !after_digit && !after_midnum)
                .then(|| self.start_translation.clone());
        }
        // the number mode, carried from rule start to rule start: back to the last start
        // at a character that can't be in a number, after which it is off
        let mut starts = Vec::new();
        let mut at = pos;
        for t in chosen.iter().rev().filter(|t| t.length() > 0) {
            at -= t.length();
            if !self.can_be_in_number(chars[at]) {
                break;
            }
            starts.push(at);
        }
        let in_number = starts.into_iter().rev().fold(false, |in_number, start| {
            self.step(chars, start, in_number).0
        });
        self.step(chars, pos, in_number).1
    }

    fn can_be_in_number(&self, c: char) -> bool {
        self.numeric_chars.contains(&c)
            || self.extra_numeric_chars.contains(&c)
            || self.starting_numeric_chars.contains(&c)
    }

    /// The number mode after a rule starts at `pos`, and the indication that goes there
    fn step(
        &self,
        chars: &[char],
        pos: usize,
        in_number: bool,
    ) -> (bool, Option<ResolvedTranslation>) {
        let c = chars[pos];
        if !in_number {
            let starts = self.numeric_chars.contains(&c)
                || (self.starting_numeric_chars.contains(&c)
                    && chars[pos..]
                        .iter()
                        .find(|c| !self.starting_numeric_chars.contains(c))
                        .is_some_and(|c| self.numeric_chars.contains(c)));
            (starts, starts.then(|| self.start_translation.clone()))
        } else if self.numeric_chars.contains(&c) || self.extra_numeric_chars.contains(&c) {
            (true, None)
        } else if self.terminating_chars.contains(&c) {
            (false, self.end_translation.clone())
        } else {
            (false, None)
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::{parser::RuleParser, translator::TranslationStage};

    use super::*;

    fn rule(s: &str) -> AnchoredRule {
        AnchoredRule::new(RuleParser::new(s).rule().unwrap(), None, 0)
    }

    /// A translation for each of `parts`: its input, and the rule it comes from, if any
    fn chosen(parts: &[(&str, Option<&str>)]) -> Vec<ResolvedTranslation> {
        parts
            .iter()
            .map(|(input, r)| {
                ResolvedTranslation::new(input, "", 1, TranslationStage::Main, r.map(rule))
            })
            .collect()
    }

    /// The signs `signs` puts into the translations of `parts`, with their positions
    fn signs_at(signs: &NumberSigns, parts: &[(&str, Option<&str>)]) -> Vec<(usize, String)> {
        let chars: Vec<char> = parts.iter().flat_map(|(s, _)| s.chars()).collect();
        let mut pos = 0;
        let mut result = Vec::new();
        for t in signs.apply(chosen(parts), &chars, &|_| true) {
            if t.length() == 0 {
                result.push((pos, t.output().to_string()));
            }
            pos += t.length();
        }
        result
    }

    fn builder(digits: &str) -> NumberSignsBuilder {
        let mut builder = NumberSignsBuilder::new();
        builder.numeric_characters(HashSet::from_iter(digits.chars()));
        builder.numsign("⠼", &rule("numsign 3456"));
        builder
    }

    #[test]
    fn a_midnum_keeps_a_number_going_only_if_it_is_chosen() {
        let signs = builder("135").build().unwrap();
        // the "." by `midnum`: one number
        let midnum = Some("midnum . 256");
        assert_eq!(
            signs_at(&signs, &[("1", None), (".", midnum), ("5", None)]),
            vec![(0, "⠼".to_string())]
        );
        // the "." by `always`: the "5" starts a number of its own
        let always = Some("always . 256");
        assert_eq!(
            signs_at(&signs, &[("1", None), (".", always), ("5", None)]),
            vec![(0, "⠼".to_string()), (2, "⠼".to_string())]
        );
        // a `decpoint` only after a digit
        let decpoint = Some("decpoint . 46");
        assert_eq!(
            signs_at(
                &signs,
                &[(".", decpoint), ("1", None), (".", decpoint), ("3", None)]
            ),
            vec![(1, "⠼".to_string())]
        );
    }

    #[test]
    fn a_character_a_rule_takes_along_does_not_end_a_number() {
        let mut builder = builder("2345");
        builder.numericmodechars(".,");
        let signs = builder.build().unwrap();
        // "234a5" with "4a" taken by one rule: the "a" never ends the number
        assert_eq!(
            signs_at(
                &signs,
                &[("2", None), ("3", None), ("4a", None), ("5", None)]
            ),
            vec![(0, "⠼".to_string())]
        );
        // with the "a" on its own, it does
        assert_eq!(
            signs_at(
                &signs,
                &[
                    ("2", None),
                    ("3", None),
                    ("4", None),
                    ("a", None),
                    ("5", None)
                ]
            ),
            vec![(0, "⠼".to_string()), (4, "⠼".to_string())]
        );
    }

    #[test]
    fn numericmodechars_start_a_number() {
        // `numericmodechars .,`: a run of them followed by a digit starts the number, so
        // ".7" and ",.7" get the numsign first, a "." followed by a letter doesn't
        let mut builder = builder("7");
        builder.numericmodechars(".,");
        let signs = builder.build().unwrap();
        let parts: Vec<(&str, Option<&str>)> = ".7 ,.7 .a 7.7"
            .split_inclusive(|_| true)
            .map(|c| (c, None))
            .collect();
        assert_eq!(
            signs_at(&signs, &parts),
            vec![
                (0, "⠼".to_string()),
                (3, "⠼".to_string()),
                (10, "⠼".to_string())
            ]
        );
    }

    #[test]
    fn nonumsign_where_a_number_ends_at_a_numericnocontchar() {
        let mut builder = builder("12");
        builder.nonumsign("⠰", &rule("nonumsign 56"));
        builder.numericnocontchars("abc");
        let signs = builder.build().unwrap();
        let parts: Vec<(&str, Option<&str>)> = "ab12a"
            .split_inclusive(|_| true)
            .map(|c| (c, None))
            .collect();
        assert_eq!(
            signs_at(&signs, &parts),
            vec![(2, "⠼".to_string()), (4, "⠰".to_string())]
        );
    }
}
