//! Generic mode braille indication
//!
//! Some tables need to mark a run of text as being in a particular "mode" the same way
//! capitalization is marked, but for an arbitrary character class rather than just
//! uppercase — e.g. the Dutch table's alphabet-change indicator, which puts letters from
//! other alphabets in a class named `foreign` and marks entering/leaving it just like a
//! capitalized run. `modeletter`/`begmodeword`/`endmodeword`/`begmode`/`endmode`/
//! `begmodephrase`/`endmodephrase`/`lenmodephrase` are that generic form: each takes an
//! `attribute` naming the class that drives it (most commonly a custom class declared
//! with `class`, or `digit`).
//!
//! [`Indicator`] indicates them like capitals, with
//! [`class_indicator`](super::class_indicator). The one thing specific to this module is
//! [`IndicatorBuilder::build`] deciding, per attribute, what keeps a mode word going: the
//! digits, `litdigit`s and numeric mode characters for `digit`, the letters for any
//! other mode.

use crate::collections::{HashMap, HashSet};

use crate::{
    parser::{AnchoredRule, CharacterClass, Position},
    translator::{ResolvedTranslation, table::TableContext},
};

use super::class_indicator::ClassIndicator;
use super::tiers::Tiers;

/// Builder for [`Indicator`].
#[derive(Debug)]
pub struct IndicatorBuilder {
    classes: HashMap<String, Tiers>,
    /// The `base` links, from the derived character to its base, such as "1" to "a" with
    /// `base digit 1 a`
    bases: HashMap<char, char>,
    /// The `numericmodechars` and `midendnumericmodechars`, which a `digit` mode goes on
    /// across
    numeric_mode_chars: HashSet<char>,
}

impl IndicatorBuilder {
    pub fn new() -> Self {
        Self {
            classes: HashMap::default(),
            bases: HashMap::default(),
            numeric_mode_chars: HashSet::default(),
        }
    }

    /// A `base` rule: a character's first one counts
    pub fn base(&mut self, derived: char, base: char) {
        self.bases.entry(derived).or_insert(base);
    }

    pub fn numeric_mode_chars(&mut self, chars: &str) {
        self.numeric_mode_chars.extend(chars.chars());
    }

    fn class_mut(&mut self, name: &str) -> &mut Tiers {
        self.classes
            .entry(name.to_string())
            .or_insert_with(Tiers::new)
    }

    pub fn modeletter(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).letter(dots, origin);
    }

    pub fn begmodeword(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).word(dots, origin);
    }

    pub fn endmodeword(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).word_end(dots, origin);
    }

    pub fn begmode(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).begin(dots, origin);
    }

    pub fn endmode(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).end(dots, origin);
    }

    pub fn begmodephrase(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).phrase_begin(dots, origin);
    }

    pub fn endmodephrase(
        &mut self,
        name: &str,
        dots: &str,
        position: &Position,
        origin: &AnchoredRule,
    ) {
        self.class_mut(name).phrase_end(dots, position, origin);
    }

    pub fn lenmodephrase(&mut self, name: &str, len: usize) {
        self.class_mut(name).phrase_length(len);
    }

    pub fn build(self, ctx: &TableContext) -> Option<Indicator> {
        let classes = ctx.character_classes();
        let class = |c: CharacterClass| classes.get(&c).unwrap_or_default();
        let classes: Vec<ClassIndicator> = self
            .classes
            .into_iter()
            .filter(|(_, tiers)| tiers.is_indicating())
            .map(|(name, tiers)| {
                let members = class(CharacterClass::from(name.as_str()));
                // a `digit` mode word goes on across digits, `litdigit`s and the numeric
                // mode characters, any other across letters
                let word_chars = if name == "digit" {
                    &(&members | &class(CharacterClass::Litdigit)) | &self.numeric_mode_chars
                } else {
                    class(CharacterClass::Letter)
                };
                ClassIndicator::new(
                    tiers,
                    members,
                    word_chars,
                    &self.bases,
                    class(CharacterClass::Space),
                )
            })
            .collect();
        if classes.is_empty() {
            None
        } else {
            Some(Indicator { classes })
        }
    }
}

/// Compiled mode indicator for one or more mode classes.
#[derive(Debug, Clone)]
pub struct Indicator {
    classes: Vec<ClassIndicator>,
}

impl Indicator {
    /// Returns sparse `(position, translation)` pairs for the given input.
    pub fn precompute(&self, input: &str) -> Vec<(usize, ResolvedTranslation)> {
        let chars: Vec<char> = input.chars().collect();
        let mut result: Vec<(usize, ResolvedTranslation)> = self
            .classes
            .iter()
            .flat_map(|class| class.indications(&chars))
            .collect();
        result.sort_by_key(|(pos, _)| *pos);
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::{CharacterClass, CharacterClasses, RuleParser};

    fn rule(s: &str) -> AnchoredRule {
        AnchoredRule::new(RuleParser::new(s).rule().unwrap(), None, 0)
    }

    fn outputs_at(result: &[(usize, ResolvedTranslation)], pos: usize) -> Vec<String> {
        result
            .iter()
            .filter(|(p, _)| *p == pos)
            .map(|(_, t)| t.output().to_string())
            .collect()
    }

    fn digit_ctx() -> TableContext {
        let cc = CharacterClasses::new(&[
            (CharacterClass::Digit, &['1', '2', '3']),
            (CharacterClass::Space, &[' ']),
        ]);
        TableContext::new(cc, CharacterClasses::default(), Default::default())
    }

    #[test]
    fn begmodeword_mirrors_numericmode_test() {
        // see liblouis/tests/yaml/numericmode.yaml
        let mut b = IndicatorBuilder::new();
        b.begmodeword("digit", "⠼", &rule("begmodeword digit 3456"));
        b.endmodeword("digit", "⠰", &rule("endmodeword digit 56"));
        let indicator = b.build(&digit_ctx()).unwrap();

        let result = indicator.precompute("123a");
        assert_eq!(outputs_at(&result, 0), vec!["⠼"]);
        assert!(outputs_at(&result, 3).is_empty());

        let result = indicator.precompute("123 ");
        assert_eq!(outputs_at(&result, 0), vec!["⠼"]);
        assert!(outputs_at(&result, 3).is_empty());
    }

    #[test]
    fn digit_mode_word_goes_on_across_the_base_letter_of_a_digit() {
        // see the generic mode block of liblouis/tests/yaml/numericmode.yaml
        let mut b = IndicatorBuilder::new();
        b.begmodeword("digit", "⠼", &rule("begmodeword digit 3456"));
        b.endmodeword("digit", "⠰", &rule("endmodeword digit 56"));
        b.base('1', 'a');
        b.numeric_mode_chars("-");
        let cc = CharacterClasses::new(&[
            (CharacterClass::Digit, &['1']),
            (CharacterClass::Letter, &['a', 't']),
        ]);
        let ctx = TableContext::new(cc, CharacterClasses::default(), Default::default());
        let indicator = b.build(&ctx).unwrap();

        // "a" goes on with the word, so the mode ends before it
        let result = indicator.precompute("1a");
        assert_eq!(outputs_at(&result, 0), vec!["⠼"]);
        assert_eq!(outputs_at(&result, 1), vec!["⠰"]);
        // "t" ends the word
        assert!(outputs_at(&indicator.precompute("1t"), 1).is_empty());
        // a numeric mode character doesn't end it either
        let result = indicator.precompute("1-1");
        assert_eq!(outputs_at(&result, 0), vec!["⠼"]);
        assert!(outputs_at(&result, 2).is_empty());
    }

    #[test]
    fn modeletter_for_single_char() {
        let mut b = IndicatorBuilder::new();
        b.modeletter("digit", "⠸", &rule("modeletter digit 6"));
        let indicator = b.build(&digit_ctx()).unwrap();

        let result = indicator.precompute("a1b");
        assert_eq!(outputs_at(&result, 1), vec!["⠸"]);
        assert!(outputs_at(&result, 0).is_empty());
    }

    #[test]
    fn modeletter_repeats_when_no_word_tier() {
        let mut b = IndicatorBuilder::new();
        b.modeletter("digit", "⠸", &rule("modeletter digit 6"));
        let indicator = b.build(&digit_ctx()).unwrap();

        let result = indicator.precompute("123");
        assert_eq!(
            outputs_at(&result, 0)
                .into_iter()
                .chain(outputs_at(&result, 1))
                .chain(outputs_at(&result, 2))
                .collect::<Vec<_>>(),
            vec!["⠸", "⠸", "⠸"]
        );
    }

    #[test]
    fn begmode_endmode_general_passage() {
        let mut b = IndicatorBuilder::new();
        b.begmode("digit", "⠼⠼", &rule("begmode digit 3456-3456"));
        b.endmode("digit", "⠰", &rule("endmode digit 56"));
        let indicator = b.build(&digit_ctx()).unwrap();

        let result = indicator.precompute("a123b");
        assert_eq!(outputs_at(&result, 1), vec!["⠼⠼"]);
        assert_eq!(outputs_at(&result, 4), vec!["⠰"]);
    }

    #[test]
    fn phrase_tier_used_once_length_threshold_reached() {
        let mut b = IndicatorBuilder::new();
        b.begmodeword("digit", "⠼", &rule("begmodeword digit 3456"));
        b.begmodephrase("digit", "⠼⠼⠼", &rule("begmodephrase digit 3456-3456-3456"));
        b.endmode("digit", "⠰", &rule("endmode digit 56"));
        b.lenmodephrase("digit", 2);
        let indicator = b.build(&digit_ctx()).unwrap();

        // Two separate digit words -> reaches the (default-lowered) threshold, uses
        // begmodephrase, falls back to the shared endmode closer (no endmodephrase set).
        let result = indicator.precompute("1 2");
        assert_eq!(outputs_at(&result, 0), vec!["⠼⠼⠼"]);
        assert_eq!(outputs_at(&result, 3), vec!["⠰"]);
    }

    #[test]
    fn a_letter_without_the_attribute_neither_ends_nor_continues_a_mode() {
        // as in liblouis: "x" doesn't carry the vowel mode, so it doesn't end the run, and
        // as a letter it doesn't end the word either
        let mut b = IndicatorBuilder::new();
        b.begmodeword("vowel", "⠸", &rule("begmodeword vowel 6"));
        b.endmodeword("vowel", "⠐", &rule("endmodeword vowel 5"));
        let cc = CharacterClasses::new(&[
            (CharacterClass::Letter, &['a', 'e', 'i', 'o', 'u', 'x', 'y']),
            (
                CharacterClass::UserDefined("vowel".to_string()),
                &['a', 'e', 'i', 'o', 'u'],
            ),
        ]);
        let ctx = TableContext::new(cc, CharacterClasses::default(), Default::default());
        let indicator = b.build(&ctx).unwrap();

        let result = indicator.precompute("aeiox");
        assert_eq!(outputs_at(&result, 0), vec!["⠸"]);
        assert!(outputs_at(&result, 4).is_empty());
        // a vowel after it is in the same word, and the same run
        let result = indicator.precompute("axe");
        assert_eq!(outputs_at(&result, 0), vec!["⠸"]);
        assert!(outputs_at(&result, 2).is_empty());
    }
}
