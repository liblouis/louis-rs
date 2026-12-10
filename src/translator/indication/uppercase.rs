//! Uppercase braille indication
//!
//! Many braille codes have fewer available cell patterns than there are letters, so
//! uppercase and lowercase often share the same cell and capitalization is marked
//! separately instead of getting its own dots.
//!
//! [`Indicator`] analyses the full input text in a single pass before translation
//! begins. At each position it checks whether the character starts, continues, or ends
//! a run of uppercase letters and, if so, emits the matching indicator: a single letter
//! gets `capsletter`, a whole word gets `begcapsword` (closed with `endcapsword` only if
//! it ends mid-word), and two or more consecutive uppercase words become one
//! `begcaps`/`begcapsphrase` span once `lencapsphrase` words are reached instead of one
//! marker per word.
//!
//! `capsmodechars` lists characters (e.g. a hyphen) that stay inside a word without
//! ending it. When a table doesn't define the tier a run would prefer, it falls back to
//! the next tier down, ultimately to marking each letter individually with `capsletter`
//! (see [`class_indicator`](super::class_indicator) and ADR-0031).

use crate::{
    parser::{AnchoredRule, CharacterClass, Position, Rule},
    translator::{ResolvedTranslation, table::TableContext},
};

use crate::collections::{HashMap, HashSet};
use std::ops::Range;

use super::class_indicator::ClassIndicator;
use super::tiers::Tiers;

/// A builder for [`Indicator`]
#[derive(Debug)]
pub struct IndicatorBuilder {
    tiers: Tiers,
    capsmodechars: HashSet<char>,
    /// The `base` links, from the derived character to its base
    bases: HashMap<char, char>,
}

impl IndicatorBuilder {
    pub fn new() -> Self {
        IndicatorBuilder {
            tiers: Tiers::new(),
            capsmodechars: HashSet::default(),
            bases: HashMap::default(),
        }
    }

    pub fn build(mut self, ctx: &TableContext) -> Option<Indicator> {
        if !self.tiers.is_indicating() {
            return None;
        }
        let classes = ctx.character_classes();
        // as in liblouis, capitals words are split by spaces, unless the table has a
        // word indicator and `capsmodechars` (ADR-0031)
        self.tiers
            .words_by_spaces(!self.tiers.has_word() || self.capsmodechars.is_empty());
        let letters = classes.get(&CharacterClass::Letter).unwrap_or_default();
        Some(Indicator(ClassIndicator::new(
            self.tiers,
            classes.get(&CharacterClass::Uppercase).unwrap_or_default(),
            &letters | &self.capsmodechars,
            &self.bases,
            classes.get(&CharacterClass::Space).unwrap_or_default(),
        )))
    }

    pub fn capsletter(&mut self, s: &str, origin: &AnchoredRule) {
        self.tiers.letter(s, origin);
    }

    pub fn begcapsword(&mut self, s: &str, origin: &AnchoredRule) {
        self.tiers.word(s, origin);
    }

    pub fn endcapsword(&mut self, s: &str, origin: &AnchoredRule) {
        self.tiers.word_end(s, origin);
    }

    pub fn begcaps(&mut self, s: &str, origin: &AnchoredRule) {
        self.tiers.begin(s, origin);
    }

    pub fn endcaps(&mut self, s: &str, origin: &AnchoredRule) {
        self.tiers.end(s, origin);
    }

    pub fn begcapsphrase(&mut self, s: &str, origin: &AnchoredRule) {
        self.tiers.phrase_begin(s, origin);
    }

    pub fn endcapsphrase(&mut self, s: &str, position: &Position, origin: &AnchoredRule) {
        self.tiers.phrase_end(s, position, origin);
    }

    pub fn lencapsphrase(&mut self, len: usize) {
        self.tiers.phrase_length(len);
    }

    pub fn capsmodechars(&mut self, s: &str) {
        self.capsmodechars.extend(s.chars());
    }

    /// A `base` rule: a character's first one counts
    pub fn base(&mut self, derived: char, base: char) {
        self.bases.entry(derived).or_insert(base);
    }
}

#[derive(Debug, Clone)]
pub struct Indicator(ClassIndicator);

impl Indicator {
    /// Returns sparse `(position, translation)` pairs.
    pub fn precompute(&self, input: &str) -> Vec<(usize, ResolvedTranslation)> {
        let chars: Vec<char> = input.chars().collect();
        self.0.indications(&chars)
    }
}

/// Backward capitals, decided from the text written once the rules are chosen.
///
/// An indicator writes nothing, so each one applied is a point in the text written: the
/// offset of the first character written after it. From its point, each indicator opens
/// a scope, and the characters inside any scope are uppercased:
///
/// * a `capsletter` covers the one character at its point, the first of a rule's output
///   if it writes several (Hungarian "Sz");
/// * a `begcapsword` covers the word that follows: up to a space or, once a letter has
///   been written, up to a character that is neither a letter nor in `capsmodechars`
///   (the "s" of "'s" is not capitalized). A non-letter before the first letter doesn't
///   end it: UEB ⠠⠠⠤⠏⠁⠝⠽ is "-PANY". An `endcapsword` or `capsletter` applied before
///   that ends it at its own point;
/// * a `begcaps` or `begcapsphrase` covers everything up to the next `endcaps` or
///   `endcapsphrase`, except the escape of an undefined cell, which has no rule. An
///   `endcapsphrase before` comes before the passage's last word, so it opens a word
///   scope at its point.
///
/// Each scope is found from its own indicator, independently of the others (ADR-0033).
/// A letter is uppercased with the table's `base uppercase` rules, not with Unicode's: in
/// Turkish the capital of "i" is "İ". Capitalizing changes no rule's choice, so it runs
/// over the translations once they are chosen, rather than guessing from the cells.
#[derive(Debug, Clone)]
pub struct BackwardCaps {
    letters: HashSet<char>,
    /// The letters and `capsmodechars` characters, which go on a capitalized word.
    word_chars: HashSet<char>,
    space_chars: HashSet<char>,
    /// The uppercase letter of a lowercase one, from the `base uppercase` rules.
    uppercase_letters: HashMap<char, char>,
}

/// A builder for [`BackwardCaps`]
#[derive(Debug, Default)]
pub struct BackwardCapsBuilder {
    capsmodechars: HashSet<char>,
}

impl BackwardCapsBuilder {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn capsmodechars(&mut self, s: &str) {
        self.capsmodechars.extend(s.chars());
    }

    pub fn build(self, ctx: &TableContext, uppercase_letters: HashMap<char, char>) -> BackwardCaps {
        let classes = ctx.character_classes();
        let letters: HashSet<char> = classes.get(&CharacterClass::Letter).unwrap_or_default();
        BackwardCaps {
            word_chars: letters.iter().copied().chain(self.capsmodechars).collect(),
            letters,
            space_chars: classes.get(&CharacterClass::Space).unwrap_or_default(),
            uppercase_letters,
        }
    }
}

impl BackwardCaps {
    fn uppercase(&self, c: char) -> char {
        self.uppercase_letters.get(&c).copied().unwrap_or(c)
    }

    /// The end of the word scope opened at `start` in `text`, ending at `end` at the latest
    fn word_end(&self, text: &[char], start: usize, end: usize) -> usize {
        let mut letter_seen = false;
        (start..end)
            .find(|&k| {
                let c = text[k];
                let ends =
                    self.space_chars.contains(&c) || letter_seen && !self.word_chars.contains(&c);
                letter_seen |= self.letters.contains(&c);
                ends
            })
            .unwrap_or(end)
    }

    /// The ranges of `text`, written by `translations`, that the capitals indicators
    /// applied cover
    fn scopes(&self, translations: &[ResolvedTranslation], text: &[char]) -> Vec<Range<usize>> {
        // the range each translation wrote
        let spans: Vec<Range<usize>> = translations
            .iter()
            .scan(0, |offset, t| {
                let start = *offset;
                *offset += t.output().chars().count();
                Some(start..*offset)
            })
            .collect();
        // the point of the first indicator after `i` that is one of `opcodes`
        let next = |i: usize, opcodes: &[&str]| {
            (i + 1..translations.len()).find(|&j| {
                translations[j]
                    .rule()
                    .is_some_and(|r| opcodes.iter().any(|o| r.is_indicator(o)))
            })
        };
        let mut scopes = Vec::new();
        for (i, t) in translations.iter().enumerate() {
            let Some(rule) = t.rule() else { continue };
            let point = spans[i].start;
            if rule.is_indicator("capsletter") && point < text.len() {
                scopes.push(point..point + 1);
            }
            let before = matches!(
                rule,
                Rule::Endcapsphrase {
                    position: Position::Before,
                    ..
                }
            );
            if rule.is_indicator("begcapsword") || before {
                let end =
                    next(i, &["endcapsword", "capsletter"]).map_or(text.len(), |j| spans[j].start);
                scopes.push(point..self.word_end(text, point, end));
            }
            if rule.is_indicator("begcaps") || rule.is_indicator("begcapsphrase") {
                let end = next(i, &["endcaps", "endcapsphrase"]).unwrap_or(translations.len());
                scopes.extend(
                    (i + 1..end)
                        .filter(|&j| translations[j].rule().is_some())
                        .map(|j| spans[j].clone()),
                );
            }
        }
        scopes
    }

    /// Uppercases the output of `translations` after a capital sign, inside
    /// capitalized words and inside capitals passages.
    pub fn apply(&self, translations: Vec<ResolvedTranslation>) -> Vec<ResolvedTranslation> {
        let text: Vec<char> = translations
            .iter()
            .flat_map(|t| t.output().chars().collect::<Vec<_>>())
            .collect();
        let scopes = self.scopes(&translations, &text);
        if scopes.is_empty() {
            return translations;
        }
        let mut upper = vec![false; text.len()];
        for k in scopes.into_iter().flatten() {
            upper[k] = true;
        }
        let mut offset = 0;
        translations
            .into_iter()
            .map(|t| {
                let output = t.output();
                let start = offset;
                offset += output.chars().count();
                if !upper[start..offset].contains(&true) {
                    return t;
                }
                let output: String = text[start..offset]
                    .iter()
                    .zip(&upper[start..offset])
                    .map(|(&c, &u)| if u { self.uppercase(c) } else { c })
                    .collect();
                t.with_output(&output)
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::{CharacterClass, CharacterClasses, RuleParser};
    use crate::translator::TranslationStage;

    fn rule(s: &str) -> AnchoredRule {
        AnchoredRule::new(RuleParser::new(s).rule().unwrap(), None, 0)
    }

    fn pairs(t: &[(usize, ResolvedTranslation)]) -> Vec<(usize, String)> {
        t.iter()
            .map(|(pos, r)| (*pos, r.output().to_string()))
            .collect()
    }

    fn space_ctx() -> TableContext {
        let cc = CharacterClasses::new(&[(CharacterClass::Space, &[' '])]);
        TableContext::new(cc, CharacterClasses::default(), Default::default())
    }

    /// Letters "a" to "f" with their capitals, and a space
    fn ctx() -> TableContext {
        let cc = CharacterClasses::new(&[
            (CharacterClass::Uppercase, &['A', 'B', 'C', 'D', 'E', 'F']),
            (
                CharacterClass::Letter,
                &['A', 'B', 'C', 'D', 'E', 'F', 'a', 'b', 'c', 'd', 'e', 'f'],
            ),
            (CharacterClass::Space, &[' ']),
        ]);
        TableContext::new(cc, CharacterClasses::default(), Default::default())
    }

    fn base_builder() -> IndicatorBuilder {
        let mut builder = IndicatorBuilder::new();
        for (upper, lower) in ['A', 'B', 'C', 'D', 'E', 'F'].into_iter().zip('a'..='f') {
            builder.base(upper, lower);
        }
        builder
    }

    #[test]
    fn precompute_indicator() {
        let mut builder = base_builder();
        builder.capsletter("⠇", &rule("capsletter 123"));
        let indicator = builder.build(&ctx()).unwrap();

        assert_eq!(
            pairs(&indicator.precompute("Abc ")),
            vec![(0, "⠇".to_string())]
        );
    }

    #[test]
    fn precompute_end_indication() {
        let mut builder = base_builder();
        builder.begcapsword("⠇", &rule("begcapsword 123"));
        builder.endcapsword("⠠", &rule("endcapsword 6"));
        let indicator = builder.build(&ctx()).unwrap();

        assert_eq!(
            pairs(&indicator.precompute("ABCa")),
            vec![(0, "⠇".to_string()), (3, "⠠".to_string()),]
        );
    }

    #[test]
    fn begcaps_fallback_when_no_word_tier() {
        // Mirrors liblouis emphasis.yaml's begcaps/endcaps/capsletter test.
        let mut builder = base_builder();
        builder.capsletter("⠇", &rule("capsletter 123"));
        builder.begcaps("⠠⠠", &rule("begcaps 6-6"));
        builder.endcaps("⠄", &rule("endcaps 3"));
        let indicator = builder.build(&ctx()).unwrap();

        // "ABc": partial word, run "AB" ends mid-word before lowercase 'c' -> begcaps/endcaps,
        // closing unconditionally right before 'c'.
        assert_eq!(
            pairs(&indicator.precompute("ABc")),
            vec![(0, "⠠⠠".to_string()), (2, "⠄".to_string())]
        );

        // "aBC ": partial word, run "BC" ends at the space -> begcaps/endcaps still closes
        // explicitly (unlike endcapsword, which would stay silent here).
        assert_eq!(
            pairs(&indicator.precompute("aBC ")),
            vec![(1, "⠠⠠".to_string()), (3, "⠄".to_string())]
        );

        // "ABC" alone: a whole word, but begcapsword isn't defined, so it falls back to
        // the mode tier too.
        assert_eq!(
            pairs(&indicator.precompute("ABC")),
            vec![(0, "⠠⠠".to_string()), (3, "⠄".to_string())]
        );
    }

    #[test]
    fn capsletter_repeats_when_no_word_or_mode_tier() {
        let mut builder = base_builder();
        builder.capsletter("⠇", &rule("capsletter 123"));
        let indicator = builder.build(&ctx()).unwrap();

        assert_eq!(
            pairs(&indicator.precompute("ABC")),
            vec![
                (0, "⠇".to_string()),
                (1, "⠇".to_string()),
                (2, "⠇".to_string())
            ]
        );
    }

    #[test]
    fn whole_word_passage_uses_begcaps_over_begcapsword() {
        let mut builder = base_builder();
        builder.begcapsword("⠠", &rule("begcapsword 6"));
        builder.begcaps("⠠⠠", &rule("begcaps 6-6"));
        builder.endcaps("⠄", &rule("endcaps 3"));
        builder.lencapsphrase(2);
        let indicator = builder.build(&ctx()).unwrap();

        // Two consecutive whole-uppercase words -> one begcaps/endcaps span, not two
        // begcapsword markers.
        assert_eq!(
            pairs(&indicator.precompute("ABC DEF")),
            vec![(0, "⠠⠠".to_string()), (7, "⠄".to_string())]
        );

        // A single whole-uppercase word still prefers the word tier.
        assert_eq!(
            pairs(&indicator.precompute("ABC")),
            vec![(0, "⠠".to_string())]
        );
    }

    #[test]
    fn hyphenated_segments_dont_count_as_separate_words() {
        // Mirrors liblouis capitalization.yaml: "-" is a plain sign (not a capsmodechar),
        // so "ABC-DEF" is two word-tier segments but only one *linguistic* word — it must
        // not reach the (default) 2-word passage threshold on its own.
        let mut builder = base_builder();
        builder.begcapsword("⠠", &rule("begcapsword 6"));
        builder.begcaps("⠠⠠", &rule("begcaps 6-6"));
        builder.endcaps("⠄", &rule("endcaps 3"));
        let indicator = builder.build(&ctx()).unwrap();

        assert_eq!(
            pairs(&indicator.precompute("ABC-DEF")),
            vec![(0, "⠠".to_string()), (4, "⠠".to_string())]
        );
    }

    #[test]
    fn phrase_tier_used_once_length_threshold_reached() {
        let mut builder = base_builder();
        builder.begcapsword("⠠", &rule("begcapsword 6"));
        builder.begcaps("⠠⠠", &rule("begcaps 6-6"));
        builder.endcaps("⠄", &rule("endcaps 3"));
        builder.begcapsphrase("⠠⠠⠠", &rule("begcapsphrase 6-6-6"));
        builder.lencapsphrase(3);
        let indicator = builder.build(&ctx()).unwrap();

        // Two words: below lencapsphrase, which also gates begcaps here (mirrors
        // liblouis capitalization.yaml, where lencapsphrase gates begcaps even though
        // begcapsphrase is what actually reaches the threshold below) -> per-word.
        assert_eq!(
            pairs(&indicator.precompute("AB CD")),
            vec![(0, "⠠".to_string()), (3, "⠠".to_string())]
        );

        // Three words: reaches lencapsphrase, uses begcapsphrase; with no endcapsphrase
        // defined, falls back to the shared endcaps closer.
        assert_eq!(
            pairs(&indicator.precompute("AB CD EF")),
            vec![(0, "⠠⠠⠠".to_string()), (8, "⠄".to_string())]
        );
    }

    fn written(caps: &BackwardCaps, translations: Vec<ResolvedTranslation>) -> String {
        caps.apply(translations)
            .iter()
            .map(|t| t.output().to_string())
            .collect()
    }

    /// A backward indicator: it reads its cells and writes nothing.
    fn sign(cells: &str, r: &str) -> ResolvedTranslation {
        ResolvedTranslation::new(cells, "", 1, TranslationStage::Main, rule(r))
    }

    /// Text from a rule, unlike the escape of an undefined cell
    fn text(cells: &str, output: &str) -> ResolvedTranslation {
        ResolvedTranslation::new(cells, output, 1, TranslationStage::Main, rule("always x 1"))
    }

    #[test]
    fn capsletter_uppercases_the_next_character_written() {
        let caps = BackwardCapsBuilder::new().build(
            &space_ctx(),
            HashMap::from_iter([('s', 'S'), ('a', 'A'), ('i', 'İ')]),
        );
        // only the first of a digraph rule's output, as in Hungarian "Sz"
        let capsletter = || sign("⠠", "capsletter 6");
        assert_eq!(
            written(&caps, vec![capsletter(), text("⠱", "sz"), text("⠁", "a")]),
            "Sza"
        );
        // a `multind` that includes a capsletter acts like one
        assert_eq!(
            written(
                &caps,
                vec![
                    sign("⠰⠠", "multind 56-6 letsign capsletter"),
                    text("⠁", "a")
                ]
            ),
            "A"
        );
        // the table's capital, not Unicode's
        assert_eq!(written(&caps, vec![capsletter(), text("⠊", "i")]), "İ");
    }

    #[test]
    fn capitals_passage_uppercases_until_its_end() {
        let caps = BackwardCapsBuilder::new().build(
            &space_ctx(),
            HashMap::from_iter([('a', 'A'), ('b', 'B'), ('c', 'C')]),
        );
        let space = || text(" ", " ");
        // `after` ends the passage after its last word
        assert_eq!(
            written(
                &caps,
                vec![
                    sign("⠠⠠⠠", "begcapsphrase 6-6-6"),
                    text("⠁", "a"),
                    space(),
                    text("⠃", "b"),
                    sign("⠠⠄", "endcapsphrase after 6-3"),
                    space(),
                    text("⠉", "c"),
                ]
            ),
            "A B c"
        );
        // `before` comes before the last word, which is still capitalized
        assert_eq!(
            written(
                &caps,
                vec![
                    sign("⠘⠘", "begcapsphrase 45-45"),
                    text("⠁", "a"),
                    space(),
                    sign("⠘", "endcapsphrase before 45"),
                    text("⠃", "b"),
                    space(),
                    text("⠉", "c"),
                ]
            ),
            "A B c"
        );
        // `begcaps` and `endcaps` mark a passage too, as in the Vietnamese tables
        assert_eq!(
            written(
                &caps,
                vec![
                    sign("⠨⠨", "begcaps 46-46"),
                    text("⠁", "a"),
                    space(),
                    text("⠃", "b"),
                    sign("⠱", "endcaps 156"),
                    space(),
                    text("⠉", "c"),
                ]
            ),
            "A B c"
        );
    }

    #[test]
    fn word_scope_ends_at_the_first_non_letter_after_a_letter() {
        let mut builder = BackwardCapsBuilder::new();
        builder.capsmodechars("'");
        let caps = builder.build(&ctx(), ('a'..='f').zip('A'..='F').collect());
        let begcapsword = || sign("⠠⠠", "begcapsword 6-6");
        let hyphen = || text("⠤", "-");
        // a non-letter before the first letter doesn't end it, as in UEB "-PANY"
        assert_eq!(
            written(
                &caps,
                vec![begcapsword(), hyphen(), text("⠁", "a"), text("⠃", "b")]
            ),
            "-AB"
        );
        // a hyphen after a letter ends it, even within one rule's output
        assert_eq!(
            written(&caps, vec![begcapsword(), text("⠁⠤", "a-"), text("⠃", "b")]),
            "A-b"
        );
        // `capsmodechars` don't end it, a space does
        assert_eq!(
            written(
                &caps,
                vec![
                    begcapsword(),
                    text("⠁⠄⠃", "a'b"),
                    text(" ", " "),
                    text("⠉", "c")
                ]
            ),
            "A'B c"
        );
        // nor does an `endcapsword` applied before that
        assert_eq!(
            written(
                &caps,
                vec![
                    begcapsword(),
                    text("⠁", "a"),
                    sign("⠠⠄", "endcapsword 6-3"),
                    text("⠃", "b")
                ]
            ),
            "Ab"
        );
    }
}
