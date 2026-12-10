//! Emphasis (italic, bold, underline, …) braille indication.
//!
//! Analyses the [`EmphasisSpan`] list supplied by the caller and emits the
//! appropriate indicator cells (emphletter, begemphword, …) before or after
//! the relevant character positions.
//!
//! The choice of indicator (letter / word / phrase) depends on the full
//! run context, so the entire decision is made during precompute.

use crate::collections::{HashMap, HashSet};
use std::cmp::Reverse;

use super::IndicationOrder;
use super::tiers::{Character, Tiers};
use crate::{
    emphasis::{Emphasis, EmphasisSpan},
    parser::{AnchoredRule, CharacterClass, CharacterClasses, Position, Rule},
    translator::{ResolvedTranslation, table::TableContext},
};

/// The indicators of one emphasis class (e.g. "italic"), and the characters that change
/// where it is indicated
#[derive(Debug, Clone)]
struct EmphasisClass {
    class_name: String,
    tiers: Tiers,
    /// The characters that, besides the letters, keep a word indicator going
    /// (`emphmodechars`); without any, every character but a space does
    emphmodechars: HashSet<char>,
    /// The characters that can't carry the emphasis (`noemphchars`); without any, the
    /// spaces can't
    noemphchars: HashSet<char>,
    letters: HashSet<char>,
    character_classes: CharacterClasses,
}

impl EmphasisClass {
    fn new(class_name: String) -> Self {
        // a passage is four words unless `lenemphphrase` says otherwise
        let mut tiers = Tiers::new();
        tiers.phrase_length(4);
        EmphasisClass {
            class_name,
            tiers,
            emphmodechars: HashSet::default(),
            noemphchars: HashSet::default(),
            letters: HashSet::default(),
            character_classes: CharacterClasses::default(),
        }
    }

    /// What this class says about each character of `chars`, with `spans` the emphasis
    fn characters(&self, chars: &[char], spans: &[EmphasisSpan]) -> Vec<Character> {
        let mut emphasized = vec![false; chars.len()];
        for span in spans.iter().filter(|span| span.class() == self.class_name) {
            let end = span.range().end.min(chars.len());
            emphasized[span.range().start.min(end)..end].fill(true);
        }
        chars
            .iter()
            .zip(emphasized)
            .map(|(&c, emphasized)| {
                let space = self.character_classes.is_whitespace(c);
                let carries = if self.noemphchars.is_empty() {
                    !space
                } else {
                    !self.noemphchars.contains(&c)
                };
                let keeps_word = self.letters.contains(&c)
                    || if self.emphmodechars.is_empty() {
                        !space
                    } else {
                        self.emphmodechars.contains(&c)
                    };
                Character::new()
                    .in_run(carries && emphasized)
                    .carries(carries)
                    .ends_word(!keeps_word)
                    .space(space)
            })
            .collect()
    }

    /// The indicators for the emphasis of this class, each with its place among the
    /// indicators at the same position: a begin opens as long as what it begins, an end
    /// closes what it ends (see [`IndicationOrder`]).
    fn emit(
        &self,
        chars: &[char],
        spans: &[EmphasisSpan],
        definition_order: usize,
        result: &mut Vec<(usize, IndicationOrder, ResolvedTranslation)>,
    ) {
        // Without a span of this class no character is in a run, so there is nothing to
        // indicate. A table can define many classes (UEB ten) and most text has none of
        // them, so looking at every character for each class anyway costs a large share
        // of the translation.
        if !spans.iter().any(|span| span.class() == self.class_name) {
            return;
        }
        let characters = self.characters(chars, spans);
        let indications = self.tiers.indications(&characters);
        for (i, (pos, t)) in indications.iter().enumerate() {
            let order = match t.rule() {
                Some(
                    Rule::Endemph { .. } | Rule::Endemphword { .. } | Rule::Endemphphrase { .. },
                ) => {
                    // where what it ends began: the last begin before it
                    let opened = indications[..i]
                        .iter()
                        .rev()
                        .find(|(_, t)| !is_end(t))
                        .map_or(0, |(p, _)| *p);
                    IndicationOrder::EmphasisEnd {
                        opened: Reverse(opened),
                        definition_order,
                    }
                }
                _ => {
                    // where what it begins ends: the next end, or for a word or a letter,
                    // the end of the word
                    let next_end = indications[i + 1..]
                        .iter()
                        .find(|(_, t)| is_end(t))
                        .map(|(p, _)| *p);
                    let word_end = (pos + 1..chars.len())
                        .find(|&p| characters[p].separates_words())
                        .unwrap_or(chars.len());
                    let until = match t.rule() {
                        Some(Rule::Emphletter { .. }) => pos + 1,
                        Some(Rule::Begemphword { .. }) => {
                            next_end.map_or(word_end, |e| e.min(word_end))
                        }
                        _ => next_end.unwrap_or(chars.len()),
                    };
                    IndicationOrder::EmphasisBegin {
                        until: Reverse(until),
                        definition_order: Reverse(definition_order),
                    }
                }
            };
            result.push((*pos, order, t.clone()));
        }
    }
}

fn is_end(t: &ResolvedTranslation) -> bool {
    matches!(
        t.rule(),
        Some(Rule::Endemph { .. } | Rule::Endemphword { .. } | Rule::Endemphphrase { .. })
    )
}

// ── Builder ─────────────────────────────────────────────────────────────────

/// Builder for [`Indicator`].
#[derive(Debug)]
pub struct IndicatorBuilder {
    classes: HashMap<String, EmphasisClass>,
    /// Tracks emphclass declaration order so the built `Indicator` preserves it.
    class_order: Vec<String>,
}

impl IndicatorBuilder {
    pub fn new() -> Self {
        Self {
            classes: HashMap::default(),
            class_order: Vec::new(),
        }
    }

    fn class_mut(&mut self, name: &str) -> &mut EmphasisClass {
        if !self.classes.contains_key(name) {
            self.class_order.push(name.to_string());
            self.classes
                .insert(name.to_string(), EmphasisClass::new(name.to_string()));
        }
        self.classes.get_mut(name).unwrap()
    }

    pub fn emphclass(&mut self, name: &str) {
        self.class_mut(name);
    }

    pub fn emphletter(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).tiers.letter(dots, origin);
    }

    pub fn begemphword(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).tiers.word(dots, origin);
    }

    pub fn endemphword(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).tiers.word_end(dots, origin);
    }

    pub fn begemphphrase(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).tiers.phrase_begin(dots, origin);
    }

    pub fn endemphphrase(
        &mut self,
        name: &str,
        dots: &str,
        position: &Position,
        origin: &AnchoredRule,
    ) {
        self.class_mut(name)
            .tiers
            .phrase_end(dots, position, origin);
    }

    pub fn lenemphphrase(&mut self, name: &str, len: usize) {
        self.class_mut(name).tiers.phrase_length(len);
    }

    pub fn begemph(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).tiers.begin(dots, origin);
    }

    pub fn endemph(&mut self, name: &str, dots: &str, origin: &AnchoredRule) {
        self.class_mut(name).tiers.end(dots, origin);
    }

    pub fn emphmodechars(&mut self, name: &str, chars: &str) {
        self.class_mut(name).emphmodechars = chars.chars().collect();
    }

    pub fn noemphchars(&mut self, name: &str, chars: &str) {
        self.class_mut(name).noemphchars = chars.chars().collect();
    }

    pub fn build(mut self, ctx: &TableContext) -> Option<Indicator> {
        let classes: Vec<EmphasisClass> = self
            .class_order
            .into_iter()
            .filter_map(|name| {
                let mut c = self.classes.remove(&name)?;
                c.character_classes = ctx.character_classes().clone();
                c.letters = ctx
                    .character_classes()
                    .get(&CharacterClass::Letter)
                    .unwrap_or_default();
                Some(c)
            })
            .filter(|c| c.tiers.is_indicating())
            .collect();
        if classes.is_empty() {
            None
        } else {
            Some(Indicator { classes })
        }
    }
}

// ── Indicator ────────────────────────────────────────────────────────────────

/// Compiled emphasis indicator for one or more emphasis classes.
#[derive(Debug, Clone)]
pub struct Indicator {
    classes: Vec<EmphasisClass>,
}

impl Indicator {
    /// The indicators for the given input and emphasis spans, at their positions and with
    /// their place among the indicators at the same position.
    ///
    /// Position `n` (where `n = input.chars().count()`) is valid and used for
    /// translations that must appear after all input characters (e.g. `endemph`
    /// at end of string).
    pub fn precompute(
        &self,
        input: &str,
        spans: &[EmphasisSpan],
    ) -> Vec<(usize, IndicationOrder, ResolvedTranslation)> {
        let chars: Vec<char> = input.chars().collect();
        let mut result = Vec::new();
        // the classes are in the order of their `emphclass` rules (`IndicatorBuilder`)
        for (definition_order, class) in self.classes.iter().enumerate() {
            class.emit(&chars, spans, definition_order, &mut result);
        }
        result
    }
}

/// The emphasis open at a point of a back-translation, from the indicators chosen before
/// it: the classes active for the phrase, for the word and for the next rule only.
#[derive(Debug, Default)]
struct EmphasisState {
    phrase: HashSet<String>,
    word: HashSet<String>,
    next: HashSet<String>,
}

impl EmphasisState {
    /// Whether `rule`, an indicator that ends emphasis, has emphasis to end
    fn ends_something(&self, rule: &Rule) -> bool {
        match rule {
            // `endemphword` and `endemphphrase` can share their dots (UEB), so like liblouis
            // an end without a word to end ends the phrase
            Rule::Endemphword { name, .. } | Rule::Endemph { name, .. } => {
                self.word.contains(name.as_str()) || self.phrase.contains(name.as_str())
            }
            Rule::Endemphphrase {
                name,
                position: Position::After,
                ..
            } => self.phrase.contains(name.as_str()),
            _ => false,
        }
    }

    /// Takes in the translation chosen next, and returns the classes of what it writes
    fn step(&mut self, translation: &ResolvedTranslation) -> HashSet<String> {
        match translation.rule() {
            Some(Rule::Emphletter { name, .. }) => {
                self.next.insert(name.clone());
            }
            Some(Rule::Begemphword { name, .. } | Rule::Begemph { name, .. }) => {
                self.word.insert(name.clone());
            }
            Some(Rule::Endemphword { name, .. } | Rule::Endemph { name, .. }) => {
                if !self.word.remove(name.as_str()) {
                    self.phrase.remove(name.as_str());
                }
            }
            Some(Rule::Begemphphrase { name, .. }) => {
                self.phrase.insert(name.clone());
            }
            Some(Rule::Endemphphrase { name, .. }) => {
                self.phrase.remove(name.as_str());
            }
            _ => (),
        }
        // a space ends a word's emphasis. liblouis only ends it after writing the space,
        // which so gets the emphasis of the word before it; louis-rs doesn't do that
        if matches!(translation.rule(), Some(Rule::Space { .. })) {
            self.word.clear();
        }
        if translation.output().is_empty() {
            return HashSet::default();
        }
        let classes = &(&self.phrase | &self.word) | &self.next;
        self.next.clear();
        classes
    }
}

/// The emphasis of what the chosen backward `translations` output: an `emphletter`
/// emphasizes what the next rule writes, a `begemphword` or `begemph` everything up to the
/// next `space` rule or the matching end, and a `begemphphrase` everything up to its
/// `endemphphrase`.
pub fn backward_emphasis(translations: &[ResolvedTranslation]) -> Emphasis {
    let mut state = EmphasisState::default();
    let mut spans = Vec::new();
    let mut position = 0;
    for translation in translations {
        let written = translation.output().chars().count();
        for class in state.step(translation) {
            spans.push(EmphasisSpan::new(class, position..position + written));
        }
        position += written;
    }
    spans.into_iter().collect()
}

fn is_emphasis_indicator(rule: &Rule) -> bool {
    matches!(
        rule,
        Rule::Emphletter { .. }
            | Rule::Begemphword { .. }
            | Rule::Endemphword { .. }
            | Rule::Begemph { .. }
            | Rule::Endemph { .. }
            | Rule::Begemphphrase { .. }
            | Rule::Endemphphrase { .. }
    )
}

/// Whether `rule` is an emphasis indicator that ends emphasis, rather than one that starts
/// it or marks it for a letter. An `endemphphrase` `before` comes before the last word of
/// the phrase, so it starts that word's emphasis.
fn ends_emphasis(rule: &Rule) -> bool {
    matches!(
        rule,
        Rule::Endemphword { .. }
            | Rule::Endemph { .. }
            | Rule::Endemphphrase {
                position: Position::After,
                ..
            }
    )
}

/// Collects, backward, the emphasis indicators and the characters, to find the cells that
/// are both
#[derive(Debug, Default)]
pub struct BackwardIndicatorsBuilder {
    indicators: HashMap<String, Vec<AnchoredRule>>,
    characters: HashMap<String, ResolvedTranslation>,
}

impl BackwardIndicatorsBuilder {
    pub fn indicator(&mut self, dots: &str, rule: &AnchoredRule) {
        self.indicators
            .entry(dots.to_string())
            .or_default()
            .push(rule.clone());
    }

    /// A character definition backward; the first for the same cells is the one read
    pub fn character(&mut self, dots: &str, translation: ResolvedTranslation) {
        self.characters
            .entry(dots.to_string())
            .or_insert(translation);
    }

    pub fn build(self, ctx: &TableContext) -> Option<BackwardIndicators> {
        let mut characters = self.characters;
        let shared: HashMap<_, _> = self
            .indicators
            .into_iter()
            .filter_map(|(dots, indicators)| {
                let character = characters.remove(&dots)?;
                Some((
                    dots,
                    SharedCells {
                        indicators,
                        character,
                    },
                ))
            })
            .collect();
        (!shared.is_empty()).then(|| BackwardIndicators {
            shared,
            letters: ctx
                .character_classes()
                .get(&CharacterClass::Letter)
                .unwrap_or_default(),
        })
    }
}

/// Cells that are an emphasis indicator, maybe more than one, and also a character
#[derive(Debug, Clone)]
struct SharedCells {
    /// The indicators, in definition order
    indicators: Vec<AnchoredRule>,
    character: ResolvedTranslation,
}

/// Backward, reads the cells that are both an emphasis indicator and a character as the
/// one that means something where they stand: an indicator that ends emphasis where
/// emphasis is open, else one that starts it where a word starts and follows, else the
/// character. Dutch ⠸ is `begemphword` and `_`: ⠸⠙⠊⠗⠅ is an emphasized "dirk", but in
/// ⠇⠊⠎⠁⠸⠙⠊⠗⠅ and before a space it is "_".
#[derive(Debug, Clone)]
pub struct BackwardIndicators {
    shared: HashMap<String, SharedCells>,
    letters: HashSet<char>,
}

impl BackwardIndicators {
    pub fn apply(&self, translations: Vec<ResolvedTranslation>) -> Vec<ResolvedTranslation> {
        let mut state = EmphasisState::default();
        let mut result: Vec<ResolvedTranslation> = Vec::with_capacity(translations.len());
        for (i, translation) in translations.iter().enumerate() {
            let shared = translation
                .rule()
                .filter(|rule| is_emphasis_indicator(rule))
                .and_then(|_| self.shared.get(&translation.input()));
            let chosen = match shared {
                Some(shared) => {
                    self.read(shared, translation, &state, &result, &translations[i + 1..])
                }
                None => translation.clone(),
            };
            state.step(&chosen);
            result.push(chosen);
        }
        result
    }

    fn read(
        &self,
        shared: &SharedCells,
        translation: &ResolvedTranslation,
        state: &EmphasisState,
        before: &[ResolvedTranslation],
        after: &[ResolvedTranslation],
    ) -> ResolvedTranslation {
        let indicator = |rule: &AnchoredRule| {
            ResolvedTranslation::new(
                &translation.input(),
                "",
                translation.weight(),
                translation.stage(),
                rule.clone(),
            )
        };
        let (ends, starts): (Vec<_>, Vec<_>) = shared
            .indicators
            .iter()
            .partition(|rule| ends_emphasis(&rule.rule));
        if let Some(end) = ends.iter().find(|rule| state.ends_something(&rule.rule)) {
            return indicator(end);
        }
        if let Some(start) = starts.first()
            && !self.follows_letter(before)
            && Self::word_follows(after)
        {
            // the start the translation chose, if it chose one
            return match translation.rule() {
                Some(rule) if !ends_emphasis(rule) => translation.clone(),
                _ => indicator(start),
            };
        }
        shared.character.clone().with_input(&translation.input())
    }

    /// Whether the text written so far ends in a letter
    fn follows_letter(&self, before: &[ResolvedTranslation]) -> bool {
        before
            .iter()
            .rev()
            .find_map(|t| t.output().chars().last())
            .is_some_and(|c| self.letters.contains(&c))
    }

    /// Whether a word follows: the next translation that writes something is not a space
    fn word_follows(after: &[ResolvedTranslation]) -> bool {
        after
            .iter()
            .find(|t| !t.output().is_empty())
            .is_some_and(|t| !matches!(t.rule(), Some(Rule::Space { .. })))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::emphasis::EmphasisSpan;
    use crate::parser::{AnchoredRule, RuleParser};
    use crate::translator::table::TableContext;

    fn rule(s: &str) -> AnchoredRule {
        AnchoredRule::new(RuleParser::new(s).rule().unwrap(), None, 0)
    }

    /// A space and the letters and period of the tests: a character in no class is a space
    fn context() -> TableContext {
        let mut rules = vec![rule("space \\s 0"), rule("punctuation . 256")];
        rules.extend(
            "abcdehlo"
                .chars()
                .map(|c| rule(&format!("lowercase {c} 1"))),
        );
        TableContext::compile(&rules).unwrap()
    }

    fn outputs_at(
        result: &[(usize, IndicationOrder, ResolvedTranslation)],
        pos: usize,
    ) -> Vec<String> {
        result
            .iter()
            .filter(|(p, _, _)| *p == pos)
            .map(|(_, _, t)| t.output().to_string())
            .collect()
    }

    #[test]
    fn emphletter_for_single_char() {
        let mut b = IndicatorBuilder::new();
        b.emphletter("italic", "⠨", &rule("always a 1"));
        let indicator = b.build(&context()).unwrap();

        let result = indicator.precompute("hello", &[EmphasisSpan::new("italic", 2..3)]);
        assert_eq!(outputs_at(&result, 2), vec!["⠨"]);
        assert!(outputs_at(&result, 0).is_empty());
    }

    #[test]
    fn begemphword_for_whole_word() {
        let mut b = IndicatorBuilder::new();
        b.begemphword("italic", "⠨", &rule("always a 1"));
        let indicator = b.build(&context()).unwrap();

        let result = indicator.precompute("hello", &[EmphasisSpan::new("italic", 0..5)]);
        assert_eq!(outputs_at(&result, 0), vec!["⠨"]);
    }

    #[test]
    fn words_before_unemphasized_punctuation_each_get_a_word_indicator() {
        // "ab cd." with "ab cd" emphasized: a word indicator for each word, and the last
        // closed before the period, not one word indicator for the whole run
        let mut b = IndicatorBuilder::new();
        b.begemphword("italic", "⠨", &rule("always a 1"));
        b.endemphword("italic", "⠠", &rule("always a 1"));
        let indicator = b.build(&context()).unwrap();

        let result = indicator.precompute("ab cd.", &[EmphasisSpan::new("italic", 0..5)]);
        assert_eq!(outputs_at(&result, 0), vec!["⠨"]);
        assert_eq!(outputs_at(&result, 3), vec!["⠨"]);
        assert_eq!(outputs_at(&result, 5), vec!["⠠"]);
    }

    #[test]
    fn noemphchars_neither_start_nor_end_a_run() {
        let mut b = IndicatorBuilder::new();
        b.emphletter("italic", "⠨", &rule("always a 1"));
        b.noemphchars("italic", ",");
        let indicator = b.build(&TableContext::default()).unwrap();

        // the comma doesn't end the run, so without a word indicator every character of
        // it, the comma too, gets the letter indicator, as in liblouis: ⠨⠁⠨⠂⠨⠃
        let result = indicator.precompute("a,b", &[EmphasisSpan::new("italic", 0..3)]);
        assert_eq!(outputs_at(&result, 0), vec!["⠨"]);
        assert_eq!(outputs_at(&result, 1), vec!["⠨"]);
        assert_eq!(outputs_at(&result, 2), vec!["⠨"]);
    }

    #[test]
    fn emphmodechars_keep_a_word_going() {
        let mut b = IndicatorBuilder::new();
        b.begemphword("italic", "⠨", &rule("always a 1"));
        b.emphmodechars("italic", " -");
        let ctx = TableContext::compile(&[rule("lowercase a 1"), rule("punctuation - 36")]);
        let indicator = b.build(&ctx.unwrap()).unwrap();

        // the hyphen keeps the word going, so "aa-aa" is one word with one indicator, as
        // "well-known" in liblouis
        let result = indicator.precompute("aa-aa", &[EmphasisSpan::new("italic", 0..5)]);
        assert_eq!(outputs_at(&result, 0), vec!["⠨"]);
        assert!((1..=5).all(|pos| outputs_at(&result, pos).is_empty()));
    }
}
