use std::{cmp::Reverse, ops::Range, sync::Arc};

use crate::{
    Direction,
    parser::{AnchoredRule, HasNocross, Rule},
    translator::{
        character_writer::CharacterWriter, effect::Effect, regexp::CharacterRange, swap::Swapper,
    },
};

/// A translation can have multiple stages.
///
/// The `Main` translation is always done. The others are only done if
/// specific rules are present in a translation table
#[derive(Debug, PartialEq, Clone, Default, Copy)]
pub enum TranslationStage {
    /// Pre-translation stage where the `correct` rules are applied
    Pre,
    /// Main translation stage where all the translation and the
    /// context rules are applied
    #[default]
    Main,
    /// The second post-translation stage where the `pass2` rules are applied
    Post1,
    /// The third post-translation stage where the `pass3` rules are applied
    Post2,
    /// The fourth post-translation stage where the `pass4` rules are applied
    Post3,
    /// Mapping between braille cells and the characters a display table shows them as.
    /// Applied to the braille side: after every other stage when translating to braille,
    /// before every other stage when translating from it.
    Display,
}

impl std::fmt::Display for TranslationStage {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            TranslationStage::Pre => write!(f, "Pre"),
            TranslationStage::Main => write!(f, "Main"),
            TranslationStage::Post1 => write!(f, "Pass2"),
            TranslationStage::Post2 => write!(f, "Pass3"),
            TranslationStage::Post3 => write!(f, "Pass4"),
            TranslationStage::Display => write!(f, "Display"),
        }
    }
}

/// Wrapper type to handle different kinds of translation targets.
///
/// In most case a translation just translates to a literal string. However in some cases the output
/// depends on a capture from the input or even some modified (_swapped_) version of the capture
#[derive(Debug, PartialEq, Clone)]
pub enum TranslationTarget {
    /// Translate to a literal string
    Literal(String),
    /// Translate to the result of a capture
    Capture,
    /// Translate to the result of a capture but also apply the mapping defined in the [`Swapper`]
    Swap(Swapper),
    /// Translate the captured characters one by one by their character definitions, without
    /// any other rule or indicator: forward a character to its cells, backward a cell to its
    /// character. Given no definitions, as in a pass, copy them as they are.
    TranslateCapture,
}

impl std::fmt::Display for TranslationTarget {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            TranslationTarget::Literal(s) => write!(f, "{}", s),
            t => unreachable!(
                "to_string() should never be invoked on an unresolved TranslationTarget {:?}",
                t
            ),
        }
    }
}

impl TranslationTarget {
    /// What this target writes for the `captured` text, and where each captured character
    /// lands in it
    pub fn resolve(
        &self,
        captured: &str,
        writer: &CharacterWriter,
    ) -> (String, Vec<PositionMapping>) {
        match self {
            TranslationTarget::Literal(s) => (s.clone(), Vec::new()),
            TranslationTarget::Capture => copy_with_mappings(captured, |c| c.to_string()),
            // like liblouis's swapReplace, a character the swap class lacks is dropped
            TranslationTarget::Swap(swapper) => copy_with_mappings(captured, |c| {
                swapper.swap(c).unwrap_or_default().to_string()
            }),
            // FIXME: a character without a definition stays as it is, where liblouis's
            // putCharacter uses the `undefined` rule or the `\x…/` escape
            TranslationTarget::TranslateCapture => {
                copy_with_mappings(captured, |c| writer.write(c))
            }
        }
    }
}

/// `text` written character by character with `write`, and where each character lands
/// in it. A character `write` drops lands nowhere.
fn copy_with_mappings(
    text: &str,
    write: impl Fn(char) -> String,
) -> (String, Vec<PositionMapping>) {
    let mut output = String::new();
    let mut mappings = Vec::new();
    let mut len = 0;
    for (input, c) in text.chars().enumerate() {
        let copy = write(c);
        let n = copy.chars().count();
        if n > 0 {
            mappings.push(PositionMapping {
                input,
                output: len..len + n,
            });
        }
        output.push_str(&copy);
        len += n;
    }
    (output, mappings)
}

/// Where one character of a translation's input comes out: input character `input`
/// became the output characters `output`. A translation lists these only for the
/// characters whose output is known exactly, the ones a rule's `*` copies and the text a
/// `context` or pass rule copies from before its `[`. Every other position maps to the
/// start of the translation.
#[derive(Debug, PartialEq, Eq, Clone)]
pub struct PositionMapping {
    input: usize,
    output: Range<usize>,
}

impl PositionMapping {
    /// The input character
    pub fn input(&self) -> usize {
        self.input
    }

    /// The output characters the input character became
    pub fn output(&self) -> Range<usize> {
        self.output.clone()
    }

    /// This mapping moved by `input` characters of input and `output` of output
    pub fn shifted(&self, input: usize, output: usize) -> Self {
        PositionMapping {
            input: self.input + input,
            output: self.output.start + output..self.output.end + output,
        }
    }

    #[cfg(test)]
    /// `n` characters mapped one to one, from input `input` on to output `output` on
    pub fn run(input: usize, output: usize, n: usize) -> Vec<PositionMapping> {
        (0..n)
            .map(|i| PositionMapping {
                input: input + i,
                output: output + i..output + i + 1,
            })
            .collect()
    }
}

/// A sequence of [`TranslationTarget`]
#[derive(Debug, Clone, PartialEq, Default)]
pub struct TranslationTargets(Vec<TranslationTarget>);

impl std::fmt::Display for TranslationTargets {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let s: String = self.0.iter().map(|t| t.to_string()).collect();
        write!(f, "{}", s)
    }
}

pub trait Resolve {
    /// `writer` writes the characters of a [`TranslationTarget::TranslateCapture`]
    fn resolve(
        self,
        captured: &str,
        consumed: CharacterRange,
        weight: usize,
        writer: &CharacterWriter,
    ) -> ResolvedTranslation;
}

#[derive(Debug, PartialEq, Clone)]
pub struct UnresolvedTranslation {
    output: Vec<TranslationTarget>,
    stage: TranslationStage,
    effects: Vec<Effect>,
    origin: Option<Arc<AnchoredRule>>,
}

impl UnresolvedTranslation {
    pub fn new(
        output: &[TranslationTarget],
        stage: TranslationStage,
        effects: &[Effect],
        origin: impl Into<Option<AnchoredRule>>,
    ) -> Self {
        Self {
            output: output.to_vec(),
            stage,
            effects: effects.to_vec(),
            origin: origin.into().map(Arc::new),
        }
    }
}

impl Resolve for UnresolvedTranslation {
    fn resolve(
        self,
        captured: &str,
        consumed: CharacterRange,
        weight: usize,
        writer: &CharacterWriter,
    ) -> ResolvedTranslation {
        let mut output = String::new();
        let mut mappings = Vec::new();
        for target in &self.output {
            let (written, written_mappings) = target.resolve(captured, writer);
            let len = output.chars().count();
            mappings.extend(written_mappings.iter().map(|m| m.shifted(0, len)));
            output.push_str(&written);
        }
        ResolvedTranslation {
            input: captured.to_string(),
            output,
            mappings,
            length: consumed.len(),
            weight,
            offset: consumed.start,
            stage: self.stage,
            effects: self.effects,
            origin: self.origin,
        }
    }
}

#[derive(Debug, PartialEq, Clone)]
pub enum Translation {
    Resolved(ResolvedTranslation),
    Unresolved(UnresolvedTranslation),
}

impl Default for Translation {
    fn default() -> Self {
        Translation::Resolved(ResolvedTranslation::default())
    }
}

impl Resolve for Translation {
    fn resolve(
        self,
        captured: &str,
        consumed: CharacterRange,
        weight: usize,
        writer: &CharacterWriter,
    ) -> ResolvedTranslation {
        match self {
            Translation::Resolved(translation) => translation
                .with_weight(weight)
                .with_length(consumed.len())
                .with_offset(consumed.start),
            Translation::Unresolved(unresolved) => {
                unresolved.resolve(captured, consumed, weight, writer)
            }
        }
    }
}

/// Precedence levels for [`Rules`](Rule): when two rules match the same input and nothing
/// else separates them, the higher one wins, see [`Rank`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Precedence {
    /// `letter`, `punctuation`, `digit`, ..., plus `litdigit` and `base`: only
    /// the fallback when no other rule matches, which liblouis expresses by putting them
    /// at the end of its rule chains.
    CharacterDefinition,
    /// Backward-only emphasis indicators (`begemphword`, `endemphphrase`, ...). Any other
    /// rule with the same dots wins over them, as `endcapsword 6-3` does over
    /// `endemphword italic 6-3` in `fr-bfu-comp6.utb`.
    Emphasis,
    /// Backward-only indicator opcodes (`capsletter`, `numsign`, ...). Above the
    /// character definitions, whose dots they can coincide with in some tables, but below
    /// `always`: a same-dots `always` rule is a more specific language rule that must
    /// still win.
    Indicator,
    /// `always`: liblouis puts it after the other translation rules of the same length, but
    /// only in its multi-character chains, so [`Rank`] treats a
    /// one-character `always` match as [`Precedence::Translation`].
    Always,
    /// Every other rule: the word family, `match`, `context`, the passes, ...
    Translation,
}

/// A trait to query the precedence of a [`Rule`].
pub trait HasPrecedence {
    /// Returns the precedence level of this Rule.
    fn precedence(&self) -> Precedence;
}

impl HasPrecedence for Rule {
    fn precedence(&self) -> Precedence {
        match self {
            Rule::Space { .. }
            | Rule::Digit { .. }
            | Rule::Punctuation { .. }
            | Rule::Math { .. }
            | Rule::Sign { .. }
            | Rule::Letter { .. }
            | Rule::Uppercase { .. }
            | Rule::Lowercase { .. }
            | Rule::Grouping { .. }
            // outside liblouis' character definition opcodes, but they define a character too:
            // `base` a derived one. `litdigit` must also not beat a `lowercase` with the same
            // dots backward, it only applies in a number
            | Rule::Litdigit { .. }
            | Rule::Base { .. } => Precedence::CharacterDefinition,
            Rule::Capsletter { .. }
            | Rule::Begcapsword { .. }
            | Rule::Endcapsword { .. }
            | Rule::Begcaps { .. }
            | Rule::Endcaps { .. }
            | Rule::Begcapsphrase { .. }
            | Rule::Endcapsphrase { .. }
            | Rule::Numsign { .. }
            | Rule::Nonumsign { .. }
            | Rule::Begcomp { .. }
            | Rule::Endcomp { .. } => Precedence::Indicator,
            Rule::Begemph { .. }
            | Rule::Endemph { .. }
            | Rule::Emphletter { .. }
            | Rule::Begemphword { .. }
            | Rule::Endemphword { .. }
            | Rule::Begemphphrase { .. }
            | Rule::Endemphphrase { .. } => Precedence::Emphasis,
            Rule::Always { .. } => Precedence::Always,
            _ => Precedence::Translation,
        }
    }
}

impl HasPrecedence for AnchoredRule {
    fn precedence(&self) -> Precedence {
        self.rule.precedence()
    }
}

/// The key used to pick between competing translation candidates at the same position: the
/// highest wins. The fields are compared in the order they are declared, so that order is the
/// order of precedence; each one only matters when all the fields above it tie.
///
/// The indications at a position have the same kind of key, `IndicationOrder`, which keeps
/// them all and puts them in order, lowest first, rather than picking one.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Rank {
    /// A main-stage `context` rule whose test starts with no literal wins over everything
    /// else. liblouis files rules under their leading characters; having none, these go on a
    /// separate list. Forward, it checks that list after choosing a rule from the chains, and
    /// the first one that matches overrides that choice (`findForPassRule`), unless that
    /// choice is a `context` rule itself. One ranking cannot follow that exception, so it is
    /// left out (ADR-0016). Backward, the list is checked before the chains
    /// (`passSelectRule` in `backTranslateString`), so the rule wins outright. An artifact of
    /// liblouis's indexing rather than a priority anyone chose, but tables depend on it.
    context_no_leading_literal: bool,
    /// A zero-length candidate, e.g. a `context` or `match` rule that only emits an
    /// indicator, is not competing for the same input at all: it consumes nothing and lets
    /// the next iteration pick the rule that does. Ranking it by characters consumed would
    /// mean it could never win, so it goes ahead of every consuming candidate instead.
    zero_length: bool,
    /// Characters consumed: a longer match always beats a shorter one. For a `context`
    /// rule, the literal liblouis files it under (`Test::leading_literal_len`).
    length: usize,
    /// Pass and `correct` rules: how many characters of the test are spelled out literally
    /// rather than given by a class, so `@123` beats `$a` on the same cell. liblouis sorts
    /// pass rules by their leading literals alone and takes the first match, never comparing
    /// the input consumed; here [`length`](Rank::length) still comes first.
    literals: usize,
    /// Backward main stage, matches of two or more cells only: the characters the rule
    /// writes, more winning, as liblouis orders its multi-cell backward rule chains by cells
    /// plus characters. An indicator writes none. A `context` rule comes first: liblouis files
    /// it by the length of its compiled test and action, which in practice exceeds every
    /// other rule on the same cells. Ties fall to [`precedence`](Rank::precedence), where a
    /// character definition then counts as a translation rule, so `always` still comes last
    /// and definition order decides the rest. 0 everywhere else.
    multicell_backward_output: usize,
    /// The kind of rule: a translation rule beats `always`, which beats an indicator, which
    /// beats a character definition. On a one-character match `always` counts as a
    /// translation rule, as liblouis only puts it last in its multi-character chains. On a
    /// backward match of several cells a character definition counts as a translation rule,
    /// see [`multicell_backward_output`](Rank::multicell_backward_output).
    precedence: Precedence,
    /// Backward main stage only: the rule producing more text wins, as liblouis sorts its
    /// backward rule chains by output length. Forward and in the passes liblouis does not look
    /// at the output, and this is 0.
    output_length: usize,
    /// A `nocross` rule beats its plain twin: it only applies when no syllable break falls
    /// inside the match, so it is the more specific of the two. Forward only, as liblouis
    /// back-translates `nocross` rules as plain ones.
    nocross: bool,
    /// Definition order, the earliest-defined rule winning, as in liblouis. Only reached when
    /// nothing in the rules themselves separates the candidates, and it keeps the outcome
    /// deterministic and compatible with liblouis.
    definition_order: Reverse<usize>,
}

/// The basic unit of a translation.
///
/// Maps an `input` string to an `output` which is typically also a string.
#[derive(Debug, PartialEq, Clone, Default)]
pub struct ResolvedTranslation {
    /// Input string to be translated
    input: String,
    /// The translation of `input`, typically Unicode braille. In the case of back-translation the
    /// `input` contains Unicode braille and the output plain text.
    output: String,
    /// Where the characters of `input` come out in `output`, see [`PositionMapping`].
    /// Empty for a translation that copies nothing, and for one whose input or output was
    /// changed after it was made.
    mappings: Vec<PositionMapping>,
    /// Number of matched chars in `input`
    length: usize,
    /// Weight of a translation. Typically this is the length of the input, but often it includes
    /// word boundaries as well. In some cases the weight has to be calculated dynamically, for
    /// instance for `match` opcodes where the length of the matched input often depends on regular
    /// expressions.
    weight: usize,
    /// For a `context` or pass rule, the number of characters before its `[`: where the VM's
    /// consumed span starts, and then how many leading characters the candidate copies.
    /// Zero for everything else.
    offset: usize,
    /// The stage in which this translation is applied
    stage: TranslationStage,
    /// A possibly empty list of [`Effect`]s. These will be applied to the
    /// [`Environment`](crate::translator::effect::Environment) if this Translation is used
    effects: Vec<Effect>,
    /// Which translation rule was the cause for this translation. Shared, as every
    /// translation of a rule, and every candidate the rule yields while translating, is a
    /// clone of the one made when the table was compiled.
    origin: Option<Arc<AnchoredRule>>,
}

impl ResolvedTranslation {
    /// An indication: dots from an indicator `rule`, such as a `capsletter` or `numsign`,
    /// that consume no input.
    pub fn indication(dots: &str, rule: &AnchoredRule) -> Self {
        Self::new("", dots, 1, TranslationStage::Main, rule.clone())
    }

    pub fn new(
        input: &str,
        output: &str,
        weight: usize,
        stage: TranslationStage,
        // FIXME: this is some weird thing recommended by Claude: apparently the `impl
        // Into<Option<T>>` trait bound automatically converts `T` to `Some(T)` and `None` to
        // `None`, giving you the overloaded behavior you want with a single function. This is more
        // idiomatic than having separate `new` and `new_with_origin` methods.
        origin: impl Into<Option<AnchoredRule>>,
    ) -> Self {
        Self {
            input: input.to_string(),
            output: output.to_string(),
            mappings: Vec::new(),
            length: input.chars().count(),
            weight,
            offset: 0,
            stage,
            effects: Vec::default(),
            origin: origin.into().map(Arc::new),
        }
    }

    pub fn input(&self) -> &str {
        &self.input
    }

    pub fn output(&self) -> &str {
        &self.output
    }

    pub fn length(&self) -> usize {
        self.length
    }

    pub fn weight(&self) -> usize {
        self.weight
    }

    /// This candidate's [`Rank`] when translating in `direction`.
    pub fn rank(&self, direction: Direction) -> Rank {
        // a translation without a rule, such as the fallback for an undefined character,
        // ranks lowest
        let (literals, precedence, definition_order) = match &self.origin {
            Some(o) => (o.rule.literal_count(), o.precedence(), o.definition_order()),
            None => (0, Precedence::CharacterDefinition, usize::MAX),
        };
        // A main-stage `context` rule with literal characters is in liblouis's rule chain
        // under those characters, and competes by their number, not by what it consumes.
        // Backward, liblouis files the rule in the chains under its leading cells, and a rule
        // without a leading literal is tried before the chains (`back_passDoTest` in
        // `passSelectRule`), see `context_no_leading_literal`.
        let leading_literal_len = match (self.stage, self.rule()) {
            (TranslationStage::Main, Some(Rule::Context { test, .. })) => {
                Some(test.leading_literal_len())
            }
            _ => None,
        };
        // the characters a rule writes, not the space a `joinword` or `joinnum` puts back
        let written = match self.rule() {
            Some(Rule::Joinword { chars, .. } | Rule::Joinnum { chars, .. }) => {
                chars.chars().count()
            }
            _ => self.output.chars().count(),
        };
        let multicell_backward = direction == Direction::Backward
            && self.stage == TranslationStage::Main
            && self.length > 1;
        let multicell_backward_output = match (multicell_backward, self.rule(), precedence) {
            (false, _, _) => 0,
            (true, Some(Rule::Context { .. }), _) => usize::MAX,
            (true, _, Precedence::Indicator | Precedence::Emphasis) => 0,
            (true, _, _) => written,
        };
        Rank {
            context_no_leading_literal: leading_literal_len == Some(0),
            zero_length: self.length == 0,
            length: leading_literal_len
                .filter(|&n| n > 0)
                .unwrap_or(self.length),
            literals,
            multicell_backward_output,
            precedence: match precedence {
                Precedence::Always if self.length < 2 => Precedence::Translation,
                Precedence::CharacterDefinition if multicell_backward => Precedence::Translation,
                p => p,
            },
            output_length: match (direction, self.stage) {
                (Direction::Backward, TranslationStage::Main) => written,
                _ => 0,
            },
            nocross: direction == Direction::Forward
                && self.origin.as_ref().is_some_and(|o| o.is_nocross()),
            definition_order: Reverse(definition_order),
        }
    }

    pub fn offset(&self) -> usize {
        self.offset
    }

    pub fn origin(&self) -> Option<&AnchoredRule> {
        self.origin.as_deref()
    }

    /// This translation, as caused by the rule `other` came from
    pub fn with_origin_of(self, other: &ResolvedTranslation) -> Self {
        Self {
            origin: other.origin.clone(),
            ..self
        }
    }

    /// The rule this translation came from, borrowed. Prefer this over
    /// [`origin`](Self::origin) where only the rule is needed.
    pub fn rule(&self) -> Option<&Rule> {
        self.origin.as_ref().map(|anchored| &anchored.rule)
    }

    pub fn stage(&self) -> TranslationStage {
        self.stage
    }

    pub fn effects(&self) -> &Vec<Effect> {
        &self.effects
    }

    /// Set the `input` of a translation.
    pub fn with_input(self, input: &str) -> Self {
        Self {
            input: input.to_string(),
            mappings: Vec::new(),
            length: input.chars().count(),
            ..self
        }
    }

    /// Set the `weight` of a translation.
    pub fn with_weight(self, weight: usize) -> Self {
        Self { weight, ..self }
    }

    /// Set the `length` of a translation.
    pub fn with_length(self, length: usize) -> Self {
        Self { length, ..self }
    }

    /// Set the `output` of a translation.
    pub fn with_output(self, output: &str) -> Self {
        Self {
            output: output.to_string(),
            mappings: Vec::new(),
            ..self
        }
    }

    /// Set the `offset` of a translation.
    pub fn with_offset(self, offset: usize) -> Self {
        Self { offset, ..self }
    }

    /// See [`PositionMapping`]
    pub(crate) fn mappings(&self) -> &[PositionMapping] {
        &self.mappings
    }

    pub(crate) fn with_mappings(self, mappings: Vec<PositionMapping>) -> Self {
        Self { mappings, ..self }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::translator::CharacterDefinition;
    use crate::translator::swap::Swapper;

    #[test]
    fn rank_breaks_ties_by_precedence_then_definition_order() {
        use crate::parser::RuleParser;
        let best = |sources: &[&str], input: &str| {
            let rules: Vec<_> = sources
                .iter()
                .map(|s| AnchoredRule::from(RuleParser::new(s).rule().unwrap()))
                .collect();
            crate::parser::in_definition_order(&rules)
                .into_iter()
                .map(|r| ResolvedTranslation::new(input, "x", 1, TranslationStage::Main, r))
                .max_by_key(|t| t.rank(Direction::Forward))
                .unwrap()
                .origin()
                .unwrap()
                .definition_order()
        };
        // a character definition is only the fallback
        assert_eq!(best(&["letter a 1", "always a 2"], "a"), 1);
        // on one character `always` is just another rule: the earliest-defined wins
        assert_eq!(best(&["always a 2", "word a 4"], "a"), 0);
        // on several, any other rule beats `always`
        assert_eq!(best(&["always ab 2", "word ab 4"], "ab"), 1);
        // among equals, the earliest-defined rule wins
        assert_eq!(best(&["always ab 2", "always ab 3"], "ab"), 0);
    }

    #[test]
    fn multicell_backward_ranks_by_characters_written() {
        use crate::parser::RuleParser;
        let best = |candidates: &[(&str, &str)], cells: &str| {
            let rules: Vec<_> = candidates
                .iter()
                .map(|(s, _)| AnchoredRule::from(RuleParser::new(s).rule().unwrap()))
                .collect();
            crate::parser::in_definition_order(&rules)
                .into_iter()
                .zip(candidates)
                .map(|(r, (_, out))| {
                    ResolvedTranslation::new(cells, out, 1, TranslationStage::Main, r)
                })
                .max_by_key(|t| t.rank(Direction::Backward))
                .unwrap()
                .origin()
                .unwrap()
                .definition_order()
        };
        // the rule writing more characters wins, even `always` over `word`
        assert_eq!(
            best(&[("word ab 1-2", "ab"), ("always abc 1-2", "abc")], "⠁⠃"),
            1
        );
        // a character definition is not demoted: the earlier rule wins
        let semicolon = [("punctuation \\x061B 5-23", "؛"), ("postpunc ; 5-23", ";")];
        assert_eq!(best(&semicolon, "⠐⠆"), 0);
        // `always` comes last among rules writing as many characters
        assert_eq!(
            best(&[("always ab 1-2", "ab"), ("word ab 1-2", "ab")], "⠁⠃"),
            1
        );
        // a `context` rule comes first
        let context = [("lowercase α 46-1", "α"), ("context @46-1 \"AB\"", "AB")];
        assert_eq!(best(&context, "⠨⠁"), 1);
        // on one cell, a character definition is still only the fallback
        assert_eq!(best(&[("letter a 1", "a"), ("postpunc ; 1", ";")], "⠁"), 1);
    }

    #[test]
    fn backward_context_without_leading_literal_comes_first() {
        use crate::parser::RuleParser;
        let best = |sources: &[(&str, &str)]| {
            let rules: Vec<_> = sources
                .iter()
                .map(|(s, _)| AnchoredRule::from(RuleParser::new(s).rule().unwrap()))
                .collect();
            crate::parser::in_definition_order(&rules)
                .into_iter()
                .zip(sources)
                .map(|(r, (_, out))| {
                    ResolvedTranslation::new("⠂", out, 1, TranslationStage::Main, r)
                })
                .max_by_key(|t| t.rank(Direction::Backward))
                .unwrap()
                .origin()
                .unwrap()
                .definition_order()
        };
        // liblouis tries a backward context rule without leading cells before the chains
        let reset = ("nofor context !#5=0[!%class] *#5=0", ",");
        let partword = ("nofor partword ,\\s 2", ", ");
        assert_eq!(best(&[reset, partword]), 0);
        // a context rule with a leading literal is in the chains, and writes fewer chars
        let literal = ("nofor context !#5=0@2 \"x\"", "x");
        assert_eq!(best(&[literal, partword]), 1);
    }

    #[test]
    fn resolve_translate_capture() {
        let mut definitions = CharacterDefinition::new();
        definitions.insert('a', "⠁");
        definitions.insert('b', "⠃");

        let translation = UnresolvedTranslation::new(
            &[TranslationTarget::TranslateCapture],
            TranslationStage::Main,
            &[],
            None,
        );
        let writer = CharacterWriter::new(definitions, Direction::Forward, Some("⠿".into()), false);
        let result = translation.resolve("abc", 0..3, 0, &writer);
        // `c` has no definition and comes out by the `undefined` rule
        assert_eq!(result.output(), "⠁⠃⠿");
    }

    #[test]
    fn translation_capture_empty() {
        let translation = UnresolvedTranslation::new(
            &[TranslationTarget::Capture],
            TranslationStage::Main,
            &[],
            None,
        );
        let result = translation.resolve("", 0..0, 0, &CharacterWriter::verbatim());

        assert_eq!(result.input(), "");
        assert_eq!(result.output(), "");
    }

    #[test]
    fn translation_capture_literal() {
        let translation = UnresolvedTranslation::new(
            &[TranslationTarget::Capture],
            TranslationStage::Main,
            &[],
            None,
        );
        let result = translation.resolve("captured", 0..8, 0, &CharacterWriter::verbatim());

        assert_eq!(result.input(), "captured");
        assert_eq!(result.output(), "captured");
    }

    #[test]
    fn translation_capture_capture() {
        let translation = UnresolvedTranslation::new(
            &[
                TranslationTarget::Literal("<".to_string()),
                TranslationTarget::Capture,
                TranslationTarget::Literal(">".to_string()),
            ],
            TranslationStage::Main,
            &[],
            None,
        );
        let result = translation.resolve("MIDDLE", 0..8, 0, &CharacterWriter::verbatim());

        assert_eq!(result.input(), "MIDDLE");
        assert_eq!(result.output(), "<MIDDLE>");
    }

    #[test]
    fn translation_capture_swap() {
        let swapper = Swapper::new(&[('x', "X"), ('y', "Y")]);

        let translation = UnresolvedTranslation::new(
            &[
                TranslationTarget::Literal("<".to_string()),
                TranslationTarget::Swap(swapper),
                TranslationTarget::Literal(">".to_string()),
            ],
            TranslationStage::Main,
            &[],
            None,
        );
        let result = translation.resolve("xyz", 0..8, 0, &CharacterWriter::verbatim());

        assert_eq!(result.input(), "xyz");
        // like liblouis's swapReplace, a character the swap class lacks is dropped
        assert_eq!(result.output(), "<XY>");
    }

    #[test]
    fn translation_capture_unicode() {
        let translation = UnresolvedTranslation::new(
            &[
                TranslationTarget::Literal("<".to_string()),
                TranslationTarget::Capture,
                TranslationTarget::Literal(">".to_string()),
            ],
            TranslationStage::Main,
            &[],
            None,
        );
        let result = translation.resolve("café🚀🚀", 0..6, 0, &CharacterWriter::verbatim());

        assert_eq!(result.input(), "café🚀🚀");
        assert_eq!(result.length(), 6);
    }
}
