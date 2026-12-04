use std::collections::{HashMap, HashSet};

use log::warn;

use crate::{
    Direction,
    parser::{
        AnchoredRule, Braille, BrailleChar, BrailleChars, CharacterClass, CharacterClasses,
        HasDirection, HasNocross, Position, WithClass, WithMatch, in_definition_order,
    },
    translator::{
        CharacterDefinition, ClassConstraints, CompileError, ResolvedTranslation, Rule,
        TranslationMode, TranslationOptions, TranslationStage,
        beg_word::BegWordScanner,
        context_pattern::{ContextPatterns, ContextPatternsBuilder, split_copied},
        effect::Environment,
        end_word::EndWordScanner,
        indication::{
            Indicator, Indicators, PrecomputedIndications, Rewriter, Rewriters, computer_braille,
            contraction::ContractionSignsBuilder,
            emphasis,
            largesign::LargeSigns,
            lettersign::{self, EndnumLetterSign},
            mode, numeric,
            uppercase::{self, BackwardCapsBuilder},
        },
        match_pattern::{MatchPatterns, MatchPatternsBuilder},
        position_constraints::{
            BackwardCapsPassageConstrainer, BackwardNoContractConstrainerBuilder,
            BackwardNumericConstrainerBuilder, CapsNoContConstrainerBuilder,
            ComputerBrailleConstrainer, Constrainer, Constrainers, Constraint,
            CursorWordConstrainer, HyphenationConstrainerBuilder, JoinConstrainerBuilder,
            NoContConstrainerBuilder, NoContractionsConstrainer, NumericConstrainerBuilder,
            PositionConstraints, PunctuationConstrainerBuilder, RepwordConstrainerBuilder,
            TypeConstrainerBuilder,
        },
        standing_alone::StandingAloneScanner,
        table::TableContext,
        translation::{TranslationSubset, TranslationTarget},
        trie::{Transition, Trie},
    },
};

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

#[derive(Debug)]
/// Character Translations map characters to a [`ResolvedTranslation`]. This cannot be done using
/// the [`Trie`] as the trie provides a case insensitive mapping only. The [`CharacterTranslation`]
/// on the other hand is case sensitive
struct CharacterTranslation(HashMap<char, ResolvedTranslation>);
impl CharacterTranslation {
    fn new() -> Self {
        Self(HashMap::new())
    }

    fn insert(&mut self, from: char, translation: ResolvedTranslation) {
        // first rule wins, as in liblouis
        self.0.entry(from).or_insert(translation);
    }

    fn get(&self, from: &char) -> Option<&ResolvedTranslation> {
        self.0.get(from)
    }
}

#[derive(Debug)]
pub struct PrimaryTable {
    undefined: Option<String>,
    /// Fallback character definitions that are used as a last resort to translate unknown
    /// characters to their hex representation. Also lent to the `context` rules, whose `*`
    /// translates the characters between `[` and `]` by them
    fallback_definitions: CharacterDefinition,
    /// A mapping of characters and their respective [`ResolvedTranslation`]
    character_translations: CharacterTranslation,
    /// The `digit` definitions that a `litdigit` overrides in `character_translations`:
    /// computer braille writes a digit without a `comp6` rule by its definition
    digit_definitions: CharacterTranslation,
    /// A prefix tree that contains all the translation rules and their
    /// [`ResolvedTranslations`](ResolvedTranslation)
    trie: Trie,
    /// A prefix tree that contains comp6 (computer braille) translation rules.
    /// These are only consulted when `UseComp6` is set at a character position.
    comp6_trie: Trie,
    match_patterns: MatchPatterns,
    context_patterns: ContextPatterns,
    /// All the nocross translation rules are stored in a separate trie
    nocross_trie: Trie,
    indicators: Indicators,
    constrainers: Constrainers,
    /// Detects compbrl-triggered computer braille regions.
    compbrl_words: Option<computer_braille::CompbrlWords>,
    /// Forward, finds the word at the cursor (`compbrlAtCursor`)
    direction: Direction,
    /// Backward-only: overrides the trie's default (letter) reading for a braille cell
    /// that is shared between a digit and a letter, keyed by the cell itself. Consulted
    /// only inside a `numsign` span (see [`Constraint::PreferDigit`]).
    ///
    /// [`Constraint::PreferDigit`]: crate::translator::position_constraints::Constraint::PreferDigit
    backward_digit_overrides: HashMap<char, ResolvedTranslation>,
    /// Rewrite the translations chosen, see [`Rewriters`].
    rewriters: Rewriters,
}

/// A builder for [`PrimaryTable`]
#[derive(Debug)]
struct PrimaryTableBuilder {
    undefined: Option<String>,
    character_translations: CharacterTranslation,
    digit_definitions: CharacterTranslation,
    trie: Trie,
    comp6_trie: Trie,
    nocross_trie: Trie,
    match_patterns: MatchPatternsBuilder,
    context_patterns: ContextPatternsBuilder,
    numeric_indicator: numeric::IndicatorBuilder,
    uppercase_indicator: uppercase::IndicatorBuilder,
    mode_indicator: mode::IndicatorBuilder,
    lettersign_indicator: lettersign::IndicatorBuilder,
    contraction_signs: ContractionSignsBuilder,
    /// Whether the table has `largesign` rules, whose spaces `LargeSigns` drops and puts back
    largesigns: bool,
    /// Drops the letter sign before an `endnum`, forward, if the table has one
    endnum_letter_sign: Option<EndnumLetterSign>,
    emphasis_indicator: emphasis::IndicatorBuilder,
    computer_braille_indicator: computer_braille::IndicatorBuilder,
    numeric_constrainer: NumericConstrainerBuilder,
    backward_caps: BackwardCapsBuilder,
    backward_numeric_constrainer: BackwardNumericConstrainerBuilder,
    backward_nocontract_constrainer: BackwardNoContractConstrainerBuilder,
    backward_caps_passage: BackwardCapsPassageConstrainer,
    hyphenation_constrainer: HyphenationConstrainerBuilder,
    type_constrainer: TypeConstrainerBuilder,
    punctuation_constrainer: PunctuationConstrainerBuilder,
    join_constrainer: JoinConstrainerBuilder,
    nocont_constrainer: NoContConstrainerBuilder,
    capsnocont_constrainer: CapsNoContConstrainerBuilder,
    repword_constrainer: RepwordConstrainerBuilder,
    uppercase_letters: HashMap<char, char>,
    backward_digit_overrides: HashMap<char, ResolvedTranslation>,
    compbrl_triggers: Vec<String>,
}

impl PrimaryTableBuilder {
    /// `lookahead_classes` must be the character classes to resolve the lookahead
    /// (`Transition::End`, `ClassConstraints::following`) boundary checks against: text classes for
    /// forward translation, dots classes for backward. `lookbehind_classes` is the same for the
    /// lookbehind checks, and is the text classes in both directions, since the lookbehind
    /// reads the output produced so far when translating backward (see
    /// [`PrimaryTable::trace`]). The tries need both from construction on, since
    /// `Trie::insert` resolves those checks against them immediately rather than deferring
    /// to match time. `beg_word` resolves `Transition::BegWord`, `end_word` resolves
    /// `Transition::EndWord` and `Transition::ContinuesWord`, `standing_alone` resolves
    /// `Transition::StandsAloneBefore` and `Transition::StandsAloneAfter`.
    fn new(
        lookahead_classes: CharacterClasses,
        lookbehind_classes: CharacterClasses,
        beg_word: BegWordScanner,
        end_word: EndWordScanner,
        standing_alone: StandingAloneScanner,
    ) -> Self {
        Self {
            undefined: None,
            character_translations: CharacterTranslation::new(),
            digit_definitions: CharacterTranslation::new(),
            trie: Trie::new()
                .with_context(lookahead_classes.clone())
                .with_lookbehind_classes(lookbehind_classes.clone())
                .with_beg_word_scanner(beg_word.clone())
                .with_end_word_scanner(end_word.clone())
                .with_standing_alone_scanner(standing_alone.clone()),
            comp6_trie: Trie::new()
                .with_context(lookahead_classes.clone())
                .with_lookbehind_classes(lookbehind_classes.clone())
                .case_sensitive(),
            nocross_trie: Trie::new()
                .with_context(lookahead_classes)
                .with_lookbehind_classes(lookbehind_classes)
                .with_beg_word_scanner(beg_word)
                .with_end_word_scanner(end_word)
                .with_standing_alone_scanner(standing_alone),
            match_patterns: MatchPatternsBuilder::new(),
            context_patterns: ContextPatternsBuilder::new(),
            numeric_indicator: numeric::IndicatorBuilder::new(),
            uppercase_indicator: uppercase::IndicatorBuilder::new(),
            mode_indicator: mode::IndicatorBuilder::new(),
            lettersign_indicator: lettersign::IndicatorBuilder::new(),
            contraction_signs: ContractionSignsBuilder::new(),
            largesigns: false,
            endnum_letter_sign: None,
            emphasis_indicator: emphasis::IndicatorBuilder::new(),
            computer_braille_indicator: computer_braille::IndicatorBuilder::new(),
            numeric_constrainer: NumericConstrainerBuilder::new(),
            backward_caps: BackwardCapsBuilder::new(),
            backward_numeric_constrainer: BackwardNumericConstrainerBuilder::new(),
            backward_nocontract_constrainer: BackwardNoContractConstrainerBuilder::new(),
            backward_caps_passage: BackwardCapsPassageConstrainer::default(),
            hyphenation_constrainer: HyphenationConstrainerBuilder::new(),
            type_constrainer: TypeConstrainerBuilder::new(),
            punctuation_constrainer: PunctuationConstrainerBuilder::new(),
            join_constrainer: JoinConstrainerBuilder::new(),
            nocont_constrainer: NoContConstrainerBuilder::new(),
            capsnocont_constrainer: CapsNoContConstrainerBuilder::new(),
            repword_constrainer: RepwordConstrainerBuilder::new(),
            backward_digit_overrides: HashMap::new(),
            uppercase_letters: HashMap::new(),
            compbrl_triggers: Vec::new(),
        }
    }

    fn get_trie_mut(&mut self, rule: &AnchoredRule) -> &mut Trie {
        if rule.is_nocross() {
            &mut self.nocross_trie
        } else {
            &mut self.trie
        }
    }

    fn insert_character(&mut self, c: char, dots: &str, direction: Direction, rule: &AnchoredRule) {
        match direction {
            Direction::Forward => {
                // Forward translation is case sensitive, so we cannot solely rely on the trie which
                // is case insensitive. We also need to keep the rules in a case sensitive storage
                let translation = ResolvedTranslation::new(
                    c.to_string().as_str(),
                    dots,
                    1,
                    TranslationStage::Main,
                    rule.clone(),
                );
                self.character_translations.insert(c, translation);
            }
            Direction::Backward => {
                // Backward translation is not case sensitive, so we do not need a separate case
                // sensitive storage for translations. We can handle them like other rules via the
                // trie
                self.trie
                    .insert_char(c, dots, direction, TranslationStage::Main, rule)
            }
        }
    }

    /// Inserts a zero-output entry for a backward indicator opcode (`capsletter`,
    /// `begcapsword`, `numsign`, ...), so its dots are recognized in backward
    /// translation instead of falling through to a coincidentally-identical
    /// character definition. Only meaningful for `Direction::Backward`.
    fn insert_backward_indicator(&mut self, dots: &str, rule: &AnchoredRule) {
        self.insert_backward_indicator_between(dots, None, None, rule);
    }

    /// [`Self::insert_backward_indicator`], with checks on the text before the indicator
    /// and on the cells after it.
    fn insert_backward_indicator_between(
        &mut self,
        dots: &str,
        before: Option<Transition>,
        after: Option<Transition>,
        rule: &AnchoredRule,
    ) {
        self.trie.insert(
            "",
            dots,
            before,
            after,
            Direction::Backward,
            ClassConstraints::default(),
            TranslationStage::Main,
            rule,
        );
    }

    /// Backward, an emphasis indicator's cells say where emphasis starts or stops and
    /// stand for no text, so they are consumed rather than read as the characters that
    /// happen to share their dots. The emphasis itself would go into the typeform, which
    /// louis-rs does not report yet. Only meaningful for `Direction::Backward`.
    ///
    /// When the dots are also those of a character that isn't a letter, as with
    /// `begemphphrase italic 56` and "¨" in the Danish 1993 tables, the indicator is
    /// only consumed in front of a letter, like `letsign`.
    fn insert_backward_emphasis_indicator(
        &mut self,
        opcode: &str,
        dots: &str,
        rule: &AnchoredRule,
        ctx: &TableContext,
        letter_dots: &HashSet<String>,
    ) {
        if Self::backward_indicator_dots_available(opcode, dots, letter_dots) {
            if ctx.character_definitions().defines_dots(dots) {
                // An indicator that comes before the emphasized text isn't read right
                // after a letter either, where the dots are the character: Dutch ⠸ is
                // begemphword and also `_`, as in "lisa_dirk".
                let after = match rule.rule {
                    Rule::Endemphword { .. }
                    | Rule::Endemph { .. }
                    | Rule::Endemphphrase {
                        position: Position::After,
                        ..
                    } => None,
                    _ => Some(Self::not_after_letter()),
                };
                self.insert_backward_indicator_between(
                    dots,
                    after,
                    Some(Self::before_letter()),
                    rule,
                );
            } else {
                self.insert_backward_indicator(dots, rule);
            }
        }
    }

    /// Like [`Self::insert_backward_indicator`], but only consumes the cell when the
    /// *next* cell is a letter or sign cell.
    ///
    /// `letsign`'s dots are routinely shared with an ordinary punctuation character
    /// (English defines both `letsign 56` and `punctuation ; 56`), so an unguarded
    /// backward indicator would swallow every `;`.
    fn insert_backward_indicator_before_letter(&mut self, dots: &str, rule: &AnchoredRule) {
        self.insert_backward_indicator_between(dots, None, Some(Self::before_letter()), rule);
    }

    /// Like [`Self::insert_backward_indicator_before_letter`], but also not right after
    /// a letter, as liblouis takes a `letsign`. After one, the dots are something else:
    /// Danish ⠰ is also `endcapsword`.
    fn insert_backward_letsign(&mut self, dots: &str, rule: &AnchoredRule) {
        self.insert_backward_indicator_between(
            dots,
            Some(Self::not_after_letter()),
            Some(Self::before_letter()),
            rule,
        );
    }

    /// A letter or sign cell follows.
    fn before_letter() -> Transition {
        Transition::End(vec![CharacterClass::Letter, CharacterClass::Sign])
    }

    /// The text written so far doesn't end in a letter.
    fn not_after_letter() -> Transition {
        Transition::NotStart(vec![CharacterClass::Letter])
    }

    /// Returns whether `opcode`'s `dots` are safe to register as a backward indicator:
    /// some tables include a shared subtable purely for other opcodes (e.g.
    /// Malayalam/Punjabi including `en-in-g1.ctb`), whose `capsletter`/`begcapsword`
    /// happen to coincide with one of the table's own script letters. Since
    /// the table itself doesn't actually intend a conflict — the collision is an
    /// accident of composing independently-authored subtables — this is reported as a
    /// warning (the opcode is ignored for backward translation, the letter wins) rather
    /// than a hard error, mirroring how a missing `letsign`/`nocontractionsign`
    /// counterpart is already handled.
    fn backward_indicator_dots_available(
        opcode: &str,
        dots: &str,
        letter_dots: &HashSet<String>,
    ) -> bool {
        if letter_dots.contains(dots) {
            warn!(
                "{opcode} dots {dots} collide with a letter definition in this table; \
                 ignoring {opcode} for backward translation"
            );
            false
        } else {
            true
        }
    }

    /// Backward, a `litdigit` is read only inside a number, as in liblouis: records it
    /// as the reading of its cell there (see `Constraint::PreferDigit`), and nowhere
    /// else. Six-dot literary codes reuse the letter cells a-j for the digits.
    ///
    /// A digit is always a single braille cell; a rule where that doesn't hold is
    /// skipped, mirroring `CharacterClasses::insert_dots`.
    fn register_backward_digit_override(
        &mut self,
        character: char,
        dots: &BrailleChars,
        rule: &AnchoredRule,
    ) {
        let dots_str = dots.to_string();
        if dots.len() == 1 {
            let cell = dots.iter().next().unwrap().to_unicode();
            // the first definition of a cell wins, as in liblouis: a table defines its own
            // digits (Arabic ١) before it includes the shared ones (`litdigits6Dots.uti`)
            self.backward_digit_overrides
                .entry(cell)
                .or_insert_with(|| {
                    ResolvedTranslation::new(
                        &dots_str,
                        &character.to_string(),
                        1,
                        TranslationStage::Main,
                        rule.clone(),
                    )
                });
        }
    }

    fn build(self, direction: Direction, ctx: &TableContext) -> PrimaryTable {
        let triggers = self.compbrl_triggers;
        let indicators = [
            self.computer_braille_indicator
                .build()
                .map(Indicator::ComputerBraille),
            self.emphasis_indicator.build(ctx).map(Indicator::Emphasis),
            // forward only, as liblouis's `insertLetterSign`
            self.lettersign_indicator
                .build(ctx)
                .filter(|_| direction == Direction::Forward)
                .map(Indicator::LetterSign),
            self.uppercase_indicator
                .build(ctx)
                .map(Indicator::Uppercase),
            self.mode_indicator.build(ctx).map(Indicator::Mode),
            self.numeric_indicator.build().map(Indicator::Numeric),
        ]
        .into_iter()
        .flatten()
        .collect();
        PrimaryTable {
            rewriters: Rewriters::new(
                [
                    self.endnum_letter_sign.map(Rewriter::EndnumLetterSign),
                    (direction == Direction::Forward)
                        .then(|| self.contraction_signs.build())
                        .flatten()
                        .map(Rewriter::ContractionSigns),
                    (direction == Direction::Forward && self.largesigns)
                        .then(|| Rewriter::LargeSigns(LargeSigns::new(ctx.character_classes()))),
                    (direction == Direction::Backward).then(|| {
                        Rewriter::BackwardCaps(
                            self.backward_caps.build(ctx, self.uppercase_letters),
                        )
                    }),
                    (direction == Direction::Backward && self.largesigns).then(|| {
                        Rewriter::BackwardLargeSigns(LargeSigns::new(ctx.character_classes()))
                    }),
                ]
                .into_iter()
                .flatten()
                .collect(),
            ),
            undefined: self.undefined,
            character_translations: self.character_translations,
            digit_definitions: self.digit_definitions,
            direction,
            fallback_definitions: ctx.character_definitions().clone(),
            trie: self.trie,
            comp6_trie: self.comp6_trie,
            nocross_trie: self.nocross_trie,
            match_patterns: self.match_patterns.build(),
            context_patterns: self.context_patterns.build(),
            indicators: Indicators::new(indicators),
            constrainers: Constrainers::new(
                [
                    Some(Constrainer::ComputerBraille(ComputerBrailleConstrainer {})),
                    self.numeric_constrainer.build().map(Constrainer::Numeric),
                    self.backward_numeric_constrainer
                        .build()
                        .map(Constrainer::BackwardNumeric),
                    self.backward_nocontract_constrainer
                        .build()
                        .map(Constrainer::BackwardNoContract),
                    self.backward_caps_passage
                        .build()
                        .map(Constrainer::BackwardCapsPassage),
                    // liblouis's `nocross`/hyphenation-based syllable-break check is a
                    // forward-translation-only mechanism (lou_backTranslateString.c never
                    // consults it); a nocross rule is always an unrestricted candidate
                    // during backward translation.
                    (direction == Direction::Forward)
                        .then(|| self.hyphenation_constrainer.build())
                        .flatten()
                        .map(Constrainer::Hyphenation),
                    (direction == Direction::Forward)
                        .then(|| Constrainer::Type(self.type_constrainer.build())),
                    // backward, `prepunc` and `postpunc` are gated in the trie by where a
                    // word begins and ends instead (see the `Rule::Prepunc` arm)
                    (direction == Direction::Forward)
                        .then(|| self.punctuation_constrainer.build())
                        .flatten()
                        .map(Constrainer::Punctuation),
                    (direction == Direction::Forward)
                        .then(|| self.join_constrainer.build())
                        .flatten()
                        .map(Constrainer::Join),
                    (direction == Direction::Forward)
                        .then(|| self.nocont_constrainer.build())
                        .flatten()
                        .map(Constrainer::NoCont),
                    (direction == Direction::Forward)
                        .then(|| self.capsnocont_constrainer.build())
                        .flatten()
                        .map(Constrainer::CapsNoCont),
                    (direction == Direction::Forward)
                        .then(|| self.repword_constrainer.build())
                        .flatten()
                        .map(Constrainer::Repword),
                    // liblouis honours `noContractions` forward only
                    (direction == Direction::Forward)
                        .then_some(Constrainer::NoContractions(NoContractionsConstrainer)),
                    (direction == Direction::Forward).then(|| {
                        Constrainer::CursorWord(CursorWordConstrainer {
                            character_classes: ctx.character_classes.clone(),
                        })
                    }),
                ]
                .into_iter()
                .flatten()
                .collect(),
            ),
            // forward only, as in liblouis, whose back-translation has no compbrl
            compbrl_words: (direction == Direction::Forward && !triggers.is_empty()).then(|| {
                computer_braille::CompbrlWords {
                    triggers,
                    character_classes: ctx.character_classes.clone(),
                }
            }),
            backward_digit_overrides: self.backward_digit_overrides,
        }
    }
}

impl PrimaryTable {
    /// Resolves `before CLASS`/`after CLASS` rule modifiers into the trie's
    /// [`ClassConstraints`]. `before` is a lookahead (the character *after* the match must be
    /// in the class); `after` is a lookbehind (the character *before* the match must be in
    /// the class). A class the table doesn't define is left out.
    fn resolve_class_constraints(
        ctx: &TableContext,
        with_classes: &[WithClass],
    ) -> ClassConstraints {
        let defined = |class: &str| {
            let key = CharacterClass::from(class);
            ctx.character_classes.get(&key).map(|_| key)
        };
        let preceding = with_classes
            .iter()
            .filter_map(|wc| match wc {
                WithClass::After { class } => defined(class),
                WithClass::Before { .. } => None,
            })
            .collect();
        let following = with_classes
            .iter()
            .filter_map(|wc| match wc {
                WithClass::Before { class } => defined(class),
                WithClass::After { .. } => None,
            })
            .collect();
        ClassConstraints::new(preceding, following)
    }

    /// The after-side boundary check for a rule that must end a word: a class test on the
    /// next character forward, a scan of the braille that follows backward (see
    /// [`EndWordScanner`]).
    fn word_end(direction: Direction) -> Transition {
        match direction {
            Direction::Forward => {
                Transition::End(vec![CharacterClass::Space, CharacterClass::Punctuation])
            }
            Direction::Backward => Transition::EndWord,
        }
    }

    /// What may stand next to a `sufword` or `prfword` on its word's side: a space,
    /// punctuation or a `seqdelimiter`, so that Norwegian "for/bak" contracts "for"
    fn word_delimiters() -> Vec<CharacterClass> {
        // in both directions; liblouis's back-translation ignores seqdelimiter so far
        // (liblouis#2253)
        vec![
            CharacterClass::Space,
            CharacterClass::Punctuation,
            CharacterClass::Seqdelimiter,
        ]
    }

    /// The after-side boundary check for a rule that must not end a word: a letter test on
    /// the next character forward, the same scan negated backward.
    fn word_continues(direction: Direction) -> Transition {
        match direction {
            Direction::Forward => Transition::End(vec![CharacterClass::Letter]),
            Direction::Backward => Transition::ContinuesWord,
        }
    }

    pub fn compile(
        rules: &[AnchoredRule],
        direction: Direction,
        _stage: TranslationStage,
        ctx: &TableContext,
    ) -> Result<Self, CompileError> {
        // definition order is the order of `rules`, see `Rank::definition_order`
        let rules = &in_definition_order(rules);
        // Word/number boundary checks must consult the classes of the characters they are
        // checked against. The lookahead (`Transition::End`, `ClassConstraints::following`)
        // reads the input, which is text forward and braille backward. The lookbehind
        // (`Transition::Start`, `ClassConstraints::preceding`) reads text in both directions:
        // backward it reads the output produced so far, as liblouis's `back_setBefore` and
        // `isBegWord` do, because a braille cell does not say how it was translated.
        let lookahead_classes = match direction {
            Direction::Forward => ctx.character_classes.clone(),
            Direction::Backward => ctx.dots_classes().clone(),
        };
        // only backward tries insert `Transition::BegWord`, `Transition::EndWord` and
        // `Transition::ContinuesWord`
        let (beg_word, end_word) = match direction {
            Direction::Forward => (BegWordScanner::default(), EndWordScanner::default()),
            Direction::Backward => (
                BegWordScanner::new(&ctx.character_classes),
                EndWordScanner::compile(rules),
            ),
        };
        // backward, an `always` rule on a cell outranks a `prepunc` or `postpunc` rule on it.
        // liblouis decides by table order, and tables put the `always` rule first to override
        // the punctuation (`pu-in-g1.utb`: "needed to override ! in en-in-g1.ctb"); without
        // this the word-boundary transition would give the punctuation rule the higher weight
        // liblouis looks for a character's own rules before it derives it from a `base`
        // rule, so a character defined in its own right translates by that definition,
        // whatever the order; the `base` rule only adds its class
        let defined_characters: HashSet<char> = rules
            .iter()
            .filter(|rule| rule.rule.is_direction(direction))
            .filter_map(|rule| match &rule.rule {
                Rule::Space { character, .. }
                | Rule::Punctuation { character, .. }
                | Rule::Digit { character, .. }
                | Rule::Litdigit { character, .. }
                | Rule::Letter { character, .. }
                | Rule::Lowercase { character, .. }
                | Rule::Uppercase { character, .. }
                | Rule::Sign { character, .. }
                | Rule::Math { character, .. }
                | Rule::Hyphen { character, .. }
                | Rule::Decpoint { character, .. } => Some(*character),
                _ => None,
            })
            .collect();
        let always_cells: HashSet<String> = rules
            .iter()
            .filter_map(|rule| match &rule.rule {
                Rule::Always {
                    dots: Braille::Explicit(dots),
                    ..
                } if dots.len() == 1 && rule.rule.is_direction(Direction::Backward) => {
                    Some(dots.to_string())
                }
                _ => None,
            })
            .collect();
        // forward, a table with a `seqdelimiter` checks whether a `word` or `contraction`
        // rule stands alone rather than for a space or punctuation on either side
        let standing_alone = match direction {
            Direction::Forward => StandingAloneScanner::new(
                &ctx.character_classes,
                rules
                    .iter()
                    .filter_map(|rule| match &rule.rule {
                        Rule::Seqafterpattern { chars } => Some(chars.clone()),
                        _ => None,
                    })
                    .collect(),
            ),
            Direction::Backward => None,
        };
        let (stands_alone_before, stands_alone_after) = match standing_alone {
            Some(_) => (Transition::StandsAloneBefore, Transition::StandsAloneAfter),
            None => (
                Transition::Start(vec![CharacterClass::Space, CharacterClass::Punctuation]),
                Self::word_end(direction),
            ),
        };
        let mut builder = PrimaryTableBuilder::new(
            lookahead_classes,
            ctx.character_classes.clone(),
            beg_word,
            end_word,
            standing_alone.clone().unwrap_or_default(),
        );

        // In literary braille tables, digit and litdigit serve distinct roles:
        //
        //   digit    — defines the "computer" dot pattern for a digit character, primarily
        //              used for *backward* translation (matching a dot pattern back to a digit).
        //              Some tables (e.g. digits6DotsPlusDot6.uti) add an extra dot so the
        //              pattern is unambiguous in backward translation.
        //
        //   litdigit — defines the *literary* dot pattern used in *forward* translation when
        //              the numeric indicator (numsign) is active.  Tables that target literary
        //              braille include a separate litdigit file alongside the digit file.
        //
        // When both are defined for the same character (a common pattern), litdigit must win
        // for forward translation.  We collect the set of characters that have a litdigit rule
        // so that we can skip the digit rule for those characters in the forward direction.
        let litdigit_chars: HashSet<char> = if direction == Direction::Forward {
            rules
                .iter()
                .filter_map(|r| {
                    if let Rule::Litdigit { character, .. } = &r.rule {
                        Some(*character)
                    } else {
                        None
                    }
                })
                .collect()
        } else {
            HashSet::new()
        };

        // Backward-only: the dots of the letter definitions, which an indicator's dots
        // can coincide with (see `backward_indicator_dots_available`).
        let letter_dots: HashSet<String> = if direction == Direction::Backward {
            rules
                .iter()
                .filter_map(|r| match &r.rule {
                    Rule::Letter { dots, .. }
                    | Rule::Lowercase { dots, .. }
                    | Rule::Uppercase { dots, .. } => Some(dots.to_string()),
                    _ => None,
                })
                .collect()
        } else {
            HashSet::new()
        };

        for rule in rules {
            match &rule.rule {
                // only forward: backward, liblouis spells an undefined cell as its dots
                Rule::Undefined { dots } if direction == Direction::Forward => {
                    builder.undefined = Some(dots.to_string());
                }
                Rule::Undefined { .. } => (),
                Rule::Space {
                    character, dots, ..
                } => {
                    builder.insert_character(*character, &dots.to_string(), direction, rule);
                }
                // not a character definition: a rule like any other, so it beats one,
                // wherever the table defines its character
                Rule::Hyphen {
                    character, dots, ..
                } => builder.get_trie_mut(rule).insert(
                    &character.to_string(),
                    &dots.to_string(),
                    None,
                    None,
                    direction,
                    ClassConstraints::default(),
                    TranslationStage::Main,
                    rule,
                ),
                Rule::Punctuation {
                    character, dots, ..
                } => {
                    builder.insert_character(*character, &dots.to_string(), direction, rule);
                }
                Rule::Digit {
                    character, dots, ..
                } => {
                    // Forward, a litdigit rule for this character takes precedence; the
                    // definition is kept for computer braille
                    if litdigit_chars.contains(character) {
                        let translation = ResolvedTranslation::new(
                            &character.to_string(),
                            &dots.to_string(),
                            1,
                            TranslationStage::Main,
                            rule.clone(),
                        );
                        builder.digit_definitions.insert(*character, translation);
                    } else {
                        builder.insert_character(*character, &dots.to_string(), direction, rule);
                    }
                }
                Rule::Litdigit {
                    character, dots, ..
                } => {
                    match direction {
                        Direction::Forward => builder.insert_character(
                            *character,
                            &dots.to_string(),
                            direction,
                            rule,
                        ),
                        Direction::Backward => {
                            builder.register_backward_digit_override(*character, dots, rule)
                        }
                    }
                }
                Rule::Letter {
                    character, dots, ..
                } => {
                    builder.insert_character(*character, &dots.to_string(), direction, rule);
                }
                Rule::Lowercase {
                    character, dots, ..
                } => {
                    builder.insert_character(*character, &dots.to_string(), direction, rule);
                }
                Rule::Uppercase {
                    character, dots, ..
                } => {
                    builder.insert_character(*character, &dots.to_string(), direction, rule);
                }
                Rule::Sign {
                    character, dots, ..
                } => {
                    builder.insert_character(*character, &dots.to_string(), direction, rule);
                }
                Rule::Math {
                    character, dots, ..
                } => {
                    builder.insert_character(*character, &dots.to_string(), direction, rule);
                }
                Rule::Numsign { dots } => {
                    builder.numeric_indicator.numsign(&dots.to_string(), rule);
                    // Unlike the other indicators, `numsign` wins over a letter with the
                    // same dots (Punjabi ਣ, Latvian ž, both 3456): liblouis tries a
                    // cell's character definition only after the rules on it, and a
                    // number sign reads as one.
                    if direction == Direction::Backward {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder
                            .backward_numeric_constrainer
                            .numsign(&dots.to_string());
                    }
                }
                Rule::Nonumsign { dots, .. } => {
                    builder.numeric_indicator.nonumsign(&dots.to_string(), rule);
                    builder.numeric_constrainer.nonumsign(&dots.to_string());
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "nonumsign",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        // not right after a letter, as liblouis takes it
                        builder.insert_backward_indicator_between(
                            &dots.to_string(),
                            Some(PrimaryTableBuilder::not_after_letter()),
                            None,
                            rule,
                        );
                        builder
                            .backward_numeric_constrainer
                            .nonumsign(&dots.to_string());
                        builder
                            .backward_nocontract_constrainer
                            .indicator_not_after_letter(&dots.to_string());
                    }
                }
                Rule::Numericnocontchars { chars } => {
                    builder.numeric_indicator.numericnocontchars(chars);
                    builder.numeric_constrainer.numeric_mode();
                }
                Rule::Numericmodechars { chars } => {
                    builder.numeric_indicator.numericmodechars(chars);
                    builder.numeric_constrainer.numeric_mode();
                    builder.mode_indicator.numeric_mode_chars(chars);
                }
                Rule::Midendnumericmodechars { chars } => {
                    builder.numeric_indicator.midendnumericmodechars(chars);
                    builder.numeric_constrainer.numeric_mode();
                    builder.mode_indicator.numeric_mode_chars(chars);
                }
                Rule::Capsletter { dots, .. } => {
                    builder.type_constrainer.capsletter();
                    builder
                        .uppercase_indicator
                        .capsletter(&dots.to_string(), rule);
                    // See `backward_indicator_dots_available` for why this can be skipped.
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "capsletter",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder
                            .backward_nocontract_constrainer
                            .caps_indicator(&dots.to_string());
                    }
                }
                Rule::Begcapsword { dots, .. } => {
                    builder
                        .uppercase_indicator
                        .begcapsword(&dots.to_string(), rule);
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "begcapsword",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder
                            .backward_nocontract_constrainer
                            .caps_indicator(&dots.to_string());
                    }
                }
                Rule::Endcapsword { dots, .. } => {
                    builder
                        .uppercase_indicator
                        .endcapsword(&dots.to_string(), rule);
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "endcapsword",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder
                            .backward_nocontract_constrainer
                            .caps_indicator(&dots.to_string());
                    }
                }
                Rule::Begcaps { dots } => {
                    builder.uppercase_indicator.begcaps(&dots.to_string(), rule);
                    builder
                        .backward_nocontract_constrainer
                        .caps_indicator(&dots.to_string());
                    // backward, a capitals passage like `begcapsphrase`
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "begcaps",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder.backward_caps_passage.begin(&dots.to_string());
                    }
                }
                Rule::Endcaps { dots } => {
                    builder.uppercase_indicator.endcaps(&dots.to_string(), rule);
                    builder
                        .backward_nocontract_constrainer
                        .caps_indicator(&dots.to_string());
                    // backward, the end of a capitals passage like `endcapsphrase after`
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "endcaps",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder.backward_caps_passage.end(&dots.to_string());
                    }
                }
                Rule::Capsmodechars { chars } => {
                    builder.uppercase_indicator.capsmodechars(chars);
                    builder.backward_caps.capsmodechars(chars);
                }
                Rule::Begcapsphrase { dots } => {
                    builder
                        .uppercase_indicator
                        .begcapsphrase(&dots.to_string(), rule);
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "begcapsphrase",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder.backward_caps_passage.begin(&dots.to_string());
                        builder
                            .backward_nocontract_constrainer
                            .caps_indicator(&dots.to_string());
                    }
                }
                Rule::Endcapsphrase { dots, position } => {
                    builder
                        .uppercase_indicator
                        .endcapsphrase(&dots.to_string(), position, rule);
                    // read only where the passage ends, see `Constraint::CapsPassageEnd`
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "endcapsphrase",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots.to_string(), rule);
                        builder.backward_caps_passage.end(&dots.to_string());
                    }
                }
                Rule::Lencapsphrase { number } => {
                    builder.uppercase_indicator.lencapsphrase(*number as usize);
                }
                Rule::Modeletter { name, dots, .. } => {
                    builder
                        .mode_indicator
                        .modeletter(name, &dots.to_string(), rule);
                }
                Rule::Begmodeword { name, dots, .. } => {
                    builder
                        .mode_indicator
                        .begmodeword(name, &dots.to_string(), rule);
                }
                Rule::Endmodeword { name, dots, .. } => {
                    builder
                        .mode_indicator
                        .endmodeword(name, &dots.to_string(), rule);
                }
                Rule::Begmode { name, dots } => {
                    builder
                        .mode_indicator
                        .begmode(name, &dots.to_string(), rule);
                }
                Rule::Endmode { name, dots } => {
                    builder
                        .mode_indicator
                        .endmode(name, &dots.to_string(), rule);
                }
                Rule::Begmodephrase { name, dots } => {
                    builder
                        .mode_indicator
                        .begmodephrase(name, &dots.to_string(), rule);
                }
                Rule::Endmodephrase {
                    name,
                    dots,
                    position,
                } => {
                    builder
                        .mode_indicator
                        .endmodephrase(name, &dots.to_string(), position, rule);
                }
                Rule::Lenmodephrase { name, number } => {
                    builder.mode_indicator.lenmodephrase(name, *number as usize);
                }
                Rule::Emphclass { name } => {
                    builder.emphasis_indicator.emphclass(name);
                }
                Rule::Emphletter { name, dots } => {
                    builder
                        .emphasis_indicator
                        .emphletter(name, &dots.to_string(), rule);
                    if direction == Direction::Backward {
                        builder.insert_backward_emphasis_indicator(
                            "emphletter",
                            &dots.to_string(),
                            rule,
                            ctx,
                            &letter_dots,
                        );
                    }
                }
                Rule::Begemphword { name, dots } => {
                    builder
                        .emphasis_indicator
                        .begemphword(name, &dots.to_string(), rule);
                    if direction == Direction::Backward {
                        builder.insert_backward_emphasis_indicator(
                            "begemphword",
                            &dots.to_string(),
                            rule,
                            ctx,
                            &letter_dots,
                        );
                    }
                }
                Rule::Endemphword { name, dots } => {
                    builder
                        .emphasis_indicator
                        .endemphword(name, &dots.to_string(), rule);
                    if direction == Direction::Backward {
                        builder.insert_backward_emphasis_indicator(
                            "endemphword",
                            &dots.to_string(),
                            rule,
                            ctx,
                            &letter_dots,
                        );
                    }
                }
                Rule::Begemphphrase { name, dots } => {
                    builder
                        .emphasis_indicator
                        .begemphphrase(name, &dots.to_string(), rule);
                    if direction == Direction::Backward {
                        builder.insert_backward_emphasis_indicator(
                            "begemphphrase",
                            &dots.to_string(),
                            rule,
                            ctx,
                            &letter_dots,
                        );
                    }
                }
                Rule::Endemphphrase {
                    name,
                    dots,
                    position,
                } => {
                    builder.emphasis_indicator.endemphphrase(
                        name,
                        &dots.to_string(),
                        position,
                        rule,
                    );
                    if direction == Direction::Backward {
                        builder.insert_backward_emphasis_indicator(
                            "endemphphrase",
                            &dots.to_string(),
                            rule,
                            ctx,
                            &letter_dots,
                        );
                    }
                }
                Rule::Lenemphphrase { name, number } => {
                    builder
                        .emphasis_indicator
                        .lenemphphrase(name, *number as usize);
                }
                Rule::Begemph { name, dots, .. } => {
                    builder
                        .emphasis_indicator
                        .begemph(name, &dots.to_string(), rule);
                    if direction == Direction::Backward {
                        builder.insert_backward_emphasis_indicator(
                            "begemph",
                            &dots.to_string(),
                            rule,
                            ctx,
                            &letter_dots,
                        );
                    }
                }
                Rule::Endemph { name, dots, .. } => {
                    builder
                        .emphasis_indicator
                        .endemph(name, &dots.to_string(), rule);
                    if direction == Direction::Backward {
                        builder.insert_backward_emphasis_indicator(
                            "endemph",
                            &dots.to_string(),
                            rule,
                            ctx,
                            &letter_dots,
                        );
                    }
                }
                Rule::Emphmodechars { name, chars } => {
                    builder.emphasis_indicator.emphmodechars(name, chars);
                }
                Rule::Noemphchars { name, chars } => {
                    builder.emphasis_indicator.noemphchars(name, chars);
                }
                Rule::Letsign { dots } => {
                    builder
                        .lettersign_indicator
                        .letsign(&dots.to_string(), rule);
                    builder
                        .contraction_signs
                        .letsign(&dots.to_string(), rule);
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "letsign",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_letsign(&dots.to_string(), rule);
                        builder
                            .backward_nocontract_constrainer
                            .indicator_not_after_letter(&dots.to_string());
                    }
                }
                Rule::Multind { dots, names, .. } => {
                    // Back-translation only: `dots` is several indicators in a row
                    // (`multind 56-6 letsign capsletter`). Each indicator's own
                    // backward guard would reject it here -- letsign wants a letter
                    // next, not the capital sign -- so the whole sequence is consumed
                    // as one unit and each named indicator's effect is keyed on it.
                    let dots = dots.to_string();
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "multind",
                            &dots,
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator(&dots, rule);
                        for name in names {
                            match name.as_str() {
                                "letsign" | "nocontractsign" | "nonumsign" => {
                                    builder.backward_nocontract_constrainer.indicator(&dots)
                                }
                                "numsign" => {
                                    builder.backward_numeric_constrainer.multind_numsign(&dots)
                                }
                                "begcapsphrase" => builder.backward_caps_passage.begin(&dots),
                                // endcapsword etc.: consuming the cells is the
                                // whole effect, the constrainers already end a
                                // caps word at the first non-letter cell.
                                _ => (),
                            }
                        }
                    }
                }
                Rule::Noletsign { chars } => {
                    builder.lettersign_indicator.noletsign(chars);
                }
                Rule::Noletsignafter { chars } => {
                    builder.lettersign_indicator.noletsignafter(chars);
                }
                Rule::Noletsignbefore { chars } => {
                    builder.lettersign_indicator.noletsignbefore(chars);
                }
                // The replacement is text, translated by the character definitions; without
                // one the characters are dropped. Forward only, like liblouis.
                Rule::Replace { chars, replacement } => {
                    if direction == Direction::Forward {
                        let dots = match replacement {
                            Some(replacement) => ctx
                                .character_definitions()
                                .braille_to_unicode(&Braille::Implicit, replacement).map_err(|e| e.at(rule))?,
                            None => String::new(),
                        };
                        builder.get_trie_mut(rule).insert(
                            chars,
                            &dots,
                            None,
                            None,
                            direction,
                            ClassConstraints::default(),
                            TranslationStage::Main,
                            rule,
                        );
                    }
                }
                // Treat a contraction rule similarly to a word rule, but forward only
                Rule::Contraction { chars } => {
                    if direction == Direction::Forward {
                        let dots = ctx
                            .character_definitions()
                            .braille_to_unicode(&Braille::Implicit, chars).map_err(|e| e.at(rule))?;
                        builder.get_trie_mut(rule).insert(
                            chars,
                            &dots,
                            Some(stands_alone_before.clone()),
                            Some(stands_alone_after.clone()),
                            direction,
                            ClassConstraints::default(),
                            TranslationStage::Main,
                            rule,
                        );
                    }
                }
                Rule::Nocontractsign { dots, .. } => {
                    builder
                        .contraction_signs
                        .nocontractsign(&dots.to_string(), rule);
                    builder
                        .numeric_constrainer
                        .nocontractsign(&dots.to_string());
                    if direction == Direction::Backward
                        && PrimaryTableBuilder::backward_indicator_dots_available(
                            "nocontractsign",
                            &dots.to_string(),
                            &letter_dots,
                        )
                    {
                        builder.insert_backward_indicator_before_letter(&dots.to_string(), rule);
                        builder
                            .backward_nocontract_constrainer
                            .indicator(&dots.to_string());
                    }
                }
                Rule::Base {
                    name,
                    derived,
                    base,
                } => {
                    builder.mode_indicator.base(*derived, *base);
                    if name == "uppercase" {
                        builder.trie.lowercase(*derived, *base);
                        builder.nocross_trie.lowercase(*derived, *base);
                    }
                    if let Some(translation) = ctx.character_definitions().get(base).cloned() {
                        // Backward, as in liblouis, the derived character has no dots of
                        // its own: the dots give the base, which a capital sign uppercases.
                        match direction {
                            Direction::Forward if defined_characters.contains(derived) => {}
                            Direction::Forward => builder.insert_character(
                                *derived,
                                &translation,
                                direction,
                                rule,
                            ),
                            // a character's first `base` rule wins, as in liblouis
                            Direction::Backward
                                if name == "uppercase"
                                    && !builder.uppercase_letters.values().any(|d| d == derived) =>
                            {
                                builder.uppercase_letters.entry(*base).or_insert(*derived);
                            }
                            Direction::Backward => {}
                        }
                    }
                    // no definition of the base character for this direction (`noback`, `nofor`), so
                    // nothing to derive; `TranslationPipeline::compile` rejects one with none at all
                }
                Rule::Comp6 { character, dots } => {
                    let character = character.to_string();
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, &character).map_err(|e| e.at(rule))?;
                    builder.comp6_trie.insert(
                        &character,
                        &dots,
                        None,
                        None,
                        direction,
                        ClassConstraints::default(),
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Repeated { chars, dots, .. } => {
                    // Like `always`; `trace` then swallows the copies of `chars`
                    // that follow. liblouis skips the single-cell backward rule
                    // as too ambiguous (`repeated \s 0` would turn every blank
                    // cell into a space).
                    let dots = dots.to_string();
                    if direction == Direction::Forward || dots.chars().count() > 1 {
                        builder.get_trie_mut(rule).insert(
                            chars,
                            &dots,
                            None,
                            None,
                            direction,
                            ClassConstraints::default(),
                            TranslationStage::Main,
                            rule,
                        );
                    }
                }
                Rule::Always {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        None,
                        None,
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    );
                }
                // A syllable is an unconditional substitution, like `always`, and other rules
                // can't run into it (see `PrimaryTable::crosses_type`).
                Rule::Syllable { chars, dots } => {
                    builder.type_constrainer.syllable(chars);
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        None,
                        None,
                        direction,
                        ClassConstraints::default(),
                        TranslationStage::Main,
                        rule,
                    );
                }
                // backward, the indicators are consumed, as liblouis does; the text between
                // them is still read with the table's rules
                Rule::Begcomp { dots, .. } => match direction {
                    Direction::Forward => builder
                        .computer_braille_indicator
                        .begcomp(&dots.to_string(), rule),
                    Direction::Backward => builder.insert_backward_indicator(&dots.to_string(), rule),
                },
                Rule::Endcomp { dots, .. } => match direction {
                    Direction::Forward => builder
                        .computer_braille_indicator
                        .endcomp(&dots.to_string(), rule),
                    Direction::Backward => builder.insert_backward_indicator(&dots.to_string(), rule),
                },
                Rule::Capsnocont {} => builder.capsnocont_constrainer.mark_present(),
                Rule::Nocont { chars } => {
                    // Forward only, like liblouis: no dots to back-translate from.
                    builder.nocont_constrainer.nocont(chars);
                }
                // literal is a deprecated synonym of compbrl
                Rule::Compbrl { chars, .. } | Rule::Literal { chars } => {
                    builder.compbrl_triggers.push(chars.clone());
                }
                Rule::Largesign { chars, dots } => {
                    builder.largesigns = true;
                    builder.lettersign_indicator.single_letter_word(chars);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots.to_string(),
                        None,
                        None,
                        direction,
                        ClassConstraints::default(),
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Word {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    builder.lettersign_indicator.single_letter_word(chars);
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(stands_alone_before.clone()),
                        Some(stands_alone_after.clone()),
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Begword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(vec![
                            CharacterClass::Space,
                            CharacterClass::Punctuation,
                        ])),
                        Some(Self::word_continues(direction)),
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    )
                }
                Rule::Midword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    if direction == Direction::Backward {
                        builder.backward_numeric_constrainer.after_letter(&dots);
                    }
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(vec![CharacterClass::Letter])),
                        Some(Self::word_continues(direction)),
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    )
                }
                Rule::Partword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    // partword fires when preceded OR followed by a letter (i.e. not standalone).
                    // Two insertions cover all non-standalone positions:
                    // 1. preceded by word char (midword + endword)
                    // 2. at word-start followed by word char (begword)
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(vec![CharacterClass::Letter])),
                        None,
                        direction,
                        class_constraints.clone(),
                        TranslationStage::Main,
                        rule,
                    );
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        None,
                        Some(Self::word_continues(direction)),
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Midendword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    if direction == Direction::Backward {
                        builder.backward_numeric_constrainer.after_letter(&dots);
                    }
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    // backward, liblouis checks nothing after a midendword
                    let after = match direction {
                        Direction::Forward => Some(Transition::End(vec![
                            CharacterClass::Letter,
                            CharacterClass::Space,
                            CharacterClass::Punctuation,
                        ])),
                        Direction::Backward => None,
                    };
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(vec![CharacterClass::Letter])),
                        after,
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Endword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    if direction == Direction::Backward {
                        builder.backward_numeric_constrainer.after_letter(&dots);
                    }
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(vec![CharacterClass::Letter])),
                        Some(Self::word_end(direction)),
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Prfword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    // a prfword is basically syntactic sugar for a word rule combined with an
                    // endword rule. So just make the two appropriate insertions in the trie
                    let after = match direction {
                        Direction::Forward => Transition::End(Self::word_delimiters()),
                        Direction::Backward => Self::word_end(direction),
                    };
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(Self::word_delimiters())),
                        Some(after.clone()),
                        direction,
                        class_constraints.clone(),
                        TranslationStage::Main,
                        rule,
                    );
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(vec![CharacterClass::Letter])),
                        Some(after),
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Sufword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    // forward, a sufword is basically syntactic sugar for a word rule combined
                    // with a begword rule; backward, liblouis checks nothing after it
                    let afters = match direction {
                        Direction::Forward => vec![
                            Some(Transition::End(Self::word_delimiters())),
                            Some(Transition::End(vec![CharacterClass::Letter])),
                        ],
                        Direction::Backward => vec![None],
                    };
                    for after in afters {
                        builder.get_trie_mut(rule).insert(
                            chars,
                            &dots,
                            Some(Transition::Start(Self::word_delimiters())),
                            after,
                            direction,
                            class_constraints.clone(),
                            TranslationStage::Main,
                            rule,
                        );
                    }
                }
                Rule::Begmidword {
                    chars,
                    dots,
                    with_classes,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    let class_constraints = Self::resolve_class_constraints(ctx, with_classes);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        Some(Transition::Start(vec![
                            CharacterClass::Letter,
                            CharacterClass::Space,
                            CharacterClass::Punctuation,
                        ])),
                        Some(Self::word_continues(direction)),
                        direction,
                        class_constraints,
                        TranslationStage::Main,
                        rule,
                    );
                }
                // whitespace on both sides, no punctuation, see the liblouis manual
                Rule::Lowword { chars, dots, .. } => builder.get_trie_mut(rule).insert(
                    chars,
                    &dots.to_string(),
                    Some(Transition::Start(vec![CharacterClass::Space])),
                    Some(Transition::End(vec![CharacterClass::Space])),
                    direction,
                    ClassConstraints::default(),
                    TranslationStage::Main,
                    rule,
                ),
                Rule::Begnum { chars, dots, .. } => builder.get_trie_mut(rule).insert(
                    chars,
                    &dots.to_string(),
                    Some(Transition::Start(vec![
                        CharacterClass::Space,
                        CharacterClass::Punctuation,
                    ])),
                    // backward, liblouis asks for a litdigit or sign cell, such as the
                    // numsign in German ⠬⠼⠙, "§ 4". With braille-patterns.cti every cell
                    // is a sign, see liblouis/liblouis#2226.
                    Some(Transition::End(match direction {
                        Direction::Forward => vec![CharacterClass::Digit],
                        Direction::Backward => {
                            vec![CharacterClass::Litdigit, CharacterClass::Sign]
                        }
                    })),
                    direction,
                    ClassConstraints::default(),
                    TranslationStage::Main,
                    rule,
                ),
                // Not a character definition: like liblouis, only before a digit (forward)
                Rule::Decpoint {
                    character, dots, ..
                } => {
                    // A decimal point extends the numeric run: digits that follow it
                    // must not get a second numsign.
                    let s = character.to_string();
                    builder.numeric_indicator.midnum(&s);
                    match direction {
                        Direction::Forward => builder.get_trie_mut(rule).insert(
                            &s,
                            &dots.to_string(),
                            None,
                            Some(Transition::End(vec![CharacterClass::Digit])),
                            direction,
                            ClassConstraints::default(),
                            TranslationStage::Main,
                            rule,
                        ),
                        // backward, before a digit or litdigit cell, as in liblouis
                        Direction::Backward => builder.get_trie_mut(rule).insert(
                            &s,
                            &dots.to_string(),
                            None,
                            Some(Transition::End(vec![
                                CharacterClass::Digit,
                                CharacterClass::Litdigit,
                            ])),
                            direction,
                            ClassConstraints::default(),
                            TranslationStage::Main,
                            rule,
                        ),
                    }
                }
                Rule::Midnum { chars, dots, .. } => {
                    builder.numeric_indicator.midnum(chars);
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots.to_string(),
                        Some(Transition::Start(vec![CharacterClass::Digit])),
                        // backward, a litdigit cell follows, as in liblouis: a number in
                        // literary braille goes on in those, not in the digit cells
                        Some(Transition::End(vec![match direction {
                            Direction::Forward => CharacterClass::Digit,
                            Direction::Backward => CharacterClass::Litdigit,
                        }])),
                        direction,
                        ClassConstraints::default(),
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Endnum { chars, dots, .. } => {
                    if direction == Direction::Forward {
                        builder.endnum_letter_sign = Some(EndnumLetterSign);
                    }
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    if direction == Direction::Backward {
                        builder.backward_numeric_constrainer.endnum(&dots);
                    }
                    builder.get_trie_mut(rule).insert(
                        chars,
                        &dots,
                        // backward, whether a number comes before and goes on after is
                        // the backward numeric constrainer's call (`PreferDigit`, checked
                        // in `trace`)
                        (direction == Direction::Forward)
                            .then(|| Transition::Start(vec![CharacterClass::Digit])),
                        None,
                        direction,
                        ClassConstraints::default(),
                        TranslationStage::Main,
                        rule,
                    );
                }
                Rule::Prepunc { chars, dots, .. } | Rule::Postpunc { chars, dots, .. } => {
                    let outranked = direction == Direction::Backward
                        && always_cells.contains(&dots.to_string());
                    // are all the characters punctuation?
                    if !outranked
                        && chars.chars().all(|c| {
                            ctx.character_classes
                                .get(&CharacterClass::Punctuation)
                                .is_some_and(|class| class.contains(&c))
                        })
                    {
                        // Forward, eligibility isn't a fixed-position lookaround (see
                        // `PunctuationConstrainer`), so the trie itself imposes no boundary;
                        // `trace()` gates it. Backward, a word must begin before a `prepunc`
                        // and end after a `postpunc`.
                        builder.punctuation_constrainer.mark_present();
                        let (before, after) = match (direction, &rule.rule) {
                            (Direction::Forward, _) => (None, None),
                            (Direction::Backward, Rule::Prepunc { .. }) => {
                                (Some(Transition::BegWord), None)
                            }
                            (Direction::Backward, _) => (None, Some(Transition::EndWord)),
                        };
                        builder.get_trie_mut(rule).insert(
                            chars,
                            &dots.to_string(),
                            before,
                            after,
                            direction,
                            ClassConstraints::default(),
                            TranslationStage::Main,
                            rule,
                        );
                    }
                }
                // Forward only, like liblouis. Fires only after a repetition of the word that
                // follows, a comparison the trie can't express: `trace()` gates it and
                // swallows the repetitions. A letter on either side of the separator holds for
                // both opcodes and keeps them apart from each other and from a plain rule
                // on the separator.
                Rule::Repword { separator, dots }
                | Rule::Rependword {
                    separator,
                    other: dots,
                    ..
                } => {
                    if direction == Direction::Forward {
                        builder.repword_constrainer.separator(*separator);
                        let (before, after) = match rule.rule {
                            Rule::Repword { .. } => {
                                (None, Some(Transition::End(vec![CharacterClass::Letter])))
                            }
                            _ => (Some(Transition::Start(vec![CharacterClass::Letter])), None),
                        };
                        builder.get_trie_mut(rule).insert(
                            &separator.to_string(),
                            &dots.to_string(),
                            before,
                            after,
                            direction,
                            ClassConstraints::default(),
                            TranslationStage::Main,
                            rule,
                        );
                    }
                }
                Rule::Joinnum { chars, dots, .. } | Rule::Joinword { chars, dots, .. } => {
                    match direction {
                        Direction::Forward => {
                            // Fires only when whitespace and then a digit (`joinnum`) or a
                            // letter (`joinword`) follow, a scan the trie can't express:
                            // `trace()` gates it and swallows the whitespace. The word end
                            // that whitespace implies is in the trie all the same, so it
                            // weighs as much as a `word` rule for the same characters and
                            // the one defined first wins, as in liblouis.
                            builder.join_constrainer.mark_present();
                            builder.get_trie_mut(rule).insert(
                                chars,
                                &dots.to_string(),
                                Some(Transition::Start(vec![
                                    CharacterClass::Space,
                                    CharacterClass::Punctuation,
                                ])),
                                Some(Self::word_end(direction)),
                                direction,
                                ClassConstraints::default(),
                                TranslationStage::Main,
                                rule,
                            );
                        }
                        Direction::Backward => {
                            // The output puts back the space that forward translation
                            // swallowed, as liblouis's insertSpace does. As in liblouis,
                            // after a space or punctuation, as Hungarian `joinword a 2`
                            // after the comma in ⠃⠂⠂⠅, and only when no space follows:
                            // "to" joins "com" in en-us-g2's ⠖⠤⠑, though ⠤ is also a
                            // hyphen.
                            builder.get_trie_mut(rule).insert(
                                &format!("{chars} "),
                                &dots.to_string(),
                                Some(Transition::Start(vec![
                                    CharacterClass::Space,
                                    CharacterClass::Punctuation,
                                ])),
                                Some(Transition::NotEnd(vec![CharacterClass::Space])),
                                direction,
                                ClassConstraints::default(),
                                TranslationStage::Main,
                                rule,
                            );
                        }
                    }
                }
                Rule::Match {
                    pre,
                    chars,
                    post,
                    dots,
                    ..
                } => {
                    let dots = ctx
                        .character_definitions()
                        .braille_to_unicode(dots, chars).map_err(|e| e.at(rule))?;
                    builder.match_patterns.insert(
                        pre,
                        chars,
                        post,
                        &dots,
                        rule,
                        ctx.character_classes(),
                    );
                }
                Rule::Context { test, action, .. } => {
                    // Forward, `*` translates the characters between `[` and `]` by their
                    // character definitions
                    let capture_target = match direction {
                        Direction::Forward => TranslationTarget::TranslateCapture,
                        Direction::Backward => TranslationTarget::Capture,
                    };
                    builder.context_patterns.insert(
                        test,
                        action,
                        rule,
                        TranslationStage::Main,
                        ctx,
                        &capture_target,
                        direction,
                    )?;
                }
                Rule::IncludeHyphenation { table, .. } => {
                    builder.hyphenation_constrainer.hyphenator(table.clone());
                }
                // compiled into the multipass and display stages
                Rule::Correct { .. }
                | Rule::Pass2 { .. }
                | Rule::Pass3 { .. }
                | Rule::Pass4 { .. }
                | Rule::Display { .. } => (),
                // collected into the table context (see `TableContext::compile`)
                Rule::Attribute { .. }
                // read into the `StandingAloneScanner` before this loop
                | Rule::Seqafterpattern { .. }
                | Rule::Seqafterchars { .. }
                | Rule::Seqbeforechars { .. }
                | Rule::Seqdelimiter { .. }
                | Rule::Swapcc { .. }
                | Rule::Swapcd { .. }
                | Rule::Swapdd { .. } => (),
                // expanded by the parser
                Rule::Include { .. } => (),
                // a no-op in liblouis too: compiled, but its only use in pattern.c is
                // commented out
                Rule::Seqafterexpression { .. } => (),
                // FIXME: not implemented yet, see TODO.org
                Rule::Class { .. }
                | Rule::Exactdots { .. }
                | Rule::Grouping { .. } => (),
            }
        }
        let classes = ctx.character_classes();
        let digits = classes.get(&CharacterClass::Digit).unwrap_or_default();
        let litdigits = classes.get(&CharacterClass::Litdigit).unwrap_or_default();
        // like liblouis, both `digit` and `litdigit` characters start a number
        let numeric_chars = &digits | &litdigits;
        // but a number sign goes only before a `digit`, unless the table uses numeric
        // mode (liblouis's `insertNumberSign` against `checkNumericMode`): Bengali defines
        // its digits only as `litdigit`, and writes them without one
        let uses_numeric_mode = rules.iter().any(|r| {
            matches!(
                r.rule,
                Rule::Numericmodechars { .. }
                    | Rule::Midendnumericmodechars { .. }
                    | Rule::Numericnocontchars { .. }
            )
        });
        builder
            .numeric_indicator
            .numeric_characters(if uses_numeric_mode {
                numeric_chars.clone()
            } else {
                digits.clone()
            });
        builder
            .numeric_constrainer
            .numeric_characters(numeric_chars);
        let classes = ctx.character_classes();
        builder.numeric_constrainer.word_ends(
            &classes.get(&CharacterClass::Space).unwrap_or_default()
                | &classes
                    .get(&CharacterClass::Seqdelimiter)
                    .unwrap_or_default(),
        );
        builder.uppercase_indicator.uppercase_characters(
            ctx.character_classes()
                .get(&CharacterClass::Uppercase)
                .unwrap_or_default(),
        );
        builder.uppercase_indicator.letter_characters(
            ctx.character_classes()
                .get(&CharacterClass::Letter)
                .unwrap_or_default(),
        );
        builder.hyphenation_constrainer.letter_characters(
            ctx.character_classes()
                .get(&CharacterClass::Letter)
                .unwrap_or_default(),
        );
        let letter_chars = ctx
            .character_classes()
            .get(&CharacterClass::Letter)
            .unwrap_or_default();
        builder
            .punctuation_constrainer
            .letter_characters(letter_chars.clone());
        builder.punctuation_constrainer.letter_or_digit_characters(
            letter_chars
                .union(
                    &ctx.character_classes()
                        .get(&CharacterClass::Digit)
                        .unwrap_or_default(),
                )
                .copied()
                .collect(),
        );
        builder
            .repword_constrainer
            .letter_characters(letter_chars.clone());
        // like liblouis's onlyLettersAhead, letters and literary digits but no digits
        let litdigit_chars = ctx
            .character_classes()
            .get(&CharacterClass::Litdigit)
            .unwrap_or_default();
        builder
            .join_constrainer
            .letter_characters(&letter_chars | &litdigit_chars);
        builder.join_constrainer.digit_characters(
            ctx.character_classes()
                .get(&CharacterClass::Digit)
                .unwrap_or_default(),
        );
        builder.capsnocont_constrainer.uppercase_characters(
            ctx.character_classes()
                .get(&CharacterClass::Uppercase)
                .unwrap_or_default(),
        );
        builder.capsnocont_constrainer.space_characters(
            ctx.character_classes()
                .get(&CharacterClass::Space)
                .unwrap_or_default(),
        );
        builder.nocont_constrainer.space_characters(
            ctx.character_classes()
                .get(&CharacterClass::Space)
                .unwrap_or_default(),
        );
        builder.join_constrainer.space_characters(
            ctx.character_classes()
                .get(&CharacterClass::Space)
                .unwrap_or_default(),
        );
        builder.punctuation_constrainer.space_characters(
            ctx.character_classes()
                .get(&CharacterClass::Space)
                .unwrap_or_default(),
        );
        if direction == Direction::Backward {
            let mut letter_cells = ctx
                .dots_classes()
                .get(&CharacterClass::Letter)
                .unwrap_or_default();
            // Multi-letter `always` rules (e.g. Hungarian "sz"/"cs" digraphs) define
            // their own dots but aren't registered in the Letter dots class; a
            // begcapsword span must still continue across them.
            for rule in rules {
                if let Rule::Always { chars, dots, .. } = &rule.rule
                    && chars.chars().all(|c| c.is_alphabetic())
                {
                    letter_cells.extend(dots.to_string().chars());
                }
            }
            // a numsign can be the inner part of a longer rule, see
            // `BackwardNumericConstrainer::covered`
            for rule in rules {
                match &rule.rule {
                    Rule::Always { chars, dots, .. }
                    | Rule::Word { chars, dots, .. }
                    | Rule::Sufword { chars, dots, .. }
                    | Rule::Prfword { chars, dots, .. }
                    | Rule::Begword { chars, dots, .. }
                    | Rule::Begmidword { chars, dots, .. }
                    | Rule::Midword { chars, dots, .. }
                    | Rule::Midendword { chars, dots, .. }
                    | Rule::Endword { chars, dots, .. }
                    | Rule::Partword { chars, dots, .. } => {
                        let dots = ctx
                            .character_definitions()
                            .braille_to_unicode(dots, chars)
                            .map_err(|e| e.at(rule))?;
                        builder.backward_numeric_constrainer.rule_dots(&dots);
                        let mut cells = dots.chars();
                        if let (Some(cell), None) = (cells.next(), cells.next())
                            && chars.chars().last().is_some_and(char::is_alphabetic)
                            && matches!(
                                rule.rule,
                                Rule::Always { .. }
                                    | Rule::Partword { .. }
                                    | Rule::Begmidword { .. }
                                    | Rule::Midword { .. }
                                    | Rule::Midendword { .. }
                                    | Rule::Endword { .. }
                            )
                        {
                            builder.backward_numeric_constrainer.inner_letter(cell);
                        }
                    }
                    Rule::Context { test, .. } => {
                        if let Some(dots) = test.literal_text() {
                            builder.backward_numeric_constrainer.rule_dots(&dots);
                        }
                    }
                    // as Dutch `sign # 5-3456`
                    Rule::Punctuation {
                        character, dots, ..
                    }
                    | Rule::Sign {
                        character, dots, ..
                    }
                    | Rule::Math {
                        character, dots, ..
                    } => {
                        builder
                            .backward_numeric_constrainer
                            .rule_dots(&dots.to_string());
                        if dots.len() > 1 && !character.is_alphabetic() {
                            builder
                                .backward_numeric_constrainer
                                .sign_dots(&dots.to_string());
                        }
                    }
                    _ => (),
                }
            }
            // a rule can take a letsign's or nocontractsign's dots as its own, see
            // `BackwardNoContractConstrainer::claiming_dots`
            for rule in rules {
                match &rule.rule {
                    // an `always` rule, where the word-family rules would only be kept off
                    // the letters after the indicator
                    Rule::Always { chars, dots, .. } => {
                        let dots = ctx
                            .character_definitions()
                            .braille_to_unicode(dots, chars)
                            .map_err(|e| e.at(rule))?;
                        builder.backward_nocontract_constrainer.rule_dots(&dots);
                    }
                    // a rule inside a word after a letter, as UEB's ⠰⠎ for "ness"
                    Rule::Begmidword { chars, dots, .. }
                    | Rule::Midword { chars, dots, .. }
                    | Rule::Midendword { chars, dots, .. }
                    | Rule::Endword { chars, dots, .. }
                    | Rule::Partword { chars, dots, .. } => {
                        let dots = ctx
                            .character_definitions()
                            .braille_to_unicode(dots, chars)
                            .map_err(|e| e.at(rule))?;
                        builder
                            .backward_nocontract_constrainer
                            .inword_rule_dots(&dots);
                    }
                    // punctuation, as Danish `prepunc ! 56-235`
                    Rule::Prepunc { dots, .. } | Rule::Postpunc { dots, .. } => {
                        builder
                            .backward_nocontract_constrainer
                            .rule_dots(&dots.to_string());
                    }
                    _ => (),
                }
            }
            builder.backward_numeric_constrainer.letter_cells(
                ctx.dots_classes()
                    .get(&CharacterClass::Letter)
                    .unwrap_or_default(),
            );
            builder
                .backward_nocontract_constrainer
                .letter_cells(letter_cells.clone());
            // the cells that come back as a letter: Norwegian ⠌ is in the letter class by
            // `noback lowercase ï 34`, but back-translates to "/"
            builder
                .backward_nocontract_constrainer
                .cells_read_as_letters(
                    letter_cells
                        .iter()
                        .filter(|cell| {
                            ctx.character_definitions()
                                .character(&cell.to_string())
                                .is_some_and(|c| {
                                    ctx.character_classes
                                        .get(&CharacterClass::Letter)
                                        .is_some_and(|letters| letters.contains(&c))
                                })
                        })
                        .copied()
                        .collect(),
                );
            // a character of several cells can start with an indicator's dots, as Danish
            // "é" does with ⠰⠿, and takes them as its own
            for dots in ctx.character_definitions().dots() {
                builder.backward_nocontract_constrainer.rule_dots(dots);
            }
            builder.backward_nocontract_constrainer.space_cells(
                ctx.dots_classes()
                    .get(&CharacterClass::Space)
                    .unwrap_or_default(),
            );
            // A `digit` cell that is also a letter reads as the letter, which a table
            // defines first, so only a `litdigit` makes it a digit inside a number.
            let mut digit_cells: HashSet<char> = ctx
                .dots_classes()
                .get(&CharacterClass::Digit)
                .unwrap_or_default()
                .difference(&letter_cells)
                .copied()
                .collect();
            digit_cells.extend(
                ctx.dots_classes()
                    .get(&CharacterClass::Litdigit)
                    .unwrap_or_default(),
            );
            builder
                .backward_numeric_constrainer
                .digit_cells(digit_cells);
            let numeric_mode_chars: HashSet<char> = rules
                .iter()
                .filter_map(|rule| match &rule.rule {
                    Rule::Numericmodechars { chars } | Rule::Midendnumericmodechars { chars } => {
                        Some(chars)
                    }
                    _ => None,
                })
                .flat_map(|chars| chars.chars())
                .collect();
            // A `decpoint` or `midnum` can give its character a cell of its own, as
            // `decpoint . 3` does in it-it-comp6.utb, where "." is otherwise 256.
            let decpoint_dots: HashSet<String> = rules
                .iter()
                .filter_map(|rule| match &rule.rule {
                    Rule::Decpoint {
                        character, dots, ..
                    } if numeric_mode_chars.contains(character) => Some(dots.to_string()),
                    Rule::Midnum { chars, dots, .. }
                        if chars.chars().count() == 1
                            && chars.chars().all(|c| numeric_mode_chars.contains(&c)) =>
                    {
                        Some(dots.to_string())
                    }
                    _ => None,
                })
                .collect();
            // Cells continue a number only if they come back as a numeric mode character:
            // Swedish lists the no-break space, but its blank cell is a space, defined first.
            let char_dots: HashSet<String> = numeric_mode_chars
                .iter()
                .filter_map(|c| ctx.character_definitions().get(c))
                .filter(|dots| {
                    ctx.character_definitions()
                        .character(dots)
                        .is_some_and(|c| numeric_mode_chars.contains(&c))
                })
                .map(|dots| dots.to_string())
                .collect();
            builder
                .backward_numeric_constrainer
                .numeric_mode_dots(&char_dots | &decpoint_dots);
        }
        Ok(builder.build(direction, ctx))
    }

    pub fn translate(&self, input: &str) -> String {
        self.trace(input, &TranslationOptions::default())
            .iter()
            .map(|t| t.output())
            .collect()
    }

    pub fn translate_with_options(&self, input: &str, options: &TranslationOptions) -> String {
        self.trace(input, options)
            .iter()
            .map(|t| t.output())
            .collect()
    }

    fn translation_candidates(
        &self,
        input: &str,
        preceding: &str,
        partial: bool,
    ) -> Vec<ResolvedTranslation> {
        self.trie
            .find_translations_partial(input, preceding, partial)
    }

    /// A nocross candidate is valid only if it doesn't cross an internal
    /// hyphenation break of the word it's part of, mirroring liblouis's
    /// `syllableBreak`. `char_pos` is the candidate's starting position in
    /// the whole input, needed to look up the precomputed breaks.
    fn nocross_candidates(
        &self,
        input: &str,
        preceding: &str,
        char_pos: usize,
        constraints: &PositionConstraints,
        partial: bool,
    ) -> Vec<ResolvedTranslation> {
        self.nocross_trie
            .find_translations_partial(input, preceding, partial)
            .into_iter()
            .filter(|t| {
                !(char_pos..char_pos + t.length().saturating_sub(1))
                    .any(|pos| constraints.hyphenation_break_at(pos))
                    && !Self::crosses_type(t, char_pos, constraints)
            })
            .collect()
    }

    /// Whether `t`, starting at `char_pos`, would take a character with a type its first
    /// character hasn't: a syllable, an emphasis span or a run of capitals starting after
    /// it ([`Constraint::TypeStart`]), unless the first character is a capital; or a change
    /// of case after its second character ([`Constraint::CaseChange`]). liblouis doesn't
    /// allow either (`validMatch`). `context` rules are tested their own way.
    ///
    /// [`Constraint::TypeStart`]: crate::translator::position_constraints::Constraint::TypeStart
    /// [`Constraint::CaseChange`]: crate::translator::position_constraints::Constraint::CaseChange
    fn crosses_type(
        t: &ResolvedTranslation,
        char_pos: usize,
        constraints: &PositionConstraints,
    ) -> bool {
        !matches!(t.rule(), Some(Rule::Context { .. }))
            && (!constraints.capital_at(char_pos)
                && (char_pos + 1..char_pos + t.length()).any(|pos| constraints.type_start_at(pos))
                // from the third character on, not even a rule starting on a capital
                || (char_pos + 2..char_pos + t.length()).any(|pos| constraints.case_change_at(pos)))
    }

    /// Whether `t`, an `always`, `word`, `match` or `syllable` rule starting at `char_pos`,
    /// would take a character an emphasis, capitals or mode indicator goes before. liblouis
    /// doesn't use these rules across such a change (`checkEmphasisChange`), so that
    /// "word" with only "wo" in italics, or "THe", is spelled out and gets its indicators.
    /// The other rules aren't checked, as in liblouis.
    fn crosses_emphasis_change(
        t: &ResolvedTranslation,
        char_pos: usize,
        indications: &PrecomputedIndications,
    ) -> bool {
        matches!(
            t.rule(),
            Some(
                Rule::Always { .. }
                    | Rule::Word { .. }
                    | Rule::Match { .. }
                    | Rule::Syllable { .. }
            )
        ) && indications.emphasis_in(char_pos + 1..char_pos + t.length())
    }

    /// Whether `t`, a rule marked `empmatchbefore` or `empmatchafter` starting at
    /// `char_pos`, has an emphasis, capitals or mode indicator right before or right after
    /// it, where it mustn't apply: `en-ueb-g2`'s "ff" groupsign isn't used in "DiffEq's",
    /// as the capital indicator for "E" follows it.
    fn meets_emphasis_change(
        t: &ResolvedTranslation,
        char_pos: usize,
        indications: &PrecomputedIndications,
    ) -> bool {
        let Some(Rule::Match {
            matches: Some(matches),
            ..
        }) = t.rule()
        else {
            return false;
        };
        let end = char_pos + t.length();
        (matches.contains(&WithMatch::Before) && indications.emphasis_in(char_pos..char_pos + 1))
            || (matches.contains(&WithMatch::After) && indications.emphasis_in(end..end + 1))
    }

    /// Whether `t`, starting at `char_pos`, neither runs into an emphasis span or a run of
    /// capitals ([`Self::crosses_emphasis_change`]) nor, forward, meets an indicator it
    /// mustn't ([`Self::meets_emphasis_change`]). This holds for `nocross` rules too.
    fn respects_emphasis(
        &self,
        t: &ResolvedTranslation,
        char_pos: usize,
        indications: &PrecomputedIndications,
    ) -> bool {
        !Self::crosses_emphasis_change(t, char_pos, indications)
            && !(self.direction == Direction::Forward
                && Self::meets_emphasis_change(t, char_pos, indications))
    }

    fn context_candidates(
        &self,
        input: &str,
        preceding: &str,
        env: &Environment,
        at_start: bool,
    ) -> Vec<ResolvedTranslation> {
        self.context_patterns
            .find(input, preceding, env, at_start, &self.fallback_definitions)
    }

    pub fn trace(&self, input: &str, options: &TranslationOptions) -> Vec<ResolvedTranslation> {
        // back-translating input that may end in the middle of a word (`partialTrans`)
        let partial = self.direction == Direction::Backward
            && options.modes().contains(TranslationMode::PartialTrans);
        let mut translations: Vec<ResolvedTranslation> = Vec::new();

        let mut env = Environment::new();
        let mut chars = input.chars();
        // backward, the output produced so far, kept up to date with `translations`
        let mut output = String::new();
        let mut output_from = 0;
        let mut seen: HashSet<TranslationSubset> = HashSet::default();
        let mut char_pos: usize = 0;
        // A zero-length candidate (e.g. a zero-width `context`/`match` action) re-enters
        // the loop at the same char_pos without advancing, so indications must only be
        // emitted the first time a given position is visited, not on every re-entry, and
        // the zero-length rules applied (`seen`) are forgotten only on moving on.
        let mut last_pos: Option<usize> = None;
        // A `match` rule's `pre` is a look-behind, run over the input before the cursor
        // read backwards: the end of this, see `MatchPatterns::find`.
        let reversed: String = input.chars().rev().collect();

        // the caller's emphasis, and the words a `compbrl` string puts in computer braille
        let spans = match &self.compbrl_words {
            Some(words) => words.spans(input, options.emphasis().spans()),
            None => options.emphasis().spans().to_vec(),
        };

        let indications = self.indicators.precompute(input, &spans);
        let constraints = self.constrainers.precompute(input, &spans, options);

        loop {
            if last_pos != Some(char_pos) {
                // nor any other indicator in the word at the cursor
                if !constraints.in_cursor_word_at(char_pos) {
                    translations.extend(indications.translations_at(char_pos));
                }
                seen.clear();
                last_pos = Some(char_pos);
            }

            // Backward, the lookbehind reads the output produced so far rather than the
            // preceding braille (liblouis's `back_setBefore`): a cell is ambiguous -- ⠂ is
            // both a comma and "aa" in Afrikaans -- but the output records which reading was
            // chosen.
            let preceding = match self.direction {
                Direction::Forward => &input[..input.len() - chars.as_str().len()],
                Direction::Backward => {
                    output.extend(translations[output_from..].iter().map(|t| t.output()));
                    output_from = translations.len();
                    output.as_str()
                }
            };

            // whether we're about to match starting at the true beginning of the whole input,
            // needed by match/context rules anchored with liblouis' `^`/`` ` `` boundary markers
            let at_start = chars.as_str().len() == input.len();

            // First check for nocross candidates
            let nocross =
                self.nocross_candidates(chars.as_str(), preceding, char_pos, &constraints, partial);
            let nocross_candidate = nocross
                .iter()
                .filter(|t| self.respects_emphasis(t, char_pos, &indications))
                .filter(|t| !(constraints.uncontracted_at(char_pos) && Self::contracts(t)))
                // not in or into the word at the cursor, which is computer braille
                .filter(|t| {
                    !constraints.in_cursor_word_at(char_pos)
                        && !constraints.reaches_into_cursor_word(char_pos, t.length())
                })
                .max_by_key(|t| t.rank(self.direction))
                .cloned();

            // given an input query the trie for matching translations
            let mut candidates = self.translation_candidates(chars.as_str(), preceding, partial);
            // backward there are no hyphenation breaks, and nocross rules compete as plain
            // ones: Danish `nocross always et 346` doesn't beat the earlier `begnum §\s 346`
            if self.direction == Direction::Backward {
                candidates.extend(nocross);
            }
            // nor do rules for whole words apply to a word that may go on
            if partial {
                candidates.retain(|t| {
                    !matches!(t.rule(), Some(Rule::Word { .. } | Rule::Lowword { .. }))
                });
                // a `joinword` puts back the space before the word it joins, which hasn't
                // been typed yet at the end of the input
                let remaining = chars.as_str().chars().count();
                candidates = candidates
                    .into_iter()
                    .map(|t| match t.rule() {
                        Some(Rule::Joinword { .. } | Rule::Joinnum { .. })
                            if t.length() == remaining =>
                        {
                            let output = t.output();
                            t.with_output(output.trim_end_matches(' '))
                        }
                        _ => t,
                    })
                    .collect();
            }

            // then the match patterns, which all match at the cursor: `pre` is checked
            // backwards from it
            let cursor_byte = input.len() - chars.as_str().len();
            let reversed_preceding = &reversed[input.len() - cursor_byte..];
            candidates.extend(self.match_patterns.find(chars.as_str(), reversed_preceding));

            // then search for context patterns, their look-behind checked backwards from the
            // cursor like `pre`. They match at the cursor and consume the text before their
            // brackets too.
            let context_candidates =
                self.context_candidates(chars.as_str(), reversed_preceding, &env, at_start);
            // merge the candidates from the context patters with the candidates from the plain translations
            candidates.extend(context_candidates);

            // Forward, some rules have a condition the trie can't express, so they're
            // inserted without it and gated here, mostly against the constrainers. A
            // rejected candidate is simply dropped, and a plainer rule or the character
            // definition (`character_translations`) takes the position, matching liblouis.
            if self.direction == Direction::Forward {
                candidates.retain(|t| match t.rule() {
                    // a variable-length scan of the input (see `PunctuationConstrainer`).
                    // Backward, the trie gates them by where a word begins and ends.
                    Some(Rule::Prepunc { .. }) => constraints.prepunc_ok_at(char_pos),
                    Some(Rule::Postpunc { .. }) => constraints.postpunc_ok_at(char_pos),
                    // whitespace and then a digit or a letter follow
                    Some(Rule::Joinnum { .. }) => {
                        constraints.space_before_digit_at(char_pos + t.length())
                    }
                    Some(Rule::Joinword { .. }) => {
                        constraints.space_before_letter_at(char_pos + t.length())
                    }
                    // not after a joined word, which liblouis spells a lower word out after
                    Some(Rule::Lowword { .. }) => !Self::follows_joinword(&translations),
                    // a repetition of the word that follows, see ADR-0020
                    Some(Rule::Repword { .. } | Rule::Rependword { .. }) => self
                        .repeated_word(t, char_pos, &translations, &constraints, &indications)
                        .is_some(),
                    _ => true,
                });
            }

            // Backward numeric mode: a cell shared with a letter (common in six-dot
            // literary codes) reads as its digit. liblouis tries no rule of more than
            // one cell at a digit cell inside a number, so a contraction spelled by the
            // digits' letters, such as the shortform ⠁⠃ "about" after ⠼, must not claim
            // them either. Candidates that consume nothing don't compete for the cell
            // and stay.
            if self.direction == Direction::Backward
                && constraints.prefer_digit_at(char_pos)
                && let Some(next_char) = chars.clone().next()
                && let Some(digit_translation) = self.backward_digit_overrides.get(&next_char)
            {
                candidates.retain(|t| t.length() == 0);
                candidates.push(digit_translation.clone());
            }

            // Backward, a `partword` doesn't apply right after a number, and an `endnum`
            // only where a number ends, after a digit and not before one: Russian ⠼⠃⠂⠑
            // is "2,5", Ukrainian ⠼⠃⠚⠃⠙⠆⠞⠁⠅ "2024; так"
            if self.direction == Direction::Backward {
                let after_number = char_pos > 0 && constraints.prefer_digit_at(char_pos - 1);
                candidates.retain(|t| match t.rule() {
                    Some(Rule::Partword { .. }) => !after_number,
                    Some(Rule::Endnum { .. }) => {
                        after_number && !constraints.prefer_digit_at(char_pos + t.length())
                    }
                    _ => true,
                });
            }

            if constraints.uncontracted_at(char_pos) {
                candidates.retain(|t| !Self::contracts(t));
            }

            // a rule can't run into a syllable (`nocross_candidates` checks that itself),
            // an emphasis span or a run of capitals
            candidates.retain(|t| {
                !Self::crosses_type(t, char_pos, &constraints)
                    && self.respects_emphasis(t, char_pos, &indications)
            });

            // from a number to the next space, suppress multi-character contractions, and
            // `match` rules of any length, as liblouis's `dontContract` does
            if constraints.dont_contract_at(char_pos) {
                candidates
                    .retain(|t| t.length() <= 1 && !matches!(t.rule(), Some(Rule::Match { .. })));
            }

            // Backward, an `endcapsphrase` or `endcaps` is read only where a capitals
            // passage ends, and there it wins over a capital indicator with the same cells
            if self.direction == Direction::Backward {
                let passage_end = constraints.caps_passage_end_at(char_pos);
                candidates.retain(|t| match t.rule() {
                    Some(Rule::Endcapsphrase { .. } | Rule::Endcaps { .. }) => passage_end,
                    Some(
                        Rule::Capsletter { .. }
                        | Rule::Begcapsword { .. }
                        | Rule::Endcapsword { .. },
                    ) => !passage_end,
                    _ => true,
                });
            }

            // Backward, once a letsign/nocontractsign/nonumsign's letters have ended, the
            // whole-word rules stay off until the next space (`begword` no longer does).
            if self.direction == Direction::Backward && constraints.no_whole_word_at(char_pos) {
                candidates.retain(|t| {
                    !matches!(
                        t.rule(),
                        Some(Rule::Word { .. } | Rule::Sufword { .. } | Rule::Prfword { .. })
                    )
                });
            }

            // Backward no-contract mode: a letsign/nocontractsign/nonumsign says the
            // cells that follow spell out letters, so the word-family rules must not
            // claim them. Only these four opcodes are suppressed -- liblouis leaves
            // `always`, `partword` and the mid-word opcodes eligible.
            if self.direction == Direction::Backward && constraints.no_contract_at(char_pos) {
                candidates.retain(|t| {
                    !matches!(
                        t.rule(),
                        Some(
                            Rule::Word { .. }
                                | Rule::Sufword { .. }
                                | Rule::Prfword { .. }
                                | Rule::Begword { .. }
                        )
                    )
                });
            }

            // No rule reaches into the word at the cursor, and none joins onto it
            let joins_cursor_word = |t: &ResolvedTranslation| {
                matches!(t.rule(), Some(Rule::Joinword { .. } | Rule::Joinnum { .. }))
                    && constraints.joins_cursor_word_at(char_pos + t.length())
            };
            candidates.retain(|t| {
                !constraints.reaches_into_cursor_word(char_pos, t.length()) && !joins_cursor_word(t)
            });

            // In computer braille mode, discard normal candidates and use comp6 rules only.
            if constraints.use_comp6_at(char_pos) {
                candidates.clear();
                candidates.extend(self.comp6_trie.find_translations(chars.as_str(), preceding));
            }

            // use the longest translation
            let candidate = candidates
                .iter()
                // drop translation candidates that we have applied already at this position in the
                // input
                .filter(|t| !seen.contains(&TranslationSubset::from(*t)))
                .max_by_key(|translation| translation.rank(self.direction));
            // A nocross rule wins if there is no plain candidate to beat (many, e.g.
            // liblouis' `nocross always en`, have no plain counterpart at all).
            if self.direction == Direction::Forward
                && let Some(nocross) = &nocross_candidate
                && candidate.is_none_or(|t| nocross.rank(self.direction) >= t.rank(self.direction))
            {
                let translation = nocross.clone();
                // move the iterator forward by the number of characters in the translation
                chars.nth(nocross.length() - 1);
                char_pos += nocross.length();
                translations.push(translation);
            } else if let Some(t) = candidate
                && let Some((index, len)) =
                    self.repeated_word(t, char_pos, &translations, &constraints, &indications)
            {
                if let Some(dots) = Self::rependword_dots(t) {
                    translations.insert(index, dots);
                }
                let repetition = Self::repetition_translations(
                    t,
                    char_pos,
                    len,
                    input,
                    &constraints,
                    &indications,
                );
                let consumed: usize = repetition.iter().map(|t| t.length()).sum();
                translations.extend(repetition);
                chars.nth(consumed - 1);
                char_pos += consumed;
            } else if let Some(t) = candidate {
                let t = &self.swallow_following(t.clone(), chars.as_str(), char_pos, &constraints);
                if t.length() == 0 {
                    // if there is a zero-length translation candiate we run the risk of an infinite
                    // loop, so remember the current translation so we only apply it once
                    seen.insert(TranslationSubset::from(t));
                } else {
                    // move the iterator forward by the number of characters in the translation
                    chars.nth(t.length() - 1);
                    char_pos += t.length();
                }
                // there is a matching translation rule, a context rule's copied text a step of
                // its own per character
                translations.extend(split_copied(t.clone(), &self.fallback_definitions));

                // update the environment if needed
                if !t.effects().is_empty() {
                    for effect in t.effects() {
                        env.apply(effect);
                    }
                }
            } else if let Some(next_char) = chars.next() {
                // no translation rule found; computer braille writes a digit by its
                // definition
                let definition = match self.digit_definitions.get(&next_char) {
                    Some(t) if constraints.use_comp6_at(char_pos) => Some(t),
                    _ => self.character_translations.get(&next_char),
                };
                char_pos += 1;
                if let Some(translation) = definition {
                    translations.push(translation.clone());
                } else if let Some(ref replacement) = self.undefined {
                    // there is a rule for undefined characters
                    let translation = ResolvedTranslation::new(
                        &next_char.to_string(),
                        replacement,
                        1,
                        TranslationStage::Main,
                        None, // FIXME: add the undefined rule here
                    );
                    translations.push(translation);
                } else {
                    // otherwise handle it as a undefined character
                    let translation = ResolvedTranslation::new(
                        &next_char.to_string(),
                        &self.handle_undefined_char(next_char, options),
                        1,
                        TranslationStage::Main,
                        None,
                    );
                    translations.push(translation);
                }
            } else {
                // the chars iterator is exhausted — slot `n` translations were
                // already emitted by the translations_at call at the top of this
                // iteration, so just break here.
                break;
            }
        }
        self.rewriters.apply(translations)
    }

    /// Whether `t` comes from an opcode that liblouis switches off in a word with a
    /// `nocont` string or with `noContractions` (its dontContract). Character
    /// definitions, `prepunc`/`postpunc`, `context` and the number opcodes still apply
    /// there.
    fn contracts(t: &ResolvedTranslation) -> bool {
        matches!(
            t.rule(),
            Some(
                Rule::Always { .. }
                    | Rule::Syllable { .. }
                    | Rule::Repeated { .. }
                    | Rule::Repword { .. }
                    | Rule::Rependword { .. }
                    | Rule::Largesign { .. }
                    | Rule::Word { .. }
                    | Rule::Partword { .. }
                    | Rule::Joinnum { .. }
                    | Rule::Lowword { .. }
                    | Rule::Joinword { .. }
                    | Rule::Sufword { .. }
                    | Rule::Prfword { .. }
                    | Rule::Begword { .. }
                    | Rule::Begmidword { .. }
                    | Rule::Midword { .. }
                    | Rule::Midendword { .. }
                    | Rule::Endword { .. }
                    | Rule::Match { .. }
            )
        )
    }

    /// Forward, some rules also consume input after their match: `repeated` the
    /// copies of its characters that immediately follow, so `repeated --- 36-36-36`
    /// turns "---------" into one 36-36-36, and `joinnum` the whitespace before the
    /// number, so `joinnum § 346` turns "§ 3" into 346 and the number.
    fn swallow_following(
        &self,
        t: ResolvedTranslation,
        rest: &str,
        char_pos: usize,
        constraints: &PositionConstraints,
    ) -> ResolvedTranslation {
        if self.direction != Direction::Forward {
            return t;
        }
        let space_at: Option<fn(&PositionConstraints, usize) -> bool> = match t.rule() {
            Some(Rule::Joinnum { .. }) => Some(PositionConstraints::space_before_digit_at),
            Some(Rule::Joinword { .. }) => Some(PositionConstraints::space_before_letter_at),
            _ => None,
        };
        if let Some(space_at) = space_at {
            let mut length = t.length();
            while space_at(constraints, char_pos + length) {
                length += 1;
            }
            let input: String = rest.chars().take(length).collect();
            return t.with_input(&input);
        }
        if !matches!(t.rule(), Some(Rule::Repeated { .. })) {
            return t;
        }
        // The matched text, not the rule's `chars`: the trie matches case-insensitively,
        // so the two can differ, even in byte length.
        let end = rest
            .char_indices()
            .nth(t.length())
            .map_or(rest.len(), |(i, _)| i);
        let unit = &rest[..end];
        let mut consumed = &rest[end..];
        while let Some(after) = consumed.strip_prefix(unit) {
            consumed = after;
        }
        let input = &rest[..rest.len() - consumed.len()];
        t.with_input(input)
    }

    /// Whether the last rule applied is a `joinword`: the last translation of some input,
    /// spaces aside. A `lowword` doesn't apply after one, as liblouis has it: a lower sign
    /// joined to the word before would read as something else, so `en-us-g2.ctb`'s "to be"
    /// is ⠖⠃⠑, not ⠖⠆.
    fn follows_joinword(translations: &[ResolvedTranslation]) -> bool {
        translations
            .iter()
            .rev()
            .find(|t| t.length() > 0 && !matches!(t.rule(), Some(Rule::Space { .. })))
            .is_some_and(|t| matches!(t.rule(), Some(Rule::Joinword { .. })))
    }

    /// The word before a `repword`/`rependword` separator at `char_pos` that the letters
    /// after it repeat: the index of its first translation and its length. None if the
    /// rule doesn't apply: there is no such word, it starts inside an earlier
    /// translation (a contraction), or capitals or emphasis change inside the word or
    /// its repetition.
    fn repeated_word(
        &self,
        t: &ResolvedTranslation,
        char_pos: usize,
        translations: &[ResolvedTranslation],
        constraints: &PositionConstraints,
        indications: &PrecomputedIndications,
    ) -> Option<(usize, usize)> {
        let constraint = match t.rule() {
            Some(Rule::Repword { .. }) => Constraint::RepeatedWord,
            Some(Rule::Rependword { .. }) => Constraint::RepeatedWordEnd,
            _ => return None,
        };
        let len = constraints.run_before(char_pos, constraint);
        if len == 0 {
            return None;
        }
        let separator_end = char_pos + t.length();
        // an indicator stands for a change of capitals or emphasis, allowed only at the
        // start of the word and of its repetition. First the word after its first
        // character, and the separator
        if indications.any_in(char_pos - len + 1..separator_end) {
            return None;
        }
        // the repetition after its first character
        if indications.any_in(separator_end + 1..separator_end + len) {
            return None;
        }
        // the word must start where a translation starts, not inside a contraction
        let mut index = translations.len();
        let mut covered = 0;
        while covered < len && index > 0 {
            index -= 1;
            covered += translations[index].length();
        }
        if covered != len {
            return None;
        }
        // step back over the indicators of the first letter (zero length), so that
        // `rependword` puts its dots before a capital sign, like liblouis
        while index > 0 && translations[index - 1].length() == 0 {
            index -= 1;
        }
        Some((index, len))
    }

    /// `rependword`'s first dots, which go before the repeated word
    fn rependword_dots(t: &ResolvedTranslation) -> Option<ResolvedTranslation> {
        match t.rule() {
            Some(Rule::Rependword { dots, .. }) => {
                Some(t.clone().with_input("").with_output(&dots.to_string()))
            }
            _ => None,
        }
    }

    /// What replaces a `repword`/`rependword` separator at `char_pos` and the repetitions
    /// of the word of `len` letters before it: the separator without output, the
    /// indicators at the start of the repetition, then the rule's dots for all the
    /// repetitions
    fn repetition_translations(
        t: &ResolvedTranslation,
        char_pos: usize,
        len: usize,
        input: &str,
        constraints: &PositionConstraints,
        indications: &PrecomputedIndications,
    ) -> Vec<ResolvedTranslation> {
        let separator_end = char_pos + t.length();
        let end = Self::repetitions_end(separator_end + len, len, constraints, indications);
        let repetitions: String = input
            .chars()
            .skip(separator_end)
            .take(end - separator_end)
            .collect();
        let mut translations = vec![t.clone().with_output("")];
        translations.extend(indications.translations_at(separator_end));
        translations.push(t.clone().with_input(&repetitions));
        translations
    }

    /// Where the repetitions of a word of `len` letters end, the first of which ends at
    /// `end`: further ones, the separator and the word again, count as long as no
    /// indicator falls in them
    fn repetitions_end(
        mut end: usize,
        len: usize,
        constraints: &PositionConstraints,
        indications: &PrecomputedIndications,
    ) -> usize {
        while (end..end + 1 + len).all(|p| constraints.repetition_at(p))
            && !indications.any_in(end + 1..end + 1 + len)
        {
            end += 1 + len;
        }
        end
    }

    fn handle_undefined_char(&self, ch: char, options: &TranslationOptions) -> String {
        if options.modes().contains(TranslationMode::NoUndefined) {
            // the caller asked for undefined input to be dropped
            return String::new();
        }
        match self.direction {
            // the output is braille, so the escape is spelled in braille
            Direction::Forward => self.escape_to_braille(&unknown_hex(ch)),
            // the output is text, so the escape is spelled in text, and a character
            // that is not a cell has no dots to spell out
            Direction::Backward => unknown_dots(ch).unwrap_or_else(|| unknown_hex(ch)),
        }
    }

    /// Render the characters of an escape as braille, preferring the table's own
    /// definitions and falling back to [`fallback`] for what it does not define. As in
    /// liblouis, only a definition of one cell counts, so the escape keeps one cell per
    /// character: `en-ueb-g1.ctb` writes a backslash as two cells, and the escape uses
    /// the fallback's instead.
    fn escape_to_braille(&self, escape: &str) -> String {
        escape
            .chars()
            .map(|c| {
                self.fallback_definitions
                    .get(&c)
                    .filter(|t| t.chars().count() == 1)
                    .cloned()
                    .unwrap_or_else(|| fallback(c).to_string())
            })
            .collect()
    }
}

/// Map a char to dots according to the North American Braille Computer Code (NABCC)
///
/// A fallback mapping for character to braille in case the table does
/// not provide a mapping. This is used as a last resort when printing
/// unicode escapes for undefined characters when the table does not
/// define the character mappings that are needed. Only the characters
/// that [`PrimaryTable::handle_undefined_char`] can produce are mapped.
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

    use crate::emphasis::EmphasisSpan;
    use search_path::SearchPath;

    use crate::parser::{RuleParser, expand_includes};

    #[test]
    fn fallback_covers_every_escaped_char() {
        // handle_undefined_char emits a quoted `\x`, `\y` or `\z` plus lowercase hex
        // digits, so fallback must map all of them without hitting the unreachable arm
        for c in r"'\xyz0123456789abcdef".chars() {
            assert_eq!(fallback(c).len(), 1);
        }
        assert_eq!(fallback('a').to_string(), "\u{2801}"); // dot 1
        assert_eq!(fallback('9').to_string(), "\u{2814}"); // dots 35, not 25
    }

    fn parse_rule(source: &str) -> AnchoredRule {
        RuleParser::new(source).rule().unwrap().into()
    }

    #[test]
    fn compbrl_marks_the_word_with_its_trigger_up_to_the_end_of_the_input() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase w 2456"),
            parse_rule("space \\s 0"),
            parse_rule("compbrl www"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        let words = table.compbrl_words.as_ref().unwrap();
        assert_eq!(
            words.spans("a awww", &[]),
            [EmphasisSpan::new(EmphasisSpan::COMPUTER_BRAILLE, 2..6)]
        );
        // fewer characters are left than the trigger has
        assert_eq!(words.spans("a ww", &[]), []);
    }

    #[test]
    fn computer_braille_has_no_indicators_and_digits_by_their_definition() {
        // as in ta-ta-g1.ctb, where a digit's definition is lowered and its litdigit isn't
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase w 2456"),
            parse_rule("base uppercase A a"),
            parse_rule("capsletter 6"),
            parse_rule("digit 1 2"),
            parse_rule("litdigit 1 1"),
            parse_rule("numsign 3456"),
            parse_rule("space \\s 0"),
            parse_rule("begcomp 456-346"),
            parse_rule("endcomp 456-156"),
            parse_rule("compbrl ww"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("A1 wwA1"), "⠠⠁⠼⠁⠀⠸⠬⠺⠺⠁⠂⠸⠱");
    }

    /// A [`SearchPath`] rooted at the crate directory, for tests that `include` one of the
    /// fixtures under `dictionaries/`.
    fn fixture_search_path() -> SearchPath {
        SearchPath::from(std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")))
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

    #[test]
    fn translate() {
        let rules = [
            parse_rule("always foo 123"),
            parse_rule("always bar 456"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("foobar"), "⠇⠸");
        assert_eq!(table.translate("  "), "⠀⠀");
        assert_eq!(table.translate("🐂"), "⠄⡳⠽⠂⠋⠲⠴⠆⠄");
    }

    #[test]
    fn repeated() {
        let rules = [
            parse_rule("punctuation - 36"),
            parse_rule("space \\s 0"),
            parse_rule("repeated --- 25-25"),
            parse_rule("repeated \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("-------- -"), "⠒⠒⠤⠤⠀⠤");
        assert_eq!(table.translate("-    -"), "⠤⠀⠤");
    }

    #[test]
    fn nocont() {
        let rules = [
            parse_rule("letter a 1"),
            parse_rule("letter b 12"),
            parse_rule("punctuation @ 4"),
            parse_rule("space \\s 0"),
            parse_rule("always ab 123456"),
            parse_rule("nocont @"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // only the word with the @ is uncontracted, all of it
        assert_eq!(table.translate("ab ab@ab ab"), "⠿⠀⠁⠃⠈⠁⠃⠀⠿");
    }

    #[test]
    fn joinnum() {
        let rules = [
            parse_rule("letter a 1"),
            parse_rule("digit 1 1"),
            parse_rule("punctuation $ 4"),
            parse_rule("space \\s 0"),
            parse_rule("joinnum $ 456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // whitespace and then a number: the whitespace goes
        assert_eq!(table.translate("$  1"), "⠸⠁");
        // no number, or no whitespace, or a letter before: plain punctuation
        assert_eq!(table.translate("$ a"), "⠈⠀⠁");
        assert_eq!(table.translate("$1"), "⠈⠁");
        assert_eq!(table.translate("a$ 1"), "⠁⠈⠀⠁");

        // backward the space comes back; with a space after the sign the rule doesn't
        // apply, and nothing else defines ⠸ here
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠸⠁"), "$ a");
        assert_eq!(table.translate("⠸⠀⠁"), "\\456/ a");
    }

    #[test]
    fn replace() {
        let rules = [
            parse_rule("letter a 1"),
            parse_rule("letter b 12"),
            parse_rule("space \\x2060 0"),
            parse_rule("replace \\x2060\t#WORD JOINER"),
            parse_rule("replace c ab"),
            parse_rule("punctuation # 3456"),
            parse_rule("replace d \\#a"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // without a replacement the character is dropped, a `#` starting a comment
        assert_eq!(table.translate("a\u{2060}b"), "⠁⠃");
        // the replacement is text, translated by the character definitions
        assert_eq!(table.translate("c"), "⠁⠃");
        // `\#` starts it with a literal `#`
        assert_eq!(table.translate("d"), "⠼⠁");
    }

    #[test]
    fn midword() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("always foo 14"),
            parse_rule("midword bar 15"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("bar"), "⠂⠁⠐"); // should not contract
        assert_eq!(table.translate("foobar"), "⠉⠂⠁⠐"); // only foo should be contracted
        assert_eq!(table.translate("foobarfoo"), "⠉⠑⠉"); // foo and bar should be contracted
        assert_eq!(table.translate("foobar foo"), "⠉⠂⠁⠐⠀⠉"); // only foo should be contracted
        assert_eq!(table.translate("foo bar foo"), "⠉⠀⠂⠁⠐⠀⠉"); // only foo should be contracted
    }

    #[test]
    fn midword_with_precedence() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("always foo 14"),
            parse_rule("always bar 24"),
            parse_rule("midword bar 26"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("bar"), "⠊"); // bar should contract with 24
        assert_eq!(table.translate("foobar"), "⠉⠊"); // bar should contract with 24
        assert_eq!(table.translate("foobarfoo"), "⠉⠢⠉"); // bar should contract with 26
        assert_eq!(table.translate("foobar foo"), "⠉⠊⠀⠉"); // bar should contract with 24
        assert_eq!(table.translate("foo bar foo"), "⠉⠀⠊⠀⠉"); // bar should contract with 24
    }

    #[test]
    fn endword() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("punctuation . 6"),
            parse_rule("always foo 14"),
            parse_rule("endword bar 15"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // liblouis's real endword requires a letter before the match (CTO_EndWord:
        // beforeAttributes & CTC_Letter), so "bar" alone (nothing precedes it) is
        // spelled out, not contracted.
        assert_eq!(table.translate("bar"), "⠂⠁⠐");
        assert_eq!(table.translate("foobar"), "⠉⠑"); // both should be contracted
        assert_eq!(table.translate("foobar."), "⠉⠑⠠"); // both should be contracted
        assert_eq!(table.translate("foobarfoo"), "⠉⠂⠁⠐⠉"); // only foo should be contracted
        assert_eq!(table.translate("foobar foo"), "⠉⠑⠀⠉"); // both should be contracted
        // "bar" is preceded by a space here, not a letter, so it's its own standalone
        // word rather than embedded in a larger one - endword requires a letter before
        // the match, so it's spelled out, not contracted.
        assert_eq!(table.translate("foo bar foo"), "⠉⠀⠂⠁⠐⠀⠉");
    }

    #[test]
    fn partword() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("punctuation . 6"),
            parse_rule("always foo 14"),
            parse_rule("partword bar 15"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // partword fires when either side is a letter (not standalone)
        assert_eq!(table.translate("bar"), "⠂⠁⠐"); // standalone: NOT contracted
        assert_eq!(table.translate("foobar"), "⠉⠑"); // word-end (prev=letter): contracted
        assert_eq!(table.translate("foobar."), "⠉⠑⠠"); // word-end (prev=letter): contracted
        assert_eq!(table.translate("foobarfoo"), "⠉⠑⠉"); // midword: contracted
        assert_eq!(table.translate("foobar foo"), "⠉⠑⠀⠉"); // word-end: contracted
        assert_eq!(table.translate("foobar. foo"), "⠉⠑⠠⠀⠉"); // word-end: contracted
        assert_eq!(table.translate("foo bar foo"), "⠉⠀⠂⠁⠐⠀⠉"); // standalone: NOT contracted
    }

    #[test]
    fn sufword() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("punctuation . 6"),
            parse_rule("always foo 14"),
            parse_rule("sufword bar 15"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("bar"), "⠑"); // bar should be contracted
        assert_eq!(table.translate("foobar"), "⠉⠂⠁⠐"); // bar should not be contracted
        assert_eq!(table.translate("barfoo"), "⠑⠉"); // bar should be contracted
        assert_eq!(table.translate("foobar."), "⠉⠂⠁⠐⠠"); // bar should not be contracted
        assert_eq!(table.translate("foobarfoo"), "⠉⠂⠁⠐⠉"); // bar should not be contracted
        assert_eq!(table.translate("foobar foo"), "⠉⠂⠁⠐⠀⠉"); // bar should not be contracted
        assert_eq!(table.translate("foobar. foo"), "⠉⠂⠁⠐⠠⠀⠉"); // bar should not be contracted
        assert_eq!(table.translate("foo bar foo"), "⠉⠀⠑⠀⠉"); // bar should be contracted
    }

    #[test]
    fn prfword() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("punctuation . 6"),
            parse_rule("always foo 14"),
            parse_rule("prfword bar 15"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("bar"), "⠑"); // bar should be contracted
        assert_eq!(table.translate("foobar"), "⠉⠑"); // bar should be contracted
        assert_eq!(table.translate("barfoo"), "⠂⠁⠐⠉"); // bar should be not contracted
        assert_eq!(table.translate("foobar."), "⠉⠑⠠"); // bar should be contracted
        assert_eq!(table.translate("foobarfoo"), "⠉⠂⠁⠐⠉"); // bar should not be contracted
        assert_eq!(table.translate("foobar foo"), "⠉⠑⠀⠉"); // bar should be contracted
        assert_eq!(table.translate("foobar. foo"), "⠉⠑⠠⠀⠉"); // bar should be contracted
        assert_eq!(table.translate("foo bar foo"), "⠉⠀⠑⠀⠉"); // bar should be contracted
    }

    #[test]
    fn begnum() {
        let rules = [
            parse_rule("digit 1 1"),
            parse_rule("lowercase a 3456"),
            parse_rule("begnum a 4"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("1"), "⠁");
        assert_eq!(table.translate("a"), "⠼");
        assert_eq!(table.translate("a1"), "⠈⠁");
    }

    #[test]
    fn endnum() {
        let rules = [
            parse_rule("digit 1 1"),
            parse_rule("lowercase h 125"),
            parse_rule("lowercase t 2345"),
            parse_rule("punctuation . 6"),
            parse_rule("always th 14"),
            parse_rule("endnum th 15"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("th"), "⠉");
        assert_eq!(table.translate("1th"), "⠁⠑");
        assert_eq!(table.translate("1th."), "⠁⠑⠠");
    }

    #[test]
    fn begnum_punctuation_indicator() {
        // '#' is punctuation, not a word char. The old Start(Word) boundary would have
        // missed it; Start(AfterSpaceOrPunct) correctly fires when preceded by
        // punctuation or at start-of-string.
        let rules = [
            parse_rule("digit 1 1"),
            parse_rule("punctuation # 3456"),
            parse_rule("punctuation . 256"),
            parse_rule("lowercase a 14"),
            parse_rule("begnum # 4"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // fires at start of string (prev = None)
        assert_eq!(table.translate("#1"), "⠈⠁");
        // fires when preceded by punctuation
        assert_eq!(table.translate(".#1"), "⠲⠈⠁");
        // does NOT fire when preceded by a letter
        assert_eq!(table.translate("a#1"), "⠉⠼⠁");
        // does NOT fire when not followed by a digit
        assert_eq!(table.translate("#a"), "⠼⠉");
    }

    #[test]
    fn endnum_punctuation_indicator() {
        // '#' is punctuation. End(Number) only checks that the preceding char is a
        // digit; there is no constraint on what follows (unlike the old End(Word)).
        let rules = [
            parse_rule("digit 1 1"),
            parse_rule("lowercase a 14"),
            parse_rule("punctuation # 3456"),
            parse_rule("endnum # 4"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // fires when preceded by a digit
        assert_eq!(table.translate("1#"), "⠁⠈");
        // does NOT fire when preceded by a letter
        assert_eq!(table.translate("a#"), "⠉⠼");
        // does NOT fire at start of string
        assert_eq!(table.translate("#"), "⠼");
        // no constraint on what follows the indicator
        assert_eq!(table.translate("1#1"), "⠁⠈⠁");
        assert_eq!(table.translate("1#a"), "⠁⠈⠉");
    }

    #[test]
    fn prepunc_postpunc() {
        let rules = [
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("punctuation ( 23678"),
            parse_rule("prepunc     ( 2356"),
            parse_rule("punctuation ) 35678"),
            parse_rule("postpunc    ) 2356"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate(")"), "⣴");
        assert_eq!(table.translate("("), "⣦");
        assert_eq!(table.translate("()"), "⣦⣴");
        assert_eq!(table.translate("foo)"), "⠄⠈⠈⠶");
        assert_eq!(table.translate("(foo"), "⠶⠄⠈⠈");
        assert_eq!(table.translate("(foo)"), "⠶⠄⠈⠈⠶");
    }

    #[test]
    fn postpunc_before_word_rule_defined_after_it() {
        // liblouis takes the first rule that applies, not the one checking more context:
        // the closing quote is the postpunc, as in en-g3.ctb
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("punctuation \" 5"),
            parse_rule("prepunc \" 236"),
            parse_rule("postpunc \" 356"),
            parse_rule("word \" 2356"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("\"a\""), "⠦⠁⠴");
    }

    #[test]
    fn base() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("base uppercase A a"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("a"), "⠁");
        assert_eq!(table.translate("A"), "⠁");
        assert_eq!(table.translate("ab"), "⠁⠃");
        assert_eq!(table.translate("Ab"), "⠁⠃");
    }

    #[test]
    fn match_simple() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("match a foo b 14"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("foo"), "⠄⠈⠈");
        assert_eq!(table.translate("afoo"), "⠁⠄⠈⠈");
        assert_eq!(table.translate("afoob"), "⠁⠉⠂");
    }

    #[test]
    fn match_pre_after_multi_character_translation() {
        // "ar" is consumed in one step, jumping over the "r" where `pre` starts
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase e 15"),
            parse_rule("lowercase r 1235"),
            parse_rule("lowercase s 234"),
            parse_rule("always ar 345"),
            parse_rule("match %a ea %a 2"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("areas"), "⠜⠂⠎");
    }

    #[test]
    fn match_with_any() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 2"),
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase r 5"),
            parse_rule("match . foo b 14"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("foo"), "⠄⠈⠈");
        assert_eq!(table.translate("afoo"), "⠁⠄⠈⠈");
        assert_eq!(table.translate("afoob"), "⠁⠉⠂");
        assert_eq!(table.translate("ffoob"), "⠄⠉⠂");
    }

    #[test]
    fn match_with_set() {
        let rules = [
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("lowercase s 7"),
            parse_rule("lowercase z 5"),
            parse_rule("match [fz] oo [fz] 14"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("oo"), "⠈⠈");
        assert_eq!(table.translate("soo"), "⡀⠈⠈");
        assert_eq!(table.translate("foof"), "⠄⠉⠄");
        assert_eq!(table.translate("zoof"), "⠐⠉⠄");
        assert_eq!(table.translate("soof"), "⡀⠈⠈⠄");
    }

    #[test]
    fn numeric_indication() {
        let rules = [
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("litdigit 1 1"),
            parse_rule("litdigit 2 12"),
            parse_rule("litdigit 3 14"),
            parse_rule("numsign 3456"),
            parse_rule("nonumsign 56"),
            parse_rule("numericnocontchars abcdefghij"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("123"), "⠼⠁⠃⠉");
        assert_eq!(table.translate("123foo"), "⠼⠁⠃⠉⠰⠄⠈⠈");
        assert_eq!(table.translate("foof"), "⠄⠈⠈⠄");
    }

    #[test]
    fn number_sign_before_a_digit() {
        // a `digit` character starts a number, not only a `litdigit` one
        let rules = [parse_rule("digit 1 1"), parse_rule("numsign 3456")];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("1"), "⠼⠁");
    }

    #[test]
    fn no_number_sign_before_a_litdigit_without_numeric_mode() {
        // liblouis's `insertNumberSign` asks for a `digit`; Bengali defines only `litdigit`
        let rules = [parse_rule("litdigit 1 1"), parse_rule("numsign 3456")];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("1"), "⠁");
    }

    #[test]
    fn backward_number_sign_wins_over_a_letter_with_its_dots() {
        // Latvian ž and the number sign are both 3456
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase ž 3456"),
            parse_rule("litdigit 1 1"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠼⠁"), "1");
    }

    #[test]
    fn uppercase_indication() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase c 14"),
            parse_rule("base uppercase A a"),
            parse_rule("base uppercase B b"),
            parse_rule("base uppercase C c"),
            parse_rule("capsletter 46"),
            parse_rule("begcapsword 6-6"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("abc"), "⠁⠃⠉");
        assert_eq!(table.translate("Abc"), "⠨⠁⠃⠉");
        assert_eq!(table.translate("ABC"), "⠠⠠⠁⠃⠉");
    }

    #[test]
    fn rependword_dots_go_before_the_capital_sign() {
        let rules = [
            parse_rule("lowercase x 1346"),
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase c 14"),
            parse_rule("base uppercase A a"),
            parse_rule("capsletter 46"),
            parse_rule("sign - 25"),
            parse_rule("repword - 123456"),
            parse_rule("rependword - 456,123456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("xAbc-Abc"), "⠭⠸⠨⠁⠃⠉⠨⠿");
    }

    #[test]
    fn lettersign_indication() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase c 14"),
            parse_rule("lowercase d 145"),
            parse_rule("lowercase e 15"),
            parse_rule("lowercase f 124"),
            parse_rule("lowercase o 135"),
            parse_rule("lowercase u 136"),
            parse_rule("lowercase t 2345"),
            parse_rule("letsign 6"),
            parse_rule("word about 1-12"),
            parse_rule("contraction ab"),
            parse_rule("contraction cd"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("about"), "⠁⠃");
        assert_eq!(table.translate("ab"), "⠠⠁⠃");
        assert_eq!(table.translate("cd"), "⠠⠉⠙");
        assert_eq!(table.translate("abcd"), "⠁⠃⠉⠙");
        assert_eq!(table.translate("ef"), "⠑⠋");
    }

    #[test]
    fn nocontractsign_indication() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase c 14"),
            parse_rule("lowercase d 145"),
            parse_rule("lowercase e 15"),
            parse_rule("lowercase f 124"),
            parse_rule("lowercase o 135"),
            parse_rule("lowercase u 136"),
            parse_rule("lowercase t 2345"),
            parse_rule("nocontractsign 6"),
            parse_rule("word about 1-12"),
            parse_rule("contraction ab"),
            parse_rule("contraction cd"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("about"), "⠁⠃");
        assert_eq!(table.translate("ab"), "⠠⠁⠃");
        assert_eq!(table.translate("cd"), "⠠⠉⠙");
        assert_eq!(table.translate("abcd"), "⠁⠃⠉⠙");
        assert_eq!(table.translate("ef"), "⠑⠋");
    }

    #[test]
    fn nonumsign_comes_after_capsletter() {
        // en-ueb-g2's pass2 rule `_$D[@6-56]$U @6` relies on this order to drop the
        // nonumsign in "1A"
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("base uppercase A a"),
            parse_rule("litdigit 1 1"),
            parse_rule("numsign 3456"),
            parse_rule("nonumsign 56"),
            parse_rule("numericnocontchars aA"),
            parse_rule("capsletter 6"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("1a"), "⠼⠁⠰⠁");
        assert_eq!(table.translate("1A"), "⠼⠁⠠⠰⠁");
    }

    #[test]
    fn nocontractsign_comes_before_capsletter() {
        // UEB writes a capitalized contraction standing alone as ⠰⠠⠃, grade 1
        // indicator first
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("base uppercase A a"),
            parse_rule("base uppercase B b"),
            parse_rule("capsletter 6"),
            parse_rule("nocontractsign 56"),
            parse_rule("contraction b"),
            parse_rule("contraction ab"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("b"), "⠰⠃");
        assert_eq!(table.translate("B"), "⠰⠠⠃");
        assert_eq!(table.translate("Ab"), "⠰⠠⠁⠃");
    }

    #[test]
    fn nocross() {
        let rules = vec![
            parse_rule("include dictionaries/nocross-test.dic"),
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase h 125"),
            parse_rule("lowercase o 135"),
            parse_rule("lowercase s 234"),
            parse_rule("lowercase t 2345"),
            parse_rule("lowercase u 136"),
            parse_rule("always hausboot 123"),
            parse_rule("nocross always hausboot 456"),
            parse_rule("always fff 123"),
            parse_rule("nocross always fff 456"),
            parse_rule("space \\s 0"),
        ];
        let rules = expand_includes(rules, &fixture_search_path(), &[]).unwrap();
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("hausboot"), "⠇");
        assert_eq!(table.translate("fff"), "⠸");
    }

    #[test]
    fn nocross_without_plain_counterpart() {
        // liblouis tables routinely define a `nocross` rule with no plain counterpart
        // (e.g. da-dk-g28.ctb's `nocross always en`) — it must still win when it's the
        // only candidate at a position, not just when it out-weighs a competing plain rule.
        let rules = vec![
            parse_rule("include dictionaries/nocross-test.dic"),
            parse_rule("lowercase f 124"),
            parse_rule("nocross always fff 456"),
            parse_rule("space \\s 0"),
        ];
        let rules = expand_includes(rules, &fixture_search_path(), &[]).unwrap();
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("fff"), "⠸");
    }

    #[test]
    fn a_hyphen_rule_beats_the_characters_definition() {
        let translate = |rules: &[&str]| {
            let rules: Vec<_> = rules.iter().map(|r| parse_rule(r)).collect();
            let context = TableContext::compile(&rules).unwrap();
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap()
                .translate("-")
        };
        // en-gb-g1.utb has `hyphen \x2010 36` after ukchardefs.cti's
        // `punctuation \x2010 36-36`
        assert_eq!(translate(&["punctuation - 36-36", "hyphen - 36"]), "⠤");
        assert_eq!(translate(&["hyphen - 36", "punctuation - 36-36"]), "⠤");
        // of two `hyphen` rules, the first
        assert_eq!(translate(&["hyphen - 36", "hyphen - 36-36"]), "⠤");
    }

    #[test]
    fn joinword_joins_the_word_that_follows() {
        let rules = [
            parse_rule("lowercase t 2345"),
            parse_rule("lowercase o 135"),
            parse_rule("lowercase b 12"),
            parse_rule("digit 1 1"),
            parse_rule("punctuation . 256"),
            parse_rule("space \\s 0"),
            parse_rule("joinword to 235"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("to  b"), "⠖⠃");
        // no word follows
        assert_eq!(table.translate("to"), "⠞⠕");
        assert_eq!(table.translate("to. b"), "⠞⠕⠲⠀⠃");
        assert_eq!(table.translate("to 1"), "⠞⠕⠀⠁");
    }

    #[test]
    fn lowword_is_spelled_out_after_a_joinword() {
        let rules = [
            parse_rule("lowercase t 2345"),
            parse_rule("lowercase o 135"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase e 15"),
            parse_rule("lowercase x 1346"),
            parse_rule("space \\s 0"),
            parse_rule("joinword to 235"),
            parse_rule("lowword be 23"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // as in liblouis: "to be" is ⠖⠃⠑, not ⠖⠆
        assert_eq!(table.translate("to be"), "⠖⠃⠑");
        assert_eq!(table.translate("to  be"), "⠖⠃⠑");
        // after anything else it is the lower word
        assert_eq!(table.translate("be"), "⠆");
        assert_eq!(table.translate("x be"), "⠭⠀⠆");
        assert_eq!(table.translate("to x be"), "⠖⠭⠀⠆");
    }

    #[test]
    fn lowword_needs_whitespace_on_both_sides() {
        let rules = [
            parse_rule("lowercase b 12"),
            parse_rule("lowercase e 15"),
            parse_rule("punctuation . 256"),
            parse_rule("punctuation ( 2356"),
            parse_rule("space \\s 0"),
            parse_rule("lowword be 23"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("be"), "⠆");
        assert_eq!(table.translate("e be e"), "⠑⠀⠆⠀⠑");
        assert_eq!(table.translate("be."), "⠃⠑⠲");
        assert_eq!(table.translate("(be"), "⠶⠃⠑");
    }

    #[test]
    fn zero_length_rule_fires_again_after_moving_on() {
        // a zero-length rule must not stay blocked at the positions after a `nocross`
        // match or a character definition
        let rules = vec![
            parse_rule("include dictionaries/nocross-test.dic"),
            parse_rule("digit 0 245"),
            parse_rule("lowercase f 124"),
            parse_rule("nocross always fff 456"),
            parse_rule("context $d[]$l @6"),
        ];
        let rules = expand_includes(rules, &fixture_search_path(), &[]).unwrap();
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("0fff0fff"), "⠚⠠⠸⠚⠠⠸");
        assert_eq!(table.translate("0f0f"), "⠚⠠⠋⠚⠠⠋");
    }

    #[test]
    fn nocross_precedence_follows_word_hyphenation() {
        // da-dk-g28.ctb defines `nocross always er` and `nocross partword re` with no
        // plain counterparts. For the word "ere" the real hyphenation break falls
        // between 'e' and 'r' ("e-re"), which disqualifies `er` (it would cross that
        // break) but not `re` (fully inside the second syllable) -- so `re` must win,
        // even though `er` starts earlier in the word.
        let rules = vec![
            parse_rule("include dictionaries/nocross-precedence-test.dic"),
            parse_rule("lowercase e 1"),
            parse_rule("lowercase r 12"),
            parse_rule("nocross always er 6"),
            parse_rule("nocross partword re 56"),
        ];
        let rules = expand_includes(rules, &fixture_search_path(), &[]).unwrap();
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        // literal 'e' (⠁) + the `re` contraction (⠰), not the `er` contraction (⠠) + 'e'
        assert_eq!(table.translate("ere"), "⠁⠰");
    }

    #[test]
    fn backtranslation() {
        let rules = [
            parse_rule("lowercase f 3"),
            parse_rule("lowercase o 4"),
            parse_rule("always foo 123"),
            parse_rule("always bar 456"),
            parse_rule("space \\s 0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠇⠸"), "foobar");
        assert_eq!(table.translate("⠀⠀"), "  ");
        assert_eq!(table.translate("⠄⠈⠈"), "foo");
    }

    #[test]
    fn indication_not_reemitted_at_zero_length_candidate() {
        // A zero-length `context` action (e.g. liblouis' `$d[]$l`, used to insert a
        // letsign between a digit and a single trailing letter) legitimately overlaps
        // with the letsign indicator that also fires there, producing two signs — a
        // table author relies on a later pass rule to collapse that expected overlap
        // (see da-dk-g28.ctb's "Remove any superfluous letsigns" pass3 rule). What must
        // not happen is a *third* sign: the translation loop revisits this position
        // without advancing (the context action is zero-length), and the indicator
        // must not be re-emitted on that second visit.
        let rules = [
            parse_rule("digit 0 1"),
            parse_rule("lowercase i 24"),
            parse_rule("letsign 6"),
            parse_rule("context $d[]$l @6"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("0i"), "⠁⠠⠠⠊");
    }

    #[test]
    fn backward_drops_emphasis_indicators() {
        // the indicators share their dots with `,`, `;` and `'`, as in UEB
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("punctuation , 2"),
            parse_rule("punctuation ; 23"),
            parse_rule("punctuation ' 3"),
            parse_rule("emphclass italic"),
            parse_rule("emphletter italic 46-23"),
            parse_rule("begemphword italic 46-2"),
            parse_rule("endemphword italic 46-3"),
            // as in the Danish 1993 tables, where ⠰ is also "¨"
            parse_rule("punctuation ¨ 56"),
            parse_rule("begemphphrase italic 56"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠁⠨⠆⠃"), "ab");
        assert_eq!(table.translate("⠨⠂⠁⠃⠨⠄"), "ab");
        assert_eq!(table.translate("⠁⠂⠃⠆"), "a,b;");
        assert_eq!(table.translate("⠰"), "¨");
        assert_eq!(table.translate("⠰⠁⠃"), "ab");
        // not right after a letter, where it is the character, as Dutch ⠸ is `_`
        assert_eq!(table.translate("⠁⠰⠃"), "a¨b");
    }

    #[test]
    fn context_translates_the_capture() {
        // `*` puts in the dots of the characters between `[` and `]`, not the characters
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("context [\"ab\"] *@3"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("ab"), "⠁⠃⠄");
    }

    #[test]
    fn context_with_variable() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("sign : 123"),
            parse_rule("sign ; 456"),
            parse_rule("context \":\" @123#1=1"),
            parse_rule("context #1=1\"a\" @3#1=1"),
            parse_rule("context \";\" @456#1=0"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("aa"), "⠁⠁");
        assert_eq!(table.translate("aa;aa"), "⠁⠁⠸⠁⠁");
        assert_eq!(table.translate("aa:aa;aa"), "⠁⠁⠇⠄⠄⠸⠁⠁");
    }

    #[test]
    fn always_with_uppercase() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase c 14"),
            parse_rule("base uppercase A a"),
            parse_rule("base uppercase B b"),
            parse_rule("base uppercase C c"),
            parse_rule("capsletter 46"),
            parse_rule("begcapsword 6-6"),
            parse_rule("always abc 78"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("abc"), "⣀");
        assert_eq!(table.translate("Abc"), "⠨⣀");
        assert_eq!(table.translate("ABC"), "⠠⠠⣀");
    }

    #[test]
    fn backward_capsletter_beats_colliding_punctuation_and_titlecases_next_letter() {
        // `capsletter` and `punctuation $` share dots 46 here, mirroring hu-hu-g1.ctb's
        // real collision (GitHub issue #4). capsletter must win and title-case the
        // following letter, not fall through to the punctuation definition.
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("base uppercase B b"),
            parse_rule("capsletter 46"),
            parse_rule("punctuation $ 46"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠨⠃"), "B");
    }

    #[test]
    fn backward_capitals_come_from_the_base_rules() {
        // as in tr-g1.ctb, where `base uppercase İ i` comes before `lowercase i`: the dots
        // give the lowercase letter, never a `base` character,
        // and a capital sign gives the letter's first `base uppercase`, not Unicode's
        let rules = [
            parse_rule("lowercase \\x0131 35"),
            parse_rule("base uppercase I \\x0131"),
            parse_rule("base uppercase \\x0130 i"),
            parse_rule("lowercase i 24"),
            parse_rule("base uppercase I i"),
            parse_rule("capsletter 6"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠊"), "i");
        assert_eq!(table.translate("⠠⠊"), "İ");
        assert_eq!(table.translate("⠠⠔"), "I");
    }

    #[test]
    fn backward_litdigit_only_inside_a_number() {
        // as in tr-g2.ctb, which includes litdigits6Dots.uti before its letters
        let rules = [
            parse_rule("litdigit 1 1"),
            parse_rule("lowercase a 1"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠁"), "a");
        assert_eq!(table.translate("⠼⠁"), "1");
    }

    #[test]
    fn backward_first_litdigit_for_a_cell_wins() {
        // as in ar-ar-g1-core.uti, which defines the Arabic digits before it includes
        // litdigits6Dots.uti
        let rules = [
            parse_rule("litdigit \\x0661 1"),
            parse_rule("litdigit 1 1"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠼⠁"), "١");
    }

    #[test]
    fn after_math_checks_the_math_class() {
        // as in pt-pt-g1.utb, where ⠷ is "[" only after a math character
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("math + 235"),
            parse_rule("lowercase á 12356"),
            parse_rule("after math always [ 12356"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠁⠷"), "aá");
        assert_eq!(table.translate("⠖⠷"), "+[");
    }

    #[test]
    fn backward_decpoint_only_before_a_digit() {
        // as in en-us-g2.ctb, where EBAE's italic sign is also the decimal point
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase s 234"),
            parse_rule("base uppercase A a"),
            parse_rule("capsletter 6"),
            parse_rule("litdigit 1 1"),
            parse_rule("numsign 3456"),
            parse_rule("punctuation . 256"),
            parse_rule("decpoint . 46"),
            parse_rule("emphclass italic"),
            parse_rule("begemphword italic 46"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠨⠎⠃"), "sb");
        assert_eq!(table.translate("⠨⠠⠁"), "A");
        assert_eq!(table.translate("⠼⠁⠨⠁"), "1.a");
    }

    #[test]
    fn backward_numsign_prefers_digit_reading_of_shared_dots() {
        // `litdigit 1` shares dots with `lowercase a` (as in six-dot literary codes,
        // where digits conventionally reuse letter cells). Inside a numsign span the
        // digit reading must win; outside it, the letter reading is unaffected.
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("litdigit 1 1"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠼⠁"), "1");
        assert_eq!(table.translate("⠁"), "a");
    }

    #[test]
    fn backward_numsign_inside_a_character_starts_no_number() {
        // as Dutch `sign # 5-3456`
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("litdigit 1 1"),
            parse_rule("numsign 3456"),
            parse_rule("sign # 5-3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠐⠼⠁"), "#a");
        assert_eq!(table.translate("⠼⠁"), "1");
    }

    #[test]
    fn backward_number_continues_across_numeric_mode_chars() {
        // as in it-it-comp6.utb: "." has a cell of its own as a decimal point
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase e 15"),
            parse_rule("litdigit 1 1"),
            parse_rule("litdigit 5 15"),
            parse_rule("punctuation , 2"),
            parse_rule("punctuation . 256"),
            parse_rule("decpoint , 2"),
            parse_rule("decpoint . 3"),
            parse_rule("numericmodechars .,"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠼⠁⠂⠑"), "1,5");
        assert_eq!(table.translate("⠼⠁⠄⠑"), "1.5");
        assert_eq!(table.translate("⠁⠂⠑"), "a,e");
    }

    #[test]
    fn backward_endnum_ends_a_number_unless_a_digit_follows() {
        // as in bg.utb, which has both rules for each operator
        let rules = [
            parse_rule("space \\s 0"),
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("litdigit 1 1"),
            parse_rule("litdigit 2 12"),
            parse_rule("sign + 235"),
            parse_rule("midendnumericmodechars +"),
            parse_rule("midnum + 235"),
            parse_rule("endnum + 235"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠼⠁⠖⠃"), "1+2");
        assert_eq!(table.translate("⠼⠁⠖⠀⠃"), "1+ b");
    }

    #[test]
    fn rule_matches_an_uppercase_letter_by_its_base() {
        // as in tr-g2.ctb: the Unicode lowercase of "İ" is "i" and a combining dot, so only
        // the table's `base uppercase` says it is "i"
        let rules = [
            parse_rule("lowercase i 24"),
            parse_rule("lowercase n 1345"),
            parse_rule("base uppercase İ i"),
            parse_rule("capsletter 6"),
            parse_rule("always in 35"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("İn"), "⠠⠔");
    }

    #[test]
    fn rule_written_with_a_capital_matches_only_the_capital() {
        // as in sv-8g1.uti, whose capitals have no `base uppercase` rule
        let rules = [
            parse_rule("lowercase o 135"),
            parse_rule("lowercase c 14"),
            parse_rule("lowercase h 125"),
            parse_rule("uppercase O 1357"),
            parse_rule("word och 14"),
            parse_rule("word Och 147"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table =
            PrimaryTable::compile(&rules, Direction::Forward, TranslationStage::Main, &context)
                .unwrap();
        assert_eq!(table.translate("och"), "⠉");
        assert_eq!(table.translate("Och"), "⡉");
    }

    #[test]
    fn backward_number_goes_on_across_a_numeric_mode_character_of_two_cells() {
        // as in da-dk-g16.ctb, where "^" is ⠘⠬ and a `midendnumericmodechars`
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("lowercase j 245"),
            parse_rule("litdigit 1 1"),
            parse_rule("litdigit 2 12"),
            parse_rule("litdigit 0 245"),
            parse_rule("math ^ 45-346"),
            parse_rule("midendnumericmodechars ^"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠼⠃⠘⠬⠁⠚"), "2^10");
    }

    #[test]
    fn backward_digit_sharing_a_letter_cell_reads_as_the_letter() {
        // as in hu-hu-g1.ctb, where `digit 1 16` comes after `lowercase é 16`: liblouis
        // only prefers a `litdigit` inside a number
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase é 16"),
            parse_rule("lowercase t 2345"),
            parse_rule("litdigit 1 1"),
            parse_rule("digit 1 16"),
            parse_rule("hyphen - 36"),
            parse_rule("midendnumericmodechars -"),
            parse_rule("numsign 3456"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠼⠁⠤⠡⠞"), "1-ét");
        assert_eq!(table.translate("⠼⠁⠤⠁"), "1-1");
    }

    #[test]
    fn backward_begcapsword_uppercases_whole_word() {
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("lowercase b 12"),
            parse_rule("base uppercase A a"),
            parse_rule("base uppercase B b"),
            parse_rule("begcapsword 46-46"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠨⠨⠁⠃"), "AB");
    }

    #[test]
    fn backward_capsletter_does_not_shadow_a_real_letter_sharing_its_dots() {
        // Regression: some tables (e.g. Malayalam, Punjabi) include a shared subtable
        // (en-in-g1.ctb) purely for other opcodes, whose capsletter/numsign happen to
        // share dots with one of the table's own script letters (Malayalam "ഃ" and
        // capsletter both use dots 6). Unlike the `$`/capsletter collision, the letter
        // must win here — capsletter should not be recognized as an indicator at all
        // for dots already claimed by a real letter.
        let rules = [
            parse_rule("lowercase a 1"),
            parse_rule("letter b 6"),
            parse_rule("capsletter 6"),
        ];
        let context = TableContext::compile(&rules).unwrap();
        let table = PrimaryTable::compile(
            &rules,
            Direction::Backward,
            TranslationStage::Main,
            &context,
        )
        .unwrap();
        assert_eq!(table.translate("⠠⠁"), "ba");
    }
}
