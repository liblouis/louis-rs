//! Store and find context rules using a simple regexp engine ([`Regexp`](crate::translator::regexp))

use crate::collections::HashSet;

use log::warn;

use crate::parser::{Action, ActionInstruction, Direction, Quantifier, Test, TestInstruction};

use crate::parser::multipass::test::Operator;
use crate::parser::{AnchoredRule, Attribute, CharacterClass, CharacterClasses};
use crate::translator::character_writer::CharacterWriter;
use crate::translator::effect::{Effect, Environment};
use crate::translator::regexp::{Comparison, CompiledRegexp, FirstCharIndex, Regexp};
use crate::translator::swap::SwapClasses;
use crate::translator::table::TableContext;
use crate::translator::translation::{
    Translation, TranslationTarget, TranslationTargets, UnresolvedTranslation,
};
use crate::translator::{CompileError, CompileErrorKind, ResolvedTranslation, TranslationStage};

impl Regexp {
    /// The body and the look-ahead, which is matched but never consumed, see [`Test`]. The
    /// look-behind is a program of its own, see [`ContextRegexp`].
    ///
    /// `cells`: the test reads braille cells, see [`Regexp::from_instruction`].
    fn from_test(
        test: &Test,
        whole_match: bool,
        ctx: &CharacterClasses,
        cells: bool,
    ) -> Result<Self, CompileErrorKind> {
        let body = Regexp::from_instructions(test.body(), whole_match, ctx, cells)?;
        let body = if whole_match {
            Regexp::Consume(Box::new(body))
        } else {
            body
        };
        let mut regexp = body;
        if !test.lookahead().is_empty() {
            let lookahead = Regexp::from_instructions(test.lookahead(), whole_match, ctx, cells)?;
            regexp = Regexp::Concat(Box::new(regexp), Box::new(lookahead));
        }
        Ok(regexp)
    }

    fn from_instructions(
        instructions: &[TestInstruction],
        whole_match: bool,
        ctx: &CharacterClasses,
        cells: bool,
    ) -> Result<Self, CompileErrorKind> {
        let Some((first, rest)) = instructions.split_first() else {
            return Ok(Regexp::Empty);
        };
        let mut ast = Regexp::from_instruction(first, whole_match, ctx, cells)?;
        for instruction in rest {
            let other = Regexp::from_instruction(instruction, whole_match, ctx, cells)?;
            ast = Regexp::Concat(Box::new(ast), Box::new(other));
        }
        Ok(ast)
    }

    /// `cells`: the test reads braille cells, as in the backward main stage. liblouis checks
    /// an attribute or class of a cell by moving on only while the cell has it
    /// (`pass_attributes` in `back_passDoTest`), so a negated one, `[!%class]`, matches a
    /// cell without consuming it. (Forward the cell is taken before the attributes are
    /// looked at, so there `!` only negates.) The cell is then left for the rule after.
    fn from_instruction(
        instruction: &TestInstruction,
        whole_match: bool,
        ctx: &CharacterClasses,
        cells: bool,
    ) -> Result<Self, CompileErrorKind> {
        Ok(match instruction {
            TestInstruction::Variable { var, op, operand } => {
                Regexp::VariableCompare(*var, (*op).into(), *operand)
            }
            TestInstruction::String { s } => Regexp::String(s.to_string()),
            TestInstruction::Dots { dots } => Regexp::String(dots.to_string()),
            TestInstruction::Attributes { attrs, quantifier } => {
                Regexp::from_multipass_attributes(attrs, quantifier, ctx)
            }
            TestInstruction::Class { name, quantifier } => {
                Regexp::from_class(name, quantifier, ctx)?
            }
            TestInstruction::Negate { test } => match test.as_ref() {
                TestInstruction::Attributes {
                    quantifier: None, ..
                }
                | TestInstruction::Class {
                    quantifier: None, ..
                } if cells => Regexp::NotFollowedBy(Box::new(Regexp::from_instruction(
                    test,
                    whole_match,
                    ctx,
                    cells,
                )?)),
                _ => Regexp::from_instruction(test, whole_match, ctx, cells)?.negate(),
            },
            TestInstruction::Replace { tests } => {
                let regexp = Regexp::Capture(Box::new(Regexp::from_instructions(
                    tests,
                    whole_match,
                    ctx,
                    cells,
                )?));
                if whole_match {
                    regexp
                } else {
                    Regexp::Consume(Box::new(regexp))
                }
            }
            TestInstruction::AtBeginning => Regexp::StartAnchor,
            TestInstruction::AtEnd => Regexp::EndAnchor,
        })
    }

    /// A repeated test of a single character, which, as in liblouis, takes as many
    /// characters as it can, up to its maximum, and the test after it starts there: `$l.`
    /// followed by `"g"` doesn't match "big", as the "g" is a letter.
    fn quantified(self, quantifier: &Option<Quantifier>) -> Self {
        let not_followed_by = Box::new(Regexp::NotFollowedBy(Box::new(self.clone())));
        match quantifier {
            None => self,
            Some(Quantifier::Number(n)) => Regexp::RepeatExactly(*n, Box::new(self)),
            Some(Quantifier::Range(min, max)) if min >= max => {
                Regexp::RepeatExactly(*max, Box::new(self))
            }
            // all the characters up to the maximum, or fewer when no more follow
            Some(Quantifier::Range(min, max)) => Regexp::Either(
                Box::new(Regexp::RepeatExactly(*max, Box::new(self.clone()))),
                Box::new(Regexp::Concat(
                    Box::new(Regexp::RepeatAtLeastAtMost(*min, max - 1, Box::new(self))),
                    not_followed_by,
                )),
            ),
            Some(Quantifier::OneOrMore) => {
                Regexp::Concat(Box::new(Regexp::OneOrMore(Box::new(self))), not_followed_by)
            }
        }
    }

    /// A `%name` test matches the characters of the class `name`, which an `attribute` or, as
    /// in liblouis, a swap rule defines. A name that is neither is a table error, as in
    /// liblouis, rather than a test that never matches (#34).
    fn from_class(
        name: &str,
        quantifier: &Option<Quantifier>,
        ctx: &CharacterClasses,
    ) -> Result<Self, CompileErrorKind> {
        let characters = ctx
            .get(&CharacterClass::from(name))
            .ok_or_else(|| CompileErrorKind::ClassNotDefined(name.to_string()))?;
        Ok(Regexp::CharacterClass(characters).quantified(quantifier))
    }

    fn from_multipass_attributes(
        attrs: &HashSet<Attribute>,
        quantifier: &Option<Quantifier>,
        ctx: &CharacterClasses,
    ) -> Self {
        // liblouis compiles `a` to the full attribute mask, so it matches any character no
        // matter what else is in the list -- an alternative with everything else is pointless
        if attrs.contains(&Attribute::Any) {
            return Regexp::Any.quantified(quantifier);
        }
        let mut characters: HashSet<char> = HashSet::default();
        for attr in attrs {
            match attr {
                Attribute::Class(class) => {
                    if let Some(chars) = ctx.get(class) {
                        characters.extend(chars);
                    }
                }
                // liblouis/liblouis#948 wants `$w` to `$z` gone, as they depend on the order of
                // the `attribute` rules: say the rule misses them rather than honour them, until
                // the tables no longer use them (ADR-0028)
                Attribute::ByOrder(_) => warn!("$w to $z are not supported, the test omits them"),
                Attribute::Any => unreachable!("handled above"),
                Attribute::Boundary => unreachable!("only in match patterns"),
            }
        }
        Regexp::CharacterClass(characters).quantified(quantifier)
    }
}

impl TranslationTarget {
    fn from_instruction(
        value: ActionInstruction,
        ctx: &SwapClasses,
        capture_target: &TranslationTarget,
    ) -> Result<Self, CompileErrorKind> {
        match value {
            ActionInstruction::String { s } => Ok(TranslationTarget::Literal(s)),
            ActionInstruction::Dots { dots } => Ok(TranslationTarget::Literal(dots.to_string())),
            ActionInstruction::SwapClass { name } => {
                let swapper = ctx
                    .get(&name)
                    .ok_or(CompileErrorKind::SwapClassNotDefined(name))?;
                Ok(TranslationTarget::Swap(swapper))
            }
            ActionInstruction::Replace => Ok(capture_target.clone()),
            ActionInstruction::Ignore => Ok(TranslationTarget::Literal("".to_string())),
            // ignore instructions that change the environment
            ActionInstruction::Assignment { .. }
            | ActionInstruction::Increment { .. }
            | ActionInstruction::Decrement { .. } => Ok(TranslationTarget::Literal("".to_string())),
        }
    }
}

impl TranslationTargets {
    fn from_instructions(
        values: &[ActionInstruction],
        ctx: &SwapClasses,
        capture_target: &TranslationTarget,
    ) -> Result<Vec<TranslationTarget>, CompileErrorKind> {
        values
            .iter()
            .cloned()
            .map(|instruction| {
                TranslationTarget::from_instruction(instruction, ctx, capture_target)
            })
            .collect()
    }
}

impl From<Operator> for Comparison {
    fn from(operator: Operator) -> Self {
        match operator {
            Operator::Eq => Comparison::Eq,
            Operator::Lt => Comparison::Lt,
            Operator::Gt => Comparison::Gt,
            Operator::LtEq => Comparison::LtEq,
            Operator::GtEq => Comparison::GtEq,
        }
    }
}

/// The effects of the instructions that change variables
fn effects(instructions: &[ActionInstruction]) -> Vec<Effect> {
    instructions
        .iter()
        .filter_map(|instruction| match *instruction {
            ActionInstruction::Assignment { variable, value } => Some(Effect::new(variable, value)),
            ActionInstruction::Increment { variable } => Some(Effect::increment(variable)),
            ActionInstruction::Decrement { variable } => Some(Effect::decrement(variable)),
            _ => None,
        })
        .collect()
}

#[derive(Debug)]
pub struct ContextPatternsBuilder {
    regexps: Vec<ContextRegexp>,
}

/// A rule's test as two programs, like a `match` rule's: the look-behind reversed, to run
/// over the reversed text before the cursor (`None` when there is none), and the body
/// followed by the look-ahead, to run from the cursor.
#[derive(Debug)]
struct ContextRegexp {
    lookbehind: Option<CompiledRegexp>,
    main: CompiledRegexp,
}

impl ContextPatternsBuilder {
    pub fn new() -> Self {
        Self {
            regexps: Vec::new(),
        }
    }

    /// Create a translation based on `test`, `action`, `origin` and `swap_classes`
    fn translation(
        &self,
        action: &Action,
        origin: &AnchoredRule,
        stage: TranslationStage,
        swap_classes: &SwapClasses,
        capture_target: &TranslationTarget,
    ) -> Result<UnresolvedTranslation, CompileError> {
        let targets =
            TranslationTargets::from_instructions(&action.actions(), swap_classes, capture_target)
                .map_err(|e| e.at(origin))?;
        let effects = effects(&action.actions());
        Ok(UnresolvedTranslation::new(
            &targets,
            stage,
            &effects,
            origin.clone(),
        ))
    }

    /// Add a `context`, `correct` or pass rule: compile its `test` into a regular expression
    /// that carries the translation made from its `action`.
    ///
    /// `capture_target` is what the action's `*` turns into, the characters between `[` and
    /// `]`: as they are in the passes, translated by the character definitions in a forward
    /// `context` rule.
    pub fn insert(
        &mut self,
        test: &Test,
        action: &Action,
        origin: &AnchoredRule,
        stage: TranslationStage,
        ctx: &TableContext,
        capture_target: &TranslationTarget,
        direction: Direction,
    ) -> Result<(), CompileError> {
        let translation = Translation::Unresolved(self.translation(
            action,
            origin,
            stage,
            ctx.swap_classes(),
            capture_target,
        )?);
        let test = test.clone().add_implicit_replace();
        // where the stage reads braille, the multipass stages and the main stage backward,
        // the character classes need to be the dots_classes
        let character_classes = match (stage, direction) {
            (TranslationStage::Pre, _) | (TranslationStage::Main, Direction::Forward) => {
                ctx.character_classes()
            }
            (TranslationStage::Main, Direction::Backward)
            | (TranslationStage::Post1 | TranslationStage::Post2 | TranslationStage::Post3, _) => {
                ctx.dots_classes()
            }
            // a display table is a plain character mapping, it has no context rules
            (TranslationStage::Display, _) => unreachable!(),
        };
        let cells = direction == Direction::Backward && stage == TranslationStage::Main;
        let main = Regexp::from_test(
            &test,
            action.consumes_whole_match(),
            character_classes,
            cells,
        )
        .map_err(|e| e.at(origin))?
        .compile_with_payload(translation);
        let lookbehind = if test.lookbehind().is_empty() {
            None
        } else {
            let lookbehind =
                Regexp::from_instructions(test.lookbehind(), false, character_classes, cells)
                    .map_err(|e| e.at(origin))?;
            Some(lookbehind.reverse().compile())
        };
        self.regexps.push(ContextRegexp { lookbehind, main });
        Ok(())
    }

    pub fn build(self) -> ContextPatterns {
        ContextPatterns {
            index: FirstCharIndex::new(self.regexps.iter().map(|r| &r.main)),
            regexps: self.regexps,
        }
    }
}

#[derive(Debug)]
pub struct ContextPatterns {
    regexps: Vec<ContextRegexp>,
    index: FirstCharIndex,
}

impl ContextPatterns {
    /// The rules that match at the cursor: their body and look-ahead match `input`, the text
    /// from the cursor on, and their look-behind matches `preceding`, the text before the
    /// cursor, which must be reversed so that it reads backwards from the cursor.
    ///
    /// `at_start` tells whether `input` begins at position 0 of the whole string being
    /// translated — needed to honor liblouis' `` ` `` ("beginning of input") test anchor,
    /// which can appear anywhere in a compiled pattern (see [`Regexp::StartAnchor`]).
    ///
    /// `writer` writes the characters the action's `*` translates in a forward `context`
    /// rule.
    ///
    /// A rule matches at the cursor and consumes the text before its `[` too, which comes
    /// out as a [`TranslationTarget::TranslateCapture`] by `writer`. The
    /// candidate's `offset` is the number of those characters, and each of them maps to its
    /// own output, see [`PositionMapping`](crate::translator::translation::PositionMapping).
    pub fn find(
        &self,
        input: &str,
        preceding: &str,
        env: &Environment,
        at_start: bool,
        writer: &CharacterWriter,
    ) -> Vec<ResolvedTranslation> {
        self.index
            .candidates(input)
            .iter()
            .filter_map(|&i| {
                let r = &self.regexps[i];
                let found = r.main.find_anchored(input, env, at_start, writer)?;
                match &r.lookbehind {
                    // the weight counts the look-behind too, as in a single forward run
                    Some(lookbehind) => lookbehind
                        .find_anchored(preceding, env, false, writer)
                        .map(|l| {
                            let weight = found.weight() + l.weight();
                            found.with_weight(weight)
                        }),
                    None => Some(found),
                }
            })
            .map(|t| {
                let offset = t.offset();
                if offset == 0 {
                    return t;
                }
                let before: String = input.chars().take(offset).collect();
                let (mut output, mut mappings) =
                    TranslationTarget::TranslateCapture.resolve(&before, writer);
                let len = output.chars().count();
                mappings.extend(t.mappings().iter().map(|m| m.shifted(offset, len)));
                output.push_str(t.output());
                let input = before + t.input();
                // the length is what the rule consumes, which can be more than its input
                let length = offset + t.length();
                t.with_input(&input)
                    .with_output(&output)
                    .with_length(length)
                    .with_mappings(mappings)
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::RuleParser;
    use crate::parser::multipass::action;
    use crate::parser::multipass::test;
    use crate::translator::translation::PositionMapping;

    fn context(class: CharacterClass, chars: &[char]) -> CharacterClasses {
        let mut ctx = CharacterClasses::default();
        for ch in chars {
            ctx.insert(class.clone(), *ch);
        }
        ctx
    }

    #[test]
    fn find_string() {
        let env = Environment::new();
        let tests = test::Parser::new("\"abc\"").tests().unwrap();
        let stage = TranslationStage::Main;
        let ctx = CharacterClasses::default();
        let re = Regexp::from_test(&tests, true, &ctx, false)
            .unwrap()
            .compile();
        assert_eq!(
            re.find("abc", &env).unwrap(),
            ResolvedTranslation::new("", "", 3, stage, None).with_length(3)
        );
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn backward_negated_class_takes_no_cell() {
        // A `context` rule test reading braille cells: liblouis moves on only while the
        // cell has the attribute (`pass_attributes` in `back_passDoTest`), so a negated
        // class test matches a cell without consuming it and `*` copies nothing.
        // `ru-litbrl.ctb` ends a mode this way before a comma, which the rule after the
        // context rule then writes.
        let env = Environment::new();
        let ctx = context(CharacterClass::Letter, &['⠁', '⠃']);
        let tests = test::Parser::new("[!$l]").tests().unwrap();
        let matched = Regexp::from_test(&tests, true, &ctx, true)
            .unwrap()
            .compile()
            .find("⠂", &env)
            .unwrap();
        assert_eq!(matched.length(), 0);
        assert_eq!(matched.output(), "");
        let re = Regexp::from_test(&tests, true, &ctx, true)
            .unwrap()
            .compile();
        assert!(!re.is_match("⠁", &env));
        // forward the cell is taken before the attributes are looked at
        let re = Regexp::from_test(&tests, true, &ctx, false)
            .unwrap()
            .compile();
        assert_eq!(re.find("⠂", &env).unwrap().length(), 1);
    }

    #[test]
    fn find_attribute_digit() {
        let env = Environment::new();
        let tests = test::Parser::new("$d").tests().unwrap();
        let stage = TranslationStage::Main;
        let ctx = context(CharacterClass::Digit, &['1', '2', '3']);
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            stage,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("1", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("2", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("3", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn repeated_test_takes_all_it_can() {
        let env = Environment::new();
        let ctx = context(CharacterClass::Letter, &['b', 'g', 'i']);
        let matches = |test: &str, input: &str| {
            let tests = test::Parser::new(test).tests().unwrap();
            let re = Regexp::from_test(&tests, true, &ctx, false)
                .unwrap()
                .compile();
            re.is_match(input, &env)
        };
        // the repetition takes the "g", so none is left for the test after it
        assert!(!matches(r#"$l."g""#, "big"));
        assert!(matches(r#"$l."-""#, "bi-"));
        // up to its maximum, after which the next test goes on
        assert!(matches(r#"$l1-2"g""#, "big"));
        assert!(!matches(r#"$l1-3"g""#, "big"));
        // a negated test likewise takes everything that isn't a letter
        assert!(!matches(r#"!$l."-""#, "--"));
        assert!(matches(r#"!$l."g""#, "--g"));
    }

    /// `$a` is liblouis' "any character": it matches whatever is there, even with no
    /// character classes defined at all
    #[test]
    fn find_attribute_any() {
        let env = Environment::new();
        let tests = test::Parser::new("$a").tests().unwrap();
        let stage = TranslationStage::Main;
        let ctx = CharacterClasses::default();
        let re = Regexp::from_test(&tests, true, &ctx, false)
            .unwrap()
            .compile();
        assert_eq!(
            re.find("x", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(re.find("", &env), None);
    }

    #[test]
    fn find_attribute_uppercase() {
        let env = Environment::new();
        let tests = test::Parser::new("$U").tests().unwrap();
        let stage = TranslationStage::Main;
        let ctx = context(CharacterClass::Uppercase, &['A', 'B', 'C']);
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            stage,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("A", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("A", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("C", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn find_attribute_uppercase_punctuation_or_sign() {
        let env = Environment::new();
        let tests = test::Parser::new("$USp").tests().unwrap();
        let mut ctx = CharacterClasses::default();
        let stage = TranslationStage::Main;
        for c in ['A', 'B', 'C'] {
            ctx.insert(CharacterClass::Uppercase, c);
        }
        for c in ['.', ',', '!'] {
            ctx.insert(CharacterClass::Punctuation, c);
        }
        for c in ['%', '&', '/'] {
            ctx.insert(CharacterClass::Sign, c);
        }
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            stage,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("%", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find(".", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("A", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn find_character_class() {
        let env = Environment::new();
        let tests = test::Parser::new("%letter").tests().unwrap();
        let stage = TranslationStage::Main;
        let ctx = context(CharacterClass::Letter, &['a', 'b', 'c']);
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            stage,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("a", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("b", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("c", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn find_character_class_three() {
        let env = Environment::new();
        let tests = test::Parser::new("%letter3").tests().unwrap();
        let stage = TranslationStage::Main;
        let ctx = context(CharacterClass::Letter, &['a', 'b', 'c']);
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            stage,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("abc", &env).unwrap(),
            ResolvedTranslation::new("", "", 3, stage, None).with_length(3)
        );
        assert_eq!(
            re.find("bbb", &env).unwrap(),
            ResolvedTranslation::new("", "", 3, stage, None).with_length(3)
        );
        assert_eq!(
            re.find("ccc", &env).unwrap(),
            ResolvedTranslation::new("", "", 3, stage, None).with_length(3)
        );
        assert_eq!(re.find("a", &env), None);
        assert_eq!(re.find("aa", &env), None);
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn find_character_class_any() {
        let env = Environment::new();
        let tests = test::Parser::new("%letter.").tests().unwrap();
        let stage = TranslationStage::Main;
        let ctx = context(CharacterClass::Letter, &['a', 'b', 'c']);
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            stage,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("a", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("b", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(
            re.find("c", &env).unwrap(),
            ResolvedTranslation::new("", "", 1, stage, None).with_length(1)
        );
        assert_eq!(re.find("y", &env), None);
        assert_eq!(
            re.find("bbb", &env).unwrap(),
            ResolvedTranslation::new("", "", 3, stage, None).with_length(3)
        );
        assert_eq!(
            re.find("ccc", &env).unwrap(),
            ResolvedTranslation::new("", "", 3, stage, None).with_length(3)
        );
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn find_capture_with_character_class() {
        let env = Environment::new();
        let tests = test::Parser::new("\"a\"[%digit]\"b\"").tests().unwrap();
        let ctx = context(CharacterClass::Digit, &['1', '2', '3']);
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            TranslationStage::Main,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("a1b", &env).unwrap(),
            ResolvedTranslation::new("1", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(
            re.find("a2b", &env).unwrap(),
            ResolvedTranslation::new("2", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(
            re.find("a3b", &env).unwrap(),
            ResolvedTranslation::new("3", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(re.find("bbb", &env), None);
        assert_eq!(re.find("ccc", &env), None);
        assert_eq!(re.find("a", &env), None);
        assert_eq!(re.find("aa", &env), None);
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn find_capture_with_attribute() {
        let env = Environment::new();
        let tests = test::Parser::new("\"a\"[$dU]\"b\"").tests().unwrap();
        let mut ctx = context(CharacterClass::Digit, &['1', '2', '3']);
        for c in ['A', 'B', 'C'] {
            ctx.insert(CharacterClass::Uppercase, c);
        }
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            TranslationStage::Main,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(
            re.find("a1b", &env).unwrap(),
            ResolvedTranslation::new("1", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(
            re.find("a2b", &env).unwrap(),
            ResolvedTranslation::new("2", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(
            re.find("a3b", &env).unwrap(),
            ResolvedTranslation::new("3", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(
            re.find("aAb", &env).unwrap(),
            ResolvedTranslation::new("A", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(
            re.find("aBb", &env).unwrap(),
            ResolvedTranslation::new("B", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(
            re.find("aCb", &env).unwrap(),
            ResolvedTranslation::new("C", "", 3, TranslationStage::Main, None).with_length(3)
        );
        assert_eq!(re.find("bbb", &env), None);
        assert_eq!(re.find("ccc", &env), None);
        assert_eq!(re.find("a", &env), None);
        assert_eq!(re.find("aa", &env), None);
        assert_eq!(re.find("def", &env), None);
    }

    #[test]
    fn find_capture_with_attribute_and_quantifier() {
        let env = Environment::new();
        let tests = test::Parser::new("\"a\"[$dU3]\"b\"").tests().unwrap();
        let mut ctx = context(CharacterClass::Digit, &['1', '2', '3']);
        for c in ['A', 'B', 'C'] {
            ctx.insert(CharacterClass::Uppercase, c);
        }
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("".to_string())],
            TranslationStage::Main,
            &[],
            None,
        ));
        let regexp = Regexp::from_test(&tests, true, &ctx, false).unwrap();
        let re = regexp.compile_with_payload(translation);
        assert_eq!(re.find("a1b", &env), None);
        assert_eq!(re.find("a22b", &env), None);
        assert_eq!(re.find("a31b", &env), None);
        assert_eq!(
            re.find("a123b", &env).unwrap(),
            ResolvedTranslation::new("123", "", 5, TranslationStage::Main, None).with_length(5)
        );
        assert_eq!(
            re.find("a222b", &env).unwrap(),
            ResolvedTranslation::new("222", "", 5, TranslationStage::Main, None).with_length(5)
        );
        assert_eq!(
            re.find("a321b", &env).unwrap(),
            ResolvedTranslation::new("321", "", 5, TranslationStage::Main, None).with_length(5)
        );
        assert_eq!(
            re.find("aABCb", &env).unwrap(),
            ResolvedTranslation::new("ABC", "", 5, TranslationStage::Main, None).with_length(5)
        );
        assert_eq!(
            re.find("aBBBb", &env).unwrap(),
            ResolvedTranslation::new("BBB", "", 5, TranslationStage::Main, None).with_length(5)
        );
        assert_eq!(
            re.find("aCBAb", &env).unwrap(),
            ResolvedTranslation::new("CBA", "", 5, TranslationStage::Main, None).with_length(5)
        );
        assert_eq!(re.find("bbb", &env), None);
        assert_eq!(re.find("ccc", &env), None);
        assert_eq!(re.find("a", &env), None);
        assert_eq!(re.find("aa", &env), None);
        assert_eq!(re.find("def", &env), None);
    }

    // just create some fake anchored rule for testing purposes
    fn origin(line: &str) -> AnchoredRule {
        let rule = RuleParser::new(line).rule().unwrap();
        AnchoredRule::new(rule, None, 0)
    }

    #[test]
    fn context_simple() {
        let env = Environment::new();
        let tests = test::Parser::new("\"abc\"").tests().unwrap();
        let action = action::Parser::new("\"A_B_C\"").actions().unwrap();
        let origin = origin("context \"abc\" \"A_B_C\"");
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &TableContext::default(),
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            ResolvedTranslation::new("abc", "A_B_C", 3, TranslationStage::Main, origin.clone());
        let patterns = builder.build();
        assert_eq!(
            patterns.find("abc", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        assert_eq!(
            patterns.find("def", "", &env, true, &CharacterWriter::verbatim()),
            []
        );
    }

    #[test]
    fn context_capture() {
        let env = Environment::new();
        let tests = test::Parser::new(r#"["abc"]"#).tests().unwrap();
        let action = action::Parser::new(r#""<"*">""#).actions().unwrap();
        let origin = origin(r#"context "abc" "<"*">""#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &TableContext::default(),
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            ResolvedTranslation::new("abc", "<abc>", 3, TranslationStage::Main, origin.clone())
                .with_mappings(PositionMapping::run(0, 1, 3));
        let patterns = builder.build();
        assert_eq!(
            patterns.find("abc", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        assert!(
            patterns
                .find("def", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_at_beginning_anchor() {
        let env = Environment::new();
        let tests = test::Parser::new(r#"`"a""#).tests().unwrap();
        let action = action::Parser::new(r#""X""#).actions().unwrap();
        let origin = origin(r#"context `"a" "X""#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &TableContext::default(),
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            ResolvedTranslation::new("a", "X", 1, TranslationStage::Main, origin.clone());
        let patterns = builder.build();
        // matches when `input` truly starts at position 0 of the whole string being translated
        assert_eq!(
            patterns.find("a", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        // does not match when we are mid-string, even though the substring looks identical
        assert!(
            patterns
                .find("a", "", &env, false, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_at_end_anchor() {
        let env = Environment::new();
        let tests = test::Parser::new(r#""a"~"#).tests().unwrap();
        let action = action::Parser::new(r#""X""#).actions().unwrap();
        let origin = origin(r#"context "a"~ "X""#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &TableContext::default(),
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            ResolvedTranslation::new("a", "X", 1, TranslationStage::Main, origin.clone());
        let patterns = builder.build();
        // matches when "a" is exactly the whole remaining input
        assert_eq!(
            patterns.find("a", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        // does not match when there is trailing input after "a"
        assert!(
            patterns
                .find("ab", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_at_beginning_anchor_after_other_test() {
        // liblouis/liblouis#2071: `quotation-marks.uti:26` places `` ` `` after `#1=0` rather
        // than first. The manual says it must be first, but the compiler doesn't enforce that,
        // and both `` ` `` and `#1=0` are zero-width test-phase conditions, so this must behave
        // identically to `context_at_beginning_anchor` above.
        let mut env = Environment::new();
        env.apply(&Effect::new(1, 0));
        let tests = test::Parser::new(r#"#1=0`"a""#).tests().unwrap();
        let action = action::Parser::new(r#""X""#).actions().unwrap();
        let origin = origin(r#"context #1=0`"a" "X""#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &TableContext::default(),
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            ResolvedTranslation::new("a", "X", 1, TranslationStage::Main, origin.clone());
        let patterns = builder.build();
        assert_eq!(
            patterns.find("a", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        assert!(
            patterns
                .find("a", "", &env, false, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_negated_beginning_and_end_anchor() {
        let env = Environment::new();
        let tests = test::Parser::new(r#"!`"a""#).tests().unwrap();
        let action = action::Parser::new(r#""X""#).actions().unwrap();
        let origin = origin(r#"context !`"a" "X""#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &TableContext::default(),
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            ResolvedTranslation::new("a", "X", 1, TranslationStage::Main, origin.clone());
        let patterns = builder.build();
        // "not at the beginning" -- opposite of `context_at_beginning_anchor`
        assert!(
            patterns
                .find("a", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
        assert_eq!(
            patterns.find("a", "", &env, false, &CharacterWriter::verbatim()),
            [translation]
        );
    }

    #[test]
    fn context_lookbehind_is_not_consumed() {
        // `_1$d[...]`: the parser makes `$d` a look-behind, checked backwards from the
        // cursor, so the rule is found at the bracket and only the bracket is consumed
        let env = Environment::new();
        let tests = test::Parser::new(r#"_1$d["b"]"#).tests().unwrap();
        let action = action::Parser::new(r#""X""#).actions().unwrap();
        let origin = origin(r#"context _1$d["b"] "X""#);
        let stage = TranslationStage::Main;
        let ctx = TableContext::new(
            CharacterClasses::new(&[(CharacterClass::Digit, &['a'])]),
            CharacterClasses::default(),
            SwapClasses::default(),
        );
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &ctx,
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let patterns = builder.build();
        // "a" is a digit here, so the rule fires on "b", the look-behind checked backwards
        // from it: `length()` is 1, just "b", while `weight()`, used only to rank competing
        // candidates, counts the digit too
        let translation = ResolvedTranslation::new("b", "X", 2, stage, origin.clone());
        assert_eq!(
            patterns.find("b", "a", &env, false, &CharacterWriter::verbatim()),
            [translation]
        );
        // does not fire when the preceding character isn't a digit
        assert!(
            patterns
                .find("b", "b", &env, false, &CharacterWriter::verbatim())
                .is_empty()
        );
        // nor at the start of the input, with nothing before it
        assert!(
            patterns
                .find("b", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_lookahead_is_not_consumed() {
        // `[...]!$d_`: the parser makes `!$d` a look-ahead, checked after the bracket and
        // left for the next position to translate on its own.
        let env = Environment::new();
        let tests = test::Parser::new(r#"["b"]!$d_"#).tests().unwrap();
        let action = action::Parser::new(r#""X""#).actions().unwrap();
        let origin = origin(r#"context ["b"]!$d_ "X""#);
        let stage = TranslationStage::Main;
        let ctx = TableContext::new(
            CharacterClasses::new(&[(CharacterClass::Digit, &['1'])]),
            CharacterClasses::default(),
            SwapClasses::default(),
        );
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &ctx,
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let patterns = builder.build();
        // matches, and only consumes "b" (`length()` 1), when followed by a non-digit; `weight()`
        // is 2, reflecting the whole "b"+"z" span that was checked
        let translation = ResolvedTranslation::new("b", "X", 2, stage, origin.clone());
        assert_eq!(
            patterns.find("bz", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        // does not fire when followed by a digit
        assert!(
            patterns
                .find("b1", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_lookbehind_and_lookahead_without_brackets_or_with_star() {
        // th-g2.ctb: `"ใคร"!%ToneAndVowels_` has no brackets and `"เ"[...]"ีย"!"์"_ *...`
        // copies with `*`, so both consume the whole body, but not the look-ahead or
        // look-behind
        let env = Environment::new();
        let ctx = TableContext::new(
            CharacterClasses::new(&[(CharacterClass::Digit, &['1'])]),
            CharacterClasses::default(),
            SwapClasses::default(),
        );
        let find_after = |test: &str, action: &str, preceding: &str, input: &str| {
            let origin = origin(&format!("context {test} {action}"));
            let tests = test::Parser::new(test).tests().unwrap();
            let action = action::Parser::new(action).actions().unwrap();
            let mut builder = ContextPatternsBuilder::new();
            builder
                .insert(
                    &tests,
                    &action,
                    &origin,
                    TranslationStage::Main,
                    &ctx,
                    &TranslationTarget::Capture,
                    Direction::Forward,
                )
                .unwrap();
            builder
                .build()
                .find(
                    input,
                    preceding,
                    &env,
                    preceding.is_empty(),
                    &CharacterWriter::verbatim(),
                )
                .iter()
                .map(|t| (t.output().to_string(), t.length()))
                .collect::<Vec<_>>()
        };
        let find = |test: &str, action: &str, input: &str| find_after(test, action, "", input);
        assert_eq!(find(r#""b"!$d_"#, r#""X""#, "bz"), [("X".into(), 1)]);
        assert_eq!(find(r#""b"!$d_"#, r#""X""#, "b1"), []);
        assert_eq!(
            find(r#""a"["b"]!$d_"#, r#"*"Y""#, "abz"),
            [("bY".into(), 2)]
        );
        // a look-back spanning more than the last instruction
        assert_eq!(find(r#""b"!$d"c"_2"#, r#""X""#, "bzc"), [("X".into(), 1)]);
        // one that ends inside a string splits it
        assert_eq!(find(r#""b""cd"_1"#, r#""X""#, "bcd"), [("X".into(), 2)]);
        // a look-behind with `*`, as da-dk-g26.ctb's `_$D[@6-46-6] *`, consumes only the
        // bracket
        assert_eq!(
            find_after(r#"_$d["b"]"#, r#"*"Y""#, "1", "b"),
            [("bY".into(), 1)]
        );
        assert_eq!(find_after(r#"_$d["b"]"#, r#"*"Y""#, "z", "b"), []);
        // and at the start of the input there is nothing to look behind at
        assert_eq!(find(r#"_$d["b"]"#, r#"*"Y""#, "b"), []);
    }

    #[test]
    fn context_beginning_and_end_anchor_regression() {
        // Regression test for da-dk-g26.ctb's `["-"]~ @36-36: a hyphen that is both anchored to
        // the beginning and the end of input (i.e. the whole input is exactly "-") must not match
        // when there is trailing text after the hyphen, e.g. "-0". Before this fix, the `~`
        // anchor was silently ignored, so this rule matched "-0" and doubled the hyphen cell.
        let env = Environment::new();
        let tests = test::Parser::new(r#"`["-"]~"#).tests().unwrap();
        let action = action::Parser::new("*").actions().unwrap();
        let origin = origin(r#"context `["-"]~ *"#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &TableContext::default(),
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            ResolvedTranslation::new("-", "-", 1, TranslationStage::Main, origin.clone())
                .with_mappings(PositionMapping::run(0, 0, 1));
        let patterns = builder.build();
        assert_eq!(
            patterns.find("-", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        assert!(
            patterns
                .find("-0", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
        assert!(
            patterns
                .find("-", "", &env, false, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_capture_with_class() {
        let env = Environment::new();
        let tests = test::Parser::new("@135[%accent]@13456").tests().unwrap();
        let action = action::Parser::new("*@136").actions().unwrap();
        let origin = origin("pass2 @135[%accent]@13456 *@136");
        let stage = TranslationStage::Post1;
        let ctx = TableContext::new(
            CharacterClasses::new(&[(CharacterClass::UserDefined("accent".to_string()), &['΄'])]),
            CharacterClasses::new(&[(CharacterClass::UserDefined("accent".to_string()), &['⠐'])]),
            SwapClasses::default(),
        );
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &ctx,
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            // `*@136` copies the bracket and advances to `endMatch`, so all three cells go
            ResolvedTranslation::new("⠐", "⠐⠥", 3, TranslationStage::Post1, origin.clone())
                .with_length(3)
                .with_mappings(PositionMapping::run(0, 0, 1));
        let patterns = builder.build();
        assert_eq!(
            patterns.find("⠕⠐⠽", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        assert!(
            patterns
                .find("⠕", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_capture_advanced() {
        let env = Environment::new();
        let tests = test::Parser::new(r#"$p3["abc"]$p3"#).tests().unwrap();
        let action = action::Parser::new(r#""<"*">""#).actions().unwrap();
        let context = TableContext::new(
            CharacterClasses::new(&[(CharacterClass::Punctuation, &['{', '}'])]),
            CharacterClasses::default(),
            SwapClasses::default(),
        );
        let origin = origin(r#"context $p3"abc"$p3 "<"*">""#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &context,
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        let translation =
            // `"<"*">"` copies the bracket and advances to `endMatch`, eating both `$p3`s
            ResolvedTranslation::new("abc", "<abc>", 9, TranslationStage::Main, origin.clone())
                .with_length(9)
                .with_mappings(PositionMapping::run(0, 1, 3));
        let patterns = builder.build();
        assert_eq!(
            patterns.find("{{{abc}}}", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        assert!(
            patterns
                .find("def", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
    }

    #[test]
    fn context_swap() {
        let env = Environment::new();
        let tests = test::Parser::new(r#"$p3["abc"]$p3"#).tests().unwrap();
        let action = action::Parser::new(r#""<"%foo">""#).actions().unwrap();
        let context = TableContext::new(
            CharacterClasses::new(&[(CharacterClass::Punctuation, &['{', '}'])]),
            CharacterClasses::default(),
            SwapClasses::new(&[("foo", &[('a', "A"), ('b', "B"), ('c', "C")])]),
        );
        let origin = origin(r#"context $p3"abc"$p3 "<"%foo">""#);
        let stage = TranslationStage::Main;
        let mut builder = ContextPatternsBuilder::new();
        builder
            .insert(
                &tests,
                &action,
                &origin,
                stage,
                &context,
                &TranslationTarget::Capture,
                Direction::Forward,
            )
            .unwrap();
        // the leading `$p3` is copied and consumed, the trailing one only looked at
        let translation = ResolvedTranslation::new(
            "{{{abc",
            "{{{<ABC>",
            9,
            TranslationStage::Main,
            origin.clone(),
        )
        .with_offset(3)
        .with_mappings([PositionMapping::run(0, 0, 3), PositionMapping::run(3, 4, 3)].concat());
        let patterns = builder.build();
        assert_eq!(
            patterns.find("{{{abc}}}", "", &env, true, &CharacterWriter::verbatim()),
            [translation]
        );
        assert!(
            patterns
                .find("def", "", &env, true, &CharacterWriter::verbatim())
                .is_empty()
        );
    }
}
