//! Cursor-based multipass tests that cannot be represented by a forward NFA.
//! Ordinary patterns retain the regexp engine. Rewinds count Unicode scalars.
use super::effect::Environment;
use super::translation::{Resolve, UnresolvedTranslation};
use super::{CharacterDefinition, CompileErrorKind, ResolvedTranslation};
use crate::parser::multipass::test::Operator;
use crate::parser::{
    Attribute, CharacterClass, CharacterClasses, Direction, Quantifier, TestInstruction,
};
use std::collections::HashSet;

#[derive(Debug)]
enum Op {
    Text(String),
    Class(Option<HashSet<char>>, usize, usize),
    Variable(u8, Operator, u8),
    Negate(Box<Op>),
    Back(u8),
    Start,
    End,
    Open,
    Close,
}

#[cfg(test)]
mod tests {
    use crate::{Direction, Translator};
    #[test]
    fn arbitrary_cursor_tests_match_c_339_observations() {
        let source = "letter a 1\nletter b 12\nletter c 14\nletter x 1346\nnoback context \"ab\"_1[\"b\"] @14\nnoback context \"ab\" @1346\n";
        assert_eq!(
            Translator::from_table_source(source, Direction::Forward)
                .unwrap()
                .translate("ab"),
            "⠁⠉"
        );
        let source =
            "letter a 1\nletter b 12\ndigit 1 1\ndigit 2 12\nnoback correct [$d2]_2 \"a\"\n";
        assert_eq!(
            Translator::from_table_source(source, Direction::Forward)
                .unwrap()
                .translate("12"),
            "⠁"
        );
        let source = "letter f 124\nletter u 136\nletter o 135\nnofor correct _[\"fu\"] \"oo\"\n";
        assert_eq!(
            Translator::from_table_source(source, Direction::Backward)
                .unwrap()
                .translate("⠋⠥"),
            "foo"
        );
        let source =
            "letter a 1\nletter b 12\nattribute foo a\nnoback correct %foo_[\"ab\"] \"b\"\n";
        assert_eq!(
            Translator::from_table_source(source, Direction::Forward)
                .unwrap()
                .translate("ab"),
            "⠃"
        );
    }

    #[test]
    fn terminal_attribute_prefix_checks_its_name_without_creating_a_rule() {
        let valid = "letter a 1\nattribute x a\nafter x\n";
        assert_eq!(
            Translator::from_table_source(valid, Direction::Forward)
                .unwrap()
                .translate("a"),
            "⠁"
        );
        assert!(
            Translator::from_table_source("letter a 1\nafter missing\n", Direction::Forward)
                .is_err()
        );
        assert!(Translator::from_table_source("letter a 1\nafter\n", Direction::Forward).is_err());
    }
}
#[derive(Debug)]
pub(super) struct CursorProgram {
    ops: Vec<Op>,
    translation: UnresolvedTranslation,
    whole_match: bool,
    direction: Direction,
}
impl CursorProgram {
    pub fn compile(
        tests: &[TestInstruction],
        ctx: &CharacterClasses,
        translation: UnresolvedTranslation,
        whole_match: bool,
        direction: Direction,
    ) -> Result<Self, CompileErrorKind> {
        fn compile(
            tests: &[TestInstruction],
            ctx: &CharacterClasses,
            ops: &mut Vec<Op>,
        ) -> Result<(), CompileErrorKind> {
            for test in tests {
                let limits = |q: &Option<Quantifier>| match q {
                    None => (1, 1),
                    Some(Quantifier::Number(n)) => (*n as usize, *n as usize),
                    Some(Quantifier::Range(a, b)) => (*a as usize, *b as usize),
                    Some(Quantifier::OneOrMore) => (1, 65535),
                };
                let instruction = match test {
                    TestInstruction::Lookback(n) => Op::Back(*n),
                    TestInstruction::String { s } => Op::Text(s.clone()),
                    TestInstruction::Dots { dots } => Op::Text(dots.to_string()),
                    TestInstruction::Variable { var, op, operand } => {
                        Op::Variable(*var, *op, *operand)
                    }
                    TestInstruction::AtBeginning => Op::Start,
                    TestInstruction::AtEnd => Op::End,
                    TestInstruction::Class { name, quantifier } => {
                        let set = ctx
                            .get(&CharacterClass::from(name.as_str()))
                            .ok_or_else(|| CompileErrorKind::ClassNotDefined(name.clone()))?;
                        let (min, max) = limits(quantifier);
                        Op::Class(Some(set), min, max)
                    }
                    TestInstruction::Attributes { attrs, quantifier } => {
                        let set = if attrs.contains(&Attribute::Any) {
                            None
                        } else {
                            let mut set = HashSet::new();
                            for attr in attrs {
                                match attr {
                                    Attribute::Class(class) => {
                                        set.extend(ctx.get(class).unwrap_or_default())
                                    }
                                    Attribute::ByOrder(order) => {
                                        set.extend(ctx.by_order(*order).unwrap_or_default())
                                    }
                                    _ => {}
                                }
                            }
                            Some(set)
                        };
                        let (min, max) = limits(quantifier);
                        Op::Class(set, min, max)
                    }
                    TestInstruction::Negate { test } => {
                        let mut nested = Vec::new();
                        compile(std::slice::from_ref(test), ctx, &mut nested)?;
                        Op::Negate(Box::new(nested.pop().expect("one negated test")))
                    }
                    TestInstruction::Replace { tests } => {
                        ops.push(Op::Open);
                        compile(tests, ctx, ops)?;
                        Op::Close
                    }
                };
                ops.push(instruction);
            }
            Ok(())
        }
        let mut ops = Vec::new();
        compile(tests, ctx, &mut ops)?;
        Ok(Self {
            ops,
            translation,
            whole_match,
            direction,
        })
    }
    pub fn find(
        &self,
        source: &str,
        start: usize,
        env: &Environment,
        definitions: &CharacterDefinition,
    ) -> Option<ResolvedTranslation> {
        fn test(
            op: &Op,
            source: &str,
            pos: &mut usize,
            env: &Environment,
            direction: Direction,
            negate: bool,
        ) -> bool {
            if let Op::Negate(inner) = op {
                return test(inner, source, pos, env, direction, !negate);
            }
            if let Op::Class(set, min, max) = op {
                let from = *pos;
                let mut count = 0;
                for (offset, character) in source[from..].char_indices().take(*max) {
                    let member = set.as_ref().is_none_or(|set| set.contains(&character));
                    let accepts = if negate && direction == Direction::Forward {
                        !member
                    } else {
                        member
                    };
                    if !accepts {
                        break;
                    }
                    *pos = from + offset + character.len_utf8();
                    count += 1;
                }
                return if negate && direction == Direction::Backward {
                    count < *min
                } else {
                    count >= *min
                };
            }
            let result = match op {
                Op::Text(text) => {
                    let result = source[*pos..].starts_with(text);
                    if result || negate {
                        for _ in text.chars() {
                            let Some(character) = source[*pos..].chars().next() else {
                                return false;
                            };
                            *pos += character.len_utf8();
                        }
                    }
                    result
                }
                Op::Back(count) => {
                    if *count > 0 {
                        let Some((offset, _)) =
                            source[..*pos].char_indices().rev().nth(*count as usize - 1)
                        else {
                            return false;
                        };
                        *pos = offset;
                    }
                    true
                }
                Op::Start => *pos == 0,
                Op::End => *pos == source.len(),
                Op::Variable(slot, op, wanted) => {
                    let actual = env.get(*slot).copied().unwrap_or(0);
                    match op {
                        Operator::Eq => actual == *wanted,
                        Operator::Gt => actual > *wanted,
                        Operator::Lt => actual < *wanted,
                        Operator::GtEq => actual >= *wanted,
                        Operator::LtEq => actual <= *wanted,
                    }
                }
                _ => unreachable!("markers are handled by the program"),
            };
            result != negate
        }
        let mut pos = start;
        let (mut open, mut close) = (None, None);
        let mut farthest = start;
        for op in &self.ops {
            match op {
                Op::Open => open = Some(pos),
                Op::Close => close = Some(pos),
                _ if !test(op, source, &mut pos, env, self.direction, false) => return None,
                _ => {}
            }
            farthest = farthest.max(pos);
        }
        let (open, close) = (open.unwrap_or(start), close.unwrap_or(pos));
        if close < open {
            return None;
        }
        let end = if self.whole_match { pos } else { close };
        if end < start || close < start {
            return None;
        }
        let offset = source[start..open.max(start)].chars().count();
        let consumed = source[start..end].chars().count();
        if consumed < offset {
            return None;
        }
        Some(
            self.translation
                .clone()
                .resolve(
                    &source[open..close],
                    offset..consumed,
                    source[start..farthest].chars().count(),
                    definitions,
                )
                .with_input(&source[open.max(start)..close]),
        )
    }
}
