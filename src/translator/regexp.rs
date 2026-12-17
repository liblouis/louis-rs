//! Regular expression engine implemented using a virtual machine.
//!
//! This module implements a regular expression compiler and virtual machine
//! executor based on the approach described in [Regular Expression Matching:
//! the Virtual Machine Approach](https://swtch.com/~rsc/regexp/regexp2.html) by
//! Russ Cox.
//!
//! The engine compiles regular expression ASTs into a sequence of virtual
//! machine instructions that can be executed to match patterns against input
//! strings. This approach provides efficient matching with linear time
//! complexity and support for features like character classes, quantifiers, and
//! captures.

mod character_set;
mod first_char_index;

pub use first_char_index::FirstCharIndex;

use crate::collections::HashSet;
use std::ops::Range;

use character_set::CharacterSet;

use smallvec::SmallVec;

use crate::translator::{
    CharacterDefinition, ResolvedTranslation,
    effect::Environment,
    translation::{Resolve, Translation},
};

/// Whether `actual` matches `expected` case-insensitively, lowercasing only `actual`.
/// A character without a single-character lowercase mapping never matches.
///
/// This runs for most characters of the input, and `to_lowercase` looks the character up
/// in the Unicode tables, so an ASCII character is lowercased directly and any other is
/// looked up once.
fn chars_match_case_insensitive(actual: char, expected: char) -> bool {
    if actual.is_ascii() {
        return actual.to_ascii_lowercase() == expected;
    }
    let mut lowercase = actual.to_lowercase();
    lowercase.len() == 1 && lowercase.next() == Some(expected)
}

/// Abstract syntax tree representation of regular expressions
#[derive(Debug, Clone)]
pub enum Regexp {
    Concat(Box<Regexp>, Box<Regexp>),
    Either(Box<Regexp>, Box<Regexp>),
    Optional(Box<Regexp>),
    ZeroOrMore(Box<Regexp>),
    OneOrMore(Box<Regexp>),
    Any,
    CharacterClass(HashSet<char>),
    NotCharacterClass(HashSet<char>),
    RepeatExactly(u8, Box<Regexp>),
    RepeatAtLeastAtMost(u8, u8, Box<Regexp>),
    /// The part of the regexp that is captured. Never nest one inside another: The VM
    /// instructions do not handle that.
    Capture(Box<Regexp>),
    /// The part of the regexp that is consumed, as opposed to merely matched. Never nest
    /// one inside another: The VM instructions do not handle that.
    Consume(Box<Regexp>),
    /// Convenience that is unrolled into a sequence of [`Char`](Instruction#variant.Char)
    String(String),
    /// Convenience that is unrolled into a sequence of [`NotChar`](Instruction#variant.NotChar)
    NotString(String),
    /// Like [`String`](Regexp::String), but each character is compared case-insensitively —
    /// mirroring `TrieNode::char_transition`, which lowercases the *input* character before
    /// comparing against the (by table-author
    /// convention, already lowercase) stored one, rather than folding both sides. liblouis' own
    /// `match` opcode does the same for its literal `chars` field: it's found via the same
    /// case-insensitive `validMatch`/`toLowercase` used for every other opcode, and only the
    /// `pre`/`post` context patterns go through the strictly case-sensitive pattern matcher.
    CaseInsensitiveString(String),
    /// Check whether the variable at index compares to the given value as given
    VariableCompare(VariableIndex, Comparison, u8),
    Group(Box<Regexp>),
    /// To support empty captures, we need an empty AST
    Empty,
    /// Zero-width assertion that matches only when there is no input left, i.e. the match has
    /// reached the true end of the whole string being translated
    EndAnchor,
    /// Zero-width assertion that matches only when there is still input left. The negation of
    /// [`EndAnchor`](Regexp::EndAnchor).
    NotEndAnchor,
    /// Zero-width assertion that matches only when the match has consumed no input yet
    /// *and* the caller confirms this whole call started at the true beginning of the
    /// original string being translated.
    StartAnchor,
    /// Zero-width assertion that matches unless the match is at the true beginning of the
    /// original string. The negation of [`StartAnchor`](Regexp::StartAnchor).
    NotStartAnchor,
    /// Never matches, regardless of input. The negation of [`Empty`](Regexp::Empty).
    Never,
    /// Zero-width assertion that matches unless the next character matches the test of a
    /// single character it holds ([`CharacterClass`](Regexp::CharacterClass),
    /// [`NotCharacterClass`](Regexp::NotCharacterClass) or [`Any`](Regexp::Any)). After a
    /// repetition of that test, it makes the repetition take every character it can.
    NotFollowedBy(Box<Regexp>),
}

impl Regexp {
    pub fn compile(&self) -> CompiledRegexp {
        self.compile_with_payload(Translation::default())
    }

    /// liblouis's `!`, which is not a logical complement: it keeps the structure of what it
    /// negates (sequences, alternatives, repetitions) and inverts each test of a single
    /// character, which still consumes that character (`notOperator` in liblouis's
    /// `pattern_check_expression`). So `!(ab)` is `!a!b`, and `!(a|b)` is `!a|!b`.
    pub fn negate(self) -> Regexp {
        match self {
            Regexp::Concat(left, right) => {
                Regexp::Concat(Box::new(left.negate()), Box::new(right.negate()))
            }
            Regexp::Either(left, right) => {
                Regexp::Either(Box::new(left.negate()), Box::new(right.negate()))
            }
            Regexp::Optional(regexp) => Regexp::Optional(Box::new(regexp.negate())),
            Regexp::ZeroOrMore(regexp) => Regexp::ZeroOrMore(Box::new(regexp.negate())),
            Regexp::OneOrMore(regexp) => Regexp::OneOrMore(Box::new(regexp.negate())),
            // `Any` matches every possible character, so no character fails to match it --
            // its negation can therefore never succeed.
            Regexp::Any => Regexp::Never,
            Regexp::CharacterClass(class) => Regexp::NotCharacterClass(class),
            // A `NotCharacterClass` comes from an attribute set that takes in the undefined
            // characters, such as a match pattern's `%_`; `!%_` negates it.
            Regexp::NotCharacterClass(class) => Regexp::CharacterClass(class),
            Regexp::RepeatExactly(n, regexp) => Regexp::RepeatExactly(n, Box::new(regexp.negate())),
            Regexp::RepeatAtLeastAtMost(n, m, regexp) => {
                Regexp::RepeatAtLeastAtMost(n, m, Box::new(regexp.negate()))
            }
            // unreachable: the parser rejects negating a capture before it reaches here
            Regexp::Capture(_) => unreachable!(),
            Regexp::Consume(_) => unreachable!(),
            Regexp::String(s) => Regexp::NotString(s),
            // unreachable: the parser rejects double negation before it reaches here
            Regexp::NotString(_) => unreachable!(),
            // unreachable: only ever built from a match rule's `chars` operand, which is parsed
            // separately from `pre`/`post` as a plain string and never goes through `Pattern::Negate`
            Regexp::CaseInsensitiveString(_) => unreachable!(),
            Regexp::VariableCompare(slot, comparison, value) => {
                Regexp::VariableCompare(slot, comparison.negate(), value)
            }
            Regexp::Group(regexp) => Regexp::Group(Box::new(regexp.negate())),
            Regexp::Empty => Regexp::Never,
            Regexp::Never => Regexp::Empty,
            Regexp::EndAnchor => Regexp::NotEndAnchor,
            Regexp::NotEndAnchor => Regexp::EndAnchor,
            Regexp::StartAnchor => Regexp::NotStartAnchor,
            Regexp::NotStartAnchor => Regexp::StartAnchor,
            Regexp::NotFollowedBy(regexp) => Regexp::NotFollowedBy(Box::new(regexp.negate())),
        }
    }

    /// The regexp that matches the reverse of what `self` matches, so that a look-behind
    /// can run forward over the reversed text before the cursor, the way liblouis runs a
    /// `match` rule's `pre` backwards (`_lou_pattern_reverse`). Sequences swap their order,
    /// the anchors swap their ends, everything else keeps its shape.
    pub fn reverse(self) -> Regexp {
        let rev = |r: Box<Regexp>| Box::new(r.reverse());
        match self {
            Regexp::Concat(left, right) => Regexp::Concat(rev(right), rev(left)),
            Regexp::Either(left, right) => Regexp::Either(rev(left), rev(right)),
            Regexp::Optional(r) => Regexp::Optional(rev(r)),
            Regexp::ZeroOrMore(r) => Regexp::ZeroOrMore(rev(r)),
            Regexp::OneOrMore(r) => Regexp::OneOrMore(rev(r)),
            Regexp::RepeatExactly(n, r) => Regexp::RepeatExactly(n, rev(r)),
            Regexp::RepeatAtLeastAtMost(n, m, r) => Regexp::RepeatAtLeastAtMost(n, m, rev(r)),
            Regexp::Capture(r) => Regexp::Capture(rev(r)),
            Regexp::Consume(r) => Regexp::Consume(rev(r)),
            Regexp::Group(r) => Regexp::Group(rev(r)),
            Regexp::String(s) => Regexp::String(s.chars().rev().collect()),
            Regexp::NotString(s) => Regexp::NotString(s.chars().rev().collect()),
            Regexp::CaseInsensitiveString(s) => {
                Regexp::CaseInsensitiveString(s.chars().rev().collect())
            }
            Regexp::StartAnchor => Regexp::EndAnchor,
            Regexp::EndAnchor => Regexp::StartAnchor,
            Regexp::NotStartAnchor => Regexp::NotEndAnchor,
            Regexp::NotEndAnchor => Regexp::NotStartAnchor,
            Regexp::NotFollowedBy(r) => Regexp::NotFollowedBy(rev(r)),
            other @ (Regexp::Any
            | Regexp::CharacterClass(_)
            | Regexp::NotCharacterClass(_)
            | Regexp::VariableCompare(..)
            | Regexp::Empty
            | Regexp::Never) => other,
        }
    }

    /// Compile a regular expression and attach the given translation as a payload
    pub fn compile_with_payload(&self, payload: Translation) -> CompiledRegexp {
        let mut instructions = Vec::new();
        let mut character_classes = Vec::new();
        let translations = Vec::from([payload]);
        self.emit(&mut instructions, &mut character_classes);
        instructions.push(Instruction::Match(0));
        CompiledRegexp {
            prefix: literal_prefix(&instructions),
            instructions,
            character_classes,
            translations,
        }
    }

    /// Emit byte code instructions for the RegExp AST and collect all character classes
    /// used in the RegExp.
    fn emit(&self, instructions: &mut Vec<Instruction>, character_classes: &mut Vec<CharacterSet>) {
        match self {
            Regexp::Concat(left, right) => {
                left.emit(instructions, character_classes);
                right.emit(instructions, character_classes);
            }
            Regexp::Either(left, right) => {
                let p1 = instructions.len();
                instructions.push(Instruction::Split(p1 + 1, 0));
                left.emit(instructions, character_classes);
                let p2 = instructions.len();
                instructions.push(Instruction::Jump(0));
                instructions[p1] = Instruction::Split(p1 + 1, p2 + 1);
                right.emit(instructions, character_classes);
                instructions[p2] = Instruction::Jump(instructions.len());
            }
            Regexp::Optional(regexp) => {
                let pos = instructions.len();
                instructions.push(Instruction::Split(pos + 1, 0));
                regexp.emit(instructions, character_classes);
                instructions[pos] = Instruction::Split(pos + 1, instructions.len());
            }
            Regexp::ZeroOrMore(regexp) => {
                let pos = instructions.len();
                instructions.push(Instruction::Split(pos + 1, 0));
                regexp.emit(instructions, character_classes);
                instructions.push(Instruction::Jump(pos));
                instructions[pos] = Instruction::Split(pos + 1, instructions.len());
            }
            Regexp::OneOrMore(regexp) => {
                let pos = instructions.len();
                regexp.emit(instructions, character_classes);
                instructions.push(Instruction::Split(pos, instructions.len() + 1));
            }
            Regexp::Any => instructions.push(Instruction::Any),
            Regexp::CharacterClass(characters) => {
                character_classes.push(characters.into());
                instructions.push(Instruction::Class(character_classes.len() - 1));
            }
            Regexp::NotCharacterClass(characters) => {
                character_classes.push(characters.into());
                instructions.push(Instruction::NotClass(character_classes.len() - 1));
            }
            Regexp::RepeatExactly(n, regexp) => {
                for _ in 0..*n {
                    regexp.emit(instructions, character_classes);
                }
            }
            Regexp::RepeatAtLeastAtMost(min, max, regexp) => {
                for _ in 0..*min {
                    regexp.emit(instructions, character_classes);
                }
                // each further copy is optional, and skipping one ends the repetition
                let mut splits = Vec::new();
                for _ in *min..*max {
                    let pos = instructions.len();
                    splits.push(pos);
                    instructions.push(Instruction::Split(pos + 1, 0));
                    regexp.emit(instructions, character_classes);
                }
                let end = instructions.len();
                for pos in splits {
                    instructions[pos] = Instruction::Split(pos + 1, end);
                }
            }
            Regexp::Capture(regexp) => {
                instructions.push(Instruction::CaptureStart);
                regexp.emit(instructions, character_classes);
                instructions.push(Instruction::CaptureEnd);
            }
            Regexp::Consume(regexp) => {
                instructions.push(Instruction::ConsumeStart);
                regexp.emit(instructions, character_classes);
                instructions.push(Instruction::ConsumeEnd);
            }
            Regexp::String(s) => {
                for c in s.chars() {
                    instructions.push(Instruction::Char(c))
                }
            }
            Regexp::NotString(s) => {
                for c in s.chars() {
                    instructions.push(Instruction::NotChar(c))
                }
            }
            Regexp::CaseInsensitiveString(s) => {
                for c in s.chars() {
                    instructions.push(Instruction::CaseInsensitiveChar(c))
                }
            }
            Regexp::VariableCompare(index, comparison, value) => {
                instructions.push(Instruction::VariableCompare(*index, *comparison, *value))
            }
            Regexp::Group(regexp) => {
                regexp.emit(instructions, character_classes);
            }
            Regexp::Empty => (),
            Regexp::EndAnchor => instructions.push(Instruction::AssertEnd),
            Regexp::NotEndAnchor => instructions.push(Instruction::AssertMoreInput),
            Regexp::StartAnchor => instructions.push(Instruction::AssertStart),
            Regexp::NotStartAnchor => instructions.push(Instruction::AssertNotStart),
            Regexp::Never => instructions.push(Instruction::Fail),
            Regexp::NotFollowedBy(regexp) => match regexp.as_ref() {
                Regexp::CharacterClass(characters) => {
                    character_classes.push(characters.into());
                    instructions.push(Instruction::AssertNextNotIn(character_classes.len() - 1));
                }
                Regexp::NotCharacterClass(characters) => {
                    character_classes.push(characters.into());
                    instructions.push(Instruction::AssertNextIn(character_classes.len() - 1));
                }
                Regexp::Any => instructions.push(Instruction::AssertEnd),
                // the negation of `Any`, which no character matches
                Regexp::Never => (),
                _ => unreachable!("NotFollowedBy holds the test of a single character"),
            },
        }
    }
}

type InstructionIndex = usize;
type CharacterClassIndex = usize;
type TranslationIndex = usize;
type VariableIndex = u8;

/// How a variable is compared to a value in a `context` or multipass test
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Comparison {
    Eq,
    NotEq,
    Lt,
    Gt,
    LtEq,
    GtEq,
}

impl Comparison {
    fn holds(self, actual: u8, value: u8) -> bool {
        match self {
            Comparison::Eq => actual == value,
            Comparison::NotEq => actual != value,
            Comparison::Lt => actual < value,
            Comparison::Gt => actual > value,
            Comparison::LtEq => actual <= value,
            Comparison::GtEq => actual >= value,
        }
    }

    fn negate(self) -> Self {
        match self {
            Comparison::Eq => Comparison::NotEq,
            Comparison::NotEq => Comparison::Eq,
            Comparison::Lt => Comparison::GtEq,
            Comparison::Gt => Comparison::LtEq,
            Comparison::LtEq => Comparison::Gt,
            Comparison::GtEq => Comparison::Lt,
        }
    }
}

/// Virtual machine instruction set for pattern matching
#[derive(Debug, Clone, PartialEq)]
pub enum Instruction {
    /// Match a single char
    Char(char),
    /// Match any character that is not char.
    NotChar(char),
    /// Match a single char case-insensitively — see [`Regexp::CaseInsensitiveString`]
    CaseInsensitiveChar(char),
    /// Match a set of chars. Contains a reference to the character class.
    Class(CharacterClassIndex),
    /// Match any character that is not in the set of chars.
    NotClass(CharacterClassIndex),
    /// Match any character
    Any,
    /// Mark a successful match of the regexp. Contains a reference to the
    /// payload, the [`Translation`]
    Match(TranslationIndex),
    /// Jump to the [`Instruction`] at given index
    Jump(InstructionIndex),
    /// Continue executing the virtual machine at both given indexes
    Split(InstructionIndex, InstructionIndex),
    /// Start a capture
    CaptureStart,
    /// End a capture
    CaptureEnd,
    /// Where the actual match starts (after the lookbehind)
    ConsumeStart,
    /// Where the actual match ends (before the lookahead)
    ConsumeEnd,
    /// Test whether a variable compares to a value as given
    VariableCompare(VariableIndex, Comparison, u8),
    /// Zero-width assertion: succeeds only if there is no input left
    AssertEnd,
    /// Zero-width assertion: succeeds only if there is still input left
    AssertMoreInput,
    /// Zero-width assertion: succeeds only if no input has been consumed yet and the
    /// whole call started at the true beginning of the original string being translated
    AssertStart,
    /// Zero-width assertion: succeeds unless at the true beginning of the original string
    AssertNotStart,
    /// Never matches, regardless of input
    Fail,
    /// Zero-width assertion: succeeds if there is no input left or the next character
    /// is not in the set of chars
    AssertNextNotIn(CharacterClassIndex),
    /// Zero-width assertion: succeeds if there is no input left or the next character
    /// is in the set of chars
    AssertNextIn(CharacterClassIndex),
}

/// Compiled version of [`Regexp`]. Contains bytecode and associated data structures
#[derive(Debug, Clone)]
pub struct CompiledRegexp {
    /// The bytecode instructions that execute the pattern matching
    instructions: Vec<Instruction>,
    /// Character classes defined in this regexp. They are are stored separately
    /// from the instructions to improve cache locality
    character_classes: Vec<CharacterSet>,
    /// Each match contains a [`Translation`] as a payload. Again, these are
    /// stored separately from the instructions to improve cache locality
    translations: Vec<Translation>,
    /// The `Char`s and `CaseInsensitiveChar`s every match begins with, see
    /// [`literal_prefix`]. [`CompiledRegexp::find_anchored`] compares them with the input
    /// before it sets up the VM: most patterns tried at a position fail on their first
    /// few characters, and that comparison is far cheaper than a VM run.
    prefix: Vec<Instruction>,
}

/// The characters every match of `instructions` begins with: the `Char`s and
/// `CaseInsensitiveChar`s at the start of the program, past the zero-width captures
/// between them, up to the first other instruction. The VM starts at the first
/// instruction and can only go on to the next one until it reaches that other
/// instruction, so every match passes through all of them in order. Whatever makes part
/// of a pattern optional or a choice starts with a `Split`, which ends the prefix; a loop
/// that jumps back into it, as in `(ab)+`, only repeats what is already there.
fn literal_prefix(instructions: &[Instruction]) -> Vec<Instruction> {
    instructions
        .iter()
        .take_while(|instruction| {
            matches!(
                instruction,
                Instruction::Char(_)
                    | Instruction::CaseInsensitiveChar(_)
                    | Instruction::CaptureStart
                    | Instruction::CaptureEnd
                    | Instruction::ConsumeStart
                    | Instruction::ConsumeEnd
            )
        })
        .filter(|instruction| {
            matches!(
                instruction,
                Instruction::Char(_) | Instruction::CaseInsensitiveChar(_)
            )
        })
        .cloned()
        .collect()
}

pub type CharacterRange = Range<usize>;

/// A single candidate execution path through the RegExp compiled program at the current
/// input position, carrying the captured span in progress along that path.
///
/// See the section "Pike's Implementation" at <https://swtch.com/~rsc/regexp/regexp2.html>
struct Thread {
    pc: InstructionIndex,
    captured: CharacterRange,
    consumed: CharacterRange,
}

/// A bitset over instruction indices, used to track which `pc`s have already been added
/// to a [`ThreadList`]'s thread set during the current step. Inline for programs up to 64
/// instructions; falling back to a heap-allocated word array only for the rare pattern
/// that exceeds that.
#[derive(Clone)]
struct Bitset(SmallVec<[u64; 1]>);

impl Bitset {
    fn new(len: usize) -> Self {
        Bitset(SmallVec::from_elem(0, len.div_ceil(64).max(1)))
    }

    fn get(&self, index: usize) -> bool {
        self.0[index / 64] & (1 << (index % 64)) != 0
    }

    fn insert(&mut self, index: usize) {
        self.0[index / 64] |= 1 << (index % 64);
    }

    fn clear(&mut self) {
        self.0.fill(0);
    }
}

/// The threads alive at one input position, in priority order, i.e. the preference order between
/// alternatives that determines which one wins when both succeed (leftmost-first/Perl semantics, as
/// opposed to POSIX leftmost-longest which would pick differently).
///
/// See the section "Pike's Implementation" at <https://swtch.com/~rsc/regexp/regexp2.html>
struct ThreadList {
    /// Inline up to 64 concurrently-active threads -- the longest program surveyed had 27
    /// character-consuming instructions in total, an easy bound on how many threads can be alive
    /// at once -- spilling to the heap beyond that.
    threads: SmallVec<[Thread; 64]>,
    /// Which `pc`s have already been added during the current step, to ensure a `pc` reachable by
    /// more than one epsilon path is only ever added once.
    seen: Bitset,
}

impl ThreadList {
    fn new(program_len: usize) -> Self {
        Self {
            threads: SmallVec::new(),
            seen: Bitset::new(program_len),
        }
    }

    fn start_step(&mut self) {
        self.threads.clear();
        self.seen.clear();
    }
}

impl CompiledRegexp {
    /// Follow every epsilon transition reachable from `pc` without consuming input,
    /// adding each character-consuming or `Match` instruction reached to `list`, in
    /// priority order. A path whose assertion or variable check fails is simply dropped.
    fn add_thread(
        &self,
        list: &mut ThreadList,
        pc: InstructionIndex,
        captured: CharacterRange,
        consumed: CharacterRange,
        // `sp` is a byte offset (the captured span slices the input), `cp` the same
        // position counted in chars (the consumed span is reported in chars)
        sp: usize,
        cp: usize,
        input: &str,
        at_start: bool,
        env: &Environment,
    ) {
        if list.seen.get(pc) {
            return;
        }
        list.seen.insert(pc);
        match self.instructions[pc] {
            Instruction::Jump(target) => self.add_thread(
                list, target, captured, consumed, sp, cp, input, at_start, env,
            ),
            Instruction::Split(a, b) => {
                self.add_thread(
                    list,
                    a,
                    captured.clone(),
                    consumed.clone(),
                    sp,
                    cp,
                    input,
                    at_start,
                    env,
                );
                self.add_thread(list, b, captured, consumed, sp, cp, input, at_start, env);
            }
            Instruction::CaptureStart => self.add_thread(
                list,
                pc + 1,
                // The end is only known once the matching `CaptureEnd` is reached. Start
                // empty, so the span stays a well-formed range meanwhile.
                sp..sp,
                consumed,
                sp,
                cp,
                input,
                at_start,
                env,
            ),
            Instruction::CaptureEnd => self.add_thread(
                list,
                pc + 1,
                captured.start..sp,
                consumed,
                sp,
                cp,
                input,
                at_start,
                env,
            ),
            Instruction::ConsumeStart => self.add_thread(
                list,
                pc + 1,
                captured,
                // The end is only known once the matching `ConsumeEnd` is reached. Start
                // empty, so the span stays a well-formed range meanwhile.
                cp..cp,
                sp,
                cp,
                input,
                at_start,
                env,
            ),
            Instruction::ConsumeEnd => self.add_thread(
                list,
                pc + 1,
                captured,
                consumed.start..cp,
                sp,
                cp,
                input,
                at_start,
                env,
            ),
            Instruction::VariableCompare(var, comparison, expected) => {
                // as in liblouis, a variable that was never set is 0
                if comparison.holds(env.get(var).copied().unwrap_or(0), expected) {
                    self.add_thread(
                        list,
                        pc + 1,
                        captured,
                        consumed,
                        sp,
                        cp,
                        input,
                        at_start,
                        env,
                    );
                }
            }
            Instruction::AssertEnd => {
                if sp == input.len() {
                    self.add_thread(
                        list,
                        pc + 1,
                        captured,
                        consumed,
                        sp,
                        cp,
                        input,
                        at_start,
                        env,
                    );
                }
            }
            Instruction::AssertMoreInput => {
                if sp != input.len() {
                    self.add_thread(
                        list,
                        pc + 1,
                        captured,
                        consumed,
                        sp,
                        cp,
                        input,
                        at_start,
                        env,
                    );
                }
            }
            Instruction::AssertStart => {
                if at_start && sp == 0 {
                    self.add_thread(
                        list,
                        pc + 1,
                        captured,
                        consumed,
                        sp,
                        cp,
                        input,
                        at_start,
                        env,
                    );
                }
            }
            Instruction::AssertNotStart => {
                if !(at_start && sp == 0) {
                    self.add_thread(
                        list,
                        pc + 1,
                        captured,
                        consumed,
                        sp,
                        cp,
                        input,
                        at_start,
                        env,
                    );
                }
            }
            Instruction::AssertNextNotIn(index) | Instruction::AssertNextIn(index) => {
                let in_class = matches!(self.instructions[pc], Instruction::AssertNextIn(_));
                let holds = input[sp..]
                    .chars()
                    .next()
                    .is_none_or(|c| self.character_classes[index].contains(c) == in_class);
                if holds {
                    self.add_thread(
                        list,
                        pc + 1,
                        captured,
                        consumed,
                        sp,
                        cp,
                        input,
                        at_start,
                        env,
                    );
                }
            }
            Instruction::Fail => (),
            // Add a Thread for character consuming instructions. The epsilon closure ends here.
            _ => list.threads.push(Thread {
                pc,
                captured,
                consumed,
            }),
        }
    }

    /// Does the input match the regular expression in the given environment?
    #[cfg(test)]
    pub fn is_match(&self, input: &str, env: &Environment) -> bool {
        self.find(input, env).is_some()
    }

    /// [`find_anchored`](CompiledRegexp::find_anchored) for tests: not at the start of the
    /// input, and without character definitions
    #[cfg(test)]
    pub fn find(&self, input: &str, env: &Environment) -> Option<ResolvedTranslation> {
        self.find_anchored(input, env, false, &CharacterDefinition::default())
    }

    /// If the input matches the regular expression in the given environment return the associated
    /// translation, otherwise return None.
    ///
    /// `at_start` tells the VM whether this call's `input` begins at the true beginning of the
    /// original string being translated (see [`Regexp::StartAnchor`]), and
    /// `fallback_definitions` are the table's character definitions, for a `TranslateCapture`
    /// in the translation.
    pub fn find_anchored(
        &self,
        input: &str,
        env: &Environment,
        at_start: bool,
        fallback_definitions: &CharacterDefinition,
    ) -> Option<ResolvedTranslation> {
        let mut chars = input.chars();
        for expected in &self.prefix {
            let actual = chars.next()?;
            let matches = match *expected {
                Instruction::Char(c) => actual == c,
                Instruction::CaseInsensitiveChar(c) => chars_match_case_insensitive(actual, c),
                // `literal_prefix` keeps nothing else
                _ => unreachable!(),
            };
            if !matches {
                return None;
            }
        }
        let mut current_threads = ThreadList::new(self.instructions.len());
        let mut next_threads = ThreadList::new(self.instructions.len());
        let mut current = &mut current_threads;
        let mut next = &mut next_threads;
        let mut sp = 0;
        let mut length = 0;
        // The captured span, consumed span, consumed-char count and translation of the
        // best match found so far. A lower-priority thread reaching `Match` doesn't end
        // the search immediately: a still-alive higher-priority thread might go on to
        // match later
        let mut matched: Option<(CharacterRange, CharacterRange, usize, TranslationIndex)> = None;

        current.start_step();
        self.add_thread(current, 0, 0..0, 0..0, sp, 0, input, at_start, env);

        while !current.threads.is_empty() {
            let next_char = input[sp..].chars().next();
            next.start_step();
            for thread in &current.threads {
                match self.instructions[thread.pc] {
                    Instruction::Match(index) => {
                        matched = Some((
                            thread.captured.clone(),
                            thread.consumed.clone(),
                            length,
                            index,
                        ));
                        // every remaining thread in this step is lower priority than the one
                        // that just matched, and so could never improve on it
                        break;
                    }
                    Instruction::Char(expected) => {
                        if next_char == Some(expected) {
                            self.add_thread(
                                next,
                                thread.pc + 1,
                                thread.captured.clone(),
                                thread.consumed.clone(),
                                sp + expected.len_utf8(),
                                length + 1,
                                input,
                                at_start,
                                env,
                            );
                        }
                    }
                    Instruction::NotChar(expected) => {
                        if let Some(actual) = next_char
                            && actual != expected
                        {
                            self.add_thread(
                                next,
                                thread.pc + 1,
                                thread.captured.clone(),
                                thread.consumed.clone(),
                                sp + actual.len_utf8(),
                                length + 1,
                                input,
                                at_start,
                                env,
                            );
                        }
                    }
                    Instruction::CaseInsensitiveChar(expected) => {
                        if let Some(actual) = next_char
                            && chars_match_case_insensitive(actual, expected)
                        {
                            self.add_thread(
                                next,
                                thread.pc + 1,
                                thread.captured.clone(),
                                thread.consumed.clone(),
                                sp + actual.len_utf8(),
                                length + 1,
                                input,
                                at_start,
                                env,
                            );
                        }
                    }
                    Instruction::Class(index) => {
                        if let Some(actual) = next_char
                            && self.character_classes[index].contains(actual)
                        {
                            self.add_thread(
                                next,
                                thread.pc + 1,
                                thread.captured.clone(),
                                thread.consumed.clone(),
                                sp + actual.len_utf8(),
                                length + 1,
                                input,
                                at_start,
                                env,
                            );
                        }
                    }
                    Instruction::NotClass(index) => {
                        if let Some(actual) = next_char
                            && !self.character_classes[index].contains(actual)
                        {
                            self.add_thread(
                                next,
                                thread.pc + 1,
                                thread.captured.clone(),
                                thread.consumed.clone(),
                                sp + actual.len_utf8(),
                                length + 1,
                                input,
                                at_start,
                                env,
                            );
                        }
                    }
                    Instruction::Any => {
                        if let Some(actual) = next_char {
                            self.add_thread(
                                next,
                                thread.pc + 1,
                                thread.captured.clone(),
                                thread.consumed.clone(),
                                sp + actual.len_utf8(),
                                length + 1,
                                input,
                                at_start,
                                env,
                            );
                        }
                    }
                    _ => unreachable!(
                        "add_thread only ever adds Char/NotChar/CaseInsensitiveChar/Class/NotClass/Any/Match instructions to a thread list"
                    ),
                }
            }
            let Some(c) = next_char else { break };
            std::mem::swap(&mut current, &mut next);
            sp += c.len_utf8();
            length += 1;
        }

        matched.map(|(captured, consumed, length, index)| {
            let captured = &input[captured];
            self.translations[index].clone().resolve(
                captured,
                consumed,
                length,
                fallback_definitions,
            )
        })
    }
}

#[cfg(test)]
mod tests {
    use crate::translator::{
        TranslationStage,
        effect::Effect,
        translation::{PositionMapping, TranslationTarget, UnresolvedTranslation},
    };

    use super::*;

    #[test]
    fn chars_match_case_insensitive_lowercases_actual_only() {
        assert!(chars_match_case_insensitive('A', 'a'));
        assert!(chars_match_case_insensitive('a', 'a'));
        assert!(!chars_match_case_insensitive('a', 'A'));
        assert!(chars_match_case_insensitive('Ä', 'ä'));
        assert!(!chars_match_case_insensitive('Ä', 'a'));
        // `İ` lowercases to two characters, `i` and a combining dot above
        assert!(!chars_match_case_insensitive('İ', 'i'));
    }

    #[test]
    fn literal_prefix_stops_at_a_branch() {
        let string = |s: &str| Box::new(Regexp::String(s.to_string()));
        let prefix = |re: Regexp| re.compile().prefix;
        let ci = |s: &str| Box::new(Regexp::CaseInsensitiveString(s.to_string()));
        assert_eq!(
            prefix(Regexp::Concat(ci("ab"), Box::new(Regexp::Any))),
            vec![
                Instruction::CaseInsensitiveChar('a'),
                Instruction::CaseInsensitiveChar('b')
            ]
        );
        // what follows an alternative isn't in every match
        assert_eq!(
            prefix(Regexp::Concat(
                string("a"),
                Box::new(Regexp::Either(string("b"), string("c")))
            )),
            vec![Instruction::Char('a')]
        );
        // `(ab)+` jumps back to its start, but every match still begins with `ab`
        assert_eq!(
            prefix(Regexp::OneOrMore(string("ab"))),
            vec![Instruction::Char('a'), Instruction::Char('b')]
        );
        assert_eq!(prefix(Regexp::Optional(string("a"))), vec![]);
    }

    #[test]
    fn literal_prefix_rejects_without_changing_matches() {
        let env = Environment::new();
        let re = Regexp::Concat(
            Box::new(Regexp::CaseInsensitiveString("ab".to_string())),
            Box::new(Regexp::ZeroOrMore(Box::new(Regexp::String(
                "c".to_string(),
            )))),
        )
        .compile();
        assert!(re.is_match("ab", &env));
        assert!(re.is_match("ABcc", &env));
        assert!(!re.is_match("a", &env));
        assert!(!re.is_match("ac", &env));
        assert!(!re.is_match("", &env));
        let repeated = Regexp::OneOrMore(Box::new(Regexp::String("ab".to_string()))).compile();
        assert!(repeated.is_match("abab", &env));
        assert!(!repeated.is_match("ba", &env));
    }

    #[test]
    fn character() {
        let env = Environment::new();
        let re = Regexp::String("a".to_string()).compile();
        assert!(re.is_match("a", &env));
        assert!(!re.is_match("b", &env));
    }

    #[test]
    fn alteration() {
        let env = Environment::new();
        let re = Regexp::Either(
            Box::new(Regexp::String("a".to_string())),
            Box::new(Regexp::String("b".to_string())),
        )
        .compile();
        assert!(re.is_match("a", &env));
        assert!(re.is_match("b", &env));
        assert!(re.is_match("ab", &env));
        assert!(!re.is_match("c", &env));
    }

    #[test]
    fn multiple_alterations() {
        let env = Environment::new();
        let re = Regexp::Either(
            Box::new(Regexp::String("a".to_string())),
            Box::new(Regexp::Either(
                Box::new(Regexp::String("b".to_string())),
                Box::new(Regexp::String("c".to_string())),
            )),
        )
        .compile();
        assert!(re.is_match("a", &env));
        assert!(re.is_match("b", &env));
        assert!(re.is_match("ab", &env));
        assert!(re.is_match("c", &env));
        assert!(!re.is_match("d", &env));
    }

    #[test]
    fn reverse() {
        // (ab|c)+d? reversed is d?(ba|c)+
        let env = Environment::new();
        let re = Regexp::Concat(
            Box::new(Regexp::OneOrMore(Box::new(Regexp::Either(
                Box::new(Regexp::String("ab".into())),
                Box::new(Regexp::String("c".to_string())),
            )))),
            Box::new(Regexp::Optional(Box::new(Regexp::String("d".to_string())))),
        )
        .reverse();
        let re = re.compile();
        assert!(re.is_match("dbac", &env));
        assert!(re.is_match("cba", &env));
        assert!(!re.is_match("ab", &env));
        // the start of the input is the end of the reversed input
        assert!(matches!(Regexp::StartAnchor.reverse(), Regexp::EndAnchor));
    }

    #[test]
    fn concatenation() {
        let env = Environment::new();
        let re = Regexp::Concat(
            Box::new(Regexp::String("a".to_string())),
            Box::new(Regexp::String("b".to_string())),
        )
        .compile();
        assert!(re.is_match("ab", &env));
        assert!(re.is_match("abc", &env));
        assert!(!re.is_match("a", &env));
        assert!(!re.is_match("b", &env));
        assert!(!re.is_match("ba", &env));
        assert!(!re.is_match("c", &env));
    }

    #[test]
    fn catastrophic_backtracking_pattern_is_bounded() {
        // Regression test for "Denial of Service via Regex Catastrophic Backtracking on Custom
        // Tables" (Shielder/OSTIF security audit, April 2026): `(a+)+b` matched against a long
        // run of `a`s with no trailing `b` took exponential time under the old recursive
        // backtracking matcher (confirmed to still be running after an 8s timeout on a 43-char
        // input); the thread-list VM this replaced it with bounds the whole match to
        // `instructions * input length`, regardless of how many ways the input could be
        // partitioned between the nested quantifiers.
        let env = Environment::new();
        let re = Regexp::Concat(
            Box::new(Regexp::OneOrMore(Box::new(Regexp::OneOrMore(Box::new(
                Regexp::String("a".to_string()),
            ))))),
            Box::new(Regexp::String("b".to_string())),
        )
        .compile();
        let input = "a".repeat(10_000);
        let start = std::time::Instant::now();
        assert!(!re.is_match(&input, &env));
        assert!(start.elapsed() < std::time::Duration::from_secs(1));
    }

    #[test]
    fn zero_width_loop_body_is_bounded() {
        // A quantifier whose body never consumes any input (e.g. Empty) compiles to bytecode
        // that jumps back to its own Split without ever advancing the input position. The VM's
        // per-step pc dedup terminates that epsilon cycle after one extra (immediately discarded)
        // visit, regardless of quantifier kind, so this doesn't need any special-casing at
        // compile time.
        let env = Environment::new();
        assert!(
            Regexp::ZeroOrMore(Box::new(Regexp::Empty))
                .compile()
                .is_match("", &env)
        );
        assert!(
            Regexp::OneOrMore(Box::new(Regexp::Empty))
                .compile()
                .is_match("", &env)
        );
    }

    #[test]
    fn kleene() {
        let env = Environment::new();
        let re = Regexp::ZeroOrMore(Box::new(Regexp::String("a".to_string()))).compile();
        assert!(re.is_match("", &env));
        assert!(re.is_match("a", &env));
        assert!(re.is_match("aa", &env));
        assert!(re.is_match("aaaaa", &env));
        assert!(re.is_match("b", &env));
        assert!(re.is_match("ba", &env));
        assert!(re.is_match("ab", &env));
        assert!(re.is_match("c", &env));
        assert!(re.is_match("abc", &env));
    }

    #[test]
    fn one_or_more() {
        let env = Environment::new();
        let re = Regexp::OneOrMore(Box::new(Regexp::String("a".to_string()))).compile();
        assert!(!re.is_match("", &env));
        assert!(re.is_match("a", &env));
        assert!(re.is_match("aa", &env));
        assert!(re.is_match("ab", &env));
        assert!(re.is_match("abc", &env));
        assert!(re.is_match("aaaaa", &env));
        assert!(!re.is_match("b", &env));
        assert!(!re.is_match("ba", &env));
        assert!(!re.is_match("c", &env));
    }

    #[test]
    fn any() {
        let env = Environment::new();
        let re = Regexp::Any.compile();
        assert!(re.is_match("abb", &env));
    }

    #[test]
    fn negate_any() {
        // Every character matches Any, so nothing matches its negation.
        let env = Environment::new();
        let re = Regexp::Any.negate().compile();
        assert!(!re.is_match("a", &env));
        assert!(!re.is_match("", &env));
    }

    #[test]
    fn optional() {
        let env = Environment::new();
        let re = Regexp::Concat(
            Box::new(Regexp::Optional(Box::new(Regexp::Concat(
                Box::new(Regexp::String("a".to_string())),
                Box::new(Regexp::Any),
            )))),
            Box::new(Regexp::String("b".to_string())),
        )
        .compile();
        assert!(re.is_match("acb", &env));
        assert!(re.is_match("axb", &env));
        assert!(re.is_match("b", &env));
        assert!(re.is_match("bbb", &env));
        assert!(!re.is_match("c", &env));
    }

    #[test]
    fn character_class() {
        let env = Environment::new();
        let re = Regexp::OneOrMore(Box::new(Regexp::CharacterClass(HashSet::from_iter([
            'a', 'b', 'c',
        ]))))
        .compile();
        assert!(re.is_match("acb", &env));
        assert!(re.is_match("axb", &env));
        assert!(re.is_match("b", &env));
        assert!(re.is_match("bbb", &env));
        assert!(re.is_match("c", &env));
        assert!(!re.is_match("x", &env));
    }

    #[test]
    fn repeat_exactly() {
        let env = Environment::new();
        // exactly one 'a'
        let re = Regexp::RepeatExactly(1, Box::new(Regexp::String("a".to_string()))).compile();
        assert!(re.is_match("a", &env));
        assert!(!re.is_match("c", &env));
        assert!(!re.is_match("bbb", &env));
        assert!(!re.is_match("", &env));
        assert!(re.is_match("aa", &env));
        assert!(re.is_match("aaaa", &env));

        // exactly two 'a'
        let re = Regexp::RepeatExactly(2, Box::new(Regexp::String("a".to_string()))).compile();
        assert!(re.is_match("aa", &env));
        assert!(!re.is_match("c", &env));
        assert!(!re.is_match("bbb", &env));
        assert!(!re.is_match("", &env));
        assert!(!re.is_match("a", &env));
        assert!(re.is_match("aaa", &env));
        assert!(re.is_match("aaaa", &env));

        // exactly three 'a'
        let re = Regexp::RepeatExactly(3, Box::new(Regexp::String("a".to_string()))).compile();
        assert!(re.is_match("aaa", &env));
        assert!(!re.is_match("c", &env));
        assert!(!re.is_match("bbb", &env));
        assert!(!re.is_match("a", &env));
        assert!(!re.is_match("aa", &env));
        assert!(re.is_match("aaaa", &env));
    }

    #[test]
    fn repeat_at_least_at_most() {
        let env = Environment::new();
        // at least three and at most five 'a's
        let re =
            Regexp::RepeatAtLeastAtMost(3, 5, Box::new(Regexp::String("a".to_string()))).compile();
        assert!(!re.is_match("a", &env));
        assert!(!re.is_match("aa", &env));
        assert!(re.is_match("aaa", &env));
        assert!(re.is_match("aaaa", &env));
        assert!(re.is_match("aaaaa", &env));
        assert!(re.is_match("aaaaaa", &env));
        assert!(re.is_match("aaaaaaaaaaaaaaaaaaaaaa", &env));
        assert!(re.is_match("aaab", &env));
        assert!(!re.is_match("c", &env));
        assert!(!re.is_match("bbb", &env));
    }

    #[test]
    fn repeat_at_least_at_most_then_more() {
        let env = Environment::new();
        // one to three 'a's, then a 'b': every count in the range, as `$l1-30` needs
        let re = Regexp::Concat(
            Box::new(Regexp::RepeatAtLeastAtMost(
                1,
                3,
                Box::new(Regexp::String("a".to_string())),
            )),
            Box::new(Regexp::String("b".to_string())),
        )
        .compile();
        assert!(!re.is_match("b", &env));
        assert!(re.is_match("ab", &env));
        assert!(re.is_match("aab", &env));
        assert!(re.is_match("aaab", &env));
        assert!(!re.is_match("aaaab", &env));
    }

    #[test]
    fn variable_equal() {
        let mut env = Environment::new();
        let re = Regexp::Concat(
            Box::new(Regexp::VariableCompare(1, Comparison::Eq, 1)),
            Box::new(Regexp::String("a".to_string())),
        )
        .compile();
        // these should not match as the variable is not defined
        assert!(!re.is_match("a", &env));
        assert!(!re.is_match("aa", &env));
        assert!(!re.is_match("aaab", &env));
        assert!(!re.is_match("c", &env));
        assert!(!re.is_match("bbb", &env));
        let effect = Effect::new(1, 42);
        env.apply(&effect);
        // these should not match as the variable is 42 instead of 1
        assert!(!re.is_match("a", &env));
        assert!(!re.is_match("aa", &env));
        assert!(!re.is_match("aaab", &env));
        assert!(!re.is_match("c", &env));
        assert!(!re.is_match("bbb", &env));
        let effect = Effect::new(1, 1);
        env.apply(&effect);
        // these should match as the variable is finally equal to 1
        assert!(re.is_match("a", &env));
        assert!(re.is_match("aa", &env));
        assert!(re.is_match("aaab", &env));
        assert!(!re.is_match("c", &env));
        assert!(!re.is_match("bbb", &env));
    }

    #[test]
    fn variable_comparisons() {
        let matches = |comparison, env: &Environment| {
            Regexp::VariableCompare(1, comparison, 3)
                .compile()
                .is_match("", env)
        };
        let mut env = Environment::new();
        // as in liblouis, a variable that was never set is 0
        assert!(matches(Comparison::Lt, &env));
        assert!(
            Regexp::VariableCompare(1, Comparison::Eq, 0)
                .compile()
                .is_match("", &env)
        );
        env.apply(&Effect::new(1, 3));
        assert!(matches(Comparison::Eq, &env));
        assert!(matches(Comparison::LtEq, &env));
        assert!(matches(Comparison::GtEq, &env));
        assert!(!matches(Comparison::Lt, &env));
        assert!(!matches(Comparison::Gt, &env));
        assert!(!matches(Comparison::NotEq, &env));
        // negating flips the comparison
        assert!(
            Regexp::VariableCompare(1, Comparison::Lt, 3)
                .negate()
                .compile()
                .is_match("", &env)
        );
    }

    #[test]
    fn captured() {
        let env = Environment::new();
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Capture],
            TranslationStage::Main,
            &[],
            None,
        ));
        let re = Regexp::Concat(
            Box::new(Regexp::String("foo".to_string())),
            Box::new(Regexp::Concat(
                Box::new(Regexp::Capture(Box::new(Regexp::Concat(
                    Box::new(Regexp::Any),
                    Box::new(Regexp::String("ar".to_string())),
                )))),
                Box::new(Regexp::String("foo".to_string())),
            )),
        )
        .compile_with_payload(translation);

        assert_eq!(re.find("foo", &env), None);
        assert_eq!(re.find("foobar", &env), None);
        assert_eq!(
            re.find("foobarfoo", &env).unwrap(),
            ResolvedTranslation::new("bar", "bar", 3, TranslationStage::Main, None)
                .with_offset(0)
                .with_length(0) // nothing is consumed
                .with_weight(9)
                .with_mappings(PositionMapping::run(0, 0, 3))
        );
        assert_eq!(
            re.find("fooxarfoo", &env).unwrap(),
            ResolvedTranslation::new("xar", "xar", 3, TranslationStage::Main, None)
                .with_offset(0)
                .with_length(0) // nothing is consumed
                .with_weight(9)
                .with_mappings(PositionMapping::run(0, 0, 3))
        );
        assert_eq!(
            re.find("foobarfoobar", &env).unwrap(),
            ResolvedTranslation::new("bar", "bar", 3, TranslationStage::Main, None)
                .with_offset(0)
                .with_length(0) // nothing is consumed
                .with_weight(9)
                .with_mappings(PositionMapping::run(0, 0, 3))
        );
        assert_eq!(re.find("aaaaaa", &env), None);
        assert_eq!(re.find("bbb", &env), None);
    }

    #[test]
    fn capture_replace_with_literal() {
        let env = Environment::new();
        let translation = Translation::Unresolved(UnresolvedTranslation::new(
            &[TranslationTarget::Literal("baz".to_string())],
            TranslationStage::Main,
            &[],
            None,
        ));
        let re = Regexp::Concat(
            Box::new(Regexp::String("foo".to_string())),
            Box::new(Regexp::Concat(
                Box::new(Regexp::Capture(Box::new(Regexp::Concat(
                    Box::new(Regexp::Any),
                    Box::new(Regexp::String("ar".to_string())),
                )))),
                Box::new(Regexp::String("foo".to_string())),
            )),
        )
        .compile_with_payload(translation);

        assert_eq!(re.find("foo", &env), None);
        assert_eq!(re.find("foobar", &env), None);
        assert_eq!(
            re.find("foobarfoo", &env).unwrap(),
            ResolvedTranslation::new("bar", "baz", 3, TranslationStage::Main, None)
                .with_offset(0)
                .with_length(0) // nothing is consumed
                .with_weight(9)
        );
        assert_eq!(
            re.find("fooxarfoo", &env).unwrap(),
            ResolvedTranslation::new("xar", "baz", 3, TranslationStage::Main, None)
                .with_offset(0)
                .with_length(0) // nothing is consumed
                .with_weight(9)
        );
        assert_eq!(
            re.find("foobarfoobar", &env).unwrap(),
            ResolvedTranslation::new("bar", "baz", 3, TranslationStage::Main, None)
                .with_offset(0)
                .with_length(0) // nothing is consumed
                .with_weight(9)
        );
    }

    #[test]
    fn offset() {
        let env = Environment::new();
        let translation = Translation::Resolved(ResolvedTranslation::new(
            "bar",
            "baz",
            9,
            TranslationStage::Main,
            None,
        ));
        let re = Regexp::Concat(
            Box::new(Regexp::String("f".to_string())),
            Box::new(Regexp::Concat(
                Box::new(Regexp::String("o".to_string())),
                Box::new(Regexp::Concat(
                    Box::new(Regexp::String("o".to_string())),
                    Box::new(Regexp::Concat(
                        Box::new(Regexp::Consume(Box::new(Regexp::Capture(Box::new(
                            Regexp::Concat(
                                Box::new(Regexp::String("b".to_string())),
                                Box::new(Regexp::Concat(
                                    Box::new(Regexp::String("a".to_string())),
                                    Box::new(Regexp::String("r".to_string())),
                                )),
                            ),
                        ))))),
                        Box::new(Regexp::Concat(
                            Box::new(Regexp::String("f".to_string())),
                            Box::new(Regexp::Concat(
                                Box::new(Regexp::String("o".to_string())),
                                Box::new(Regexp::String("o".to_string())),
                            )),
                        )),
                    )),
                )),
            )),
        )
        .compile_with_payload(translation);

        assert_eq!(re.find("foo", &env), None);
        assert_eq!(re.find("foobar", &env), None);
        assert_eq!(
            re.find("foobarfoo", &env).unwrap(),
            ResolvedTranslation::new("bar", "baz", 3, TranslationStage::Main, None)
                .with_offset(3)
                .with_weight(9)
        );
        assert_eq!(
            re.find("foobarfoobar", &env).unwrap(),
            ResolvedTranslation::new("bar", "baz", 3, TranslationStage::Main, None)
                .with_offset(3)
                .with_weight(9)
        );
        assert_eq!(re.find("aaaaaa", &env), None);
        assert_eq!(re.find("bbb", &env), None);
    }
}
