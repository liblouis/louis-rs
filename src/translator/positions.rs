//! Mapping between input positions and output positions of a translation

use std::iter::repeat_n;

use crate::{
    parser::{Direction, Position, Rule},
    translator::{ResolvedTranslation, translation::PositionMapping},
};

/// A translation as the position algorithms see it
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct TranslationLengths<'a> {
    /// The length of the text the translation consumes
    input: usize,
    /// The length of what the translation writes
    output: usize,
    /// Whether the translation is an indicator that closes the text before it, such as `endemph`,
    /// whose cells belong to the last character it closes rather than to the next one
    closes: bool,
    /// Where the translation's input characters come out, see [`PositionMapping`]
    mappings: &'a [PositionMapping],
    /// The direction of the translation: backward `input` and `output` are exchanged, but
    /// the mappings are not
    direction: Direction,
    /// Where the replacement of a `context` or pass rule starts, after the text it copies
    /// from before its `[`: output chars no mapping covers come from this input char
    replacement_start: usize,
}

impl TranslationLengths<'_> {
    /// The input char that output char `k` comes from: the one a mapping gives, any other
    /// the one the replacement starts at. Backward the mappings run from cells to text, so
    /// the lookup goes the other way.
    fn source(&self, k: usize) -> usize {
        match self.direction {
            Direction::Forward => self
                .mappings
                .iter()
                .find(|m| m.output().contains(&k))
                .map(|m| m.input()),
            Direction::Backward => self
                .mappings
                .iter()
                .find(|m| m.input() == k)
                .map(|m| m.output().start),
        }
        .unwrap_or(self.replacement_start)
    }

    /// The first output char that comes from input char `i`, if any
    fn first_output_of(&self, i: usize) -> Option<usize> {
        (0..self.output).find(|&k| self.source(k) == i)
    }
}

/// The lengths of every translation of one stage -- all the position algorithms need.
fn stage_lengths(
    translations: &[ResolvedTranslation],
    direction: Direction,
) -> Vec<TranslationLengths<'_>> {
    translations
        .iter()
        .map(|translation| {
            let (input, output) = (translation.length(), translation.output().chars().count());
            let mappings = translation.mappings();
            // the replacement starts after the text copied from before the `[`, on either side
            let copied = translation.offset();
            let (start_input, start_output) = if mappings.is_empty() {
                (0, 0)
            } else {
                let output = mappings
                    .iter()
                    .filter(|m| m.input() < copied)
                    .map(|m| m.output().end)
                    .max()
                    .unwrap_or(0);
                (copied, output)
            };
            match direction {
                Direction::Forward => TranslationLengths {
                    input,
                    output,
                    closes: closes(translation.rule()),
                    mappings,
                    direction,
                    replacement_start: start_input,
                },
                Direction::Backward => TranslationLengths {
                    input: output,
                    output: input,
                    closes: false,
                    mappings,
                    direction,
                    replacement_start: start_output,
                },
            }
        })
        .collect()
}

/// The indicators written after the text they close: not an `endemphphrase` that comes
/// before the last word
fn closes(rule: Option<&Rule>) -> bool {
    matches!(
        rule,
        Some(
            Rule::Endemph { .. }
                | Rule::Endemphword { .. }
                | Rule::Endcaps { .. }
                | Rule::Endcapsword { .. }
                | Rule::Endmode { .. }
                | Rule::Endmodeword { .. }
                | Rule::Endemphphrase {
                    position: Position::After,
                    ..
                }
                | Rule::Endcapsphrase {
                    position: Position::After,
                    ..
                }
                | Rule::Endmodephrase {
                    position: Position::After,
                    ..
                }
        )
    )
}

fn compute_output_positions(translations: &[TranslationLengths]) -> Vec<usize> {
    let mut output_positions: Vec<usize> = Vec::new();
    let mut output_offset: usize = 0;
    // Inserted output, an indicator with no input or the text a rule writes for an empty
    // replacement, has no input char of its own to record a position for. It goes with the
    // next real input char instead, so remember where such a run started until that char
    // shows up.
    let mut pending_insertion_start: Option<usize> = None;

    for translation in translations {
        if translation.input == 0 {
            // a closing indicator's cells go with the character before, whose position is
            // already recorded
            if !translation.closes {
                pending_insertion_start.get_or_insert(output_offset);
            }
        } else if translation.output == 0 {
            // A deleted unit produces no output of its own, so its input chars point where the
            // preceding character does, not at the next one: in "Abc-Abc" with `repword`, the
            // "-" goes with the "c" before it. At the very start there is no preceding
            // character, and everything points at 0.
            let position = pending_insertion_start
                .take()
                .unwrap_or_else(|| output_positions.last().copied().unwrap_or(0));
            output_positions.extend(repeat_n(position, translation.input));
        } else {
            // every char a rule consumes points at the first output that comes from it, and a
            // char none comes from where the char before it does: "above" as ⠁⠃⠧ is 5 times
            // the ⠁
            let mut last = output_offset;
            for i in 0..translation.input {
                let position = match (i, pending_insertion_start.take()) {
                    (0, Some(start)) => start,
                    _ => translation
                        .first_output_of(i)
                        .map_or(last, |k| output_offset + k),
                };
                output_positions.push(position);
                last = position;
            }
            // output that comes from past the input, text a rule writes in place of an empty
            // replacement, goes with the next character
            if let Some(k) = translation.first_output_of(translation.input) {
                pending_insertion_start = Some(output_offset + k);
            }
        }
        output_offset += translation.output;
    }
    output_positions
}

fn compute_input_positions(translations: &[TranslationLengths]) -> Vec<usize> {
    let mut input_positions: Vec<usize> = Vec::new();
    let mut input_offset: usize = 0;

    for translation in translations {
        // every cell of a rule points at the character it comes from, liblouis's
        // `posMapping`, and a closing indicator's at the last character it closes
        input_positions.extend((0..translation.output).map(|i| {
            if translation.closes {
                input_offset.saturating_sub(1)
            } else {
                input_offset + translation.source(i)
            }
        }));
        input_offset += translation.input;
    }
    input_positions
}

/// Where every input char ends up in the output and where every output char comes from,
/// composed over all translation stages.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct PositionMap {
    /// The output position of every input char
    output_positions: Vec<usize>,
    /// The input position of every output char
    input_positions: Vec<usize>,
    input_len: usize,
    output_len: usize,
}

impl PositionMap {
    /// Compose the positions of `stages`, the translations of every stage in execution
    /// order, into a map between the original input of `input_len` chars and the final output.
    ///
    /// liblouis keeps one position mapping between the braille and the text, and only ever fills
    /// its gaps -- a character the translation consumed without producing anything -- on the
    /// *text* side. Forward that is the pipeline's input, so [`compute_output_positions`] (which
    /// fills gaps) computes the input-indexed array and [`compute_input_positions`] the
    /// output-indexed one. Backward the text is the pipeline's *output*, so the two swap roles:
    /// feeding either one a stage whose lengths are exchanged makes it produce the other array.
    pub fn from_trace(
        input_len: usize,
        stages: &[Vec<ResolvedTranslation>],
        direction: Direction,
    ) -> Self {
        // an index equal to the length of the text it points into means "past the end"
        let mut output_positions: Vec<usize> = (0..input_len).collect();
        let mut input_positions: Vec<usize> = (0..input_len).collect();
        let mut output_len = input_len;
        for translations in stages {
            let lengths = stage_lengths(translations, direction);
            let (stage_output_positions, stage_input_positions) = match direction {
                Direction::Forward => (
                    compute_output_positions(&lengths),
                    compute_input_positions(&lengths),
                ),
                Direction::Backward => (
                    compute_input_positions(&lengths),
                    compute_output_positions(&lengths),
                ),
            };
            let stage_output_len = stage_input_positions.len();
            debug_assert_eq!(stage_output_positions.len(), output_len);
            output_positions = output_positions
                .iter()
                .map(|&p| {
                    stage_output_positions
                        .get(p)
                        .copied()
                        .unwrap_or(stage_output_len)
                })
                .collect();
            input_positions = stage_input_positions
                .iter()
                .map(|&p| input_positions.get(p).copied().unwrap_or(input_len))
                .collect();
            output_len = stage_output_len;
        }
        clamp_to_last(&mut output_positions, output_len);
        clamp_to_last(&mut input_positions, input_len);
        Self {
            output_positions,
            input_positions,
            input_len,
            output_len,
        }
    }

    pub fn output_positions(&self) -> &[usize] {
        &self.output_positions
    }

    pub fn input_positions(&self) -> &[usize] {
        &self.input_positions
    }

    /// The output position of a cursor at input position `cursor`. A cursor past the end of the
    /// input ends up past the end of the output.
    pub fn cursor(&self, cursor: usize) -> usize {
        self.output_positions
            .get(cursor)
            .copied()
            .unwrap_or(self.output_len)
    }

    /// Split into `(output_positions, input_positions)`
    pub fn into_parts(self) -> (Vec<usize>, Vec<usize>) {
        (self.output_positions, self.input_positions)
    }
}

fn clamp_to_last(positions: &mut [usize], len: usize) {
    let last = len.saturating_sub(1);
    for position in positions {
        *position = (*position).min(last);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::{AnchoredRule, RuleParser};
    use crate::translator::TranslationStage;

    fn translation(input: &str, output: &str) -> ResolvedTranslation {
        ResolvedTranslation::new(input, output, 0, TranslationStage::Main, None)
    }

    /// The lengths the position algorithms actually consume.
    fn align(input: &str, output: &str) -> TranslationLengths<'static> {
        TranslationLengths {
            input: input.chars().count(),
            output: output.chars().count(),
            closes: false,
            mappings: &[],
            direction: Direction::Forward,
            replacement_start: 0,
        }
    }

    fn forward_map(input_len: usize, stages: &[Vec<ResolvedTranslation>]) -> PositionMap {
        PositionMap::from_trace(input_len, stages, Direction::Forward)
    }

    fn backward_map(input_len: usize, stages: &[Vec<ResolvedTranslation>]) -> PositionMap {
        PositionMap::from_trace(input_len, stages, Direction::Backward)
    }

    #[test]
    fn output_positions() {
        // every char a rule consumes points at its first cell
        assert_eq!(compute_output_positions(&[align("abc", "⠁⠃⠇")]), [0, 0, 0]);
        assert_eq!(compute_output_positions(&[align("foo", "⠁")]), [0, 0, 0]);
        assert_eq!(compute_output_positions(&[align("foo", "⠁⠃")]), [0, 0, 0]);
        assert_eq!(compute_output_positions(&[align("a", "⠁⠃⠇")]), [0]);
        assert_eq!(
            compute_output_positions(&[align("a", "⠁"), align("b", "⠃"), align("c", "⠇")]),
            [0, 1, 2]
        );
        assert_eq!(
            compute_output_positions(&[align("abc", "⠁⠃⠇"), align("abc", "⠁⠃⠇")]),
            [0, 0, 0, 3, 3, 3]
        );
        assert_eq!(
            compute_output_positions(&[align("foo", "⠁"), align("abc", "⠁⠃⠇")]),
            [0, 0, 0, 1, 1, 1]
        );
        assert_eq!(
            compute_output_positions(&[align("a", "⠁⠃⠇"), align("abc", "⠁⠃⠇")]),
            [0, 3, 3, 3]
        );
    }

    #[test]
    fn input_positions() {
        // every cell of a rule points at where it starts
        assert_eq!(compute_input_positions(&[align("abc", "⠁⠃⠇")]), [0, 0, 0]);
        assert_eq!(compute_input_positions(&[align("foo", "⠁")]), [0]);
        assert_eq!(compute_input_positions(&[align("foo", "⠁⠃")]), [0, 0]);
        assert_eq!(compute_input_positions(&[align("a", "⠁⠃⠇")]), [0, 0, 0]);
        assert_eq!(
            compute_input_positions(&[align("a", "⠁"), align("b", "⠃"), align("c", "⠇")]),
            [0, 1, 2]
        );
        assert_eq!(
            compute_input_positions(&[align("abc", "⠁⠃⠇"), align("abc", "⠁⠃⠇")]),
            [0, 0, 0, 3, 3, 3]
        );
        assert_eq!(
            compute_input_positions(&[align("foo", "⠁"), align("abc", "⠁⠃⠇")]),
            [0, 3, 3, 3]
        );
        assert_eq!(
            compute_input_positions(&[align("a", "⠁⠃⠇"), align("abc", "⠁⠃⠇")]),
            [0, 0, 0, 1, 1, 1]
        );
    }

    fn stage(steps: &[(&str, &str)]) -> Vec<ResolvedTranslation> {
        steps
            .iter()
            .map(|(input, output)| translation(input, output))
            .collect()
    }

    #[test]
    fn map_identity() {
        let map = forward_map(2, &[stage(&[("a", "⠁"), ("b", "⠃")])]);
        assert_eq!(map.output_positions(), [0, 1]);
        assert_eq!(map.input_positions(), [0, 1]);
        assert_eq!(map.cursor(0), 0);
        assert_eq!(map.cursor(1), 1);
    }

    #[test]
    fn map_one_to_many() {
        let map = forward_map(1, &[stage(&[("a", "⠁⠃")])]);
        assert_eq!(map.output_positions(), [0]);
        assert_eq!(map.input_positions(), [0, 0]);
    }

    #[test]
    fn map_many_to_one() {
        let map = forward_map(3, &[stage(&[("foo", "⠁")])]);
        assert_eq!(map.output_positions(), [0, 0, 0]);
        assert_eq!(map.input_positions(), [0]);
    }

    #[test]
    fn map_leading_indicator() {
        let map = forward_map(1, &[stage(&[("", "⠠"), ("h", "⠓")])]);
        assert_eq!(map.output_positions(), [0]);
        assert_eq!(map.input_positions(), [0, 0]);
        assert_eq!(map.cursor(0), 0);
    }

    #[test]
    fn map_trailing_indicator_clamps_to_last_input() {
        let map = forward_map(1, &[stage(&[("h", "⠓"), ("", "⠠")])]);
        assert_eq!(map.output_positions(), [0]);
        assert_eq!(map.input_positions(), [0, 0]);
    }

    #[test]
    fn map_deletion_in_the_middle() {
        let map = forward_map(
            4,
            &[stage(&[("f", "⠋"), (",", "⠠"), (".", ""), ("o", "⠕")])],
        );
        // the deleted "." shares the preceding ","'s cell, as liblouis does
        assert_eq!(map.output_positions(), [0, 1, 1, 2]);
        assert_eq!(map.input_positions(), [0, 1, 3]);
    }

    #[test]
    fn map_deletion_at_the_end_clamps_to_last_output() {
        let map = forward_map(2, &[stage(&[("f", "⠋"), ("o", "")])]);
        assert_eq!(map.output_positions(), [0, 0]);
        assert_eq!(map.input_positions(), [0]);
    }

    /// liblouis fills the gaps of its position mapping on the text side, which is the pipeline's
    /// input going forward but its output going backward. A consumed character is therefore
    /// "appended to the previous" one forward and "prepended to the next" one backward -- see the
    /// two same-named cases in liblouis' `inpos_outpos.yaml`.
    #[test]
    fn map_a_consumed_character_leans_the_other_way_backward() {
        let consumed_then_kept = [stage(&[("⠠", ""), ("⠓", "H")])];

        let forward = forward_map(2, &consumed_then_kept);
        assert_eq!(forward.output_positions(), [0, 0]);
        assert_eq!(forward.input_positions(), [1]);

        let backward = backward_map(2, &consumed_then_kept);
        assert_eq!(backward.output_positions(), [0, 0]);
        // the "H" covers the consumed cell as well, rather than only its own
        assert_eq!(backward.input_positions(), [0]);
    }

    #[test]
    fn map_everything_deleted() {
        let map = forward_map(1, &[stage(&[("f", "")])]);
        assert_eq!(map.output_positions(), [0]);
        assert_eq!(map.input_positions(), []);
        assert_eq!(map.cursor(0), 0);
        assert_eq!(map.cursor(1), 0);
    }

    #[test]
    fn map_empty_input() {
        let map = forward_map(0, &[stage(&[])]);
        assert_eq!(map.output_positions(), []);
        assert_eq!(map.input_positions(), []);
        assert_eq!(map.cursor(0), 0);
    }

    #[test]
    fn map_without_stages_is_the_identity() {
        let map = forward_map(2, &[]);
        assert_eq!(map.output_positions(), [0, 1]);
        assert_eq!(map.input_positions(), [0, 1]);
        assert_eq!(map.cursor(2), 2);
    }

    #[test]
    fn map_cursor_past_the_end_maps_to_output_length() {
        let map = forward_map(1, &[stage(&[("", "⠠"), ("h", "⠓")])]);
        assert_eq!(map.cursor(1), 2);
        assert_eq!(map.cursor(7), 2);
    }

    #[test]
    fn map_composes_a_deletion_and_an_insertion_across_stages() {
        let map = forward_map(
            2,
            &[
                stage(&[("a", "⠁"), ("b", "")]),
                stage(&[("⠁", "x"), ("", "!")]),
            ],
        );
        // "b" is deleted, so it collapses onto the preceding "a"'s cell
        assert_eq!(map.output_positions(), [0, 0]);
        assert_eq!(map.input_positions(), [0, 1]);
        // a cursor past the end of the input is still carried past the end of the output
        assert_eq!(map.cursor(2), 2);
    }

    #[test]
    fn map_composes_two_stages() {
        // input "aaabcdefg", after the correction stage "abcddefg", after the main stage "xcddwg"
        let map = forward_map(
            9,
            &[
                stage(&[
                    ("aaa", "a"),
                    ("b", "b"),
                    ("c", "c"),
                    ("d", "dd"),
                    ("e", "e"),
                    ("f", "f"),
                    ("g", "g"),
                ]),
                stage(&[
                    ("ab", "x"),
                    ("c", "c"),
                    ("d", "d"),
                    ("d", "d"),
                    ("ef", "w"),
                    ("g", "g"),
                ]),
            ],
        );
        assert_eq!(map.input_positions(), [0, 4, 5, 5, 6, 8]);
        assert_eq!(map.output_positions(), [0, 0, 0, 0, 1, 2, 4, 4, 5]);
    }

    #[test]
    fn map_insertion_prepends_to_the_next_char_across_stages() {
        // "f,oobar" -> correct-stage inserts "-" before the first "o" -> "f,-oobar" ->
        // main-stage translation. liblouis attributes the inserted "-" cell to the "o"
        // that triggered the insertion rather than to the "," before it.
        let map = forward_map(
            4,
            &[
                stage(&[("f", "f"), (",", ","), ("", "-"), ("o", "o"), ("o", "o")]),
                stage(&[("f", "⠋"), (",", "⠠"), ("-", "⠤"), ("o", "⠕"), ("o", "⠕")]),
            ],
        );
        assert_eq!(map.output_positions(), [0, 1, 2, 4]);
    }

    #[test]
    fn map_consumed_indicator() {
        let map = forward_map(2, &[stage(&[("⠠", ""), ("⠓", "H")])]);
        assert_eq!(map.output_positions(), [0, 0]);
        assert_eq!(map.input_positions(), [1]);
    }

    #[test]
    fn map_closing_indicator_to_the_last_character_it_closes() {
        // "ab c" with "ab" in bold: the terminator after "b" belongs to the "b", so the
        // space starts after it
        let rule = AnchoredRule::new(
            RuleParser::new("endemph bold 46-3").rule().unwrap(),
            None,
            0,
        );
        let endemph = ResolvedTranslation::new("", "⠘⠄", 0, TranslationStage::Main, rule);
        let mut steps = stage(&[("a", "⠁"), ("b", "⠃")]);
        steps.push(endemph);
        steps.extend(stage(&[(" ", "⠀"), ("c", "⠉")]));
        let map = forward_map(4, &[steps]);
        assert_eq!(map.input_positions(), [0, 1, 1, 1, 2, 3]);
        assert_eq!(map.output_positions(), [0, 1, 4, 5]);
    }

    #[test]
    fn map_deleted_char_to_where_the_char_before_it_goes() {
        // "aBc-d", the capital sign before "Bc", which becomes one cell: the deleted "-"
        // goes where the "c" does, at the capital sign, not at the last cell written
        let map = forward_map(
            5,
            &[stage(&[
                ("a", "⠁"),
                ("", "⠨"),
                ("Bc", "⠿"),
                ("-", ""),
                ("d", "⠙"),
            ])],
        );
        assert_eq!(map.output_positions(), [0, 1, 1, 1, 3]);
    }

    #[test]
    fn map_copies_to_where_they_land() {
        // `"<"*">"` on "abc": each copied char maps to its copy, and "<" and ">" to the start
        let copy = translation("abc", "<abc>").with_mappings(PositionMapping::run(0, 1, 3));
        let map = forward_map(3, &[vec![copy]]);
        assert_eq!(map.output_positions(), [0, 2, 3]);
        assert_eq!(map.input_positions(), [0, 0, 1, 2, 0]);
    }

    #[test]
    fn map_text_written_before_a_copy() {
        // forward `"."*` on "f": the "f" maps to the "." written before its copy
        let copy = translation("f", ".f").with_mappings(PositionMapping::run(0, 1, 1));
        let map = forward_map(1, &[vec![copy]]);
        assert_eq!(map.output_positions(), [0]);
        assert_eq!(map.input_positions(), [0, 0]);
        // backward `"f"*` on ⠕: the cell maps to its copy, the "f" before it to the cell
        let copy = translation("⠕", "fo").with_mappings(PositionMapping::run(0, 1, 1));
        let map = backward_map(1, &[vec![copy]]);
        assert_eq!(map.output_positions(), [1]);
        assert_eq!(map.input_positions(), [0, 0]);
    }

    #[test]
    fn map_into_parts() {
        let map = forward_map(1, &[stage(&[("a", "⠁⠃")])]);
        assert_eq!(map.into_parts(), (vec![0], vec![0, 0]));
    }
}
