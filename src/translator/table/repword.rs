//! `repword` and `rependword`: a word repeated after a separator is written once, followed
//! by the rule's dots for its repetitions (ADR-0020). Whether a separator starts a
//! repetition depends on the translations chosen so far: the word must start where a
//! translation starts.

use crate::translator::{
    ResolvedTranslation, Rule,
    indication::PrecomputedIndications,
    position_constraints::{Constraint, PositionConstraints},
};

/// The word before a `repword`/`rependword` separator at `char_pos` that the letters
/// after it repeat: the index of its first translation and its length. None if the
/// rule doesn't apply: there is no such word, it starts inside an earlier
/// translation (a contraction), or capitals or emphasis change inside the word or
/// its repetition.
pub fn repeated_word(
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
pub fn rependword_dots(t: &ResolvedTranslation) -> Option<ResolvedTranslation> {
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
pub fn repetition_translations(
    t: &ResolvedTranslation,
    char_pos: usize,
    len: usize,
    input: &str,
    constraints: &PositionConstraints,
    indications: &PrecomputedIndications,
) -> Vec<ResolvedTranslation> {
    let separator_end = char_pos + t.length();
    let end = repetitions_end(separator_end + len, len, constraints, indications);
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
