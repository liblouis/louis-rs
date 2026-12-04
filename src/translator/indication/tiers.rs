//! Where emphasis, capitals and modes are indicated (ADR-0031)
//!
//! Emphasis, capitals and modes all mark runs of text, with the same model. A kind of
//! indication says three things about each character ([`Character`]): whether it is in
//! the run, whether it carries the indication at all, and whether it ends a word
//! indicator. From these, [`Tiers::indications`] finds, in steps:
//!
//! 1. the runs: from a character in the run up to the next one that carries the
//!    indication but isn't in the run; a character that doesn't carry it neither starts
//!    nor ends a run
//! 2. the words: a run that covers a word gets a word indicator, a run of one character
//!    a letter indicator, and a run that ends inside a word a word end
//! 3. the passages: enough consecutive words in the run become one passage
//! 4. the repeats: a word indicator is given again after a character that ends it
//! 5. the fallbacks: a letter indicator per character where a tier isn't defined
//!
//! Each step takes the [`Mark`]s of the one before, letters, words, and where passages
//! begin and end, and only the last turns them into indicators at positions. The steps
//! follow liblouis's; the tests of each step are in liblouis's YAML suite.

use std::ops::Range;

use crate::parser::{AnchoredRule, Position};
use crate::translator::ResolvedTranslation;

/// What a kind of indication says about one character
#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct Character {
    /// In the run: emphasized, uppercase, or with the mode's attribute. Only a character
    /// that carries the indication is in the run.
    in_run: bool,
    /// Carries the indication: one that doesn't, neither starts nor ends a run
    carries: bool,
    /// Ends a word indicator: a run that goes on after it needs its indicator again
    ends_word: bool,
    /// A space, for capitals words split by spaces
    space: bool,
}

impl Character {
    /// A character that is in no run, carries nothing, and keeps a word going
    pub fn new() -> Self {
        Self::default()
    }

    pub fn in_run(self, in_run: bool) -> Self {
        Self { in_run, ..self }
    }

    pub fn carries(self, carries: bool) -> Self {
        Self { carries, ..self }
    }

    pub fn ends_word(self, ends_word: bool) -> Self {
        Self { ends_word, ..self }
    }

    pub fn space(self, space: bool) -> Self {
        Self { space, ..self }
    }

    /// Neither carries the indication nor keeps a word going: it separates words
    pub fn separates_words(&self) -> bool {
        self.ends_word && !self.carries
    }
}

/// The indicators of one class of emphasis, of capitals or of one mode, with how the
/// table splits its words
#[derive(Debug, Clone)]
pub struct Tiers {
    letter: Option<ResolvedTranslation>,
    word: Option<ResolvedTranslation>,
    word_end: Option<ResolvedTranslation>,
    begin: Option<ResolvedTranslation>,
    end: Option<ResolvedTranslation>,
    phrase_begin: Option<ResolvedTranslation>,
    phrase_end: Option<ResolvedTranslation>,
    phrase_end_position: Position,
    /// The words a passage needs at least; with 0 there are no passages
    phrase_length: usize,
    /// Only characters in the run get a letter indicator: capitals and modes
    letters_in_run_only: bool,
    /// Words are split by spaces, not by the characters that neither carry the
    /// indication nor keep a word going: capitals in a table without `capsmodechars`
    words_by_spaces: bool,
}

impl Tiers {
    pub fn new() -> Self {
        Tiers {
            letter: None,
            word: None,
            word_end: None,
            begin: None,
            end: None,
            phrase_begin: None,
            phrase_end: None,
            phrase_end_position: Position::After,
            phrase_length: 0,
            letters_in_run_only: false,
            words_by_spaces: false,
        }
    }

    /// The letter indicator: `emphletter`, `capsletter`, `modeletter`
    pub fn letter(&mut self, dots: &str, origin: &AnchoredRule) {
        self.letter = Some(ResolvedTranslation::indication(dots, origin));
    }

    /// The word indicator: `begemphword`, `begcapsword`, `begmodeword`
    pub fn word(&mut self, dots: &str, origin: &AnchoredRule) {
        self.word = Some(ResolvedTranslation::indication(dots, origin));
    }

    /// The end of a word inside it: `endemphword`, `endcapsword`, `endmodeword`
    pub fn word_end(&mut self, dots: &str, origin: &AnchoredRule) {
        self.word_end = Some(ResolvedTranslation::indication(dots, origin));
    }

    /// The begin indicator: `begemph`, `begcaps`, `begmode`
    pub fn begin(&mut self, dots: &str, origin: &AnchoredRule) {
        self.begin = Some(ResolvedTranslation::indication(dots, origin));
    }

    /// The end indicator: `endemph`, `endcaps`, `endmode`
    pub fn end(&mut self, dots: &str, origin: &AnchoredRule) {
        self.end = Some(ResolvedTranslation::indication(dots, origin));
    }

    /// The begin of a passage: `begemphphrase`, `begcapsphrase`, `begmodephrase`
    pub fn phrase_begin(&mut self, dots: &str, origin: &AnchoredRule) {
        self.phrase_begin = Some(ResolvedTranslation::indication(dots, origin));
    }

    /// The end of a passage, after its last word or before it: `endemphphrase`,
    /// `endcapsphrase`, `endmodephrase`
    pub fn phrase_end(&mut self, dots: &str, position: &Position, origin: &AnchoredRule) {
        self.phrase_end = Some(ResolvedTranslation::indication(dots, origin));
        self.phrase_end_position = position.clone();
    }

    /// The words a passage needs at least: `lenemphphrase`, `lencapsphrase`,
    /// `lenmodephrase`
    pub fn phrase_length(&mut self, length: usize) {
        self.phrase_length = length;
    }

    /// Only characters in the run get a letter indicator, not the others that carry it
    pub fn letters_in_run_only(&mut self, in_run_only: bool) {
        self.letters_in_run_only = in_run_only;
    }

    /// Words are split by spaces, rather than by the characters that neither carry the
    /// indication nor keep a word going
    pub fn words_by_spaces(&mut self, by_spaces: bool) {
        self.words_by_spaces = by_spaces;
    }

    /// Whether there is a word indicator
    pub fn has_word(&self) -> bool {
        self.word.is_some()
    }

    pub fn is_indicating(&self) -> bool {
        self.letter.is_some()
            || self.word.is_some()
            || self.begin.is_some()
            || self.phrase_begin.is_some()
    }

    fn phrase_end_after(&self) -> Option<&ResolvedTranslation> {
        self.phrase_end
            .as_ref()
            .filter(|_| self.phrase_end_position == Position::After)
    }

    fn phrase_end_before(&self) -> Option<&ResolvedTranslation> {
        self.phrase_end
            .as_ref()
            .filter(|_| self.phrase_end_position == Position::Before)
    }

    /// A passage ends after its last word, rather than before it
    fn ends_after(&self) -> bool {
        self.end.is_some() || self.phrase_end_after().is_some()
    }

    /// The `endemphphrase … before` is the word indicator, so it is placed as one
    fn phrase_end_is_word(&self) -> bool {
        match (self.phrase_end_before(), &self.word) {
            (Some(end), Some(word)) => end.output() == word.output(),
            _ => false,
        }
    }

    /// The indications for `chars`, at their positions: at each position the ends before
    /// the begins, and the letter indicator last
    pub fn indications(&self, chars: &[Character]) -> Vec<(usize, ResolvedTranslation)> {
        let mut indicators: Vec<(usize, Indicator)> =
            self.marks(chars).iter().flat_map(indicators).collect();
        indicators.sort();
        indicators.dedup();
        indicators
            .into_iter()
            .filter_map(|(pos, indicator)| Some((pos, self.tier(indicator)?.clone())))
            .collect()
    }

    /// The table's indicator for `indicator`, if it has one
    fn tier(&self, indicator: Indicator) -> Option<&ResolvedTranslation> {
        match indicator {
            Indicator::End => self
                .end
                .as_ref()
                .or(self.phrase_end_after())
                .or(self.phrase_end_before()),
            Indicator::WordEnd => self.word_end.as_ref(),
            Indicator::Begin => self.phrase_begin.as_ref().or(self.begin.as_ref()),
            Indicator::Word => self.word.as_ref(),
            Indicator::Letter => self.letter.as_ref(),
        }
    }

    fn marks(&self, chars: &[Character]) -> Vec<Mark> {
        let in_word: Vec<bool> = chars.iter().map(|c| self.is_in_word(c)).collect();
        let segments = segments(&in_word);
        let runs = self.runs(chars, &segments);
        let mut marks: Vec<Mark> = if self.word.is_some() {
            let words = self.words(chars, &segments);
            let mut marks = self.indicated_words(chars, &runs, &words);
            if self.phrase_length > 0 {
                marks = self.passages(marks, &words, chars.len());
            }
            marks
                .into_iter()
                .flat_map(|mark| self.repeats(chars, mark))
                .collect()
        } else {
            runs.into_iter().flat_map(|run| self.run(run)).collect()
        };
        if self.letters_in_run_only {
            marks.retain(|mark| !matches!(mark, Mark::Letter(i) if !chars[*i].in_run));
        }
        marks
    }

    /// Whether `c` belongs to a word, for the words a word or passage indicator counts
    fn is_in_word(&self, c: &Character) -> bool {
        if self.words_by_spaces {
            !c.space
        } else {
            c.carries || (self.word.is_some() && !c.ends_word)
        }
    }

    /// Step 1, the runs: they begin at a character in the run and go on up to one that
    /// carries the indication without being in the run. A run ends inside the word of that
    /// character if the word has a character in the run, and otherwise after the last word
    /// that has one. With passages, a run that would end inside a word ends after the word
    /// before instead, and the word starts a run of its own.
    fn runs(&self, chars: &[Character], segments: &[Range<usize>]) -> Vec<Range<usize>> {
        let phrases = self.phrase_begin.is_some();
        let mut runs = Vec::new();
        let mut start: Option<usize> = None;
        // the end of the last word with a character in the run
        let mut last_word_end = None;
        let mut w = 0;
        while let Some(word) = segments.get(w) {
            // whether the word has a character in the run, since the run began
            let mut in_word = false;
            let mut split = false;
            for i in word.clone() {
                if chars[i].in_run {
                    start.get_or_insert(i);
                    in_word = true;
                } else if chars[i].carries
                    && let Some(s) = start
                {
                    let end = if !in_word {
                        last_word_end
                    } else if phrases && s < word.start {
                        split = true;
                        last_word_end
                    } else {
                        Some(i)
                    };
                    runs.push(s..end.unwrap_or(chars.len()));
                    start = None;
                    last_word_end = None;
                    in_word = false;
                    if split {
                        break;
                    }
                }
            }
            // after a split, the same word again
            if !split {
                if in_word {
                    last_word_end = Some(word.end);
                }
                w += 1;
            }
        }
        if let Some(s) = start {
            runs.push(s..last_word_end.unwrap_or(chars.len()));
        }
        runs
    }

    /// Without a word indicator, a run is indicated per letter, or with a begin and an
    /// end; a run of one character with a letter indicator if there is one
    fn run(&self, run: Range<usize>) -> Vec<Mark> {
        if self.letter.is_some() && (self.begin.is_none() || run.len() == 1) {
            run.map(Mark::Letter).collect()
        } else {
            vec![Mark::Begin(run.start), Mark::End(run.end)]
        }
    }

    /// The words of the segments: each from its first character that carries the
    /// indication to its last, or with a passage ending after its last word, to the end of
    /// its segment
    fn words(&self, chars: &[Character], segments: &[Range<usize>]) -> Vec<Word> {
        let phrase_end_after = self.phrase_begin.is_some() && self.ends_after();
        segments
            .iter()
            .filter_map(|segment| {
                let mut carrying = segment.clone().filter(|&i| chars[i].carries);
                let first = carrying.next()?;
                let end = if phrase_end_after {
                    segment.end
                } else {
                    carrying.next_back().unwrap_or(first) + 1
                };
                Some(Word {
                    range: first..end,
                    segment_end: segment.end,
                })
            })
            .collect()
    }

    /// Step 2, the words: a run gets a word indicator where it begins in each word it
    /// covers, or a letter indicator if it covers one character of it, and a word end
    /// where it ends inside a word.
    fn indicated_words(
        &self,
        chars: &[Character],
        runs: &[Range<usize>],
        words: &[Word],
    ) -> Vec<Mark> {
        let phrase_end_after = self.phrase_begin.is_some() && self.ends_after();
        let mut marks = Vec::new();
        for run in runs {
            for Word { range, segment_end } in words {
                if range.start >= run.end || run.start >= range.end {
                    continue;
                }
                let start = run.start.max(range.start);
                let count = (start..run.end.min(*segment_end))
                    .filter(|&i| phrase_end_after || chars[i].carries)
                    .count();
                marks.push(if self.letter.is_some() && count == 1 {
                    Mark::Letter(start)
                } else {
                    Mark::word(start..run.end.min(range.end), run.end < range.end)
                });
            }
        }
        marks
    }

    /// Step 3, the passages: at least [`Tiers::phrase_length`] consecutive words, each
    /// indicated from its start, become one passage. For capitals and modes only whole
    /// words count. A word not indicated from its start ends the passage before it, and
    /// an indication that ends inside a word ends the passage there; with the phrase end
    /// before the last word, that last word doesn't count.
    fn passages(&self, marks: Vec<Mark>, words: &[Word], n: usize) -> Vec<Mark> {
        let mut passages = Vec::new();
        let mut open: Option<Passage> = None;
        let mut rest = marks.iter().peekable();
        for Word { range: word, .. } in words {
            let parts: Vec<&Mark> =
                std::iter::from_fn(|| rest.next_if(|mark| mark.range().start < word.end)).collect();
            if parts
                .first()
                .is_none_or(|part| part.range().start != word.start)
            {
                passages.extend(open.take().and_then(|p| self.enough(p, false)));
            }
            for part in parts {
                let range = part.range();
                if self.letters_in_run_only && range != *word {
                    passages.extend(open.take().and_then(|p| self.enough(p, false)));
                    continue;
                }
                let passage = open.get_or_insert(Passage {
                    start: range.start,
                    last: part.clone(),
                    count: 0,
                    end: range.end,
                });
                passage.last = part.clone();
                passage.count += 1;
                if range.end < word.end {
                    passage.end = range.end;
                    let partial = !self.ends_after();
                    passages.extend(open.take().and_then(|p| self.enough(p, partial)));
                }
            }
            if let Some(passage) = &mut open {
                passage.end = word.end;
            }
        }
        // as in liblouis, not a passage that only begins at the last character
        passages.extend(open.filter(|p| p.start + 1 != n && p.count >= self.phrase_length));
        let mut marks: Vec<Mark> = marks
            .into_iter()
            .filter(|mark| !passages.iter().any(|p| p.covers(mark)))
            .collect();
        marks.extend(passages.iter().flat_map(|p| self.passage(p)));
        marks
    }

    /// `passage`, if it has enough words, not counting the last one if it is `partial`
    fn enough(&self, passage: Passage, partial: bool) -> Option<Passage> {
        (passage.count - usize::from(partial) >= self.phrase_length).then_some(passage)
    }

    /// The marks of `passage`: a begin, and an end after its last word or before it. The
    /// phrase end before that is the word indicator is the last word's word indicator. If
    /// the last word ends inside a word, the passage ends there too.
    fn passage(&self, passage: &Passage) -> Vec<Mark> {
        let mut marks = vec![Mark::Begin(passage.start)];
        if self.ends_after() {
            marks.push(Mark::End(passage.end));
            return marks;
        }
        let last = passage.last.range();
        if self.phrase_end_is_word() {
            marks.push(Mark::Word {
                range: last,
                ends_inside: false,
                ends_passage: true,
            });
        } else if self.phrase_end_before().is_some() {
            marks.push(Mark::End(last.start));
        }
        if passage.last.ends_inside() {
            marks.push(Mark::End(passage.end));
        }
        marks
    }

    /// Step 4, the repeats: a word indicator holds up to a character that ends it, and a
    /// word that goes on after that needs it again. A letter indicator on a character that
    /// ends the word is dropped.
    fn repeats(&self, chars: &[Character], mark: Mark) -> Vec<Mark> {
        match mark {
            Mark::Letter(i) if chars[i].ends_word => vec![],
            Mark::Word {
                range,
                ends_inside,
                ends_passage,
            } => self.stretches(chars, range, ends_inside, ends_passage),
            mark => vec![mark],
        }
    }

    /// The word indicator over `range` split at the characters that end it: a word
    /// indicator per stretch between them, or a letter indicator for a stretch of one
    /// character. A character that ends the word at its start takes a letter indicator,
    /// and the word begins after it. The phrase end that is a word indicator stays one,
    /// and is dropped if the word is repeated after it. The word end is dropped where the
    /// word has ended anyway.
    ///
    /// Step 5, the fallback: without a word end, a word indicator that ends inside its
    /// word becomes a letter indicator per character.
    fn stretches(
        &self,
        chars: &[Character],
        range: Range<usize>,
        ends_inside: bool,
        ends_passage: bool,
    ) -> Vec<Mark> {
        let letters = self.letter.is_some();
        let leading = range
            .clone()
            .take_while(|&i| letters && !ends_passage && chars[i].ends_word)
            .count();
        let start = range.start + leading;
        let mut marks: Vec<Mark> = (range.start..start).map(Mark::Letter).collect();
        if start == range.end {
            return marks;
        }
        let keeps_word: Vec<bool> = chars[start..range.end]
            .iter()
            .map(|c| !c.ends_word)
            .collect();
        let mut stretches: Vec<Range<usize>> = segments(&keeps_word)
            .into_iter()
            .map(|s| start + s.start..start + s.end)
            .collect();
        // the word indicator stays where it is, even on a character that ends the word
        if stretches.first().is_none_or(|s| s.start != start) {
            stretches.insert(0, start..start);
        }
        // whether a character that ends the word came after the last stretch
        let ended = chars[range.end - 1].ends_word;
        let is_one_letter = |stretch: &Range<usize>| {
            letters && stretch.len() == 1 && !(ends_passage && stretch.start == range.start)
        };
        let last = stretches.len() - 1;
        let word_end = ends_inside
            && !(is_one_letter(&stretches[last]) || ended || chars[range.end].ends_word);
        if word_end && self.word_end.is_none() {
            let first_word = stretches.iter().position(|s| !is_one_letter(s)).unwrap();
            marks.extend(
                stretches[..first_word]
                    .iter()
                    .map(|s| Mark::Letter(s.start)),
            );
            marks.extend((stretches[first_word].start..range.end).map(Mark::Letter));
            return marks;
        }
        let skip_first = ends_passage && stretches.len() > 1;
        for (k, stretch) in stretches.into_iter().enumerate() {
            if is_one_letter(&stretch) {
                marks.push(Mark::Letter(stretch.start));
            } else if !(k == 0 && skip_first) {
                marks.push(Mark::word(stretch, k == last && word_end));
            }
        }
        marks
    }
}

/// What the steps find, before it becomes indicators
#[derive(Debug, Clone, PartialEq)]
enum Mark {
    /// A character indicated on its own
    Letter(usize),
    /// A word indicator over `range`, and a word end after it if the run ends inside the
    /// word. With `ends_passage`, it is the phrase end before the last word of a passage.
    Word {
        range: Range<usize>,
        ends_inside: bool,
        ends_passage: bool,
    },
    /// A run or a passage begins here
    Begin(usize),
    /// A run or a passage ends here
    End(usize),
}

impl Mark {
    fn word(range: Range<usize>, ends_inside: bool) -> Mark {
        Mark::Word {
            range,
            ends_inside,
            ends_passage: false,
        }
    }

    /// The characters it covers
    fn range(&self) -> Range<usize> {
        match self {
            Mark::Letter(i) => *i..*i + 1,
            Mark::Word { range, .. } => range.clone(),
            Mark::Begin(i) | Mark::End(i) => *i..*i,
        }
    }

    fn ends_inside(&self) -> bool {
        matches!(
            self,
            Mark::Word {
                ends_inside: true,
                ..
            }
        )
    }
}

/// The indicators, in the order they go at one position
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Indicator {
    End,
    WordEnd,
    Begin,
    Word,
    Letter,
}

/// The indicators `mark` stands for, at their positions
fn indicators(mark: &Mark) -> Vec<(usize, Indicator)> {
    match mark {
        Mark::Letter(i) => vec![(*i, Indicator::Letter)],
        Mark::Word {
            range, ends_inside, ..
        } => {
            let mut indicators = vec![(range.start, Indicator::Word)];
            if *ends_inside {
                indicators.push((range.end, Indicator::WordEnd));
            }
            indicators
        }
        Mark::Begin(i) => vec![(*i, Indicator::Begin)],
        Mark::End(i) => vec![(*i, Indicator::End)],
    }
}

/// A word, from its first character that carries the indication to its last, and the
/// end of the segment it was taken from
struct Word {
    range: Range<usize>,
    segment_end: usize,
}

/// A passage being found: where it begins, its last word, how many words it has, and
/// where it ends so far
struct Passage {
    start: usize,
    last: Mark,
    count: usize,
    end: usize,
}

impl Passage {
    fn covers(&self, mark: &Mark) -> bool {
        (self.start..self.end).contains(&mark.range().start)
    }
}

/// The stretches where `flags` are set
fn segments(flags: &[bool]) -> Vec<Range<usize>> {
    let mut segments = Vec::new();
    let mut start = None;
    for (i, &flag) in flags.iter().chain([&false]).enumerate() {
        match (flag, start) {
            (true, None) => start = Some(i),
            (false, Some(s)) => {
                segments.push(s..i);
                start = None;
            }
            _ => (),
        }
    }
    segments
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::RuleParser;

    fn rule(source: &str) -> AnchoredRule {
        AnchoredRule::new(RuleParser::new(source).rule().unwrap(), None, 0)
    }

    /// The characters of `text` for emphasis: in the run where `typeform` has a `+`,
    /// and a space carries nothing and ends a word
    fn emphasis(text: &str, typeform: &str) -> Vec<Character> {
        text.chars()
            .zip(typeform.chars())
            .map(|(c, t)| {
                Character::new()
                    .in_run(c != ' ' && t == '+')
                    .carries(c != ' ')
                    .ends_word(c == ' ')
                    .space(c == ' ')
            })
            .collect()
    }

    fn positions(tiers: &Tiers, chars: &[Character]) -> Vec<(usize, String)> {
        tiers
            .indications(chars)
            .into_iter()
            .map(|(pos, t)| (pos, t.output().to_string()))
            .collect()
    }

    #[test]
    fn phrase_only_indicates_any_run() {
        // da-dk-g16: only begemphphrase and endemphphrase after
        let mut tiers = Tiers::new();
        tiers.phrase_begin("46", &rule("begemphphrase bold 46"));
        tiers.phrase_end("46", &Position::After, &rule("endemphphrase bold after 46"));
        tiers.phrase_length(4);
        let chars = emphasis("et ord med", "   +++    ");
        assert_eq!(
            positions(&tiers, &chars),
            vec![(3, "46".into()), (6, "46".into())]
        );
    }

    #[test]
    fn words_then_a_passage() {
        let mut tiers = Tiers::new();
        tiers.word("46", &rule("begemphword italic 46"));
        tiers.word_end("6-3", &rule("endemphword italic 6-3"));
        tiers.phrase_begin("46-46", &rule("begemphphrase italic 46-46"));
        tiers.phrase_end(
            "6-3",
            &Position::After,
            &rule("endemphphrase italic after 6-3"),
        );
        tiers.phrase_length(3);
        // two words: a word indicator each
        let chars = emphasis("ab cd ef", "+++++   ");
        assert_eq!(
            positions(&tiers, &chars),
            vec![(0, "46".into()), (3, "46".into())]
        );
        // three: a passage
        let chars = emphasis("ab cd ef", "++++++++");
        assert_eq!(
            positions(&tiers, &chars),
            vec![(0, "46-46".into()), (8, "6-3".into())]
        );
        // ending inside a word: a word end
        let chars = emphasis("abcd", "++  ");
        assert_eq!(
            positions(&tiers, &chars),
            vec![(0, "46".into()), (2, "6-3".into())]
        );
    }
}
