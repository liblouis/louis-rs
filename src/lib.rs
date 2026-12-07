/*! Translate text to braille and back.

louis-rs is a re-implementation of [liblouis](https://liblouis.io) in Rust. It reads
liblouis's tables and passes its test suite, but shares no code with it.

## Status

The API follows semantic versioning: breaking changes come only with a new minor
version (0.4 → 0.5), never with a patch release. Items hidden from this documentation
are not covered.

## Usage

A [`Translator`] compiles a list of tables for one [`Direction`]; translating the other
way takes a second translator. [`Translator::new`] looks the tables up in the
directories listed in the `LOUIS_TABLE_PATH` environment variable, and
[`Translator::with_search_path`] takes the directories as an argument.

```no_run
use louis::{Direction, Translator};

let translator = Translator::new(&["en-us-g1.ctb"], Direction::Forward)?;
assert_eq!(translator.translate("hello world"), "⠓⠑⠇⠇⠕⠀⠺⠕⠗⠇⠙");
# Ok::<(), louis::Error>(())
```

[`Translator::from_table_source`] compiles a table held in memory, which cannot
include other tables:

```
use louis::{Direction, Translator};

let table = "space \\s 0\nlowercase a 1\nlowercase b 12\n";
let forward = Translator::from_table_source(table, Direction::Forward)?;
assert_eq!(forward.translate("ab ba"), "⠁⠃⠀⠃⠁");
let backward = Translator::from_table_source(table, Direction::Backward)?;
assert_eq!(backward.translate("⠁⠃⠀⠃⠁"), "ab ba");
# Ok::<(), louis::Error>(())
```

Braille is read and written as Unicode braille. A [`BrailleEncoding`] writes the cells
as other characters instead, such as ASCII braille. It is loaded from a liblouis display
table (`.dis`):

```no_run
use louis::{BrailleEncoding, Direction, Translator};

let brf = BrailleEncoding::new("en-us-brf.dis")?;
let translator =
    Translator::new(&["en-us-g2.ctb"], Direction::Forward)?.with_braille_encoding(&brf);
assert_eq!(translator.translate("the"), "!");
# Ok::<(), louis::Error>(())
```

[`Translator::translate_with_options`] also maps positions between input and output,
and [`metadata`] finds tables by their metadata instead of their file name.

*/

mod braille_encoding;
mod emphasis;
mod hyphenation;
pub mod metadata;
mod parser;
mod translator;

use std::path::{Path, PathBuf};

pub use braille_encoding::BrailleEncoding;
pub use emphasis::{Emphasis, EmphasisSpan};
pub use parser::{Direction, SyntaxError, TableError};
use search_path::SearchPath;
use translator::TranslationPipeline;
pub use translator::{
    CompileError, CompileErrorKind, TranslationMode, TranslationModes, TranslationOptions,
};

/// What the `louis` command line tool needs beyond the public API: rule tracing for `trace`,
/// and the pipeline and display tables for `check-table` and the YAML test harness.
/// Not part of the public API and not covered by semver; it changes whenever the CLI does.
#[doc(hidden)]
pub mod internals {
    pub mod parser {
        pub use crate::parser::{
            AnchoredRule, Direction, EscapingContext, ParseError, TableError, expand_includes,
            table, table_expanded_in, unescape,
        };
    }
    pub mod translator {
        pub use crate::translator::{
            CompileError, DisplayTable, PositionMap, ResolvedTranslation, TranslationMode,
            TranslationModes, TranslationOptions, TranslationPipeline, TranslationStage,
        };
    }
}

/// The version of louis-rs, such as `"0.4.0"`.
pub const VERSION: &str = env!("CARGO_PKG_VERSION");

/// Why a [`Translator`] could not be built.
#[derive(thiserror::Error, Debug)]
#[non_exhaustive]
pub enum Error {
    /// The tables could not be read: each error names its table and, for a syntax error,
    /// its line.
    #[error("{}", table_errors(.0))]
    Table(Vec<TableError>),
    /// The tables were read, but a rule refers to something that no rule defines.
    #[error(transparent)]
    Compile(#[from] CompileError),
}

/// The first of `errors`, and how many more there are
fn table_errors(errors: &[TableError]) -> String {
    match errors {
        [] => "cannot read the tables".to_string(),
        [error] => error.to_string(),
        [error, rest @ ..] => format!("{error} (and {} more)", rest.len()),
    }
}

/// The result of [`Translator::translate_with_options`].
///
/// All positions are indices of characters (Unicode scalar values), not of bytes.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct TranslationResult {
    output: String,
    emphasis: Option<Emphasis>,
    output_positions: Vec<usize>,
    input_positions: Vec<usize>,
    cursor_position: Option<usize>,
}

impl TranslationResult {
    /// The translated text.
    pub fn output(&self) -> &str {
        &self.output
    }

    /// Backward, the emphasis of the output, as the braille's emphasis indicators give it:
    /// the typeform of a back-translation. Forward, where the emphasis is given with the
    /// input, always `None`.
    pub fn emphasis(&self) -> Option<&Emphasis> {
        self.emphasis.as_ref()
    }

    /// For each input character, the position of its translation in the output.
    pub fn output_positions(&self) -> &[usize] {
        &self.output_positions
    }

    /// For each output character, the position of the input it was translated from.
    pub fn input_positions(&self) -> &[usize] {
        &self.input_positions
    }

    /// The cursor position given in the options, mapped to the output.
    pub fn cursor_position(&self) -> Option<usize> {
        self.cursor_position
    }
}

/// Translates text to braille ([`Direction::Forward`]) or braille to text
/// ([`Direction::Backward`]) with a set of compiled tables.
#[derive(Debug)]
pub struct Translator(TranslationPipeline);

impl Translator {
    /// Compile `tables` for translating in `direction`.
    ///
    /// Tables are looked up in the `LOUIS_TABLE_PATH` search path. Use
    /// [`Self::with_search_path`] to supply the directories instead, which a host
    /// application managing its own table locations will want.
    ///
    /// # Errors
    ///
    /// [`Error::Table`] if a table or one it includes cannot be found, read or parsed, and
    /// [`Error::Compile`] if the rules cannot be compiled.
    pub fn new<P: AsRef<Path>>(tables: &[P], direction: Direction) -> Result<Self, Error> {
        Self::compile_tables(
            tables,
            direction,
            &SearchPath::new_or("LOUIS_TABLE_PATH", "."),
        )
    }

    /// Like [`Self::new`], but looking tables up in `search_path` instead of reading the
    /// `LOUIS_TABLE_PATH` environment variable.
    ///
    /// # Errors
    ///
    /// As for [`Self::new`].
    pub fn with_search_path<P: AsRef<Path>>(
        tables: &[P],
        direction: Direction,
        search_path: impl IntoIterator<Item = impl Into<PathBuf>>,
    ) -> Result<Self, Error> {
        let search_path: Vec<PathBuf> = search_path.into_iter().map(Into::into).collect();
        Self::compile_tables(tables, direction, &SearchPath::from(search_path))
    }

    fn compile_tables<P: AsRef<Path>>(
        tables: &[P],
        direction: Direction,
        search_path: &SearchPath,
    ) -> Result<Self, Error> {
        let mut all_rules = Vec::new();

        for table_path in tables {
            let path = table_path.as_ref();
            let rules = parser::table_expanded_in(path, search_path).map_err(Error::Table)?;
            all_rules.extend(rules);
        }

        Ok(Self(TranslationPipeline::compile(&all_rules, direction)?))
    }

    /// Build a translator from raw liblouis table source held in memory.
    ///
    /// This parses only the inline table text. Unlike [`Self::new`], it does
    /// not resolve `include` directives from the filesystem.
    ///
    /// # Errors
    ///
    /// [`Error::Table`] if the source cannot be parsed or contains an `include`, and
    /// [`Error::Compile`] if the rules cannot be compiled.
    pub fn from_table_source(table: &str, direction: Direction) -> Result<Self, Error> {
        let rules = parser::table(table, None).map_err(Error::Table)?;
        if rules
            .iter()
            .any(|rule| matches!(rule.rule, parser::Rule::Include { .. }))
        {
            return Err(Error::Table(vec![TableError::IncludesNotSupportedInMemory]));
        }

        Ok(Self(TranslationPipeline::compile(&rules, direction)?))
    }

    /// Read and write braille in `encoding` rather than as Unicode braille. An encoding
    /// given before is replaced.
    ///
    /// This is what liblouis does with the display table at the start of a table list;
    /// louis-rs takes it explicitly instead.
    pub fn with_braille_encoding(self, encoding: &BrailleEncoding) -> Self {
        let direction = self.0.direction();
        Self(self.0.with_display(encoding.compile(direction)))
    }

    /// Use the translation tables' own display mappings, including single-cell
    /// character definitions. This corresponds to C liblouis without dotsIO
    /// and without a separate display table. The default remains Unicode dots.
    pub fn with_table_braille_encoding(self) -> Self {
        Self(self.0.with_table_display())
    }

    /// The emphasis classes the tables declare with `emphclass`, such as `italic` or
    /// `bold`, in the order they declare them: the classes an [`EmphasisSpan`] can name.
    pub fn emphasis_classes(&self) -> impl Iterator<Item = &str> {
        self.0.emphasis_classes().iter().map(String::as_str)
    }

    /// Translate `input`.
    pub fn translate(&self, input: &str) -> String {
        self.0.translate(input)
    }

    /// Translate `input` with `options`, and say which input became which output.
    pub fn translate_with_options(
        &self,
        input: &str,
        options: &TranslationOptions,
    ) -> TranslationResult {
        let (output, positions, emphasis) = self.0.translate_with_options(input, options);
        let cursor_position = options
            .cursor_position()
            .map(|cursor| positions.cursor(cursor));
        let (output_positions, input_positions) = positions.into_parts();
        TranslationResult {
            output,
            output_positions,
            input_positions,
            cursor_position,
            emphasis,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_base_declaration_also_reserves_its_named_attribute_order() {
        let source = "letter a 1\nbase custom b a\nattribute other a\nnoback context [$w] @6\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate("ab"), "⠁⠠");
    }

    #[test]
    fn numbered_attributes_do_not_shift_the_named_attribute_order() {
        let source =
            "letter a 1\nletter b 12\nattribute 0 b\nattribute first a\nnoback context [$w] @6\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate("ab"), "⠠⠃");
    }

    #[test]
    fn postpunc_scans_the_current_character_for_its_letter_attribute() {
        let source = "letter : 6-123\npunctuation : 25\npostpunc : 25\nalways : 4-25\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate(":"), "⠒");
    }

    #[test]
    fn numeric_mode_follows_selected_rules_and_consumed_separators() {
        let source = "space \\s 0\ndigit 1 1\ndigit 2 12\nnumsign 3456\n\
            punctuation . 256\nalways . 256\ndecpoint . 46\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate(".1.2"), "⠲⠼⠁⠲⠼⠃");
        let source = "space \\s 0\ndigit 1 1\ndigit 2 12\nnumsign 3456\npunctuation . 256\nnumericmodechars .\n\
            noback context [\"1\"$s] @1-3456\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate("1 2"), "⠼⠁⠼⠃");
    }

    #[test]
    fn a_pass_literal_chain_precedes_a_longer_attribute_test() {
        let source = "letter a 1\nletter b 12\nletter c 14\n\
            noback pass2 #1=0[@1] @6\nnoback pass2 [$l]@12-14 @5\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate("abc"), "⠠⠃⠉");
    }

    #[test]
    fn backward_negated_lookbehind_can_leave_replacement_before_the_cursor() {
        let source = "space \\s 0\nlowercase a 1\nbase uppercase A a\ncapsletter 6\nbegcapsword 69-6\n\
            nofor pass4 _!$sp[@6@6] @69-6#1=1\n";
        let translator = Translator::from_table_source(source, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠀⠠⠠⠁⠁"), " AA");
        assert_eq!(translator.translate("⠠⠠⠁⠁"), "AA");
        assert_eq!(translator.translate("⠁⠠⠠⠁⠁"), "aAA");
    }

    #[test]
    fn a_backward_copy_maps_the_input_after_its_literal_prefix() {
        let source =
            "letter o 135\nletter b 12\nletter a 1\nletter r 1235\nnofor correct `[$a] \"f\"*\n";
        let translator = Translator::from_table_source(source, Direction::Backward).unwrap();
        let result = translator.translate_with_options("⠕⠕⠃⠁⠗", &TranslationOptions::default());
        assert_eq!(result.output(), "foobar");
        assert_eq!(result.output_positions(), &[1, 2, 3, 4, 5]);
        assert_eq!(result.input_positions(), &[0, 0, 1, 2, 3, 4]);
    }

    #[test]
    fn a_base_link_does_not_add_uppercase_to_an_explicit_letter_definition() {
        let source =
            "lowercase a 1\nletter A 2\nbase uppercase A a\ncapsletter 6\nnoback context [$U] @3\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate("A"), "⠂");
    }

    #[test]
    fn undefined_reorders_later_backward_definitions_without_producing_text() {
        for (source, expected) in [
            ("space \\x007f 0\nspace \\s 0\n", "\u{7f}"),
            ("space \\x007f 0\nundefined 0\nspace \\s 0\n", " "),
            (
                "space \\x007f 0\nundefined 0\nspace \\s 0\nspace \\t 0\n",
                " ",
            ),
            ("space \\x007f 0\nspace \\s 0\nundefined 0\n", "\u{7f}"),
        ] {
            let translator = Translator::from_table_source(source, Direction::Backward).unwrap();
            assert_eq!(translator.translate("⠀"), expected, "{source}");
        }
    }

    #[test]
    fn grouping_definitions_preserve_direction_prefixes() {
        for prefix in ["", "noback", "nofor"] {
            let source = format!("{prefix} grouping parens () 1,2\n");
            let forward = Translator::from_table_source(&source, Direction::Forward).unwrap();
            let backward = Translator::from_table_source(&source, Direction::Backward).unwrap();
            assert_eq!(
                forward.translate("()"),
                if prefix == "nofor" {
                    "⠄⡳⠭⠴⠴⠆⠦⠄⠄⡳⠭⠴⠴⠆⠔⠄"
                } else {
                    "⠁⠂"
                }
            );
            assert_eq!(
                backward.translate("⠁⠂"),
                if prefix == "noback" { "\\1/\\2/" } else { "()" }
            );
        }
    }

    #[test]
    fn nocont_runs_only_when_its_trigger_survives_rule_selection() {
        let source = "space \\s 0\nletter a 1\nletter b 12\nletter e 15\nletter x 1346\n\
            nocross always ab 6\nbegword ex 5\nnocont x\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate("exa abx xab"), "⠐⠁⠀⠁⠃⠭⠀⠭⠁⠃");
    }

    #[test]
    fn no_translate_uses_the_first_single_cell_definition_without_comp6() {
        let source = "space \\s 0\nletter a 1-1\nletter a 1\nletter a 2\nletter b 12\nletter c 14\ncomp6 a 2\nalways abc 123456\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        let emphasis = [EmphasisSpan::new(EmphasisSpan::NO_TRANSLATE, 4..7)]
            .into_iter()
            .collect();
        let options = TranslationOptions::default().with_emphasis(emphasis);
        let result = translator.translate_with_options("abc abc abc", &options);
        assert_eq!(result.output(), "⠿⠀⠁⠃⠉⠀⠿");
    }

    #[test]
    fn a_number_terminator_beats_its_letter_definition_after_a_number() {
        let source = "lowercase f 124\nlowercase h 125\nlowercase ' 6\nlitdigit 8 125\nnumsign 3456\nnonumsign 6\n";
        let translator = Translator::from_table_source(source, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠼⠓⠠⠋"), "8f");
        assert_eq!(translator.translate("⠓⠠⠋"), "h'f");
    }

    #[test]
    fn zero_width_context_repeats_capitals_before_the_same_character() {
        let source =
            "lowercase a 1\nbase uppercase A a\ncapsletter 46\nnoback context `[]$U~ @ad\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate("A"), "⠨⠀⠨⠁");
        let translator = Translator::from_table_source(
            &format!("{source}noback pass2 @46-ad-46 @45\n"),
            Direction::Forward,
        )
        .unwrap();
        assert_eq!(translator.translate("A"), "⠘⠁");
    }

    #[test]
    fn backward_context_copy_translates_cells_without_applying_contractions() {
        let source =
            "letter a 1\nletter b 12\nletter c 14\nnofor context [@1-12] *\nword abc 1-12\n";
        let translator = Translator::from_table_source(source, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠁⠃"), "ab");
    }

    #[test]
    fn table_encoding_uses_single_cell_definitions_and_first_display_rules() {
        let source = "noback display x 1\nletter a 1\nletter b 12\nletter c 1-12\n";
        let forward = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(forward.translate("abc"), "⠁⠃⠁⠃");
        let forward = forward.with_table_braille_encoding();
        let result = forward.translate_with_options("abc", &TranslationOptions::default());
        assert_eq!(result.output(), "xbxb");
        assert_eq!(result.output_positions(), &[0, 1, 2]);
        assert_eq!(result.input_positions(), &[0, 1, 2, 2]);
        let backward = Translator::from_table_source(source, Direction::Backward)
            .unwrap()
            .with_table_braille_encoding();
        assert_eq!(backward.translate("xb"), "c");
    }

    #[test]
    fn ordered_attributes_keep_first_declaration_order_in_both_directions() {
        let source = "letter a 1\nletter b 12\nletter c 14\nletter d 145\n\
            attribute first a\nattribute second b\nattribute first c\nattribute third c\nattribute fourth d\n\
            noback context [$w] @6\nnoback context [$x] @5\nnoback context [$y] @4\nnoback context [$z] @3\n\
            nofor context [$w] \"w\"\nnofor context [$x] \"x\"\nnofor context [$y] \"y\"\nnofor context [$z] \"z\"\n";
        let forward = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(forward.translate("abcd"), "⠠⠐⠠⠄");
        // Unindexed contexts run after the ordinary first cell. `c` belongs
        // to first and third: the earlier matching rule wins.
        let backward = Translator::from_table_source(source, Direction::Backward).unwrap();
        assert_eq!(backward.translate("⠁⠃⠉⠙"), "axcz");
    }

    #[test]
    fn backward_word_emphasis_includes_its_terminating_space() {
        let source = "emphclass italic\nbegemphword italic 46-2\nspace \\s 0\nletter a 1\n";
        let translator = Translator::from_table_source(source, Direction::Backward).unwrap();
        let translated = translator.translate_with_options("⠨⠂⠁⠀⠁", &TranslationOptions::default());
        assert_eq!(translated.output(), "a a");
        let expected: Emphasis = [EmphasisSpan::new("italic", 0..2)].into_iter().collect();
        assert_eq!(translated.emphasis(), Some(&expected));
    }

    #[test]
    fn backward_negated_attributes_keep_c_progress_and_boundaries() {
        // Observed with C lou_backTranslate, dotsIO, including empty input,
        // positive prefixes shorter than the minimum and the final post-rule.
        let inputs = ["", "⠁", "⠤", "⠁⠤", "⠁⠁", "⠁⠁⠤", "⠤⠁"];
        for (quantifier, expected) in [
            ("", ["", "ax", "-x", "ax-x", "aax", "aax-x", "-ax"]),
            ("2", ["", "ax", "-x", "ax-x", "ax", "ax-x", "-x"]),
            ("1-3", ["", "ax", "-x", "ax-x", "aax", "aax-x", "-ax"]),
            (".", ["", "ax", "-x", "ax-x", "aax", "aax-x", "-ax"]),
        ] {
            for class in ["%onlya", "$l"] {
                let source = format!(
                    "space \\s 0\nletter a 1\npunctuation - 36\nattribute onlya a\nnofor context [!{class}{quantifier}] \"x\"\n"
                );
                let translator =
                    Translator::from_table_source(&source, Direction::Backward).unwrap();
                for (input, expected) in inputs.iter().zip(expected) {
                    assert_eq!(
                        translator.translate(input),
                        expected,
                        "{class}{quantifier}: {input}"
                    );
                }
            }
        }
    }

    #[test]
    fn a_backward_negated_mode_reset_leaves_the_cell_for_normal_translation() {
        let source = "letter a 1\npunctuation - 36\nattribute onlya a\nnofor context [@6] #1=1\nnofor context #1=1[!%onlya] *#1=0\n";
        let translator = Translator::from_table_source(source, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠠⠤⠁"), "-a");
        assert_eq!(translator.translate("⠠⠁⠤"), "a-");
    }

    #[test]
    fn a_context_in_the_literal_rule_chain_precedes_a_variable_only_context() {
        // th-g0: a consuming context keeps the ellipsis mode alive. The
        // variable-only reset is considered only when no literal context wins.
        let source = "punctuation . 256\nnoback context \"...\" @6-6-6#1=1\nnoback context #1=1\".\" @6\nnoback context #1=1 #1=0\n";
        let translator = Translator::from_table_source(source, Direction::Forward).unwrap();
        assert_eq!(translator.translate(".........."), "⠠⠠⠠⠠⠠⠠⠠⠠⠠⠠");
    }

    #[test]
    fn a_match_with_a_leading_hyphen_requires_the_rest_of_its_context() {
        let definitions =
            "lowercase a 1\nlowercase b 12\nlowercase c 14\nlowercase x 1346\npunctuation - 36\n";
        let after = Translator::from_table_source(
            &format!("{definitions}noback match - a -bc 123456\n"),
            Direction::Forward,
        )
        .unwrap();
        assert_eq!(after.translate("abc"), "⠁⠃⠉");
        assert_eq!(after.translate("ax"), "⠁⠭");
        assert_eq!(after.translate("a-bc"), "⠿⠤⠃⠉");
        let before = Translator::from_table_source(
            &format!("{definitions}noback match -bc a - 123456\n"),
            Direction::Forward,
        )
        .unwrap();
        assert_eq!(before.translate("bca"), "⠃⠉⠁");
        assert_eq!(before.translate("-bca"), "⠤⠃⠉⠿");
    }

    #[test]
    fn zero_width_context_rules_do_not_chain_at_one_position() {
        // liblouis's posIncremented gates all context rules after a
        // zero-width action, not just another application of the same rule.
        let table = "lowercase a 1\nnoback context []\"a\" @6\nnoback context []\"a\" @4\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        let result = forward
            .translate_with_options("aa", &TranslationOptions::default().with_cursor_position(1));
        assert_eq!(result.output(), "⠠⠁⠠⠁");
        assert_eq!(result.output_positions(), [0, 2]);
        assert_eq!(result.input_positions(), [0, 0, 1, 1]);
        assert_eq!(result.cursor_position(), Some(2));
    }

    #[test]
    fn a_zero_width_context_effect_does_not_enable_another_context_at_the_same_position() {
        let table =
            "lowercase a 1\nnoback context #1=0[]\"a\" #1=1\nnoback context #1=1[]\"a\" @6\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("aa"), "⠁⠠⠁");
    }

    #[test]
    fn a_zero_width_pass_rule_does_not_enable_another_pass_at_the_same_position() {
        let table = "lowercase a 1\nnoback pass2 []@1 @6\nnoback pass2 []@1 @4\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("aa"), "⠠⠁⠠⠁");
    }

    // a translator is meant to be shared between threads
    #[test]
    fn translator_is_send_and_sync() {
        fn assert_send_sync<T: Send + Sync>() {}
        assert_send_sync::<Translator>();
    }

    #[test]
    fn translator_from_table_source() {
        let table = "space \\s 0\nletter a 1\nletter b 12\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(translator.translate("ab"), "⠁⠃");
    }

    #[test]
    fn back_translation_returns_the_emphasis() {
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nemphclass italic\n\
                     emphletter italic 46-23\nbegemphword italic 46-2\nendemphword italic 46-3\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        let emphasis = |braille| {
            translator
                .translate_with_options(braille, &TranslationOptions::default())
                .emphasis()
                .unwrap()
                .clone()
        };
        // a letter, then a word up to its end indicator
        assert_eq!(
            emphasis("⠨⠆⠁⠃").spans(),
            [EmphasisSpan::new("italic", 0..1)]
        );
        assert_eq!(
            emphasis("⠃⠀⠨⠂⠁⠃⠨⠄⠁").spans(),
            [EmphasisSpan::new("italic", 2..4)]
        );
        // C includes the terminating space in a word without an end indicator.
        assert_eq!(
            emphasis("⠨⠂⠁⠃⠀⠁").spans(),
            [EmphasisSpan::new("italic", 0..3)]
        );
        // forward, the emphasis comes with the input
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert!(
            forward
                .translate_with_options("ab", &TranslationOptions::default())
                .emphasis()
                .is_none()
        );
    }

    #[test]
    fn an_undefined_base_character_does_not_prevent_table_compilation() {
        let translator =
            Translator::from_table_source("base uppercase A a", Direction::Forward).unwrap();
        assert_eq!(translator.translate("Aa"), "⠄⡳⠭⠴⠴⠲⠂⠄⠄⡳⠭⠴⠴⠖⠂⠄");
        // defined forward only: backward there is nothing to derive, which is fine
        let table = "noback lowercase a 1\nbase uppercase A a\n";
        for direction in [Direction::Forward, Direction::Backward] {
            assert!(Translator::from_table_source(table, direction).is_ok());
        }
    }

    const ABCX: &str = "letter a 1\nletter b 12\nletter c 14\nletter x 1346\n";

    #[test]
    fn a_test_naming_no_class_or_swap_is_a_table_error() {
        let table = format!("{ABCX}noback correct \"a\"[%typo]\"c\" \"b\"\n");
        let error = Translator::from_table_source(&table, Direction::Forward).unwrap_err();
        let Error::Compile(error) = error else {
            panic!("expected a compile error, got {error:?}");
        };
        assert_eq!(
            error.to_string(),
            "line 5: typo is neither a class nor a swap"
        );
    }

    #[test]
    fn a_test_naming_a_swap_matches_what_it_maps_from() {
        let table = format!("{ABCX}swapcd sw x 12\nnoback correct \"a\"[%sw]\"c\" \"b\"\n");
        let translator = Translator::from_table_source(&table, Direction::Forward).unwrap();
        assert_eq!(translator.translate("axc"), "⠁⠃⠉");
    }

    #[test]
    fn the_class_rule_defines_a_class_like_attribute() {
        let table = format!("{ABCX}class foo x\nnoback correct \"a\"[%foo]\"c\" \"b\"\n");
        let translator = Translator::from_table_source(&table, Direction::Forward).unwrap();
        assert_eq!(translator.translate("axc"), "⠁⠃⠉");
    }

    #[test]
    fn a_braille_encoding_writes_the_cells_both_ways() {
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\n";
        let encoding = BrailleEncoding::from_table_source("display a 1\ndisplay b 12\n").unwrap();
        let forward = Translator::from_table_source(table, Direction::Forward)
            .unwrap()
            .with_braille_encoding(&encoding);
        assert_eq!(forward.translate("ab ba"), "ab⠀ba");
        let backward = Translator::from_table_source(table, Direction::Backward)
            .unwrap()
            .with_braille_encoding(&encoding);
        assert_eq!(backward.translate("ab⠀ba"), "ab ba");
        // a second encoding replaces the first, in either direction
        let other = BrailleEncoding::from_table_source("display x 1\ndisplay y 12\n").unwrap();
        assert_eq!(forward.with_braille_encoding(&other).translate("ab"), "xy");
        assert_eq!(backward.with_braille_encoding(&other).translate("xy"), "ab");
        // and without one, Unicode braille
        let plain = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(plain.translate("ab"), "⠁⠃");
    }

    #[test]
    fn unicode_braille_has_no_virtual_dots() {
        // ru-litbrl.ctb: Cyrillic а is ⠁ with a virtual dot 9, which its display table shows
        let table = "space \\s 0\nlowercase a 19\nlowercase b 12\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("ab ba"), "⠁⠃⠀⠃⠁");
        let result = forward.translate_with_options("ab", &TranslationOptions::default());
        assert_eq!(result.output(), "⠁⠃");
        assert_eq!(result.output_positions(), [0, 1]);
        // a braille encoding still gets the virtual dot
        let encoding = BrailleEncoding::from_table_source("display x 19\ndisplay y 1\n").unwrap();
        assert_eq!(
            forward.with_braille_encoding(&encoding).translate("aa"),
            "xx"
        );
        // and without a rule for it, shows the cell without it
        let encoding = BrailleEncoding::from_table_source("display y 1\n").unwrap();
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(
            forward.with_braille_encoding(&encoding).translate("aa"),
            "yy"
        );
    }

    #[test]
    fn a_contraction_does_not_cross_where_emphasis_ends() {
        // en-ueb-g2's "word" with only "wo" in italics: spelled out, so that the
        // emphasis can end after "wo" (#69)
        let table = "emphclass italic\nbegemphword italic 46-2\nendemphword italic 46-3\n\
                     lowercase w 2456\nlowercase o 135\nlowercase r 1235\nlowercase d 145\n\
                     always word 45-2456\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("word"), "⠘⠺");
        let italic: Emphasis = [EmphasisSpan::new("italic", 0..2)].into_iter().collect();
        let options = TranslationOptions::default().with_emphasis(italic);
        assert_eq!(
            forward.translate_with_options("word", &options).output(),
            "⠨⠂⠺⠕⠨⠄⠗⠙"
        );
    }

    #[test]
    fn empmatchafter_keeps_a_rule_from_an_emphasis_change_after_it() {
        // en-ueb-g2's "ff" groupsign, not used right before an indicator (#82)
        let table = "emphclass italic\nbegemphword italic 46-2\nendemphword italic 46-3\n\
                     lowercase a 1\nlowercase b 12\nlowercase f 124\n\
                     empmatchafter match %a ff %a 235\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("affb"), "⠁⠖⠃");
        let italic: Emphasis = [EmphasisSpan::new("italic", 3..4)].into_iter().collect();
        let options = TranslationOptions::default().with_emphasis(italic);
        assert_eq!(
            forward.translate_with_options("affb", &options).output(),
            "⠁⠋⠋⠨⠂⠃"
        );
    }

    #[test]
    fn a_rule_does_not_take_a_change_of_case_after_its_second_letter() {
        // "NorthEast" isn't contracted as "northeast"; "Man" still contracts
        let table = "lowercase m 134\nlowercase a 1\nlowercase n 1345\n\
                     base uppercase M m\nbase uppercase A a\nbase uppercase N n\n\
                     always man 2345\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("man"), "⠞");
        assert_eq!(forward.translate("Man"), "⠞");
        assert_eq!(forward.translate("mAn"), "⠍⠁⠝");
        assert_eq!(forward.translate("maN"), "⠍⠁⠝");
    }

    #[test]
    fn a_capitals_passage_ends_after_the_last_symbols_sequence() {
        // UEB 8.5.3: "CAUTION: WET PAINT!" ends in ⠏⠁⠔⠞⠖⠠⠄, the terminator after the "!"
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\n\
                     base uppercase A a\nbase uppercase B b\npunctuation ! 235\n\
                     capsletter 6\nbegcapsword 6-6\nendcapsword 6-3\n\
                     begcapsphrase 6-6-6\nendcapsphrase after 6-3\nlencapsphrase 3\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("AB AB AB!"), "⠠⠠⠠⠁⠃⠀⠁⠃⠀⠁⠃⠖⠠⠄");
    }

    /// UEB-like italic and underline emphasis and capitals, for the nesting tests
    const NESTING_TABLE: &str = "space \\s 0\nlowercase a 1\nlowercase b 12\n\
        base uppercase A a\nbase uppercase B b\n\
        emphclass italic\nemphclass underline\n\
        begemphword italic 46-2\nendemphword italic 46-3\nlenemphphrase italic 3\n\
        begemphphrase italic 46-2356\nendemphphrase italic after 46-3\n\
        begemphword underline 456-2\nendemphword underline 456-3\n\
        capsletter 6\nbegcapsword 6-6\nendcapsword 6-3\n\
        begcapsphrase 6-6-6\nendcapsphrase after 6-3\nlencapsphrase 3\n";

    fn with_emphasis(spans: &[(&str, std::ops::Range<usize>)]) -> TranslationOptions {
        let emphasis: Emphasis = spans
            .iter()
            .map(|(class, range)| EmphasisSpan::new(*class, range.clone()))
            .collect();
        TranslationOptions::default().with_emphasis(emphasis)
    }

    #[test]
    fn emphasis_classes_that_open_together_nest() {
        // the same run: the later-declared class opens first, outermost (UEB 8.6.2)
        let forward = Translator::from_table_source(NESTING_TABLE, Direction::Forward).unwrap();
        let options = with_emphasis(&[("italic", 0..2), ("underline", 0..2)]);
        assert_eq!(
            forward.translate_with_options("ab", &options).output(),
            "⠸⠂⠨⠂⠁⠃"
        );
    }

    #[test]
    fn capitals_close_before_the_emphasis_around_them() {
        // "ROMEO AND JULIET" in italics: ⠨⠶⠠⠠⠠ … ⠠⠄⠨⠄ (UEB 8.6.2)
        let forward = Translator::from_table_source(NESTING_TABLE, Direction::Forward).unwrap();
        let options = with_emphasis(&[("italic", 0..8)]);
        assert_eq!(
            forward
                .translate_with_options("AB AB AB", &options)
                .output(),
            "⠨⠶⠠⠠⠠⠁⠃⠀⠁⠃⠀⠁⠃⠠⠄⠨⠄"
        );
    }

    #[test]
    fn an_unemphasized_space_does_not_end_emphasis() {
        let forward = Translator::from_table_source(NESTING_TABLE, Direction::Forward).unwrap();
        let options = with_emphasis(&[("italic", 0..2), ("italic", 3..8)]);
        assert_eq!(
            forward
                .translate_with_options("ab ab ab", &options)
                .output(),
            "⠨⠶⠁⠃⠀⠁⠃⠀⠁⠃⠨⠄"
        );
    }

    #[test]
    fn a_translator_lists_its_emphasis_classes() {
        let table = "emphclass italic\nemphclass bold\nemphclass italic\nletter a 1\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(
            translator.emphasis_classes().collect::<Vec<_>>(),
            ["italic", "bold"]
        );
    }

    #[test]
    fn partial_input_has_no_word_end() {
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase y 13456\n\
                     word about 1-12\njoinword by 356\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        let partial = TranslationOptions::default()
            .with_modes([TranslationMode::PartialTrans].into_iter().collect());
        let translate = |braille, options: &TranslationOptions| {
            translator
                .translate_with_options(braille, options)
                .output()
                .to_string()
        };
        // the input could still become a longer word, so `word about` doesn't apply
        assert_eq!(translate("⠁⠃", &TranslationOptions::default()), "about");
        assert_eq!(translate("⠁⠃", &partial), "ab");
        // a `joinword` applies, and puts its space back only once a word follows
        assert_eq!(translate("⠴", &partial), "by");
        assert_eq!(translate("⠴⠁", &partial), "by a");
    }

    #[test]
    fn a_definition_after_a_base_rule_gives_the_dots() {
        // nl-NL-g0.utb: a capital is its letter with a virtual dot, after a shared
        // `base uppercase`; the `base` rule still makes it a capital
        let table = "space \\s 0\nlowercase a 1\nlowercase v 1236\ncapsletter 46\n\
                     base uppercase V v\nnoback letter V 12367\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(translator.translate("Va"), "⠨⡧⠁");
    }

    #[test]
    fn no_contractions_spells_everything_out() {
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase c 14\n\
                     word ab 1246\nalways bc 123456\nmatch - ca - 25\n";
        let no_contractions = TranslationOptions::default()
            .with_modes([TranslationMode::NoContractions].into_iter().collect());
        let translate = |direction, input, options: &TranslationOptions| {
            Translator::from_table_source(table, direction)
                .unwrap()
                .translate_with_options(input, options)
                .output()
                .to_string()
        };
        let forward =
            |options: &TranslationOptions| translate(Direction::Forward, "ab bc ca", options);
        assert_eq!(forward(&TranslationOptions::default()), "⠫⠀⠿⠀⠒");
        // no `word`, `always` or `match` contraction
        assert_eq!(forward(&no_contractions), "⠁⠃⠀⠃⠉⠀⠉⠁");
        // liblouis ignores it backward
        assert_eq!(translate(Direction::Backward, "⠫", &no_contractions), "ab");
    }

    #[test]
    fn the_word_at_the_cursor_is_computer_braille() {
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase c 14\n\
                     always abc 123456\ncomp6 a 2\ncomp6 b 23\ncomp6 c 25\n\
                     begcomp 456-346\nendcomp 456-156\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        let translate = |mode, cursor| {
            let options = TranslationOptions::default()
                .with_modes([mode].into_iter().collect())
                .with_cursor_position(cursor);
            translator
                .translate_with_options("abc abc abc", &options)
                .output()
                .to_string()
        };
        // the whole word at the cursor, without begcomp and endcomp
        assert_eq!(translate(TranslationMode::CompbrlAtCursor, 5), "⠿⠀⠂⠆⠒⠀⠿");
        // only up to the cursor
        assert_eq!(translate(TranslationMode::CompbrlLeftCursor, 6), "⠿⠀⠂⠆⠉⠀⠿");
        // without the mode, the cursor changes nothing
        assert_eq!(translate(TranslationMode::NoUndefined, 5), "⠿⠀⠿⠀⠿");
    }

    #[test]
    fn a_table_error_says_what_and_where() {
        let error =
            Translator::from_table_source("letter a 1\nfoo b 2\nbar c 3\n", Direction::Forward)
                .unwrap_err();
        assert_eq!(
            error.to_string(),
            "line 2: opcode expected, got Some(\"foo\") (and 1 more)"
        );
    }

    #[test]
    fn translator_from_table_source_rejects_include() {
        let error =
            Translator::from_table_source("include en-us-g1.ctb", Direction::Forward).unwrap_err();
        match error {
            Error::Table(errors) => {
                assert!(matches!(
                    errors.as_slice(),
                    [TableError::IncludesNotSupportedInMemory]
                ));
            }
            other => panic!("unexpected error: {other:?}"),
        }
    }

    const NUMBER_TABLE: &str = "space \\s 0\nletter a 1\ndigit 4 145\ndigit 2 12\nnumsign 3456\n";

    const CAPS_WORD_TABLE: &str = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase c 14\nlowercase i 24\nlowercase m 134\nlowercase n 1345\nlowercase r 1235\nlowercase s 234\nlowercase t 2345\nbase uppercase A a\nbase uppercase B b\nbase uppercase C c\nbase uppercase I i\nbase uppercase M m\nbase uppercase N n\nbase uppercase R r\nbase uppercase S s\nbase uppercase T t\npunctuation ; 23\npunctuation - 36\npunctuation ' 3\nletsign 56\nbegcapsword 6-6\nendcapsword 56\nmidword bb 23\nalways 's 3-234\n";

    #[test]
    fn a_contraction_gets_its_letter_sign_only_where_it_applies() {
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase s 234\nbase uppercase A a\nletsign 56\ncapsletter 6\nword as 1356\ncontraction as\ncontraction ab\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        // the earlier `word as` applies, so no letter sign
        assert_eq!(translator.translate("as"), "⠵");
        // the contraction applies, its letter sign before the capital
        assert_eq!(translator.translate("ab"), "⠰⠁⠃");
        assert_eq!(translator.translate("Ab"), "⠰⠠⠁⠃");
    }

    #[test]
    fn a_capitalized_word_goes_on_while_letters_are_written() {
        let translator =
            Translator::from_table_source(CAPS_WORD_TABLE, Direction::Backward).unwrap();
        // whatever rule writes them: ⠆ is the semicolon and the contraction "bb"
        assert_eq!(translator.translate("⠠⠠⠗⠁⠆⠊⠞"), "RABBIT");
        // a hyphen after a letter ends the word, but not one before the first letter
        assert_eq!(translator.translate("⠠⠠⠁⠃⠤⠍⠁⠝"), "AB-man");
        assert_eq!(translator.translate("⠠⠠⠤⠍⠁⠝"), "-MAN");
        // it can end partway through what a rule writes
        assert_eq!(translator.translate("⠠⠠⠍⠁⠝⠄⠎"), "MAN's");
        // after a letter, ⠰ is `endcapsword`, not `letsign`
        assert_eq!(translator.translate("⠠⠠⠁⠃⠰⠉"), "ABc");
    }

    #[test]
    fn a_rule_after_one_of_two_classes_applies_after_either() {
        // French `after conabr after bvoy endword ent 126`
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase c 14\nlowercase x 1346\nattribute one a\nattribute two b\nafter one after two always yy 1346\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠁⠭⠀⠃⠭⠀⠉⠭"), "ayy byy cx");
    }

    #[test]
    fn a_class_cell_defined_only_forward_counts_backward() {
        // French `nofor before bvoyyy always ss 2346`, whose class lists braille cells that
        // braille-patterns.cti defines with `noback sign`. Without the rule, ⠮ is the letter è.
        let table = "lowercase a 1\nlowercase è 2346\nnoback sign ⠩ 146\nattribute bvoy a⠩\n\
                     always ait 146\nnofor before bvoy always ss 2346\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠁⠮⠩"), "assait");
    }

    #[test]
    fn digits_after_a_number_sign_are_not_read_as_a_contraction() {
        let table = "space \\s 0\nletter a 1\nletter b 12\nlitdigit 1 1\nlitdigit 2 12\nnumsign 3456\nword about 1-12\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠼⠁⠃⠀⠁⠃"), "12 about");
    }

    #[test]
    fn positions_with_number_sign() {
        let translator = Translator::from_table_source(NUMBER_TABLE, Direction::Forward).unwrap();
        let result = translator.translate_with_options(
            "a 42",
            &TranslationOptions::default().with_cursor_position(2),
        );
        assert_eq!(result.output(), "⠁⠀⠼⠙⠃");
        assert_eq!(result.output_positions(), [0, 1, 2, 4]);
        assert_eq!(result.input_positions(), [0, 1, 2, 2, 3]);
        assert_eq!(result.cursor_position(), Some(2));
    }

    #[test]
    fn cursor_past_the_end_maps_to_the_output_length() {
        let translator = Translator::from_table_source(NUMBER_TABLE, Direction::Forward).unwrap();
        let result = translator.translate_with_options(
            "a 42",
            &TranslationOptions::default().with_cursor_position(4),
        );
        assert_eq!(result.cursor_position(), Some(5));
    }

    #[test]
    fn positions_without_cursor() {
        let translator = Translator::from_table_source(NUMBER_TABLE, Direction::Forward).unwrap();
        let result = translator.translate_with_options("a 42", &TranslationOptions::default());
        assert_eq!(result.output(), translator.translate("a 42"));
        assert_eq!(result.cursor_position(), None);
    }

    #[test]
    fn positions_with_capital_sign() {
        let table = "lowercase h 125\nlowercase i 24\nbase uppercase H h\ncapsletter 6\n";
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        let result = forward
            .translate_with_options("Hi", &TranslationOptions::default().with_cursor_position(0));
        assert_eq!(result.output(), "⠠⠓⠊");
        assert_eq!(result.output_positions(), [0, 2]);
        assert_eq!(result.input_positions(), [0, 0, 1]);
        assert_eq!(result.cursor_position(), Some(0));

        let backward = Translator::from_table_source(table, Direction::Backward).unwrap();
        let result = backward.translate_with_options("⠠⠓⠊", &TranslationOptions::default());
        assert_eq!(result.output(), "Hi");
        assert_eq!(result.output_positions(), [0, 0, 1]);
        // backward, a consumed cell is claimed by the character that follows it, so the "H"
        // covers the capital sign as well ("prepend to next", as liblouis calls it)
        assert_eq!(result.input_positions(), [0, 2]);
    }

    #[test]
    fn positions_with_correction_insertion() {
        let table = "letter f 124\nletter o 135\nletter b 12\nletter a 1\nletter r 1235\npunctuation , 6\npunctuation - 36\nnoback correct \"f,\"[]\"o\" \"-\"\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        let result = translator.translate_with_options("f,oobar", &TranslationOptions::default());
        assert_eq!(result.output(), "⠋⠠⠤⠕⠕⠃⠁⠗");
        assert_eq!(result.output_positions(), [0, 1, 2, 4, 5, 6, 7]);
        assert_eq!(result.input_positions(), [0, 1, 2, 2, 3, 4, 5, 6]);
    }

    #[test]
    fn positions_with_pass2_deletion() {
        let table = "letter f 124\nletter o 135\nletter x 1346\nnoback pass2 @1346 ?\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        let result = translator.translate_with_options("xfoo", &TranslationOptions::default());
        assert_eq!(result.output(), "⠋⠕⠕");
        assert_eq!(result.output_positions(), [0, 0, 1, 2]);
        assert_eq!(result.input_positions(), [1, 2, 3]);
    }

    #[test]
    fn the_undefined_rule_is_only_for_forward_translation() {
        let table = "undefined 0\nspace \\s 0\nlowercase a 1\n";
        let backward = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(backward.translate("⢀"), "\\8/");
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(forward.translate("b"), "⠀");
    }

    #[test]
    fn a_blank_cell_ends_a_number_although_the_no_break_space_continues_one() {
        // Swedish has `midendnumericmodechars \x00a0`, but its blank cell comes back as the
        // space, defined first, so "⠼⠁⠀⠃" is "1 b", not "1 2"
        let table = "space \\s 0\nspace \\x00a0 0\nlowercase b 12\nlitdigit 1 1\n\
                     litdigit 2 12\nnumsign 3456\nmidendnumericmodechars \\x00a0\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠼⠁⠀⠃"), "1 b");
    }

    #[test]
    fn a_joinword_joins_whatever_follows_but_a_space() {
        // en-us-g2 `joinword to 235` before `begword com 36`, whose cell is also the hyphen,
        // so "⠖⠤⠁" is "to coma", not "!coma"
        let table = "space \\s 0\nhyphen - 36\npunctuation ! 235\nlowercase a 1\n\
                     begword com 36\njoinword to 235\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠖⠤⠁"), "to coma");
        assert_eq!(translator.translate("⠖⠀⠁"), "! a");
    }

    #[test]
    fn a_joinnum_ranks_without_the_space_it_puts_back() {
        // no-no-g2 `joinnum § 346` and `word et 346`: "et" writes more characters than "§",
        // so "⠬⠂" is "et,", not "§ ,"
        let table = "space \\s 0\npunctuation , 2\nlowercase e 15\nlowercase t 2345\n\
                     sign § 346\njoinnum § 346\nword et 346\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠬⠂"), "et,");
    }

    #[test]
    fn a_cell_of_a_longer_letter_rule_is_no_letter_before_a_numsign() {
        // en-us-g2: ⠼ is also `midendword ble`, and ⠶ is part of `always bedragg`. At the
        // start of a word ⠶ is "(", so "⠶⠼⠁" is "(1"; after a letter `midword gg` makes it
        // "gg", and ⠼ is "ble"
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase g 1245\n\
                     punctuation ( 2356\nlitdigit 1 1\nnumsign 3456\nmidendword ble 3456\n\
                     midword gg 2356\nalways bagg 12-1-2356\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠶⠼⠁"), "(1");
        assert_eq!(translator.translate("⠁⠶⠼⠁"), "aggblea");
    }

    #[test]
    fn a_numsign_after_a_sign_starting_with_the_numsign_starts_a_number() {
        // Portuguese `sign # 3456-13` and `midendword ão 3456`: in "⠼⠅⠼⠃" the ⠅ ends the
        // "#", not a word, so the second ⠼ is a numsign, not "ão" after a letter
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase k 13\n\
                     lowercase o 135\nsign # 3456-13\nlitdigit 2 12\nnumsign 3456\n\
                     midendword ao 3456\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠼⠅⠼⠃"), "#2");
        assert_eq!(translator.translate("⠁⠼"), "aao");
    }

    #[test]
    fn a_character_the_table_does_not_define_counts_as_a_space() {
        // Swedish `always ◌̹ 6-135` writes characters no rule defines, which liblouis takes
        // for spaces, so `word man 134` applies after it
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase m 134\n\
                     lowercase n 1345\nlowercase o 135\nlowercase t 2345\nlowercase u 136\n\
                     always ~ 6-135\nword man 134\nword but 12\n";
        let backward = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(backward.translate("⠠⠕⠍⠀"), "~man ");
        // forward the same before a rule: "but" before "✔" is the word
        let forward = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert!(forward.translate("but✔").starts_with("⠃⠄"));
    }

    #[test]
    fn computer_braille_indicators_are_read_back_as_indicators() {
        // en-us-g1.ctb's EBAE indicators, whose cells are also "_+" and "_wh"
        let table = "space \\s 0\nlowercase a 1\nlowercase h 125\nlowercase w 2456\n\
                     sign _ 456\nmath + 346\nalways wh 156\n\
                     begcomp 456-346\nendcomp 456-156\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠸⠬⠺⠁⠸⠱"), "wa");
        // the cells on their own are still the characters
        assert_eq!(translator.translate("⠸⠀⠬"), "_ +");
    }

    #[test]
    fn a_whole_word_rule_applies_after_punctuation_in_a_braille_word() {
        // hu-hu-g2 `joinword a 2` after `punctuation , 2`
        let table = "space \\s 0\nlowercase a 1\nlowercase b 12\nlowercase k 13\n\
                     punctuation , 2\njoinword a 2\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠃⠂⠂⠅"), "b,a k");
        // fr-bfu-g2: after a letter ⠰ is `midword or`, not the letter sign, so the word
        // rule after the apostrophe still applies
        let table = "space \\s 0\nlowercase i 24\nlowercase l 123\nlowercase s 234\n\
                     punctuation ' 3\nletsign 56\nmidword or 56\nword ils 24-234\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠇⠰⠎⠄⠊⠎"), "lors'ils");
    }

    #[test]
    fn endnum_gives_way_to_midnum_where_the_number_goes_on() {
        // hu-hu-g1_braille_input.cti's `midnum : 3` and `endnum . 3`
        let table = "space \\s 0\nlowercase a 1\nlowercase d 145\nlowercase e 15\n\
                     digit 1 18\ndigit 4 1458\ndigit 5 158\n\
                     litdigit 1 1\nlitdigit 4 145\nlitdigit 5 15\nnumsign 3456\n\
                     midnum : 3\nendnum . 3\nmidendnumericmodechars :.\n";
        let translator = Translator::from_table_source(table, Direction::Backward).unwrap();
        assert_eq!(translator.translate("⠼⠁⠁⠄⠙⠑"), "11:45");
        assert_eq!(translator.translate("⠼⠁⠁⠄"), "11.");
    }

    #[test]
    fn a_context_rule_applies_where_its_test_starts() {
        // as hu-hu-g2's `context $U["ond"]...`: the rule matches at the "g", where the
        // contraction for "gond" would otherwise take the text before its `[`
        let table = "space \\s 0\nlowercase a 1\nlowercase d 145\nlowercase g 1245\n\
                     lowercase n 1345\nlowercase o 135\nalways gond 1245-145\n\
                     context $l[\"ond\"]$l @135-1345-145\n";
        let translator = Translator::from_table_source(table, Direction::Forward).unwrap();
        assert_eq!(translator.translate("gonda"), "⠛⠕⠝⠙⠁");
        assert_eq!(translator.translate("gond"), "⠛⠙");
    }
}
