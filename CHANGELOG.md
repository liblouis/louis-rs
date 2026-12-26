# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/)
and this project adheres to [Semantic Versioning](https://semver.org/).

<!-- next-header -->

## [Unreleased] - ReleaseDate

### Added
- Releases come with prebuilt `louis` binaries for Windows, macOS and Linux,
  each for x86_64 and ARM64. They can be easily installed with
  [`cargo binstall`](https://github.com/cargo-bins/cargo-binstall).

### Fixed
- Back-translating, a `prepunc` or `postpunc` rule is no longer ignored when
  an `always` rule uses the same cell: the one defined first wins, as in
  liblouis (liblouis/liblouis#2192).

## [0.4.4] - 2026-12-23

### Added
- `TableProvider`, a trait to supply the text of tables by name, for an
  application that carries its tables with it. `Translator::with_provider`
  and `BrailleEncoding::with_provider` read the tables, and what they
  include, from one (#61).
- The feature `tables` builds the liblouis tables into the binary, about
  3 MB. `BundledTables` is the `TableProvider` for them and
  `metadata::Index::bundled` finds them by their metadata. They are the
  tables of liblouis 3.40.0, less the `hyph_*.dic`, and in a crate of
  their own, `louis-tables`, as some are LGPL-3.0-or-later. From now on a
  patch release may bring newer tables that translate differently (#61).
- `metadata::Table` gives the metadata of a table: `values` returns what it
  states for a key as written, including the `#-` lines such as
  `display-name`, and `matches` says whether a query finds it. It is read
  from a single table with `Table::new`, `with_search_path` or
  `with_provider`, and `metadata::Index::tables` lists all tables of an
  index (#128). An `Index` can be collected from any `Table`s, such as those
  of a `TableProvider` (#61).
- The `louis` command comes with the liblouis tables. It uses them if
  `LOUIS_TABLE_PATH` is not set, after the current directory, so it works
  right after `cargo install louis-cli`. `louis check` still takes all
  tables from `LOUIS_TABLE_PATH`.

### Changed
- `louis query` without `LOUIS_TABLE_PATH` searches the tables that come
  with it instead of the current directory.
- `metadata::Index::find` returns the best match first and finds more
  tables: one for a more general language, such as `de` for
  `language:de-CH`, and one that says nothing about a key of the query.
  Case makes no difference, and metadata counts only before a table's
  first rule.

### Fixed
- `metadata::Index::find` returns absolute paths. With a relative search
  path, `Translator::new` did not find the tables it returned.
- `locale` in a table's metadata or a query is read as `language` and
  `region` (#119).
- A `joinword` is not joined to a following word in computer braille, such
  as a URL, and a `largesign` before one keeps the space in front of it
  (#115).
- Whether a digit gets the number sign depends on the rules chosen
  before it, not only on the text (#112, #123).
- A position takes at most one rule that consumes nothing, the
  best-ranked one, in the main stage and in passes alike (#107).
- Back-translation: a `context` rule's `*` writes the characters of the
  cells it copies, not the cells (#90).
- A `context` rule writes an undefined character like any other
  undefined character, not as itself (#122).
- Positions: a character a `context` or pass rule copies maps to its
  copy (#114).
- A `match` pattern accepts `%m`, the characters of the `math` opcode,
  as liblouis does. A table using it no longer fails to load (#118).

## [0.4.3] - 2026-12-11

### Added
- `louis <command>` runs the executable `louis-<command>` on the `PATH`
  for any command it does not know itself, passing the remaining
  arguments and its exit status, as git and cargo run their external
  subcommands. A tool built on louis-rs, such as a braille formatter
  named `louis-typeset`, can then be run as `louis typeset`.
- `BrailleEncoding::encoder` gives an `Encoder` whose `encode` writes
  Unicode braille in the braille encoding, for braille that is changed
  after translation and needs the encoding only when it is written, such
  as pages laid out from a translator's output.

### Changed
- Translation is faster for tables with many `match` or `context` rules
  whose pattern starts with literal characters, such as the UEB tables: a
  pattern is compared with the input character by character before the
  regular expression VM runs, so a pattern that fails on its first few
  characters costs almost nothing (#111).
- Translation is faster for tables with many emphasis classes, such as
  the UEB tables: a class the text has no emphasis of is no longer looked
  at character by character (#111).
- Loading a table is faster, by about a quarter for the UEB tables, as
  whether a character is defined is no longer asked of every character
  class in turn (#111).
- Translation and table loading are faster: the library's hash maps and
  sets use rustc's Fx hasher instead of SipHash. It is cheaper per lookup,
  and as it is deterministic, a translation does the same work on every
  run (#111).
- Translation is faster for tables whose `match` or `context` patterns
  compare letters case-insensitively, such as the UEB tables: an ASCII
  character is lowercased directly instead of being looked up in the
  Unicode tables (#111).
- Translation and back-translation allocate less: reading a translation's
  input or output no longer copies it, and back-translation asks whether a
  character is a digit with one lookup instead of looking at every
  `litdigit` rule (#111).
- Translation and back-translation are faster: a translation shares the
  rule it came from instead of carrying its own copy, so the candidates
  considered at each position no longer copy their rules (#111).
- Finding the `match` and `context` patterns worth trying at a position
  no longer lowercases the character there through the Unicode tables,
  except for a capital that isn't ASCII (#111).
- Back-translated capitals are the scopes of the capitals indicators
  applied, each found from its own indicator (ADR-0033). A word after
  `begcapsword` ends at the first character after a letter that is
  neither a letter nor in `capsmodechars`, also within one rule's output:
  a rule writing "a-" then "b" gives "A-b" rather than "A-B". `endcaps`
  no longer ends an open capitals word.

### Fixed
- Text in computer braille, from a `computer_braille` span or a `compbrl`
  word, is no longer contracted by `nocross` rules, such as de-g2's
  `nocross always en` (#120).
- `Translator::emphasis_classes` also lists `computer_braille`, after the
  declared classes: an `EmphasisSpan` can name it without a declaration
  (#121).
- In a `match` rule, `-` is the empty pattern only when it is the whole
  pattern. A pattern starting with a hyphen, such as `-abc`, matches a
  literal hyphen instead of being taken as empty with the rest dropped
  (#100).
- A character in no class counts as a space to the text around it, as in
  liblouis: in UEB, "b" next to an undefined "ª" stands alone and takes
  the grade 1 indicator, and emphasis puts no indicator on "ª" (#110).
- Back-translation: cells that are both an emphasis indicator and a
  character are read as the indicator only where it ends emphasis that
  is open, or starts emphasis at the start of a word that follows, and
  as the character elsewhere (ADR-0034). Dutch ⠸ before a space is "_"
  (#89), and the ⠰ that ends a passage in the Danish 1993 tables is no
  longer "¨".

## [0.4.2] - 2026-12-05

### Added
- `EmphasisSpan::COMPUTER_BRAILLE`, the class of a span translated in
  computer braille, which needs no `emphclass` in the table (#94).

### Fixed
- Emphasis is indicated where liblouis indicates it (#105, ADR-0031).
  `emphmodechars` keep a word indicator going, rather than splitting the
  word: with `emphmodechars underline -`, "well-known" has one word
  indicator. `noemphchars` neither start nor end emphasis, rather than
  splitting it. A table with only phrase indicators, such as `da-dk-g16`,
  indicates any emphasis with them, not only four words or more. This
  affects the Danish, Dutch and German tables most.
- Capitals and modes are indicated where liblouis indicates them (#105,
  ADR-0031), with the same engine as emphasis. A character that carries no
  capitals, such as "%", a digit or an Arabic letter, neither starts nor
  ends a capitals run: in "ABC%ABC" the capitals run on across the "%", and
  in `ar-ar-g1` the Arabic letters after "HIMS" don't end its capitals.
  `capsmodechars` split capitals words for a passage, as
  "HUIS-TUIN-EN-KEUKEN-MIDDELTJES" in `nl-NL-g0`. Without `lencapsphrase`
  or `lenmodephrase` there are no capitals or mode passages, as in liblouis,
  rather than from two words on.
- Back-translated number mode follows from the rules applied, as in
  liblouis (#95, ADR-0032), rather than from a guess made from the cells
  before translating. With `en-GB-g2`, ⠇⠼⠁ is "£1" rather than "£a", and
  with `pa`, ⠼⠼⠁ is "੧" rather than "ਅ". A `partword` doesn't apply after
  a digit, rather than anywhere in a number.
- Back-translating a number, a cell that two `litdigit` rules define is read
  as the first one, as in liblouis. Tables that define their own digits
  before including `litdigits6Dots.uti` got the Western digit: with
  `ar-ar-g1.utb`, ⠼⠁ was "1" rather than "١". This affects the Arabic,
  Urdu and Kannada tables.
- Capitals passages are back-translated (#86): `begcapsphrase` and
  `endcapsphrase before|after` are read, so with `en-ueb-g2` ⠠⠠⠠⠮ ⠙⠕⠛
  ⠗⠁⠝⠠⠄ is "THE DOG RAN" rather than "The dog ran". `begcaps` and
  `endcaps` mark a passage too, as in the Vietnamese tables (#87). An
  `endcapsphrase` or `endcaps` is read only inside a passage, and there it
  wins over a capital indicator with the same cells, as in
  liblouis/liblouis#2125.
- Back-translation of `nl-NL-g0` e-mail addresses and hashtags (#88): an
  emphasis indicator with the cells of a character is not read right after a
  letter, so ⠇⠊⠎⠁⠸⠙⠊⠗⠅ is "lisa_dirk", and a number sign inside a
  character such as `sign # 5-3456` starts no number, so ⠐⠼⠙⠞⠧ is "#dtv".
- The `undefined` rule only applies forward, as in liblouis (#59). Back-
  translating, an undefined cell is spelled as its dots, such as "\8/",
  even when the table has one, and `noUndefined` drops it (#35).
- A `%name` test in a `context`, `correct` or pass rule (#34): a name that
  is neither a class nor a swap is a table error, as in liblouis, rather
  than a test that never matches. A class defined with the deprecated
  `class` opcode exists: it was parsed but never registered. `$w` to `$z`
  are still not supported, but now log a warning.
- An undefined character is escaped as liblouis does (#45): between
  quotes, as `\x` with at least four hex digits, `\y` with five or `\z`
  with eight, and in the table's dots only where a character takes one
  cell. With `en-ueb-g1.ctb`, "a中b" gave ⠁⠸⠡⠭⠲⠑⠆⠙⠃ instead of
  ⠁⠄⡳⠭⠲⠑⠆⠙⠄⠃.
- Back-translation puts the space back between large signs written
  together, as liblouis means to (liblouis/liblouis#2168): with
  `en-us-g2.ctb`, ⠷⠮ is "of the" rather than "ofthe", and ⠷⠠⠮ "of The".
  Large signs inside a word stay together, so ⠮⠁⠞⠻ is still "theater".
- A character and its cell have their classes in both directions, also
  when their definition is `noback` or `nofor`, as in liblouis (#54).
  French contracted braille's `bvoy` and `bvoyyy` list braille cells that
  `braille-patterns.cti` defines with `noback sign`, so a `before` or
  `after` rule testing them never matched backward: "laissait" came back
  as "laièait".
- Back-translating several cells, the rule writing more characters wins,
  then definition order, with `always` last and a `context` rule first, as
  in liblouis. A character definition no longer loses to any other rule
  there: with `ar-ar-g1.utb`, "بها؛" came back as "بها;".
- Back-translating, a number continues across a cell only if the cell comes
  back as a `numericmodechars` or `midendnumericmodechars` character (#55).
  Swedish lists the no-break space, which shares the blank cell with the
  space, so a number went on across every space after it: with `sv-g1.ctb`,
  ⠼⠃⠀⠃⠗⠜⠝⠙⠑ came back as "2 2rände".
- Back-translating, a `joinword` or `joinnum` applies whenever no space
  follows, as in liblouis (#56). Before, more of the same word had to
  follow, so with `en-us-g2.ctb` ⠖⠤⠑ came back as "!come", not "to come".
  It ranks by its characters, not counting the space it puts back, and a
  `begnum` applies before a `litdigit` or `sign` cell, so in German ⠬⠼⠉ is
  "§ 3".
- Back-translating, a number sign whose cell is also a rule that only
  applies after a letter, such as en-us-g2's `midendword ble`, starts a
  number after a cell of a multi-letter `always` rule (#57). Before, such a
  cell counted as a letter, so ⠠⠶⠼⠁⠶⠄ came back as "[a]", not "[1]". After
  a letter, a one-cell rule that ends in a letter still counts, so ⠁⠶⠼⠁
  stays "aggblea".
- Back-translating, a number sign right after a character of several cells
  that starts with the number sign, such as Portuguese `sign # 3456-13`,
  starts a number although the character's last cell is also a letter
  (#58). With `pt-pt-g2.ctb`, ⠼⠅⠼⠃⠚⠁⠚⠉⠾ came back as "#bjajcú", not
  "#20103]".
- A character the table doesn't define counts as a space where a rule
  checks the text before or after it, as in liblouis (#60). Back-translating
  Swedish, `word man 134` now applies after the phonetic `always ◌̹ 6-135`,
  whose characters no rule defines: ⠠⠕⠍ is "◌̹man", not "◌̹m". Forward, with
  `en-us-g2.ctb`, "but" before "✔" is the wordsign ⠃.
- Back-translating, a `decpoint` is read only before a `digit` or
  `litdigit` cell, as in liblouis (#62). Elsewhere its cells are what else
  the table makes of them: with `en-us-g2.ctb`, EBAE's italic sign, also
  `decpoint . 46`, gave ⠨⠠⠠⠎⠊⠇⠧⠊⠕ as ".SILVIO" instead of "SILVIO".
- A letter standing alone after a space gets its letter sign, as in
  liblouis (#66): `en-us-g2.ctb`'s "x y" is ⠰⠭⠀⠰⠽, not ⠰⠭⠀⠽. So does a
  letter after a digit with letters after it, as in "2bc", except before
  an `endnum` rule, so "1st" stays ⠼⠁⠌. Back-translating, the letter sign
  is no longer written into the text.
- A `lowword` doesn't apply after a `joinword`, as in liblouis (#67):
  `en-us-g2.ctb`'s "to be" is ⠖⠃⠑, not ⠖⠆.
- A `hyphen` rule translates its character even after a definition of
  it, as in liblouis (#68): `en-gb-g1.utb` writes U+2010 as ⠤, not as the
  ⠤⠤ of the `punctuation` rule it includes first. Back-translating, it
  ranks above the character definitions on its cells too.
- Back-translating, `begcomp` and `endcomp` are read as indicators, as in
  liblouis (#96). With `en-us-g2.ctb`, EBAE's ⠸⠬⠺⠺⠺⠨⠁⠃⠉⠨⠉⠕⠍⠸⠱ came back as
  "_+www.abc.com_wh" rather than "www.abc.com". The text between them is
  still read with the table's rules, as in liblouis.
- Back-translating, a whole-word rule applies after punctuation inside a
  braille word, as in liblouis (#98). A `joinword` needed a word to start,
  so with `hu-hu-g2.ctb` the article after a comma was lost:
  ⠇⠑⠛⠱⠑⠃⠃⠂⠂⠅⠊⠗⠈⠸⠝⠻⠄ is "legszebb,a királynő.", not "legszebb,,királynő.". And
  a letter sign isn't read right after a letter, so with `fr-bfu-g2.ctb`,
  where ⠰ is also `midword or`, ⠇⠰⠎⠟⠥⠄⠊⠎ is "lorsqu'ils", not "lorsqu'is".
- Back-translating, a `nonumsign` is read only before a letter or a sign, as
  in liblouis and as a `letsign` already was (#106). With nothing after it,
  `en-ueb-g2.ctb`'s ⠰ comes back as undefined rather than as nothing. In
  `no-no-g2.ctb`, ⠰⠠⠠⠝⠧⠧ gives "\56/NVV" rather than "NVV": a pass rule of
  the table turns the ⠠⠠ after it into a cell that is neither, which
  liblouis reads differently only because of liblouis/liblouis#2252.
- Back-translating, an `endnum` doesn't apply where a `litdigit` cell
  follows, and a `midnum` needs one after it, as in liblouis (#75). With
  `hu-hu-g1.ctb`, ⠼⠁⠁⠄⠙⠑ is "11:45" by `midnum : 3`, not "11.45" by the
  later `endnum . 3`.
- A `context` rule applies where its test starts, consuming the text before
  its `[`, as in liblouis (#75). Before, it applied only once the rest of
  the input had been translated up to the `[`, so a contraction starting
  earlier could take that text: with `hu-hu-g2.ctb`, "Gonda János" gave
  ⠛⠙⠁ rather than ⠛⠕⠝⠙⠁, and "Nem vállal" ⠧⠈⠇⠧ rather than ⠧⠈⠇⠇⠁⠇.
- A repeated test with a range in a `context`, `correct` or pass rule, such
  as `$l1-30`, matches any count in the range (#75). It matched only the
  minimum or the minimum plus a multiple of the rest, so with
  `hu-hu-g2.ctb`, "Gondos Réka" and "Francisco de Goya" were contracted
  where the table's `context` rules spell them out.
- A repeated test in a `context`, `correct` or pass rule, such as `$l.` or
  `%name.`, takes as many characters as it can, and the test after it
  starts there, as in liblouis (#99). A shorter repetition matched too, so
  with `hu-hu-g1.ctb` the rule `pass3 $D.$p%accentedletters.[@⠎⠣] ⠱`
  turned the ⠎⠣ of "hűtészajjal" into ⠱. `es-g2.ctb`'s `!$xs.%kw` rules
  matched only through such a shorter repetition, as `$x` is not
  supported; until they name the class instead (liblouis/liblouis#2259),
  `es-g2` doesn't mark foreign words such as "bikini" with ⠐.

## [0.4.1] - 2026-11-24

### Added
- `louis::VERSION`, the version of louis-rs, for bindings that report it,
  such as the C API's `louis_version()`.

### Changed
- An unknown escape in a quoted multipass operand, such as `"\q"`, is a
  table error, as in liblouis and as already for other opcodes. It used to
  be read as a backslash and a letter. Escape errors now name the escape:
  `invalid escape sequence '\q'`.
- In a multipass, `correct` or `context` test, negating a string or dots of
  more than one character (`!"ab"`) is a table error. liblouis negates such
  a test as a whole, louis-rs negated each character; no table in
  liblouis's corpus has one (ADR-0025).

### Fixed
- From a number to the next space, `match` rules don't apply, as in
  liblouis. With `en-ueb-g2`, the second quote in `rotate="180"` is no
  longer a closing quotation mark, and "46.42a.1" ends in a number with a
  decimal point (#77, #80).
- A negated attribute set that includes the boundary, such as
  `!%[_~^]` in a `match` rule, needs a character not in the set. It used to
  match after a space too, so `en-ueb-g2` used the "ing" groupsign at the
  start of every word but the first (#79).
- In a table with a `capsletter`, a rule that starts on a character that
  isn't a capital doesn't take a capital, as in liblouis: "GitHub" keeps
  the capital indicator of its "H" instead of contracting "tH" (#78). The
  same applies to emphasis: emphasis that starts inside a contraction
  keeps its indicator.
- Emphasis over several words that ends or starts inside a word, such as
  "Escherichia coli" in italics before a period that isn't, is indicated
  like any other: with `en-ueb-g2`, a word indicator for each of two words
  and the passage indicator for three or more, and a terminator after the
  last. It used to get a single word indicator for all the words (#76).
- Unicode braille has only dots 1 to 8, as in liblouis: a cell a table
  gives virtual dots, such as `ru-litbrl.ctb`'s Cyrillic letters, came
  out as a private use character instead. A braille encoding without a
  rule for such a cell shows it as the cell without them, so `en-ueb-g2`'s
  no-break space is a space in BRF (#81).
- A `word`, `always` or `match` rule isn't used where an emphasis or
  capitals indicator falls inside it, as in liblouis: with `en-ueb-g2`,
  "word" with only "wo" in italics is spelled out, so the emphasis ends
  after "wo", and "THe" is no longer contracted to "the", losing where the
  capitals end (#69).
- `empmatchbefore` and `empmatchafter` apply: a `match` rule marked with
  them isn't used right after or right before an emphasis or capitals
  indicator. With `en-ueb-g2`, "DiffEq's" spells out the "ff" before the
  capital E (#82).
- A rule doesn't take a change of case after its second letter, as in
  liblouis: with `en-ueb-g2`, "NorthEast" is no longer contracted as
  "northeast", losing the capital of the "E"; "The" still contracts.
- A capitals passage ends after the last word's symbols-sequence,
  punctuation included, as in liblouis and in the examples of UEB 8.5.3:
  "CAUTION: WET PAINT!" ends in ⠏⠁⠔⠞⠖⠠⠄, not ⠏⠁⠔⠞⠠⠄⠖.
- Emphasis and capitals indicators that open or close at the same place
  nest, as in liblouis and UEB 8.6.2: of two emphasis classes, the longer
  opens first, the later-declared on a tie, and closes last; capitals
  close before the emphasis around them ("ROMEO AND JULIET" in italics
  ends ⠠⠄⠨⠄). A space between emphasized words no longer ends the
  emphasis unless the table lists it in `noemphchars`.

## [0.4.0] - 2026-11-18

### Added
- `louis::metadata` finds tables by their `#+key: value` metadata, like
  liblouis's `lou_findTables`: `Index::new()` indexes the tables on
  `LOUIS_TABLE_PATH`, `Index::with_search_path` those in the given
  directories, and `Index::find` returns the tables matching a `&Query`,
  best match first. For now only tables carrying every pair of the query
  match. A `Query` is parsed with `"language:de grade:2".parse()`, or
  collected from `(key, value)` pairs.
- Back-translation returns the emphasis the braille indicates, as
  `TranslationResult::emphasis()`: liblouis's typeform output. Unlike
  liblouis, the space that ends an emphasized word is not emphasized.
- `Emphasis`, a text's emphasis spans in one order, with touching spans
  merged, so that two compare equal when they emphasize the same.
  `TranslationOptions::with_emphasis` takes one instead of a
  `Vec<EmphasisSpan>`, and `TranslationResult::emphasis()` returns one.
- `BrailleEncoding` and `Translator::with_braille_encoding`: braille can
  be read and written as other characters than Unicode braille, such as
  ASCII braille. An encoding is loaded from a liblouis display table,
  like a translation table (`new`, `with_search_path`,
  `from_table_source`), e.g. `en-us-brf.dis`.
- `louis translate` and `louis trace` call their `--display` option
  `--braille-encoding`; `--display` still works.
- `Translator::emphasis_classes` lists the emphasis classes the tables
  declare, the names an `EmphasisSpan` can use, like liblouis's
  `lou_getEmphClasses`.
- The `partialTrans` mode: back-translating braille that may end in the
  middle of a word, such as the cells typed so far, no word is taken to
  end, so rules for whole words or word ends don't apply, as in
  liblouis (#19).
- The `compbrlAtCursor` and `compbrlLeftCursor` modes: with a cursor
  position, the word at the cursor, or its part before the cursor, is
  shown uncontracted in computer braille, without `begcomp` and
  `endcomp`, as in liblouis (#20).
- The `noContractions` mode: no contracting rule applies, as in
  liblouis. Like liblouis, back-translation ignores it.

### Changed
- louis-rs is in beta: translation matches liblouis closely, and the
  library API follows semantic versioning.
- The library API, on the way to a stable one:
  - `Translator`'s constructors return `louis::Error`, either
    `Error::Table` with the `TableError`s (now public) or `Error::Compile`
    with a `CompileError` (formerly `TranslationError`), which says
    where the rule is (`path()`, `line()`) and what is wrong with it
    (`kind()`, a `CompileErrorKind`). A syntax error in
    a table carries a `SyntaxError`, which says what is wrong without
    exposing the parser's internals.
  - `translate` returns a `String` and `translate_with_options` a
    `TranslationResult`, not a `Result`: translating cannot fail.
    `translate_with_options` borrows its `TranslationOptions`.
  - `TranslationResult`'s fields are private, read with `output()`,
    `emphasis()`, `output_positions()`, `input_positions()` and
    `cursor_position()`. The positions are plain slices; they were always
    `Some`. Likewise `EmphasisSpan`'s, read with `class()` and `range()`.
  - The public enums are `#[non_exhaustive]`.
  - `TranslationOptions::with_mode` and `mode()` are `with_modes` and
    `modes()`, as they take a set of modes; `with_cursor_pos` and
    `cursor_pos()` are `with_cursor_position` and `cursor_position()`,
    like the positions.
  - `Translator::with_search_path` takes any list of paths, such as
    `["/usr/share/liblouis/tables"]`, not only a `Vec<PathBuf>`.
  - `TranslationResult` implements `Clone`, `PartialEq` and `Eq`, and so
    does `TranslationOptions` for the latter two.
  - Error messages start in lowercase and end without a full stop.
    `Error::Table` shows the first error and how many more there are,
    instead of only "errors when reading the braille table(s)", and a
    syntax error names its table.
  - `TranslationModes` implements `PartialEq`, `Eq`, `Copy` and
    `FromIterator`.
  - `TranslationMode` and `Direction` lose the `|` that returned an
    `enumset::EnumSet`. Build a set of modes with
    `TranslationModes::insert` or `collect`.
  - `TranslationMode::DotsIo` and `UcBrl` are gone. In liblouis they
    choose the output encoding; louis-rs writes Unicode braille, which is
    what `dotsIO | ucBrl` gives, unless given a `BrailleEncoding`.
- In a multipass, `correct` or `context` test, `_N` is accepted only
  before the tests that consume characters, as a look-behind, or after
  them at the end, as a look-ahead, and must step over tests of fixed
  width. Any other `_N` is a syntax error. In liblouis's tables this
  affects three rules, in `it-it-comp6.utb` and `th-g2.ctb`, which load
  again with liblouis#2196 and #2197.
- The `backwards_compatibility` feature is gone. louis-rs always behaves
  as it did with it, like liblouis: the first definition of a character
  wins.
- A `base` rule whose base character is not defined in either direction
  is an error, `CompileError::BaseCharacterNotDefined`; liblouis ignores
  it. A base character defined for one direction only (`noback`,
  `nofor`) is fine.
- `louis query` takes liblouis's query syntax, `language:de grade:2`,
  instead of `language=de,grade=2`, either as one argument or as one
  argument per pair.
- The `louis` command line tool is now its own crate, `louis-cli`; install
  it with `cargo install louis-cli`. `louis-rs` is the library only and no
  longer pulls in clap, rayon, tabled, env_logger or saphyr-parser.
- `Direction` no longer implements `clap::ValueEnum`.
- `louis parse` is replaced by `louis check-table`, which compiles a table
  in both directions and reports its errors, like liblouis's
  `lou_checktable`. It prints "No errors found." unless given `--quiet`.
  The rule dump and the rule-parsing REPL are gone.
- Translation is faster, several times so for tables with many `match`,
  `context`, `correct` or `pass2`-`pass4` rules: at each position only the
  rules that can start with the character there are tried, not all of
  them.

### Fixed
- Two large signs that only spaces separate are written without the
  space between them, as in liblouis: `en-us-g2.ctb`'s "of the" is ⠷⠮,
  not ⠷⠀⠮.
- With a table that has `compbrl` rules, translating no longer takes time
  growing with the square of the input's length: the scan for their
  triggers copied the rest of the input at every character, and
  compared every word it found with all the words before it.
- Back-translation no longer looks for `compbrl` triggers, which are
  print text and never match braille cells; liblouis uses them forward
  only too. The scan took most of the time of back-translating a long
  input.
- A character defined after a `base` rule for it is translated with its
  own dots, and the `base` rule only adds its class, as in liblouis: a
  capital of `nl-NL-g0.utb` keeps its virtual dot, and `vi-cb8.utb`'s
  capitals and Swedish Į and Ų come out as in liblouis.
- `match` rules don't contract in a word with a `nocont` string, or
  after capitals with `capsnocont`, as in liblouis.
- A trailing `_N` leaves the characters it steps back over for the next
  rule. In a rule without brackets or with a `*` action they were
  consumed and lost, as in `th-g2.ctb`'s `"ใคร"!%ToneAndVowels_`.
- A leading `_N` is a look-behind, checked backwards from the cursor. A
  rule with a `*` action no longer consumes it, and the rule is no
  longer lost when another rule consumes the look-behind together with
  the text before it, as `always ar` does in "around" with
  `context _$l["ound"]`.
- A swap class in a multipass action drops the characters it doesn't
  cover, as liblouis does, instead of keeping them.
- Multipass and `context` variables work as in liblouis: `#1+` and `#1-`
  increment and decrement, a test can compare with `<`, `>`, `<=` and
  `>=` as well as `=`, and a variable that was never set is 0. Before,
  `#1+` failed to parse, the other comparisons panicked, and an unset
  variable matched nothing.
- `louis trace` prints the attributes of a `match` rule in match syntax,
  `%[_~]`, not in the multipass letters without brackets (`s~`).

## [0.3.1] - 2026-11-11

### Changed
- `louis check` now parses YAML with saphyr-parser instead of libyaml,
  whose underlying crate is unmaintained (RUSTSEC-2024-0449). A file that
  is not UTF-8 is now rejected. Four of liblouis's test files (`en-g3`,
  `en-ueb`, `it` and `de-g2-sbs`) need liblouis#2176 to parse.
- A `match` rule's `pre` is now a real look-behind. The regexp engine
  can reverse a pattern, and `pre` runs backwards from the current
  position over the text before it, the way liblouis checks it. Before,
  the whole rule ran forward from where `pre` would have to start and
  was held until translation got to its characters, so a translation
  covering that start hid the rule. Now any `match` rule, however long
  or open-ended its `pre`, is decided at the position it applies to,
  whatever translated the text before it. Translation is faster too, as
  `pre` is only checked once the rule's characters have matched.
- The `seqafterexpression` opcode is now deliberately ignored rather than
  listed as not implemented: liblouis compiles it but never uses it
  (liblouis#2164).
- A `repword` or `rependword` separator of several characters is now a
  parse error. liblouis accepts one, but no table uses it.
- When several rules match at the same position, the longest match that
  checks the most context still wins, but what that leaves open is now
  decided as in liblouis: a character definition gives way to any other
  rule, `always` to another rule of the same length (two characters or
  more), backward the rule producing more text wins, and after that the
  rule defined first. Before, the outcome depended on the order in which
  rules were stored, and of two rules with the same characters and
  boundaries only the last one defined was kept, so nothing was left to
  fall back on when it did not apply. With `pa.tbl`, "?" gave ⠈⠦ instead
  of ⠦, and with `afr-za-g2.ctb`, "algemene" gave ⠫⠿⠍⠢⠑ instead of
  ⠫⠿⠍⠑⠝⠑.
- How much context a rule checked no longer decides between rules
  ahead of liblouis's order, and `context` rules are now chosen as
  liblouis chooses them: one whose test starts with a literal competes
  as a rule of that literal's length, and one that starts otherwise,
  with a class say, overrides any other rule that applies. With
  `en-g3.ctb`, a closing quote is now ⠴ instead of the ⠦ of a later
  `word` rule, and with `th.ctb` a longer `always` rule now beats a
  `context` rule that starts with a single character.

### Fixed
- Backward, a `base` character is no longer read from its base's dots,
  and a capital sign gives a letter's first `base uppercase` character
  rather than Unicode's uppercase, as in liblouis: with `tr-g1.ctb`,
  "⠊" gave "İ" instead of "i", and "⠠⠊" "I" instead of "İ"; with
  `sv-g2.ctb`, "gå" came out as "gÅ".
- Backward, a `capsletter` capitalizes the next character written, as
  in liblouis, not the next cell: with `fr-bfu-g2.ctb`, whose passes
  put the letter sign after the capital sign, "⠰⠨⠊⠲" gave "i." instead
  of "I.".
- Backward, a `litdigit` is read only inside a number, as in liblouis:
  with `tr-g2.tbl`, "⠰⠁" gave "1" instead of "a", and "Zekice" came
  out as "Z5kic5".
- A `contraction` now gets its letter sign and `nocontractsign` only
  where it is the rule applied, as in liblouis. Where another rule for
  the same letters applied instead, it got them anyway: with
  `en-us-g2.ctb`, "as" gave ⠰⠵ instead of ⠵, the earlier `word as`
  applying, and with `fr-bfu-g2.ctb` "d'abord" gave ⠰⠙⠄⠁ instead of ⠙⠄⠁.
- A rule no longer runs into the syllable of a `syllable` rule, as in
  liblouis: with `en-us-g2.ctb`, "adulthood" gave ⠁⠙⠥⠇⠹⠕⠕⠙ instead of
  ⠁⠙⠥⠇⠞⠓⠕⠕⠙, the `th` taking the "h" of `syllable hood`.
- In a table with a `seqdelimiter`, such as `en-ueb-g2.ctb`, a `word` or
  `contraction` rule now applies only where it stands alone as liblouis
  defines it: going back over `seqbeforechars` characters and on over
  `seqafterchars` characters and `seqafterpattern` strings must reach a
  space, a `seqdelimiter` or the end of the text. Any punctuation used
  to do. With `en-ueb-g2.ctb`, "!about" gave the shortform ⠖⠁⠃ instead
  of ⠖⠁⠃⠳⠞, and ";b" gave ⠰⠆⠰⠃ instead of ⠰⠆⠃.
- A letter with a `word` or `largesign` rule of its own no longer gets a
  letter sign, as the liblouis manual says: with `en-g3.ctb`, "I am not"
  gave ⠰⠊⠂⠝ instead of ⠊⠂⠝.
- A `contraction` now gets its letter sign even when its first letter is
  listed in `noletsign`, as in liblouis: with `da-dk-g26.ctb`, "ii" gave
  ⠊⠊ instead of ⠠⠊⠊.
- A `joinword` rule now wins over a `word` rule for the same characters
  defined after it, as in liblouis. It lost on rank, as the word end it
  needs was not counted: with `en-g3.ctb`, "the men" gave ⠮⠀⠍⠢ instead
  of ⠮⠍⠢.
- Digits no longer block contractions in every table. liblouis does so
  only in a table with numeric mode (`numericmodechars`,
  `midendnumericmodechars` or `numericnocontchars`) whose
  `nocontractsign` is its `nonumsign`, and then from the number to the
  next space, letters after it included. With `en-g3.ctb`, "12" gave
  ⠼⠁⠃ instead of ⠼⠇.
- A rule with several `before` or several `after` classes now applies
  when any one of them matches, as in liblouis, rather than never. With
  `fr-bfu-g2.ctb`, ⠨⠖⠿⠎⠊⠙⠣ gave "Présidê" instead of "Président".
- Back-translation now reads the cells of a number as digits even where
  their letters spell a contraction, as liblouis does. With
  `en-ueb-g2.ctb`, ⠼⠁⠃ gave "about" instead of "12".
- In back-translation, a letter sign now keeps contractions off the
  letters after it across capital indicators, as in liblouis. With
  `en-ueb-g2.ctb`, ⠰⠠⠠⠠⠅⠲ gave "KNOWLEDGE." instead of "K.".
- In back-translation, a letter sign no longer ends at the first cell
  that isn't a letter: as in liblouis, it lapses, and keeps `word`,
  `sufword` and `prfword` off the rest of the word. With
  `en-ueb-g2.ctb`, ⠰⠉⠲⠆ gave "c.be" instead of "c.;".
- In back-translation, a capitalized word now goes on while letters are
  written, whatever rule wrote them, and ends at the first character
  that isn't a letter or a `capsmodechars` character, as in liblouis.
  It used to end at the first cell that wasn't a letter's: with
  `en-ueb-g2.ctb`, ⠠⠠⠗⠁⠆⠊⠞ gave "RAbbit" instead of "RABBIT", and with
  `mao-nz-g1.ctb`, ⠠⠠⠅⠸⠁⠏⠸⠕ gave "Kāpō" instead of "KĀPŌ".
- In back-translation, a `letsign` or `nonumsign` no longer applies right
  after a letter, as in liblouis, so the same dots can be another
  indicator there: with `da-dk-g16.ctb`, ⠸⠋⠕⠕⠰⠃⠁⠗ is "FOObar", ⠰ ending
  the capitals.
- In back-translation, an emphasis indicator gives way to any other rule
  with the same dots: with `fr-bfu-comp6.utb`, ⠨⠨⠓⠉⠠⠄⠇ is "HCl", ⠠⠄
  ending the capitals rather than italics.
- A `match` rule whose `pre` starts inside the previous translation now
  applies, thanks to the look-behind above: with `en-ueb-g2.ctb`,
  "areas" gave ⠜⠑⠁⠎ instead of ⠜⠂⠎, as `always ar` covered the "r" that
  `match %a ea %a` needs.
- A `numericmodechars` character followed by a digit now starts a number,
  so the number sign goes before it: with `en-ueb-g1.ctb`, ".7" gave ⠲⠼⠛
  instead of ⠼⠲⠛. `midendnumericmodechars` still only keeps a number
  going.
- A quoted string in a `context`, `correct` or pass rule now decodes the
  escapes `\e`, `\f`, `\n`, `\r`, `\t` and `\v`. They were read as a
  backslash and a letter: `hu-hu-g2.ctb`'s `context [",\n"] @2` looked
  for a literal `\n` instead of a newline.
- Backward `correct` and pass rules whose action consumes nothing, such
  as `*`, `?` or a variable assignment, are no longer dropped. Tables use
  them to keep a word from a shorter correction: with `hu-hu-g1.ctb`,
  ⠗⠡⠎⠱⠌⠝⠾ gave "részszínű" instead of "résszínű".
- A `before` or `after` constraint naming the built-in `math` or
  `litdigit` class now applies. It was dropped: with `pt-pt-g1.utb`, ⠷
  back-translated to "[" instead of "á".
- Back-translation now continues a number across a `numericmodechars` or
  `midendnumericmodechars` character, as liblouis does. With
  `it-it-comp6.utb`, ⠼⠁⠚⠂⠑ gave "10,e" instead of "10,5".
- Back-translation now reads a number sign right after a letter as one,
  unless a rule that only applies after a letter, such as Punjabi's
  `midendword ਣ 3456`, uses its dots. With `hu-hu-g1.ctb`, ⠨⠁⠼⠁⠤⠃⠑⠝
  gave "Aa-ben" instead of "A1-ben".
- The `nocontractsign` now comes before a capital sign, as in liblouis.
  With `en-ueb-g2.ctb`, "B" gave ⠠⠰⠃ instead of ⠰⠠⠃.
- A `base` rule now gives its class to the base character's dots, and
  the number signs come after the capital sign, both as in liblouis.
  With `en-ueb-g2.ctb`, "1A" gave ⠼⠁⠰⠠⠁ instead of ⠼⠁⠠⠁.
- Back-translation now drops emphasis indicators. It read their cells as
  the characters that share their dots: with `en-ueb-g1.ctb`, ⠨⠂⠺⠕⠗⠙⠨⠄
  gave &/,word&/' instead of "word".
- In a `context` rule, `*` now puts in the dots of the characters it
  stands for. It copied the characters themselves into the braille: with
  `th-g1.utb`, "เอะ" gave อ⠋⠁ instead of ⠕⠋⠁.
- Tables that define their digits with `digit` rather than `litdigit` now
  get a number sign: with `fa-ir-g1.utb`, "1" gave ⠁ instead of ⠼⠁.
- `joinword` now joins the word that follows. It kept the space, and also
  applied before punctuation: with `en-us-g2.ctb`, "to bed" gave ⠖⠀⠃⠫
  instead of ⠖⠃⠫, and "to." gave ⠖⠲ instead of ⠞⠕⠲.
- `lowword` now only applies with whitespace on both sides of the word.
  Before, punctuation was enough: with `fil-g2.ctb`, the "pa" in "pa."
  was contracted to ⠖.
- A zero-length rule, such as a `context` rule that inserts a sign
  between two characters, no longer stays blocked after it has fired
  once: with `context $d[]$l @6`, "0f0f" got the sign only before the
  first "f".
- The `repword` and `rependword` opcodes now work. They were parsed but
  ignored, so reduplicated words were written out twice: with
  `ms-my-g2.ctb`, "kata-kata" was not shortened to "kata" and the sign
  for the repetition.
- A `swapdd` class now matches in the passes. Its cells were filed under
  the wrong class, so `%name` matched nothing: with `no-no-g0.utb` and
  `et-6dot.utb`, the virtual dot 9 that `pass4 %cleanvirtual` should
  remove stayed in the output.
- `decpoint` now only applies before a digit in forward translation.
  Before, it replaced the character's own definition: with
  `cy-cy-g1.utb`, the "." in "file.txt" became ⠂ instead of ⠨ in
  computer braille.
- `louis trace` no longer panics when it shows a rule of certain opcodes,
  such as the `begcomp` and `endcomp` indicators of `cy-cy-g1.utb`.
- The deprecated `literal` opcode now works, as a synonym of `compbrl`. It
  was parsed but ignored: with `cy-cy-g1.utb`, "file.txt" was not put in
  computer braille.
- The `capsnocont` opcode now works. It was parsed but ignored, so words in
  capitals were contracted: with `no-no-g1.ctb`, "OG" was contracted to ⠉.
- The `nocont` opcode now works. It was parsed but ignored, so e-mail
  addresses and URLs were contracted: with `da-dk-g26.ctb`, the "dette" in
  "www.dette.dk" was contracted.
- The `midendnumericmodechars` opcode now works. It was parsed but ignored, so
  a comma, colon or slash inside a number ended it: with `no-no-g0.utb`, "1,5"
  got a second number sign before the 5.
- The `joinnum` opcode now works. It was parsed but ignored, so a sign such as
  `§` or a currency symbol stayed separated from the number after it by a
  blank cell: with `de-g1.ctb`, "§ 3" gave ⠬⠀⠼⠉ instead of ⠬⠼⠉.
- The `repeated` opcode now works. It was parsed but ignored, so runs a table
  shortens this way, such as separator lines of hyphens or runs of spaces,
  were translated character by character.
- The `multind` opcode now works. It was parsed but ignored, so back-translation
  misread indicators that follow each other: with `multind 56-6 letsign
  capsletter` in `en-us-g2.ctb`, ⠰⠠⠁ came back as ";A" instead of "A".
- The `replace` opcode now works. It was parsed but ignored, so characters a
  table drops this way, such as the word joiner and the zero-width no-break
  space in `spaces.uti`, came out as blank cells.
- `louis check` now applies a YAML file's `flags` to the next `tests` block
  only, as liblouis's `lou_checkyaml` does. A block without `flags` that
  followed a backward block used to run backward too.
- Back-translation now applies `prepunc` and `postpunc` rules where a word
  begins or ends, as liblouis does. They used to be ignored, so in Malayalam
  `⠁⠒` gave "അഞ" instead of "അ:", reading ⠒ as a letter rather than a colon.
- Back-translation no longer checks what follows a `sufword` or `midendword`
  contraction, matching liblouis. In Malayalam the vowel sign ു is a
  `midendword`, so `⠁⠍⠖⠻⠈⠝⠝⠥⠂` gave "അമർന്നഉ," instead of "അമർന്നു,".
- Back-translation no longer fires a word contraction right before a cell that
  could be punctuation but continues the word. In Afrikaans ⠂ is both the comma
  and `aa`, so `⠍⠂⠅` gave "myaak" instead of "maak". The check for the end of a
  word now reads on past such cells to the first one that decides, as liblouis
  does, rather than judging the next cell alone.
- Back-translation no longer fires a word contraction right after a cell that
  is punctuation by its dots but was read as letters. In Afrikaans ⠂ is both
  the comma and `aa`, so `⠣⠿⠍⠂⠅` gave "aangemaakan" instead of "aangemaak".
  The check for the start of a word now looks at the text already produced, as
  liblouis does, rather than at the previous braille cell.
- Back-translating a cell the table does not define now writes the dot numbers
  between a backslash and a slash, `\12345678/`, the way liblouis does. The
  undefined cell used to be escaped as `\xHHHH` rendered in braille, putting
  braille characters into text output.
- The `noUndefined` mode is now applied in both directions. Undefined input is
  dropped instead of escaped. The flag was accepted and ignored before.
- An undefined character is now escaped with the correct braille for the hex
  digit `9`. The fallback used when a table defines no mapping of its own gave
  `9` the dots of `3`, so any `\xNNNN` escape containing a `9` was printed
  wrong.
- An escaped backslash in the quoted operand of a `context`, `correct` or
  `pass2`--`pass4` rule is now read as a single backslash instead of consuming
  the closing quote.
- The `louis` command now exits with a non-zero status when it reports an error.
  `check` exits non-zero for a YAML file it cannot read or parse; failing tests
  are a result of the run, not a failure of it, and still exit 0.
- Input and output positions no longer drift after a `correct` or
  `pass2`--`pass4` rule whose action uses `*`. Such a rule consumes its whole
  match, but only the bracketed part was counted, so every later position was
  off by the context the rule consumed.

## [0.3.0] - 2026-09-22

### Changed
- An `include`d `.dic` hyphenation dictionary is now embedded in the rule while
  includes are expanded, like every other `include`, so an expanded rule list no
  longer depends on the filesystem it was parsed on. Bad dictionaries are
  reported as table errors naming the file.
- `TableError::TableNotReadable` now names the file and the I/O error.
- `TranslationOptions` fields are now private. Construct it with
  `TranslationOptions::default()` and the `with_mode`/`with_emphasis`/
  `with_cursor_pos` builder methods, and read it back with the `mode`/
  `emphasis`/`cursor_pos` accessors.
- The `check` subcommand now runs YAML test files concurrently, and further
  parallelizes across the individual tests within each file/table
  combination, using `rayon`.
- Hyphenation dictionaries are now parsed natively (`src/hyphenation.rs`)
  instead of via the `hyphenation` crate. A `.dic` hyphenation-pattern file is
  resolved through the same `LOUIS_TABLE_PATH` search path as every other
  liblouis table, with no separate build/conversion step required.
  `LEFTHYPHENMIN`/`RIGHTHYPHENMIN`, unsupported encodings, and patterns
  carrying no hyphenation value now fail to parse instead of being silently
  accepted.

### Added
- A YAML test file's `table:` may now be a metadata query, `{language: da,
  grade: 2, dots: 6}`, and is resolved against the tables on the search path.
  Such a block was skipped before. A query that matches no table, or more than
  one, is reported as an error naming the query; liblouis picks a best match
  among several where we require exactly one.
- A display table is now a stage of the translation pipeline rather than something the
  YAML test harness applies on its own. `TranslationPipeline::with_display` adds it as
  the outermost stage on the braille side — last when translating to braille, first when
  translating from it — so it composes into `inputPos`/`outputPos` like any other stage.
- `louis translate` and `louis trace` accept `--display <TABLE>`. Without it braille is
  read and written as Unicode braille, as before; with it, cells are shown as the
  characters the display table names, so a table like `da-dk-g28.ctb` can be exercised in
  the octo braille encoding its own `include`d display table describes. `louis trace` shows
  the `display` rule behind each character as its own row, in a `Display` stage, but only
  when a display table was given -- without `--display` there is no such stage.
- Implement indication handling for backward-translation of `capsletter`,
  `begcapsword`/ `endcapsword`, and `numsign`/`nonumsign`. An opcode is only
  recognized as an indicator when its dots aren't already claimed by a real
  letter, since some tables (Malayalam, Punjabi) share a subtable whose
  `capsletter`/`numsign` coincide with one of their own script letters.
- Implement `begcaps`/`endcaps` and
  `begcapsphrase`/`endcapsphrase`/`lencapsphrase` caps-passage indication. A
  passage of two or more (or `lencapsphrase`, if set) consecutive
  whole-uppercase words is now wrapped in a single indicator instead of marking
  each word individually; hyphenated segments of one word don't count toward the
  threshold, and `begcapsphrase` is preferred over `begcaps` when both are
  defined.
- `Translator::translate_with_options` now fills `TranslationResult`'s
  `output_positions` (input char → output cell), `input_positions` (output cell
  → input char) and, when `TranslationOptions::with_cursor_pos` is given, the
  translated `cursor_pos`. Positions are composed over all pipeline stages
  (`correct`, main, `pass2`–`pass4`) in both directions.
- The `check` subcommand now verifies the `inputPos`, `outputPos` and
  `cursorPos` expectations of YAML tests. Mismatches are reported in a separate
  "Position Mismatches" column and don't count as translation failures.
- A table (including whatever it pulls in via `include`) mixing `before` and
  `after` for the same `endmodephrase` class, or for `endcapsphrase`, is now
  rejected as a table error instead of silently keeping only the last one seen.
- `Translator::with_search_path` looks tables up in a caller-supplied list of
  directories instead of reading `LOUIS_TABLE_PATH`, for a host application
  that manages its own table locations. `Translator::new` is unchanged and
  remains the `LOUIS_TABLE_PATH` shorthand. Table lookup adds no directories of
  its own to the list it is given.
- `louis parse`, `translate` and `trace` search the named table's own directory
  first, so a table given by path can `include` one sitting next to it without
  that directory being on `LOUIS_TABLE_PATH`. Unlike liblouis, which rebases on
  the including table at every level, the directory stays on the search path for
  nested includes too. This is a convenience of the command line tool; see
  `doc/adr/0015-table-lookup.org` for how table lookup differs from
  liblouis generally.

### Removed
- `TranslationResult::spacing` and the empty `SpacingInfo` struct. The field was
  never populated and liblouis is considering dropping the parameter altogether
  (liblouis/liblouis#496).

### Fixed
- The multipass attribute `$a` (any character) now matches. A `correct`,
  `context` or `pass2`--`pass4` test containing it never fired before.
- One unusable `tests:` block in a YAML test file no longer discards the whole
  file. A block whose table fails to load or compile is reported on stderr,
  naming the file, and the other blocks in that file still run.
- A YAML test file's `table:` may now name several tables as a comma separated
  list, `hbo-ihbc-rules.uti,braille-patterns.cti`.
- A `context`, `correct` or `pass2`--`pass4` rule whose action copies the
  replacement brackets with `*` now consumes everything its test matched, not
  just the bracketed part. liblouis' `passDoAction` advances the cursor to the
  end of the whole match for such a copy action, discarding what it had already
  copied ahead of the brackets; every other action stops at the end of the
  brackets instead. Rules that collapse the cells surrounding a bracket into
  one, such as the Greek diphthong rules `pass2 @1[%accent]@24 *@126`, left
  those surrounding cells in the output before.
- A contraction next to another contraction no longer blocks a `partword` rule
  in backward translation. Backward word-boundary checks classify the
  neighbouring braille cell, and the letter class they consult was seeded only
  from character definitions and `always` rules, so a cell produced by any other
  contraction opcode counted as no letter at all and a neighbouring `partword`
  never fired. The whole word-family now contributes its dots to that class. A
  contraction spelling non-letters still hits the same gap; see the
  backward-boundary entry under "Known gaps" in `TODO.org`.
- Competing translation rules are now ranked by the number of characters they
  consume first, and only then by the `before`/`after` conditions they carry. The
  two were summed into a single weight, so a rule with enough conditions could
  beat a longer match.
- A translation rule that displaced a lower-precedence rule at the same trie node
  lost its `before`/`after` conditions from its weight, so it was ranked as if it
  were unconditional.
- `comp6` rules are now looked up case sensitively. Previously `comp6 T 23457`
  never applied to `T`, so capitals lost their dot 7 form in computer braille.
- Fixed three issues found by Shielder/OSTIF's security audit: a crafted table
  with a circular or overly deep `include` chain could overflow the stack
  (finding 6.1); a pattern with nested quantifiers (e.g. `(a+)+b`) could make
  the `match`/`context` regexp engine take exponential time on a non-matching
  input, now replaced with a linear-time Pike VM (finding 6.2); and a
  double-negated `match`/`context`/`pass2`-`pass4` pattern (e.g. `!!a`) panicked
  at table-compile time instead of being rejected as a parse error (finding
  6.3).
- YAML `inputPos`/`outputPos` lists may now contain negative values; previously
  the whole test file failed to load. liblouis writes `-1` for an input position
  with no output position to point at, which we express as position 0, so the
  value is normalized when the test file is read.
- A `nocross` rule is now only rejected when it would cross a hyphenation break
  of the *whole word* it's part of (mirroring liblouis's `syllableBreak`). This
  check is now also forward translation only, matching liblouis
  (back-translation never consults it).
- YAML test files' `display`/`table` fields are now correctly recognized as an
  inline table by their YAML scalar style (block literal `|` or folded `>`)
  instead of guessing from whether the value happens to contain a newline.
- The `display` opcode's dots-to-character mapping is now also built correctly
  for backward translation.
- The `display` opcode's dots operand is now parsed as a single braille cell,
  as required by the liblouis spec.
- `dots_classes`'s `letter` class (used for backward-translation word-boundary
  checks) now also includes the dots of alphabetic `always` rules, not just
  `letter`/`lowercase`/`uppercase` opcodes.
- `letsign`, `nocontractsign` and `nonumsign` are now handled in backward
  translation. The indicator cell is consumed rather than read as whatever
  character definition shares its dots, and the `word`/`sufword`/`prfword`/
  `begword` rules are suppressed over the run of letter cells that follows, so
  the cells an indicator marks as spelled-out letters are no longer claimed by a
  contraction. The cell is only consumed ahead of a letter or sign cell, since a
  table may well use the same dots for an ordinary punctuation character.
- `contraction` rules are now compiled for forward translation only. liblouis
  gives the opcode no dots operand and keys its backward rule chains on cells, so
  the rule is never reachable backward there; we synthesized dots from the
  characters' own definitions in both directions, which additionally required a
  character definition that a `noback` chardef legitimately withholds.
- The `match`/`context` pattern parser now scopes `|` (alternation) over the
  whole surrounding sequence of tokens, matching standard regex precedence
  (concatenation binds tighter than alternation) and liblouis's own semantics.
- `base uppercase`/`base lowercase` (case-pairing) rules now also register the
  derived character in the `letter` character class, matching what the direct
  `uppercase`/`lowercase` opcodes already do.
- `partword` rules now fire when the pattern is preceded or followed by a letter
  (i.e. anywhere inside or adjacent to a word), matching the liblouis semantics.
- Unicode NFC normalization is no longer applied to input text or trie patterns.
  The normalization was causing spurious mismatches for tables that define rules
  for standalone combining characters (IPA, Hebrew, Yiddish).
- Whitespace detection now uses the table's own `space` class instead of Rust's
  built-in `char::is_whitespace()`.
- `before CLASS always` and `after CLASS always` constraints are now enforced
  during translation.
- `before`/`after` class constraints now work correctly in backward translation.
  Constraints now check against the corresponding braille character set when
  translating backward.
- Letter-sign isolation was incorrectly firing for isolated letters preceded by
  another letter (e.g. the final letter of `:bc`) or preceded by a space (word
  boundary, e.g. the "I" in "I'm"). The condition is now: fire only when the
  letter is isolated (not followed by another letter) AND its preceding
  character, if any, is neither a space nor a letter.
- The `` ` `` (beginning-of-input) and `~` (end-of-input) test anchors are
  now enforced for `context`/`correct`/`pass2`/`pass3`/`pass4` rules.
- The `^` boundary attribute inside `match` opcode patterns (e.g.
  `%[_~^]`, meaning "space, sequence-delimiter, or string boundary") is
  now enforced instead of silently contributing nothing.
- Fixed a latent infinite loop (stack overflow) in the regexp engine:
  a `*`/`+`-quantified pattern whose body always matches zero-width
  caused the matcher to recurse forever without ever advancing,
  instead of terminating after one attempt.
- `nocross` rules with no plain counterpart (the common case, e.g. liblouis'
  `nocross always en`) were never applied at all: they only competed for a
  position when a plain rule also matched there. They now compete for the
  position on their own.
- The `noletsign` opcode (letters that must never themselves be preceded by
  a letter sign) was parsed but silently ignored.
- A zero-length `context`/`match` action (e.g. liblouis' `$d[]$l`, used to
  insert a letsign between a digit and a single trailing letter) re-enters
  the translation loop at the same position without advancing, which caused
  any indicator scheduled there (letsign, numsign, capsletter, ...) to be
  emitted again on that second visit. Indicators are now emitted at most
  once per position.

## [0.2.8] - 2026-06-29

### Fixed
- `litdigit` rules now take precedence over `digit` rules in forward
  translation. In literary braille tables both opcodes are often present for the
  same character: `digit` carries the computer-style dot pattern used for
  backward translation, while `litdigit` carries the literary form used in
  numeric mode. Previously the winner was determined by insertion order, which
  caused Hungarian numbers to be translated with the wrong dot pattern.
- `\xHHHH` Unicode escape sequences in the test and action operands of
  `correct`, `pass2`, `pass3`, and `pass4` rules are now decoded correctly.
- `\xHHHH` escape sequences in YAML test file expected values are now decoded.
  liblouis test files use this non-standard syntax even in single-quoted YAML
  strings; our test runner now matches liblouis's own behaviour.

### Added
- Implement emphasis (typeform) indication: `emphletter`, `begemphword`,
  `endemphword`, `begemphphrase`, `endemphphrase`, `begemph`, `endemph`,
  `emphmodechars`, and `noemphchars` are all supported. When multiple emphasis
  classes open or close at the same position their indicators are ordered
  according to the liblouis stack rule (the class that closes last opens first).
- Implement computer braille: `comp6` rules are now activated only inside
  computer braille regions instead of firing unconditionally. Computer
  braille regions are detected from the `computer_braille` typeform and
  from `compbrl` pattern matches (which expand to the surrounding word).
  `begcomp` and `endcomp` indicators are emitted at region boundaries.
- The library now has a basic API that covers both simple and advanced use
  cases. See `translator.translate` and `translator.translate_with_options` in
  `lib.rs`.
- Implement (at least partly) the `largesign` opcode.
- Implement the basic behaviour of the `decpoint` and `hyphen` opcode.
- Add `trace` as a separate command (instead of `translate --tracing`)
- Add an option to change the style of the traces
- Normalize all input text to NFC Unicode form before translation. Users can
  supply NFD or NFC text and get correct output for tables that define rules for
  precomposed characters. Note: tables that define rules for standalone
  combining characters (IPA, Hebrew, Yiddish) are currently broken by NFC.

### Changed
- Braille indication (numeric, uppercase, letter sign, no-contract) is now
  pre-computed from the input text before the translation loop begins. Each
  indicator runs as a single pass over the input and records which events fire
  at each character position; the translation loop consults an immutable
  per-position array instead of advancing mutable state machines in parallel.
  User-supplied typeform annotations (`TextAttribute`) are merged into the same
  array, unifying built-in and typeform indication under one mechanism.
- `always` rules now correctly take precedence over character-definition
  opcodes (`letter`, `punctuation`, `sign`, etc.), matching liblouis
  behaviour. Previously both had equal precedence, so whichever appeared
  first in the table won — meaning `always` rules intended to override a
  character definition were silently ignored when the definition came from
  an included file. This fixes translation for many tables.
- When showing a trace of a translation show all rules in one table,
  instead a table for each stage.
- `begnum` now correctly matches non-word indicator characters (e.g.
  `#`, `(`) preceded by space or punctuation, matching the C liblouis
  behaviour (`beforeAttributes & (CTC_Space | CTC_Punctuation)`).
- `endnum` now correctly matches any indicator character preceded by a
  digit, with no constraint on what follows, matching the C liblouis
  behaviour (`beforeAttributes & CTC_Digit`).

### Fixed
- Handle numbered character classes in match regular expressions
  correctly instead of treating them as by order of definition
  character class.
- Make sure the matching of word and always rules is case insensitive
  (and gets precedence).
- Fix midnum handling: multiple `midnum` opcodes now all take effect
  (previously each one overwrote the previous), and the look-ahead
  correctly checks the character after the midnum character.

## [0.2.7] - 2026-02-10

### Added
- Implement regexp grouping as it is used in match opcodes.
- Add support for the `prepunc` and `postpunc` opcode.
- Implement regexp negation simply by rewriting the regexp AST into
  more basic negations like *not a character* or *not a character
  class*.

### Changed
- Convert all the Braille types into their own types using the [new
  type pattern](https://effective-rust.com/newtype.html).
- Since we no longer combine all regexps into one big one each regexp
  now just optionally returns one Translation. So
  `CompiledRegexp::find` returns Option now instead of a (possibly
  empty) Vec.

### Fixed
- Fixed the parsing of in alternation expressions `match` rules, i.e.
  `match a|b foo - 26`.
- Fix the parsing of the `swapdd` operands.
- Fix the parsing of the `grouping` braille tuple.
- Fix a problem with the '.' quantifier in Context and Multipass
  regular expressions.

## [0.2.6] - 2026-01-27

### Changed
- Migrate to `cargo release`.

## [0.2.5] - 2026-01-27

### Added
-   Add support for context opcodes. Everything works except for
    negation.
-   Add support for variables in context and multipass opcodes.
-   Add proper support to display `match`, `correct`, `context` and
    all the multipass rules.

## [0.2.4] - 2026-01-16
### Added
-   Add support for a translation pipeline. This simplifies the code and
    improves back-translation, where the pipeline is just applied in
    reverse.
-   Add support for multipass opcodes. Everything works except for
    negation and variables.
-   Migrate to a virtual machine based regular expression engine, because
    the NFA based engine was way too slow.
-   Add support for what liblouis calls *character attributes* in match
    patterns. They are essentially named character classes, like
    *digit*, *letter*, *lowercase*, etc.
### Removed
-   The NFA based regular expression engine.

## [0.2.3] - 2025-12-04
### Added
-   Implement support for the multipass opcodes, at least for the ones
    that do not require regular expressions, e.g. rules like
    
        pass2 @123 @15
    
    should work now.
-   Tracing now works across all translation stages. If any rules for
    pre and post translations are defined these translations are also
    shown.

## [0.2.2] - 2025-12-01
### Fixed
-   Fix an infinite loop when back-translating `correct` rules.

## 0.2.1
### Changed
-   Make it clear that the library API is unstable.

<!-- next-url -->
[Unreleased]: https://github.com/liblouis/louis-rs/compare/v0.4.4...HEAD
[0.4.4]: https://github.com/liblouis/louis-rs/compare/v0.4.3...v0.4.4
[0.4.3]: https://github.com/liblouis/louis-rs/compare/v0.4.2...v0.4.3
[0.4.2]: https://github.com/liblouis/louis-rs/compare/v0.4.1...v0.4.2
[0.4.1]: https://github.com/liblouis/louis-rs/compare/v0.4.0...v0.4.1
[0.4.0]: https://github.com/liblouis/louis-rs/compare/v0.3.1...v0.4.0
[0.3.1]: https://github.com/liblouis/louis-rs/compare/v0.3.0...v0.3.1
[0.3.0]: https://github.com/liblouis/louis-rs/compare/v0.2.8...v0.3.0
[0.2.8]: https://github.com/liblouis/louis-rs/compare/v0.2.7...v0.2.8
[0.2.7]: https://github.com/liblouis/louis-rs/compare/v0.2.6...v0.2.7
[0.2.6]: https://github.com/liblouis/louis-rs/compare/v0.2.5...v0.2.6
[0.2.5]: https://github.com/liblouis/louis-rs/compare/v0.2.4...v0.2.5
[0.2.4]: https://github.com/liblouis/louis-rs/compare/v0.2.3...v0.2.4
[0.2.3]: https://github.com/liblouis/louis-rs/compare/v0.2.2...v0.2.3
[0.2.2]: https://github.com/liblouis/louis-rs/compare/v0.1.0...v0.2.2
