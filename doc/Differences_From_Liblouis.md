# Deliberate differences from liblouis

louis-rs aims to be as compatible with [liblouis](https://liblouis.io/) as makes
sense: same tables, same YAML tests, same output. This document collects the
places where it deliberately does something else, and why.

Gaps that are merely unfinished work live in
[Liblouis_Parity.md](Liblouis_Parity.md) instead. Everything here is a decision,
not a to-do.

Each difference names its **migration path**: how someone moving off liblouis
gets the output they had. A difference without one is not finished
([ADR-0018](adr/0018-parity-or-migration-path.org)), and "none yet" below marks
the work that is still owed.

## Table lookup

Tables are looked up in `LOUIS_TABLE_PATH`. This is **not** liblouis's
`LOUIS_TABLEPATH`: the names differ by an underscore, and so does the format.
`LOUIS_TABLE_PATH` is separated by the platform path separator, a colon on Unix,
the way `PATH` is; `LOUIS_TABLEPATH` is separated by commas. Exporting one has no
effect on the other, and a comma separated value handed to louis-rs is read as a
single directory whose name contains commas.

They are kept apart deliberately, because the separator is not the only
difference: louis-rs does not search liblouis's compiled-in install locations,
nor the `<dir>/liblouis/tables/` form of each entry, so the same directories can
legitimately resolve differently under the two implementations.

A table named on the command line is looked up in its own directory first, so a
table can include one sitting next to it without that directory being on
`LOUIS_TABLE_PATH`:

```shell
$ louis check-table /some/where/top.utb   # finds an "include base.utb" next to it
```

Without a `LOUIS_TABLE_PATH`, `louis` looks in the current directory and then among the
liblouis tables that come with it.

These steps belong to the command line tool. The library resolves names
against the search path it is handed and nothing else, so an application owning
its own tables passes their directories to `Translator::with_search_path`.

The library can also do without directories, which liblouis cannot: with the feature
`tables` the liblouis tables are built in (`BundledTables`), and an application can
supply the text of its own tables through a `TableProvider`.

**Migration path:** none yet. Rename `LOUIS_TABLEPATH` to `LOUIS_TABLE_PATH`,
replace its commas with colons, and name the install directory explicitly if you
relied on it. louis-rs does not yet notice a `LOUIS_TABLEPATH` it is ignoring;
a diagnostic for that is the missing piece.

## Display tables, or braille encodings

A display table maps braille cells to the characters they are shown as: a braille
encoding, as louis-rs calls it (`BrailleEncoding`), such as ASCII braille. liblouis
takes it from the first table of a table list, so a table that includes one of
its own sets it: `da-dk-g28.ctb` includes `da-dk-octobraille.dis`, and liblouis
therefore renders Danish braille in that CP1252 encoding.

louis-rs does not. Braille is read and written as Unicode braille (U+2800) unless
an encoding is named explicitly, whether or not the translation table includes a
display table:

```shell
$ louis translate da-dk-g28.ctb "ørene"
⠪⠷⠫
$ louis translate --braille-encoding da-dk-octobraille.dis da-dk-g28.ctb "ørene"
øàë
```

Unicode braille is the more useful default for reading dot patterns off a
terminal, and coupling the display table to the translation table is a liblouis
design wart rather than something worth reproducing. The library takes the
encoding through `Translator::with_braille_encoding`, `louis` through
`--braille-encoding` (or `--display`), and the YAML test harness through a test's
`display:` key.

The mapping is a stage of the pipeline like any other, so `trace` names the
`display` rule behind each character:

```shell
$ louis trace --braille-encoding da-dk-octobraille.dis da-dk-g28.ctb "ørene"
øàë
┌───┬──────┬────┬───────────────┬─────────┐
│   │ From │ To │ Rule          │ Stage   │
├───┼──────┼────┼───────────────┼─────────┤
│ 1 │ ø    │ ⠪  │ lowercase ø ⠪ │ Main    │
│ 2 │ re   │ ⠷  │ partword re ⠷ │ Main    │
│ 3 │ ne   │ ⠫  │ partword ne ⠫ │ Main    │
│ 4 │ ⠪    │ ø  │ display ø ⠪   │ Display │
│ 5 │ ⠷    │ à  │ display à ⠷   │ Display │
│ 6 │ ⠫    │ ë  │ display ë ⠫   │ Display │
└───┴──────┴────┴───────────────┴─────────┘
```

Without an encoding, translating to braille ends in a Unicode braille stage instead.
It has no rules, so the trace doesn't show it.

**Migration path:** name the display table, as a `BrailleEncoding`. The liblouis
YAML tests that relied on the fallback are changed to name theirs, with a
`display:` key: liblouis [#2102](https://github.com/liblouis/liblouis/pull/2102)
fixed three, [#2216](https://github.com/liblouis/liblouis/pull/2216) the rest.
For an application, none yet: louis-rs does not say when a translation table
brings display rules that it is ignoring.

## A cell with virtual dots and no `display` rule

A table can give a cell virtual dots (9 to F) to tell it apart from another, as
`en-ueb-g2.ctb` writes the no-break space as a blank cell with dot A. A braille
encoding with a `display` rule for the cell, virtual dots and all, shows it by that
rule. Without one, liblouis writes the print character instead, the no-break space
itself, which is no braille. louis-rs shows the cell without its virtual dots, by the
encoding's rule for that: a blank cell, a space in BRF.

**Migration path:** where the print character is wanted, add a `display` rule for the
cell to the encoding, such as `display \x00a0 a` with `include text_nabcc.dis`.

## The `dotsIO` and `ucBrl` modes

In liblouis, `dotsIO` makes a translation write, or read back, dot patterns rather than
the display table's characters, and `ucBrl` with it makes those dot patterns Unicode
braille. louis-rs has no such modes: braille is Unicode braille unless a
`BrailleEncoding` is named, so every translation already does what `dotsIO | ucBrl`
does. That includes dropping the virtual dots (9 to F) a table writes, which Unicode
braille has no room for. `dotsIO` alone gives liblouis's dot values, `0x8000` plus a bit
per dot, which screen readers such as NVDA and TalkBack use to drive a braille display.

**Migration path:** drop the modes. For Unicode braille, use a `Translator` without a
`BrailleEncoding`; for a display table's characters, use one with it. For dot values,
subtract `0x2800` from each cell of Unicode braille: bit 0 is dot 1, bit 7 dot 8,
the bits `dotsIO` gives without its `0x8000`. The same holds for the C API,
[louis-capi](https://github.com/liblouis/louis-capi).

## Attributes `$w`, `$x`, `$y` and `$z`

In multipass and `correct`/`context` rules, `$w` to `$z` name the first four
user-defined character classes by the order of their `attribute` rules. louis-rs
does not implement them. They are slated for removal upstream
([liblouis#948](https://github.com/liblouis/liblouis/issues/948)), because a rule
whose meaning depends on declaration order is brittle.

**Migration path:** rewrite the rules with the class's own name. Proposed for
`th-g1.utb`, `th-g1.uti` and `th-g2.ctb` in
[liblouis#2195](https://github.com/liblouis/liblouis/pull/2195); still to be done
upstream for `da-dk-g16`, `da-dk-g26` and their variants, `es-g2.ctb`,
`sv-6common.uti` and the `zhcn` tables. Until then those rules are silently dropped.

## `_N` only before or after the tests it steps over

In a multipass, `correct` or `context` test, liblouis's `_N` steps the cursor back N
characters, anywhere in the test. louis-rs accepts it in two places only, where it
means something a regular expression can say: before the tests that consume
characters, as a look-behind (`_$l["ound"]`: "ound" after a letter), and after them at
the end, as a look-ahead (`"ใคร"!%ToneAndVowels_`: "ใคร" not followed by a vowel or
tone mark, which stays unconsumed). Variable tests may stand anywhere, and the
characters stepped over must be covered by tests of fixed width. Anything else, a `_N`
between consuming tests or one that steps into a bracket, is a parse error, and the
table does not load.

In liblouis's corpus three rules used `_N` otherwise, and in each case the rule was
either redundant or a fragile way of saying something simpler.

**Migration path:** upstream fixes for the tables:
[liblouis#2196](https://github.com/liblouis/liblouis/pull/2196) for
`it-it-comp6.utb` and [#2197](https://github.com/liblouis/liblouis/pull/2197) for
`th-g2.ctb`. Three inline tables in liblouis's own multipass tests still step back
into a bracket and don't load; a liblouis change to test the same with the two
supported forms is still owed. A table outside the corpus fails with
`'_' must come before the tests it steps back over, or after them at the end, and step
over tests of fixed width only`, naming the line.

## No negated strings of more than one character in `context` rules

In a multipass, `correct` or `context` test, liblouis negates a string or dots test as a
whole and still consumes its characters: `!"ab"` takes any two characters except "ab".
louis-rs rejects a negated string or dots of more than one character with a parse
error, and the table does not load ([ADR-0025](adr/0025-negation.org)). A negated
single character works as in liblouis.

**Migration path:** not needed for the corpus, which has none. A table using one fails
with `negating a string or dots of more than one character is not supported`, naming
the line. If a table needs it, it can be supported by spelling it out as alternatives
(`!"abc"` is `[^a].. | a[^b]. | ab[^c]`), see the ADR.

## A negated test in a `context` rule takes one character backward too

liblouis's manual says of `!` in a test: "`!$d` is true only if the character is NOT a
digit", a test on one character, as `[^0-9]` in a regular expression. louis-rs does
that in both directions. Back-translating, liblouis instead lets a negated attribute
test succeed without taking a cell, so the cell after it is translated by its own rule.
`ru-litbrl.ctb` relies on this to end a Latin capitals sequence with `nofor context
#5=3[!%upperlatin] *#5=0`: for `⠨⠨⠁⠃⠤⠉` liblouis gives `AB-ц`, louis-rs `AB⠤ц`, as
the rule's `*` copies the cell it took. Most of the 22 remaining back-translation
failures in liblouis's ru, uk and bel tests come from this.

**Migration path:** none yet. The tables need to end the sequence with a rule that
takes no cell, depending on which reading of `!` liblouis settles on
([liblouis#2252](https://github.com/liblouis/liblouis/issues/2252)).

## No search test `/`

In a multipass, `correct` or `context` test, liblouis's `/` searches the rest of the
input for the tests that follow it. louis-rs does not implement it. The manual gives
it two sentences and no example, so it leaves open how far the search reaches and
which tests may follow; in liblouis, a `` ` ``, `~` or another `/` after it makes
translation hang ([liblouis#2280](https://github.com/liblouis/liblouis/issues/2280)).

**Migration path:** not needed for the corpus: no table or test in liblouis uses it.
A table with one fails to load with `invalid multipass operand: invalid test`,
naming the line.

## No `maxOutputLength`

liblouis writes into an output buffer the caller provides, and stops when it is full,
reporting how much input it used. Its YAML tests check this with `maxOutputLength` and
`realInputLength`. louis-rs returns a `String`, which grows as needed, so there is no
buffer to overflow and no option to limit the output; `louis check` skips these tests.

**Migration path:** a caller that needs a limit can truncate the output, and find the
input consumed with the position map.

## Emphasis indicators are read without a typeform

Back-translating, liblouis reads `emphletter`, `begemphword`, `endemphword`,
`begemphphrase` and `endemphphrase` only when the caller passes a typeform buffer;
without one, their cells are read as the characters that share them, or spelled as
undefined cells ([liblouis#2183](https://github.com/liblouis/liblouis/issues/2183)).
louis-rs always reads them, so the text doesn't depend on whether the typeform is asked
for. Where an indicator's cells are also a character's, it reads them as the indicator
only where it ends open emphasis, or starts emphasis at the start of a word that follows,
and as the character elsewhere (ADR-0034): Dutch ⠸⠀⠃ is "_ b", ⠸⠃ an emphasized "b".

**Migration path:** none needed where liblouis is given a typeform buffer. Without one,
liblouis's text differs where an indicator stands.

## A word's emphasis ends before the space

Back-translating, an emphasis indicator for a word without an end indicator emphasizes
the word up to the next space. liblouis also emphasizes that space, since it ends the word
only after writing it: for `⠨⠂⠮ ⠯` it gives italic over "the ", and for `⠨⠂ ⠨⠄` an
italic space. louis-rs leaves the space plain, as the forward translation would read it.
Eight cases in liblouis's `backtranslation_emphasis.yaml` expect the space emphasized
([liblouis#2191](https://github.com/liblouis/liblouis/issues/2191)).

**Migration path:** where liblouis's typeform is needed, extend each emphasis span of a
word that ends right before a space by that space.

## `base` rules need a defined base character

liblouis accepts a `base` rule whose base character is not defined, and the
derived character then has no dots of its own. louis-rs rejects the table with
`base character 'å' of 'Å' not defined`. A definition for one direction
(`noback`, `nofor`) is enough: backward, a `base` rule whose base is defined
`noback` simply has nothing to derive. In liblouis's corpus only `ht-g1.utb` is
affected (å, ó and ø, through `fr-bfu-comp6-puncs-math.uti`).

**Migration path:** define the base character. For `ht-g1.utb` see
[liblouis#2190](https://github.com/liblouis/liblouis/pull/2190).

## `repword` separators

liblouis accepts a `repword` or `rependword` separator of several characters.
louis-rs accepts only one character and rejects a longer separator with a parse
error ([ADR-0020](adr/0020-repword.org)). Reduplication is written with a single
hyphen, and the only table using these opcodes, `ms-my-g2.ctb`, uses `-`.

**Migration path:** not needed for the corpus. A table using one fails to load
with `expected a single char, got Some("--")`.

## Opcodes not implemented

`uplow`, `locale`, `backmatch`, `compdots`, `nobreak` and `macro` are not
implemented: two are deprecated upstream, three are undocumented in liblouis's own
manual, and none appears in any table or test in liblouis's corpus
([ADR-0012](adr/0012-unimplemented-opcodes.org)).

**Migration path:** not needed for the corpus. A table using one fails to load
with `opcode expected, got Some("uplow")`.

`exactdots` and `grouping`, both meant for liblouisutdml's math processing, are
not implemented either and no table uses them. They are parsed and ignored, so a
table with one still loads; a multipass rule using a grouping (`{name`, `}name`)
fails to parse ([ADR-0012](adr/0012-unimplemented-opcodes.org)).
