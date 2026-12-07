# louis-rs vs. liblouis

This document retains the upstream baseline. Measurements and compatibility
overrides for this fork are recorded separately in
[COMPATIBILITY_PATCHES.md](../COMPATIBILITY_PATCHES.md); the counts below do not describe
the patched source.

louis-rs is a from-scratch Rust reimplementation of [liblouis](https://liblouis.io/),
not a port: the data structures and algorithms are different, the tables and the test
suite are the same. It translates in both directions with every table liblouis ships.

This document lists what we know louis-rs does differently from liblouis, so you can
tell whether that affects you before you switch. Anything not listed here should
behave the same as liblouis, and if it doesn't, that's a bug:
[report it](https://github.com/liblouis/louis-rs/issues).

## How close

Measured at louis-rs `8d4de3f` against liblouis `f1aacd88` plus the open pull requests
[#2176](https://github.com/liblouis/liblouis/pull/2176),
[#2190](https://github.com/liblouis/liblouis/pull/2190),
[#2194](https://github.com/liblouis/liblouis/pull/2194),
[#2196](https://github.com/liblouis/liblouis/pull/2196),
[#2197](https://github.com/liblouis/liblouis/pull/2197),
[#2232](https://github.com/liblouis/liblouis/pull/2232) and
[#2255](https://github.com/liblouis/liblouis/pull/2255), which adds the `display:` keys
that tests relying on liblouis's display fallback need. Without #2196 and #2197,
`it-it-comp6.utb` and `th-g2.ctb` don't load (see `_N` in
[Differences_From_Liblouis.md](Differences_From_Liblouis.md)).

|                                |                |
|--------------------------------|----------------|
| Assertions run                 | 2 242 770      |
| Pass                           | **99.5%**      |
| Fail                           | 143 (0.006%)   |
| Expected failure               | 0.5%           |
| Skipped                        | 2 323          |
| Tables that compile            | all but one    |

Forward and backward combined. "Expected failure" means tests liblouis itself marks as
failing (`xfail`), and louis-rs fails them too. Going the other way, 28 tests that
liblouis marks as failing pass in louis-rs, spread over 14 files. "Skipped" are tests
louis-rs doesn't run, outside the other figures: the `display`, `hyphenate` and
`hyphenateBraille` test modes, and the tests of liblouis's output buffer
(`maxOutputLength`).

Reproduce the assertion figures with the following. liblouis generates
`nl-NL-g0.utb` and `nl-chardefs.uti` from their `.in` files with m4 when it builds, so
in a checkout that hasn't been built, run `m4 -G nl-NL-g0.utb.in > nl-NL-g0.utb` and
the same for `nl-chardefs.uti` in `tables/` first; otherwise the Dutch tests don't run.

```sh
export LOUIS_TABLE_PATH=~/src/liblouis/tables:~/src/liblouis
cargo run --release -- check \
    ~/src/liblouis/tests/braille-specs/*.yaml \
    ~/src/liblouis/tests/yaml/*.yaml --summary
```

and the table figure, which compiles each table on its own in both directions as
liblouis's `lou_checktable` does, with:

```sh
cargo build --release
export LOUIS_TABLE_PATH=~/src/liblouis/tables
for f in ~/src/liblouis/tables/*.{ctb,utb,uti,tbl,cti,dis}; do
    ./target/release/louis check-table -q "$f" || echo "$f"
done
```

The few files it lists are fragments that only work when included in another table;
liblouis can't compile them on their own either. The one exception is `ht-g1.utb`: it
includes `fr-bfu-comp6-puncs-math.uti`, whose `base uppercase \x00C5 \x00e5` needs a
definition of "å" that `ht-g1.utb` doesn't have. louis-rs refuses a `base` rule whose
base character isn't defined; liblouis compiles the table, and translates "å" as
`'\x00e5'`
([liblouis/liblouis#2261](https://github.com/liblouis/liblouis/issues/2261)).

## Deliberate differences

Some differences are decisions rather than gaps: table lookup through
`LOUIS_TABLE_PATH`, display tables that must be named explicitly, `$w`–`$z`
attributes, `_N` only before or after the tests it steps over, a negated `context` test
that takes its character backward too, no `maxOutputLength`, backward word emphasis
that stops before the space, and the six unimplemented opcodes. They're collected in
[Differences_From_Liblouis.md](Differences_From_Liblouis.md), each with a migration path.

## The liblouis API in louis-rs

Python bindings live in [louis-py](https://github.com/liblouis/louis-py), a C API
in [louis-capi](https://github.com/liblouis/louis-capi): `louis_*` functions of its
own, not a replacement for `lou_*` ([ADR-0023](adr/0023-c-api.org)). It covers
what BRLTTY and TalkBack need; its README lists what is missing.

| liblouis                                              | louis-rs                                                                                      |
|-------------------------------------------------------|-----------------------------------------------------------------------------------------------|
| `lou_translate`, `lou_translateString`                | `Translator::translate_with_options`, or `translate` for just the output                      |
| `lou_backTranslate`, `lou_backTranslateString`        | The same, with a `Direction::Backward` translator                                              |
| `inputPos`, `outputPos`, `cursorPos`                  | `TranslationResult::input_positions`, `output_positions`, `cursor_position`; four known mismatches across the whole suite |
| `typeform`, forward and backward                      | `Emphasis`, as spans of named classes: `TranslationOptions::with_emphasis` going in, `TranslationResult::emphasis` coming out |
| `lou_getEmphClasses`, `lou_getTypeformForEmphClass`   | `Translator::emphasis_classes`; spans name their class, so no typeform bits are needed           |
| `lou_compileString`                                   | `Translator::from_table_source` compiles a whole table from a string; no adding rules to a table already loaded |
| `lou_checkTable`                                      | `Translator::new` returns the error; `louis check-table` on the command line                    |
| `lou_setDataPath`, `lou_registerTableResolver`        | `Translator::with_search_path`; there's no resolver callback                                   |
| `lou_findTable`, `lou_findTables`, `lou_indexTables`  | `louis::metadata::Index`; it only returns tables that match every pair of the query, it doesn't rank them the way liblouis does |
| `lou_getTableInfo`, `lou_listTables`                  | Missing                                                                                        |
| `lou_hyphenate`, `lou_translatePrehyphenated`         | Missing. `lou_hyphenate` is waiting for a user, see [ADR-0022](adr/0022-hyphenate-chartodots-dotstochar.org); hyphenation inside translation (`nocross`) works |
| `lou_charToDots`, `lou_dotsToChar`                    | Missing, waiting for a user; they will go on `BrailleEncoding` ([ADR-0022](adr/0022-hyphenate-chartodots-dotstochar.org)) |
| Logging (`lou_registerLogCallback`, `lou_setLogLevel`, …) | The [`log`](https://docs.rs/log) crate                                                    |
| `lou_free`, `lou_version`, `lou_charSize`, …          | Not needed in Rust                                                                             |

**Translation modes** (`TranslationMode`): `noContractions`, `compbrlAtCursor`,
`compbrlLeftCursor`, `noUndefined` and `partialTrans` work. `dotsIO` and `ucBrl` choose
liblouis's output encoding and have no counterpart: louis-rs writes Unicode braille,
which is what `dotsIO | ucBrl` gives, unless given a `BrailleEncoding`.

## Known wrong output

If you translate one of the languages below, these are the errors to expect. Failure
counts are the `Failure` lines `check` prints for each file, rounded.

| Tables                                | Failing | What goes wrong                                                                                                                                                                       |
|---------------------------------------|--------:|---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| Russian (`ru`)                        |     ≈52 | Forward, the alphabet indicators repeat ("ВДНХ" gives ⠘⠘⠘⠺⠘⠘⠘⠙…, not ⠘⠘⠺⠙⠝⠓, and "HАH" ⠨⠓⠘⠘⠁⠨⠓): several zero-width `context` rules fire at one position, where liblouis fires one ([#107](https://github.com/liblouis/louis-rs/issues/107)). Backward, the negated `context` test that ends a sequence of capitals or Latin letters takes the cell after it, so ⠲ comes out as itself ("ВДНХ⠲"); a deliberate difference, see [liblouis#2252](https://github.com/liblouis/liblouis/issues/2252). |
| German detailed (`de-g0-detailed`, `de-g1-detailed`), backward |       3 | After a number, ⠠ is read as an apostrophe (⠼⠓⠠⠋⠁⠉⠓ gives "8'fach", not "8fach"). |
| everything else                       |     ≈85 | 24 files, each with 20 failures or fewer.                                                                                                                                    |

**Backward translation** is where louis-rs is weakest. The word-boundary checks
(`word_start` and friends) only work forward, and backward
`capsletter`/`begcapsword` fails in `hu-hu-g1` ([#4](https://github.com/liblouis/louis-rs/issues/4)).

## Not yet measured

About 40 blocks in liblouis's YAML files don't run, because their table or include
can't be found, their YAML doesn't parse, or, in three of liblouis's own multipass
tests, a `_N` steps back into a bracket. Those tests report neither pass nor fail;
the list is under "Test suite gaps" in [TODO.org](../TODO.org). The `hyphenate`,
`hyphenateBraille` and `display` test modes aren't run either; they're counted as
skipped.

---

Working notes live in [TODO.org](../TODO.org); design decisions and the reasoning
behind them in [doc/adr/](adr/README.org); speed in
[Translation_Performance.md](Translation_Performance.md).
