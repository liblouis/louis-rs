# louis-rs: a liblouis re-implementation in Rust

louis-rs is a clean-room re-implementation of [liblouis](https://liblouis.io/),
the braille translator and back-translator, in Rust. It reads the same tables and
passes the same tests, but it is not a port: the data structures and the
translation algorithm are new, and the manual memory management behind most of
liblouis's CVEs is gone.

```shell
$ louis translate en-us-g2.ctb "It's about the blind"
⠠⠭⠄⠎⠀⠁⠃⠀⠮⠀⠃⠇
```

> [!NOTE]
> louis-rs is in beta and ready for wider testing: of the more than two million
> assertions in liblouis's own test suite that liblouis passes, it passes all but
> about 150, and the library API follows semantic versioning.
> Try it on your own texts and tables, and [report what
> breaks](https://github.com/liblouis/louis-rs/issues).

## What it does

Everything liblouis does to translate text to braille and back. Every table under
`tables/` that liblouis compiles, louis-rs compiles too, and translates through the
whole pipeline in both directions: `correct` rules, the main stage, `pass2` to `pass4`,
with hyphenation, emphasis, computer braille and the modes screen readers use. The
`louis` binary translates, traces which rule produced what, checks tables, runs
liblouis's YAML tests and finds tables by their metadata; see `louis help`.

## How it is built

-   a hand-rolled parser and a two-pass compiler for liblouis tables
-   a virtual-machine regexp engine behind the `match` and `context` opcodes, and
    a trie for everything else
-   hyphenation straight from liblouis's `.dic` files, with no external crate and
    no build step

## Documentation

-   [doc/Architecture.md](doc/Architecture.md) — the concepts and how a
    translation goes through them
-   [doc/Liblouis_Parity.md](doc/Liblouis_Parity.md) — how close louis-rs is to
    liblouis, and where the remaining failures are
-   [doc/Differences_From_Liblouis.md](doc/Differences_From_Liblouis.md) — where
    louis-rs deliberately does something other than what liblouis does, notably
    table lookup and display tables
-   [doc/adr/](doc/adr/README.org) — why the design is the way it is, one
    architecture decision record per file

## Build and try louis-rs

You need the [Rust tool chain](https://www.rust-lang.org/). Then:

    $ cargo install louis-cli

This installs the `louis` command. The library itself is the `louis-rs`
crate.

The liblouis tables come with it, so you can translate something right away:

    $ louis translate de-comp6.utb
    > Guten Tag
    ⠈⠛⠥⠞⠑⠝⠀⠈⠞⠁⠛

`trace` shows which rule produced each cell, and in which stage of the pipeline:

    $ louis trace en-us-g2.ctb
    > It's about the blind
    ⠠⠭⠄⠎⠀⠁⠃⠀⠮⠀⠃⠇
    ┌───┬───────┬─────┬─────────────────┬───────┐
    │   │ From  │ To  │ Rule            │ Stage │
    ├───┼───────┼─────┼─────────────────┼───────┤
    │ 1 │       │ ⠠   │ capsletter ⠠    │ Main  │
    │ 2 │ it's  │ ⠭⠄⠎ │ word it's ⠭⠄⠎   │ Main  │
    │ 3 │       │ ⠀   │ space   ⠀       │ Main  │
    │ 4 │ about │ ⠁⠃  │ word about ⠁⠃   │ Main  │
    │ 5 │       │ ⠀   │ space   ⠀       │ Main  │
    │ 6 │ the   │ ⠮   │ largesign the ⠮ │ Main  │
    │ 7 │       │ ⠀   │ space   ⠀       │ Main  │
    │ 8 │ blind │ ⠃⠇  │ word blind ⠃⠇   │ Main  │
    └───┴───────┴─────┴─────────────────┴───────┘

`check` runs liblouis's YAML test suites:

    $ louis check --summary ~/src/liblouis/tests/braille-specs/de-de-comp8.yaml
    ┌──────────────────┬───────┬───────────┬──────────┬──────────┬────────────┬────────────┐
    │ YAML File        │ Tests │ Successes │ Failures │ Expected │ Unexpected │ Position   │
    │                  │       │           │          │ Failures │ Successes  │ Mismatches │
    ├──────────────────┼───────┼───────────┼──────────┼──────────┼────────────┼────────────┤
    │ de-de-comp8.yaml │ 8     │ 100.0%    │ 0.0%     │ 0.0%     │ 0.0%       │ 0          │
    ┌──────────────────┌───────┌───────────┌──────────┌──────────┌────────────┌────────────┐
    │ Total            │ 8     │ 100.0%    │ 0.0%     │ 0.0%     │ 0.0%       │ 0          │
    └──────────────────└───────└───────────└──────────└──────────└────────────└────────────┘

`coverage` (experimental) lists the translation table rules that no test in a
YAML file uses. Add `--summary` for counts per file:

    $ louis coverage --summary ~/src/liblouis/tests/braille-specs/de-de-comp8.yaml

It traces the inputs that `check` would translate, including expected failures,
and skips the tests that `check` skips. A rule counts once per YAML file by its
source file and line, even across includes and both directions. For inline
tables the location gives the YAML line of the `table` key and the line inside
that table. The total adds the per-file counts.

A hit means a translation step named the rule as its origin. A rule that only
configures the translator may never appear in a trace, and several paths through
the translator can select the same rule. See [ADR-0014](doc/adr/0014-rule-level-coverage-tool.org).

`query` finds tables by their metadata, best match first:

    $ louis query language:de contraction:full
    ["de-g2.ctb", "de-g2-detailed.ctb"]

To use other tables, such as those of a liblouis checkout, list their directories in
`LOUIS_TABLE_PATH`. The tables that come with `louis` are then not used:

    $ export LOUIS_TABLE_PATH=~/src/liblouis/tables:~/src/liblouis

Any other command runs the executable `louis-<command>` on the `PATH` with the
remaining arguments, as git and cargo run their external subcommands, so tools
built on louis-rs can be run as `louis <command>`.

### As a library

    $ cargo add louis-rs

```rust
use louis::{Direction, Translator};

let translator = Translator::new(&["en-us-g2.ctb"], Direction::Forward)?;
assert_eq!(translator.translate("It's about the blind"), "⠠⠭⠄⠎⠀⠁⠃⠀⠮⠀⠃⠇");
```

This looks the table up in `LOUIS_TABLE_PATH`. With the feature `tables` the
liblouis tables are built into your program instead, which adds about 3 MB:

    $ cargo add louis-rs --features tables

```rust
use louis::{BundledTables, Direction, Translator};

let translator =
    Translator::with_provider(&["en-us-g2.ctb"], Direction::Forward, &BundledTables)?;
```

A patch release may bring newer tables that translate differently: semantic
versioning covers the API, not the braille. If your output must not change, pin
an exact version.

The [API documentation](https://docs.rs/louis-rs) has the rest.

From other languages: Python with [louis-py](https://github.com/liblouis/louis-py), C
with [louis-capi](https://github.com/liblouis/louis-capi).

## Project status

Beta. Compatibility with liblouis is driven by its own test suite, which
louis-rs runs in full — better than two million assertions, forward and backward
— on every change; [doc/Liblouis_Parity.md](doc/Liblouis_Parity.md) carries the
current figures and the reproduction steps.

## Contributing

Reports from real use are the most useful contribution right now: a text that
comes out wrong, a table that doesn't load, an API that gets in the way. Please
[file an issue](https://github.com/liblouis/louis-rs/issues); pull requests are
welcome too. [CONTRIBUTING.md](CONTRIBUTING.md) says what makes a report or a
change easy to take.

## Acknowledgments

A lot of inspiration for the hand-rolled parser comes from the
absolutely fantastic book [Crafting Interpreters](https://craftinginterpreters.com/) by Robert Nystrom.
Surely [Structure and Interpretation of Computer Programs](http://mitpress.mit.edu/9780262510875/structure-and-interpretation-of-computer-programs/) has had some
influence as must have the [Compiler Construction](https://people.inf.ethz.ch/wirth/CompilerConstruction/CompilerConstruction1.pdf) classes with Niklaus
Wirth ("as simple as possible but not simpler").

The parser is built from the grammar used in [tree-sitter-liblouis](https://github.com/liblouis/tree-sitter-liblouis),
which is a port of the [EBNF grammar](https://en.wikipedia.org/wiki/Extended_Backus%E2%80%93Naur_form) in [rewrite-louis](https://github.com/liblouis/rewrite-louis), which in turn is
a just port of the [Parsing expression grammar](https://en.wikipedia.org/wiki/Parsing_expression_grammar) from [louis-parser](https://github.com/liblouis/louis-parser).

## License

Copyright (C) 2023-2026 Swiss Library for the Blind, Visually Impaired
and Print Disabled

Licensed under LGPL-2.1-or-later. See [LICENSE](LICENSE).

The liblouis tables in `louis-tables/`, which the feature `tables` and the
`louis` command build in, have
their own licences: most are LGPL-2.1-or-later, ten are LGPL-3.0-or-later. See
[louis-tables/README.md](louis-tables/README.md).
