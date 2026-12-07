# C liblouis compatibility changes

Target fork: https://github.com/Kostenkov-2021/louis-rs

Upstream: https://github.com/liblouis/louis-rs

Base: `ded7d7019063f82416d21f6c7c1cd34913707352`, version 0.4.2.
The upstream licence, project files and test suite are retained. The library
and CLI share a workspace, with CLI dependencies separate from the library
dependencies.

The compatibility patch was developed against the base above and is applied
here on fork commit `427f3084728cb0a886840ec09e970d82fa6dfa0f`.
The fork's capitals scopes, numeric-mode corrections and dependency updates
are retained. The local verification below was run against this combined
source, using the fork's public API.

Local compatibility fixes:

- Backward negated attributes and named classes follow C's consumption of a
  matching prefix shorter than the minimum and leave the mismatching cell
  for ordinary translation. Unindexed backward contexts run once after
  replacement, including EOF, in definition order. Indicators and join
  opcodes skip this phase. This intentionally overrides the upstream
  deliberate difference to maintain C table compatibility.

- Issue 107: after a zero-width `context` rule, no other context rule runs
  until input advances. Multipass stages use the same per-position gate
  instead of a set of already-applied individual rules. Effects still apply
  immediately, but cannot enable another context rule at that position.
- Issue 100: a `match` pre/post pattern means empty only when it is exactly
  `-`. A hyphen starting a longer pattern is parsed as a literal.
- Context priority: a context already chosen from a literal-character
  chain runs before a variable-only reset. This preserves Thai ellipsis
  mode under the one-rule-per-position semantics above.

The changes follow the C engine's observable results and the checks around
`posIncremented` in `lou_translateString.c`, including rule selection and
the multipass loop. The C reference source read for this work was liblouis
`2e775aca674cd2910e272eed7736acceb4c2e4a2` (3.39.0). The small regression cases were also executed against the installed
C liblouis 3.39.0 DLL. No C source was copied into the Rust implementation.

Regression coverage lives in the library and parser unit tests and in
`tests/compatibility-regressions.yaml`. With the tables of a liblouis checkout:

```powershell
$env:LOUIS_TABLE_PATH = '<liblouis checkout>\tables;<liblouis checkout>'
cargo test --workspace
cargo run --release -p louis-cli -- check tests/compatibility-regressions.yaml --summary
```

The fixes are local changes, not merged upstream. Other known differences
remain; the upstream parity document is retained with its original baseline
and is not a measurement of this patched source.

## Local verification

The engine's 440 library tests, 16 CLI tests and 3 doctests pass with Rust
1.100.1. All 16 compatibility-regressions.yaml cases and 192 cases in
c-reference-3.39.yaml pass. The latter records independent C DLL observations,
including direction, display tables, modes and requested position arrays.
Its cursor cases request outputPos because those observations used that pointer.
The C observation fixtures are regression data for the Rust runner; no C
translator is required to execute them.

The original pinned YAML corpus also contains assertions whose expected text
differs from C: four Arabic, four Kannada and five mixed-case cases. The C
reference file preserves observed C output without editing upstream fixtures.
Reviewed replacement fixtures now live in `tests/c-compatible`; their 116
directional assertions agree with both C and Rust without xfail or skipped
cases. This includes nine formerly expected failures, five stale xfail flags,
and a newly identified Kannada capsletter/letter collision. The five ambiguous
Kannada cases retain their forward checks and specify the C backward results
separately. `tests/check-c-compatible.ps1` selects these copies in a full run.
The former 44 table-loading/compilation diagnostics and YAML reader errors
have been resolved. All 210 files can now be read and their blocks compiled,
exposing 2,243,500 directional cases. Italian expectations remain unchanged:
their ten newly exposed failures were a Rust character-chain ordering bug
around `undefined`, confirmed against C and fixed in the engine.
The complete 2026-12-07 run exited with status 0 and exact totals of zero
unexpected assertion failures, zero block errors and zero unreadable YAML
files. The summary retains the upstream expected failures and 1,229 skips.
Other files retain their original xfail and skipped cases. Loading the entire
pinned corpus is not complete C API parity: macro scope across includes,
grouping operations beyond correct-rule delimiters, and other untested APIs
are not claimed to be equivalent.
In particular, no_translate is covered for ASCII. C's rejection of unsupported
characters requires a fallible API not supplied by the current Rust interface.

## Additional local fixes

- Per-YAML-file relative include directories, without process-global mutations.
  The CLI uses owned events from unsafe-libyaml 0.2.11, preserving duplicate
  mapping keys and the flow indentation accepted by C's libyaml reader.
- GNU m4 generation of the two Dutch tables from the pinned `.in` sources,
  without modifying the source checkout or using an installed NVDA's tables.
  Verification used GNU m4 1.4.21 from MSYS2 (package SHA-256
  `b561e8871c7599502d9fae7196ee965b3fed3d7af09154eb8d2f5e4d9e5e5106`).
  The generated files match the installed 3.39.0 tables after LF normalization;
  generated files and the downloaded tool are ignored build artifacts.
- UTF-16 surrogate escapes in multipass strings, Latin-1 dictionary decoding,
  math match attributes, terminal attribute prefixes with validation, file-local
  nested macros with C dollar escaping, and grouping delimiters in correct
  rules with direction-preserving character definitions.
- C metadata candidate scoring, including locale aliases, explicit Unicode
  ranges and defaults. Cursor programs retain leading-literal and literal-count
  metadata for rule selection, and rewind by Unicode scalars.
- C backward character-chain ordering around single-cell undefined indicators.
  The indicator affects rule ordering but does not itself emit backward text.
- Exact CLI totals for unexpected assertion failures, block errors and unreadable
  YAML files, including summary mode; small failures cannot disappear in rounding.
- First-defined single-cell display mappings from character definitions, with
  explicit table encoding available through the public API; ordered named
  attributes, including names introduced by base and mode rules.
- C base-definition ordering, missing base definitions, backward word emphasis
  through the terminating space, backward capture translation, ASCII no_translate.
- Runtime numeric transitions at visited positions, numeric terminators sharing
  letter definitions, repeated capitals after zero-width contexts, and postpunc
  classification that includes the current character.
- Rewind and replay only when a nocont rule is selected; disable both ordinary
  and nocross contractions during replay.
- Backward lookbehind in source order, including negative tests consuming less
  than the lookbehind distance. Borrow source slices instead of copying the
  remaining input at every position.
- Multipass priority by initial literal length and definition order; individual
  positions for copied captures and backward literal prefixes. Forward output
  positions derive from the final composed input mapping.
- Separate cursor state when outputPos is absent, including copying in pass
  stages. Public Rust results include maps and keep the mapped cursor behavior.
- Failing CLI exit status for assertions and table errors, with source filenames.
- Backward capsletter retains C priority over a colliding script letter,
  including at EOF; the upstream Rust collision exception no longer applies
  to this opcode.

Open upstream reports 92 and 101 were also checked against C on their
small reproductions. Both already behave correctly in the 0.4.2 base:
back-translated commas stay within numbers when configured, and a context
look-ahead does not consume the following number sign. No duplicate fix was
added for those reports.
