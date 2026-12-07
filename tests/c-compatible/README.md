# C liblouis compatibility expectations

These are corrected copies of three test files from liblouis commit
`2e775aca674cd2910e272eed7736acceb4c2e4a2` (3.39.0), retained with their
original comments and copyright notices. They replace those three files when
measuring C compatibility. All other pinned corpus files run unchanged.

The reference is the installed NVDA C liblouis 3.39.0 DLL. Observations of the
13 formerly failing cases are also in `../c-reference-3.39.yaml`. Expected
outputs were measured with C before changing these fixtures, not inferred
from Rust output. This suite checks compatibility; it does not prescribe a
language's braille standard.

| File | Corrected assertions | C behavior |
| --- | ---: | --- |
| arabic.grade2.issue.yaml | 5 | Unicode display uses U+2800 blanks; partword output has no extra initial dash |
| kn.yaml | 5 backward | Ambiguous cells select punctuation or the number sign; dots 6 is consumed as capsletter, including at EOF |
| mixed-case.yaml | 13 | The first display definition for dots 46 is U+2828, and capitals affect contraction selection; removing capital cells does not retroactively contract MIT |

Kannada's five forward assertions are retained, and the five backward
assertions are now explicit. A bothDirections assertion cannot represent
these ambiguous reverse translations. The test count is unchanged.
All 116 directional assertions were checked against both C and Rust. The
local copies also correct the nine historical expected failures and remove
five obsolete expected-failure flags that C now passes. They contain no
xfail flags or skipped assertions. Historical comments describe the original
issue; the expected values now record C compatibility.

The runner reads all 210 pinned files and compiles all their blocks, exposing
2,243,500 directional cases after the loader fixes. Other files retain their
original xfail and skipped cases. Exact counts of unexpected assertions,
block errors and unreadable files are printed after the summary; a rounded
percentage is not evidence that these counts are zero.
The verified run on 2026-12-07 exited successfully: 0 unexpected assertion
failures, 0 block errors and 0 unreadable YAML files, with 1,229 existing
skipped cases. Expected failures remain visible in the summary.

Run the three corrected files with a built louis CLI:

```powershell
$env:LOUIS_TABLE_PATH = '<liblouis checkout>/tables;<liblouis checkout>'
louis check tests/c-compatible/arabic.grade2.issue.yaml tests/c-compatible/kn.yaml tests/c-compatible/mixed-case.yaml --summary
```

`../check-c-compatible.ps1` runs the whole pinned corpus with just these
three replacements. It generates `nl-chardefs.uti` and `nl-NL-g0.utb` from
the pinned sources with GNU m4 `-G`, as tables/Makefile.am does, into the
ignored `target/c-tables` build directory. This directory precedes the
checkout's tables and root search directories. Per-file relative includes
are resolved by the CLI. The runner preserves failures for unreadable YAML and table
compilation errors; corrected expectations do not make unsupported blocks
pass or skip them. SHA-256 checks of the three source files (normalized to LF)
prevent silently replacing fixtures from a different revision. Supply the
pinned checkout and the built CLI explicitly:

```powershell
./tests/check-c-compatible.ps1 -LiblouisRoot '<liblouis checkout>' -Louis '<path to louis.exe>' -M4 '<path to GNU m4>' --summary
```

Sources: [pinned liblouis tests](https://github.com/liblouis/liblouis/tree/2e775aca674cd2910e272eed7736acceb4c2e4a2/tests),
[forward C engine](https://github.com/liblouis/liblouis/blob/2e775aca674cd2910e272eed7736acceb4c2e4a2/liblouis/lou_translateString.c),
[backward C engine](https://github.com/liblouis/liblouis/blob/2e775aca674cd2910e272eed7736acceb4c2e4a2/liblouis/lou_backTranslateString.c).
