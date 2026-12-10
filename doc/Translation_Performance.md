# Translation performance

Where translation time goes, what has been done about it, and what is still on the
table. Companion to [Liblouis_Parity.md](Liblouis_Parity.md), which covers
correctness; this document covers speed.

Everything here is measured, including the things that turned out not to work. Each
idea records its own numbers so a future attempt can tell whether it is re-treading
disproven ground.

Ideas 2 and 3 have landed. Idea 1 is superseded by idea 2, and its reject comes back,
past the first character, as change 1 of #111. Idea 4 is still a sketch, and so is idea
5, the other regexp techniques of the literature.
[#111](#111--en-ueb-g2-against-liblouis) records the next round: four changes, measured
as prototypes and landed one at a time (`2a3b567`, `5c34eb7`, `f0bbe33`, `f24692c`),
three more found in the profiles after them (`919dc5a`, `5e41faf`, `f16d9c3`), and two
measured and parked.

## Measuring

```sh
export LOUIS_TABLE_PATH=~/src/liblouis/tables:~/src/liblouis
cargo bench --bench translate
cargo bench --bench parse_and_compile
```

`benches/translate.rs` has three groups, and the split matters more than it looks:

- **`translate/en-ueb-g2`** — forward, English. Latin, so almost every input
  character is ASCII.
- **`translate/en-ueb-g2-backward`** — backward, the braille the forward paragraph
  produces. Every input character is a dot pattern in U+2800..U+28FF, so *nothing*
  is ASCII.
- **`translate/el`** — forward through `el.ctb`. Non-ASCII on the text side too.

An optimisation that keys on the input alphabet can look like a large win on the
first group and a regression on the other two. Idea 3 below was nearly mis-sized
exactly that way.

### What the input actually looks like

A static scan of the 329 top-level `.ctb`/`.utb`/`.tbl` tables (December 2026),
includes expanded, counting each distinct character a table names in a
character-definition or `attribute` opcode once, and leaving out the braille cells
U+2800..U+28FF, finds 25 630 ASCII against 308 340 non-ASCII characters. Of the 326
tables that name any (`it-it-comp6.utb` and `th-g2.ctb` don't load, `unicode-braille.utb`
names only cells), two are ≤10% non-ASCII, `en-nabcc.utb` and `en-us-comp8.ctb`; 287
are over 50%. The median table is `de-g2.ctb` at 76 ASCII and 250 non-ASCII
characters.

And backward translation needs no survey: its classes are dot patterns, so they are
non-ASCII by construction, in every table.

So ASCII input is the exception, not the rule. `en-ueb-g2` forward is close to the
best case for anything that keys on ASCII, such as idea 3's bitmap, and a figure
measured only there says little about the other two regimes. That is why
[#111](#111--en-ueb-g2-against-liblouis), which starts from an `en-ueb-g2` forward
report, gives every figure for all three. Against liblouis it is not the best case
overall: there `el` forward comes closest and backward translation is furthest behind
(see [Where this leaves #111](#where-this-leaves-111)).

### Profiling

Where `perf` is unavailable — Ubuntu's default `perf_event_paranoid` of 4 refuses to
open any events — callgrind needs no privileges:

```sh
valgrind --tool=callgrind --cache-sim=no --callgrind-out-file=cg.out <binary>
callgrind_annotate --threshold=85 cg.out
```

Two traps:

- Criterion's `--profile-time` profile of the bench binary is dominated by **table
  compilation**, not translation, because the harness only manages a handful of
  iterations under valgrind. Profile a small standalone binary that loads the table
  once and translates in a loop instead.
- `callgrind_annotate --tree=caller` attributes inlined code to the callee's symbol,
  so a caller list that doesn't add up to the self cost is expected. Don't read the
  gap as a missing caller.

With `perf_event_paranoid` at 1, sampling works and is fast enough for long inputs.
`samply` refuses anything higher; at 2, `perf record` gives only a flat profile, with
no call stacks. Where the machine has no hardware counters, sample the `cpu-clock`
event, and build with frame pointers, as DWARF unwinding stops inside the regexp VM:

```sh
RUSTFLAGS=-Cforce-frame-pointers=yes CARGO_PROFILE_RELEASE_DEBUG=true cargo build --release
perf record -e cpu-clock:u --call-graph fp -o long.data target/release/louis translate de-g0.utb "$text"
perf report -i long.data --children --stdio -g none
```

### Noise

Instruction counts were not reproducible from run to run before `f24692c`. `std`'s
`RandomState` seeds SipHash afresh in every process, so how long a hash lookup probes, and in what order a
`HashMap` iterates, changes with every run. Forward `en-ueb-g2` on the same binary and
input varied by up to ±8% in `instructions:u` (Greek through `el` barely moved). A
single callgrind run carries the same noise. Most of it came from one lookup that
iterated a `HashMap` (change 3 of [#111](#111--en-ueb-g2-against-liblouis)), and the
rest went with the deterministic hasher (change 4): forward `en-ueb-g2` now gives the
same count on every run. Comparing against a build from before those changes still
needs medians of at least 15 runs. Either way, subtract a run on a one-character input
to take table loading out.

`perf stat -r N … < input` feeds the input to the first run only; the others read
end of file and measure table loading. Reopen it for every run:

```sh
perf stat -r 15 -e instructions:u,cycles:u sh -c 'target/release/louis translate en-ueb-g2.ctb < input.txt > /dev/null'
```

## Where the time goes

Callgrind, forward `en-ueb-g2`, before any of the work below (2.98 G instructions for
20 paragraph translations). For the profile after ideas 2 and 3, see
[#111](#where-the-time-went):

|                                                                  | share |
|------------------------------------------------------------------|-------|
| `CompiledRegexp::find_anchored`                                  | 33.3% |
| `CompiledRegexp::add_thread` (+ recursive self-calls)            | 25.9% |
| `hash_one::<&char>` + SipHash                                    | 12.0% |
| `memcpy` / `memset`                                              | 11.8% |
| `Vec<ResolvedTranslation>` construction in `MatchPatterns::find` | 3.5%  |

The regexp VM was **59%** of translation, and the reason is structural rather than a
slow inner loop. `MatchPatterns::find` and `ContextPatterns::find` ran *every*
compiled pattern at *every* input position:

```rust
self.regexps
    .iter()
    .flat_map(|r| r.find_anchored(input, &Environment::new(), at_start))
    .collect()
```

For `en-ueb-g2` the main stage compiles 444 `match` patterns and 57 `context`
patterns, so a 600-character paragraph set up and ran the VM about 300 000 times, and
almost every one of those runs could not possibly have matched.

## Long inputs

The benchmarks translate a word, a sentence and a paragraph, so a cost that grows with
the square of the input never shows in them. It showed when Paperback opened a DAISY
Pipeline BRF with no paragraph indents: the whole 436 KB book was one paragraph, and
back-translating it took over twenty minutes (#63).

`de-g0.utb` on 40 000 characters, user CPU, best of three, `codegen-units = 1`:

|                                              | forward | backward |
|----------------------------------------------|---------|----------|
| before                                       | 1.71 s  | 2.30 s   |
| #63's scan                                   | 0.56 s  | 0.12 s   |
| `compbrl` forward only (`7d87df0`)           |         | 0.11 s   |

The profile before: `CompbrlScanner::enrich` was 90% of backward and 54% of forward
time. It looks for the `compbrl` triggers (`de-g0-core.uti` has 20: `www.`, `.com`,
`@`, …) and turns each word holding one into a `computer_braille` span. Once per
translation, but at every character it collected the rest of the input into a new
`String` to call `starts_with` on, and it compared each span it found with all the ones
before it. And it ran backward too, where the triggers are print text and can never be
found in braille cells; liblouis has `compbrl` in `lou_translateString.c` only.

What landed (`58ad3c1`) finds each trigger with `str::match_indices` over the whole
input, widens each occurrence to its word, and sorts and deduplicates the words. On
`enrich` alone, 400 000 characters: 3.7 ms on prose against 11.3 ms for #63's scan,
and 10 ms against 50 ms on text with a URL every fifteen words, where comparing each
span with all the earlier ones made #63's quadratic again.

What is left forward grows linearly, about 14 µs per character with `de-g0.utb`
(10 000 characters 0.15 s, 20 000 0.29 s, 40 000 0.57 s, 80 000 1.14 s). 92% of it
is in `MultipassTable`, 87% in `ContextPatterns::find`: `de-g0.utb` has 446 `correct`
rules and 31 `pass2` rules, each run at every position. That is idea 2's ground, for
`context` rules; see [Measured and rejected](#measured-and-rejected) for what it is
worth. These figures predate idea 2, which has since landed.

## Idea 1 — reject a pattern by its first character

A pattern that must start with `c` cannot match at a position holding anything else,
and that is decidable at table-compile time.

### Sketch

Walk the epsilon closure of `pc` 0 — the same instructions `add_thread` walks —
and collect the characters the consuming instructions it reaches accept. Follow
assertions and variable tests rather than evaluating them, since those depend on
run-time state; the result is then a safe superset. Reaching `Match` means the
pattern matches the empty string, and `Any`/`NotChar`/`NotClass` means it
accepts characters no finite set can list; either way there is nothing to filter
on and the answer is "can't narrow".

```rust
fn first_chars(instructions: &[Instruction], classes: &[CharacterSet]) -> Option<Vec<char>>
```

`find_anchored` then rejects before building any VM state. A narrowable first set also
implies the program consumes at least one character, so empty input can be rejected
too.

Two details that are easy to get wrong:

- `Instruction::CaseInsensitiveChar` lowercases the *input* before comparing, so the
  lowercased input character has to count as a possible start as well.
- That lowercasing must not itself become the cost. `char::to_lowercase` is a Unicode
  table lookup; a first cut added 8% of `to_lower`/`ToTitlecase` before an ASCII fast
  path went in. The same fix applies to `chars_match_case_insensitive`, which was
  calling `to_lowercase()` twice per comparison (`count() == 1 && next() == …`).

### Result

−25% on forward `en-ueb-g2`. 419 of 444 `match` patterns and all 57 `context`
patterns are narrowable.

### Precedent

Standard, under several names. PCRE2 computes exactly this as a compile-time
"start-up optimization" and exposes it as `PCRE2_INFO_FIRSTBITMAP`, a 256-bit
table of possible starting code units, with `PCRE2_INFO_FIRSTCODEUNIT` for the
single-character case. RE2 computes a required prefix and first-byte set. Rust's
`regex` extracts literal prefixes into a `Prefilter` and hands them to `memchr`.
It is the FIRST set from parsing theory.

The difference is how it gets used. Those engines search unanchored, so the first set
lets them **skip ahead** in the haystack. liblouis semantics match anchored at every
position, so we use the same computation as a **reject**.

Worth knowing: liblouis has no equivalent for `context`, `correct` or `pass2`–`pass4`.
`findForPassRule` in `lou_translateString.c` walks the whole `forPassRules[pass]`
linked list at every position and calls `passDoTest` on each. This idea beats the C
implementation there rather than catching up with it.

## Idea 2 — index the patterns by first character

Idea 1 still visits all 501 patterns per position to reject them. Bucketing them
means never looking at the ones that cannot match.

### Sketch

`FirstCharIndex` holds `HashMap<char, Vec<u32>>` of pattern indices by folded
first character, plus an ascending `unfiltered` list of the patterns idea 1
could not narrow. `find` walks the union of the bucket for the current character
and `unfiltered`.

Two things that are load-bearing:

- **Folding.** Register each first-set character `c` under `fold(c)` and look up with
  `fold(input_char)`, where `fold` is "lowercase, first char". An input `a` can only
  match a pattern starting with `c` if `a == c` or `a` lowercases to `c`, and both
  imply `fold(a) == fold(c)` — so one lookup with the same folding on both sides is
  exactly right, with no reverse-case-mapping table and no second lookup to dedupe.
- **Order.** The union must stay in ascending pattern order. Candidate order decides
  equal-rank ties in `PrimaryTable::trace` (`max_by_key` returns the last maximum), so
  reordering the candidate list silently changes which rule wins. `unfiltered` is merged
  into every bucket once, at build time, so a lookup is one slice.
  `Rank::definition_order` has since made the order matter less, but keeping it costs
  nothing.

### Result

−28% on forward `en-ueb-g2`, on top of idea 1, on the branch. What landed (`50f33f6`)
is idea 2 without idea 1's reject. Measured on 116 000 characters with the literal
prefix of [#111](#111--en-ueb-g2-against-liblouis) in place, turning the index off
costs 0.40 s → 1.05 s forward `en-ueb-g2` and 14.7 s → 36.8 s for the YAML suite: the
prefix does not make the index redundant, as patterns that begin with a class or an
alternative have no literal prefix at all.

### Precedent

This is multi-pattern dispatch, not a single-regexp technique, so a conventional
regexp engine has no need for it — and the nearest precedent is **liblouis
itself**. `_lou_stringHash` is

```c
(((unsigned long int)toLowercase(c[0]) << 8) + (unsigned long int)toLowercase(c[1])) % HASHNUM
```

Rules longer than one character go into `table->forRules[hash]` buckets
(`addForwardRuleWithMultipleChars`), single-character rules hang off the character's
`otherRules` list, and `lou_translateString` looks up
`forRules[_lou_stringHash(&input->chars[pos], 1, table)]` and walks only that bucket.
So the C implementation has always done this — and it keys on the first **two**
characters. Widening our index key from one character to two was the obvious cheap
follow-up; the literal prefix of [#111](#111--en-ueb-g2-against-liblouis) goes further,
comparing every literal character a pattern starts with.

Outside braille: Hyperscan selects candidate patterns out of thousands with
literal prefilters (Teddy/FDR) before confirming with an automaton, and Snort and
Suricata pick a "fast pattern" per rule and group rules so only a candidate group
runs. Same architecture in all three — cheap filter, expensive matcher on the
survivors.

## Idea 3 — an inline bitmap for character-class membership

**Landed on `main`** as `src/translator/regexp/character_set.rs`, before idea 2 and
without idea 1. Read the Result section below before quoting a number: taken alone it
is a forward-translation win only, and the branch's figures are not the ones `main` got.

`Instruction::Class`/`NotClass` tested membership in a `HashSet<char>` for every
thread of every match attempt, and hashing a `char` with the default SipHash was ~10%
of translation.

### Sketch

An inline bitmap for ASCII, and a sorted fallback for everything else:

```rust
struct CharacterSet {
    ascii: [u64; 2],   // U+0000..U+007F
    chars: Vec<char>,  // the non-ASCII members, sorted
}
```

### Result

Forward is −26% either way. The other two regimes depend entirely on whether the
first-character prefilter of ideas 1 and 2 is already in place, so quote them together
with the baseline they were measured against:

|                            | forward `en-ueb-g2` | backward | Greek |
|----------------------------|---------------------|----------|-------|
| on top of ideas 1+2        | −26%                | −7%      | −3%   |
| on its own, against `main` | −26%                | **+4%**  | ±0%   |

Backward translation feeds the VM dot patterns, so it never touches the ASCII bitmap and
always takes the fallback. Standing alone that is not a win: binary search does *not*
beat hashing here, and the extra `cp < 128` branch costs 4%. It only turns into a gain
once the prefilter is present, because the prefilter is itself worth far more to backward
translation than to forward (13.0 ms → 4.2 ms), and what survives it is a different, much
smaller mix of match attempts.

So the bitmap is a forward-translation optimisation that the other two regimes tolerate.
Take it for the −26%, not for a uniform win.

A second bitmap over the 256 Unicode braille patterns is worth a further 13% of backward
translation, and costs ~2% of forward plus a conditionally-present field on a struct that
`en-ueb-g2` compiles 1587 of. Measured, and deliberately not taken: the fallback is fast
enough that the complexity isn't justified.

Keep the fallback `Vec` to the *non-ASCII* members only, rather than every member as the
`regexp-prefilter` branch did so that its `first_char_index` could take `chars()` as the
complete set. Dropping the ASCII members shortens every binary search and is worth 3% of
backward and 3% of Greek; the `FirstCharIndex` that landed gets the complete set from
`members()`, which adds the ASCII members from the bitmap.

### Precedent

Bitmap character classes are universal — DFA transition tables, PCRE2's class bitmaps for
the low 256 code units, `regex-automata`'s dense `ByteClasses`.

**Worth knowing while reading this code.** There are two sets of character classes —
`TableContext::character_classes` over text characters and `dots_classes` over dot
patterns — and the pattern builders pick between them **by stage, not by direction**.
`MatchPatterns` always gets the text classes; `ContextPatterns` gets the text classes
for `Pre` and `Main`, and `dots_classes` only for `Post1`–`Post3`, the `pass2`–`pass4`
stages that translate braille to braille. So a `Main` pattern tests against classes of
text characters even when translating backward: in `en-ueb-g2` backward, 1550 of the
1552 compiled classes hold no dot pattern at all.

Whether a backward `Main` pattern *should* resolve `%letter` against `dots_classes` is
a correctness question rather than a performance one — liblouis's `passDoTest` carries
a `passCharDots` flag and checks dot attributes when running backward — and the suite
does not currently show it as a failure.

## Idea 4 — compile all patterns into one automaton

Ideas 1 and 2 reduce how many VM runs happen per position. The structural fix is to
stop having more than one.

Every pattern of a stage is tried at the same position against the same input, which
is precisely a **regexp set**: alternate all of them into a single program, each
branch ending in `Match(i)`, and run the VM once per position. Shared prefixes merge
for free, and the per-run setup cost is paid once instead of once per surviving
pattern.

**The VM is already shaped for this.** `Instruction::Match` carries a
`TranslationIndex` into `CompiledRegexp::translations: Vec<Translation>`. Today that
vector always holds exactly one entry — the payload plumbing for a set already
exists and is simply unused.

### Sketch

1. Build one `CompiledRegexp` per stage: `Split` over the patterns in table order,
   each branch ending in `Match(i)` indexing `translations[i]`.
2. `find_anchored` must return **all** matches at the position, not the first.
   Today it `break`s out of the step loop on `Match` because "every remaining thread
   in this step is lower priority than the one that just matched" — true for one
   pattern, wrong for a set, since `trace` ranks the full candidate list by
   length and weight. Collect every `Match` reached instead.
3. Thread priority already runs in `Split` order, so alternating in table order
   preserves the candidate ordering that idea 2 had to protect by hand.
4. Ideas 1 and 2 do not get thrown away — they become the **start-state**
   optimisation. Rather than `Split`ing into all 501 branches, enter only the
   branches whose first-character set admits the current character. That is how RE2
   and `regex-automata` handle start states, and it is the natural home for
   `FirstCharIndex`.

### What will need attention:

- **Program size.** 501 patterns at tens of instructions each is a program of some
  thousands of instructions, against a few dozen today. `Bitset` stops fitting its
  `SmallVec<[u64; 1]>` inline storage and `ThreadList`'s `SmallVec<[Thread; 64]>`
  stops bounding the live thread count. Reusable scratch buffers — see the
  `ThreadList` item below — become a prerequisite rather than a nice-to-have.
- **Captures.** `Thread` carries a single `(usize, usize)` capture span. That is
  per-thread, so it survives alternation as-is, but the assumption should be
  re-checked against patterns that capture in more than one branch.
- **Per-pattern environment.** `ContextPatterns::find` takes an `&Environment` shared
  by all patterns, so that much is fine, but `VariableEqual`/`NotVariableEqual`
  assertions inside individual branches need to keep failing only their own branch.

### Precedent

`RegexSet` in Rust's `regex` (and `PatternID` throughout `regex-automata`),
`RE2::Set`, and Thompson's original construction. Hyperscan is built entirely
around it.

The closest analogue is actually a **lexer generator**: flex unions all token rules
into one automaton and reports which rule matched. A liblouis translation table *is*
a lexer — many patterns, anchored at the current position, longest-and-highest-
priority match wins, consume it, repeat — which is a good sign this is the right
shape rather than a clever detour.

## Idea 5 — the other regexp techniques of the literature

After the changes of #111 the regexp VM is still the largest cost forward. A callgrind
profile of `f16d9c3`, forward `en-ueb-g2`, puts `find_anchored` at 44% of translation
instructions: `context` patterns in the multipass stages 32%, `match` patterns 11%. At
`1424a54` it was called 2.5 million times on 116 000 characters, 1.1 million times from
`context` patterns at about 600 instructions a call and 1.4 million from `match`
patterns at about 300, and 40% of the calls got past the literal prefix. Backward and
`el` it is under 10%.

What the engine has to do is unusual. Every pattern is matched anchored at one position,
so nothing ever searches for where a match starts; programs are short (the longest has
27 character-consuming instructions); many patterns are tried at each position and
nearly all fail; a match must report its captured and consumed spans; `VariableCompare`
depends on state at run time; and alternatives are chosen in priority order
(leftmost-first). What the literature offers, and how it fits:

- **Done already.** A first-character filter (RE2's and `regex`'s start-set prefilter;
  `FirstCharIndex`, idea 2), a literal-prefix filter (change 1 of #111), bitmap
  character classes (`CharacterSet`, idea 3), and case folding without the Unicode
  tables for ASCII (change 5).
- **A bounded backtracker** (RE2's BitState, `regex`'s `BoundedBacktracker`):
  backtracking with a bitset of (instruction, position) pairs already tried, which keeps
  it linear. It is the usual choice when program × input is small, as it always is here:
  no thread lists, no spans copied per thread per step, and leftmost-first priority
  falls out of the order it explores alternatives. The likeliest single gain for many
  short failing attempts.
- **Two phases** (RE2, `regex`): a cheap engine answers only whether and where a match
  ends, usually a lazy DFA; the engine that finds the spans runs only on a match. With
  nearly all attempts failing, nearly all would end in the cheap phase.
- **All patterns at once** (lex/flex, RE2::Set, Hyperscan; Aho–Corasick for the literal
  parts). This is [idea 4](#idea-4--compile-all-patterns-into-one-automaton), and the
  one that answers the number of attempts per character directly.
- **Bit-parallel simulation** (Shift-And, Glushkov automata; Baeza-Yates and Gonnet
  1992, Navarro and Raffinot 2002). A pattern of at most 64 positions keeps its live
  states in one `u64`, so a character costs a few shifts and ANDs; every pattern here
  fits. A cheap first phase, without spans.
- **One-pass matching** (RE2's OnePass): a pattern that never has two live alternatives
  at once tracks its spans without a thread list. Many liblouis patterns are probably
  one-pass.
- **Mechanical ones.** Reuse the thread lists across calls (`regex`'s `Cache`;
  `find_anchored` builds two per call), a sparse set instead of clearing the bitset each
  step (Briggs and Torczon 1993), and peephole passes at compile time: thread `Jump`
  chains, merge `Char` runs into one comparison.
- **Not applicable.** Boyer–Moore skipping and inner-literal search speed up finding
  where a match starts, which is always known here; full DFA construction and
  minimisation blow up and cannot carry spans or variables; memoisation against
  catastrophic backtracking has nothing to do in a Pike VM.

`VariableCompare` is the catch for every automaton-based option: a DFA cannot depend on
state at run time, so a pattern that tests a variable either stays on the slow engine or
treats the test as "maybe" in the first phase and checks it in the second. Assertions at
the start and end are no problem; RE2's DFA handles them. Before building any of this,
profile the `context` patterns on their own: if what is left is per-call setup, reuse
and the backtracker are enough; if it is still the number of attempts, idea 4 is the one
that pays.

## #111 — `en-ueb-g2` against liblouis

[#111](https://github.com/liblouis/louis-rs/issues/111) compares louis-rs 0.4.2 with
liblouis 3.38.0 on the 7 051 forward `en-ueb-g2` translations PreTeXt makes for one
article: 1.33 s against 0.39 s, 3.4 times as long. The ratio holds from short calls
to long ones (about 2.5 µs against 0.77 µs per character), so the cost is in the
translation loop, not in a fixed cost per call. Building with `lto = "fat"` and
`codegen-units = 1` took 21% off, leaving a factor of 2.7.

### Where the time went

Callgrind on `566df4f`, forward `en-ueb-g2`, 116 000 characters of English prose
(liblouis's `NEWS`, four lines per call), `codegen-units = 1`. One run, so ±8% (see
[Noise](#noise)). Shares are of translation, 4.62 G instructions, table loading left
out:

|                                                         | share |
|---------------------------------------------------------|-------|
| `match` patterns in the main stage (regexp VM)          | 27%   |
| multipass stages (18% in `ContextPatterns::find`)       | 27%   |
| `Indicators::precompute`                                | 22%   |
| trie lookup                                             | 11%   |

Two of these were not doing useful work. Most of `Indicators::precompute` was emphasis
on text with no emphasis, and 99.3% of the `match` pattern VM runs failed.

### The plan

Four changes, each measured as a prototype and each landed as its own commit, in this
order, and four more that profiles after them turned up. Figures are medians of 15 `perf
stat` runs, translation only (table loading subtracted), each change on top of the ones
before it. The outputs of all three regimes and the YAML suite are byte-identical to the
baseline.

**1. A literal prefix for every compiled pattern** (landed, `2a3b567`). `FirstCharIndex`
picks the patterns that can start with the character at hand, but `en-ueb-g2`'s `match`
rules are whole words (`as`, `and`, `every`, `here`, `there`, …), so at every `a` all
the words starting with `a` survive: about 12.5 VM runs per input character, nearly all
of which fail on the second or third character, and each of which first allocates and
clears two `ThreadList`s. `CompiledRegexp` keeps the `Char`s and `CaseInsensitiveChar`s
every match begins with, up to the first other instruction, and `find_anchored` compares
them with the input before it sets up the VM. A loop back into the prefix, as in
`(ab)+`, only repeats it, and whatever makes a part optional or a choice starts with a
`Split`, which ends it. This is idea 1 carried past the first character, and it
supersedes the two-character index key. Forward `en-ueb-g2` −13% instructions, −9%
cycles; backward and `el` unchanged.

**2. Emphasis only for the classes the text has** (landed, `5c34eb7`).
`EmphasisClass::emit` runs every emphasis class over every character, spans or not;
`en-ueb-g2` defines about ten, and each pass asks several sets per character. A class
with no span emits nothing, so it returns before looking at the text. Forward
`en-ueb-g2` −26% cycles, backward −14%, `el` unchanged.

**3. One set of the defined characters** (landed, `f0bbe33`).
`CharacterClasses::defines` asks each of the table's class sets in turn, built-in and
user-defined, and since `5963209` `is_whitespace` calls it for every character that is
not a space. Iterating a `HashMap` in a different order every run, `any()` stops after a
different number of lookups, which is also the main source of the run-to-run noise.
`CharacterClasses` keeps the union of its members as it is filled, so `defines` is one
lookup and `chars()` a clone. Translation within ±2%, table loading `en-ueb-g2` −27%.

**4. FxHash for the library's hash maps and sets** (landed, `f24692c`). What hashing is
left is spread over the trie, `FirstCharIndex`, the indicators and the constrainers, and
SipHash is built to resist keys chosen by an attacker, which these are not: every set
and map is filled from the table, and the input is only looked up. Swapping every
`HashMap` and `HashSet` in the library for `rustc-hash`'s Fx, through a private module
of aliases (no public signature mentions a hash type): forward `en-ueb-g2` −8% cycles,
backward −3%, `el` −11%, table loading `en-ueb-g2` −41% (−49% without change 3). The
hasher is deterministic, so the noise goes too. The cost is a new dependency and an
import change in about 30 files. Earlier measurements rejected this (see [Measured and
rejected](#measured-and-rejected)); they were taken while changes 2 and 3 were still to
be found.

**5. ASCII lowercasing without the Unicode tables** (landed, `919dc5a`). A profile of
`1424a54`, after the first four had landed, still put `find_anchored` at 43% of forward
`en-ueb-g2` translation instructions: 2.5 million calls, 1.1 million of them from
multipass `context` patterns at about 600 instructions each, 1.4 million from `match`
patterns at about 300, and 40% of them past the prefix. Most of its own cycles went to
`chars_match_case_insensitive`, which called `to_lowercase` twice per comparison, once
to count the characters of the mapping and once to take the first, each a lookup in the
Unicode tables. An ASCII character is now lowercased directly, any other looked up once.
Forward `en-ueb-g2` −8% instructions, −9% cycles; backward and `el` unchanged. The
profile had put the lowercasing at about 14% of the run; part of that was samples
attributed to the instructions after each call.

**6. Reading a translation's input and output without copying** (landed, `5e41faf`).
`ResolvedTranslation::input` and `::output` returned a fresh `String` each time, for
some eighty callers that mostly only look. Back-translation made it worse:
`NumberMode::is_digit` asked every `litdigit` translation for its output, about ten
copies per check, for every translation since the start of a number, a million
allocations on 116 000 cells. Both accessors return `&str`, and `NumberMode` keeps the
set of characters its digits are read as. Forward `en-ueb-g2` −1% cycles, backward −5%,
`el` −3%.

**7. Sharing a translation's rule** (landed, `f16d9c3`). Every `ResolvedTranslation`
carried its own copy of its rule in `origin`, so cloning one deep-copied the rule's
strings, dots, multipass actions and attribute set: about 1 000 instructions and several
allocations a clone. The trie clones every translation of every node it passes, about
ten per position backward, only for `trace` to rank them and keep one. `origin` is now
an `Arc<AnchoredRule>`, made once when the table is compiled, and `origin()` returns a
reference. Forward `en-ueb-g2` −21% cycles, backward −37%, `el` −20%. This overturns the
2026-09-03 verdict under [Measured and rejected](#measured-and-rejected), which was
measured on a regexp-dominated bench and before the hashing and emphasis costs were
gone. A rule store owned by the pipeline, with an index in each translation, would save
the reference counting too; it would change every one of the 114 calls to `.rule()` and
`.origin()`, as each would need the store at hand.

**8. Finding a position's patterns without lowercasing** (landed, `1e2ecb4`).
`FirstCharIndex::candidates` lowercased the character at every position, once per stage,
through the Unicode tables: 5–7% of `el` at `f16d9c3`. The index now also stores each
bucket under the uppercase of its character, when that lowercases back to it, and looks
the character up as it is. Only on a miss, and only for a non-ASCII letter that isn't
lowercase, does it lowercase: every other character lowercases to itself, so its miss
stays a miss. A test over all of Unicode checks that property. Forward `en-ueb-g2` −4%
cycles, backward −2%, `el` −3%.

The first seven together, against `566df4f` (`codegen-units = 1`, medians of 15):

|                      | cycles   | instructions |
|----------------------|----------|--------------|
| forward `en-ueb-g2`  | −59%     | −60%         |
| backward `en-ueb-g2` | −51%     | −50%         |
| forward `el`         | −31%     | −28%         |
| loading `en-ueb-g2`  |          | −56%         |

**Parked**, measured on top of `f16d9c3` and kept in `git stash` for later:

- **The trie hands out references.** `find_translations` fills one
  `Vec<&ResolvedTranslation>` instead of a new `Vec` per node with a copy of every
  translation, and `trace` collects its candidates as `Cow<ResolvedTranslation>`:
  borrowed from the tries and the digit readings, owned from the `match` and `context`
  patterns, which build theirs as they match. Only the chosen candidate is copied.
  Backward −21% cycles, forward −2%, `el` −1%; output and YAML suite unchanged. Parked
  as too involved for the moment: the candidate type changes throughout `trace`, and the
  trie's tests need a copying helper.
- **Multipass `translate` without pass-through translations.** For every character no
  rule of a pass matches, `MultipassTable::trace` makes a translation with two new
  `String`s, and `translate` only joins the outputs. One loop, `walk`, handing each step
  to a sink: `trace` makes translations as before, `translate` pushes characters onto a
  `String`. `el` −39% cycles, forward `en-ueb-g2` −14%, backward −7%; output and YAML
  suite unchanged. Only `translate` gains: `translate_with_options`, which the C API and
  the YAML suite use, needs positions and so the translations, and `PositionMap` maps a
  whole translation to where it starts, so runs of characters can't simply become one
  translation there.

The first four together, against `566df4f`:

|                      | cycles   | instructions |
|----------------------|----------|--------------|
| forward `en-ueb-g2`  | −39%     | −46%         |
| backward `en-ueb-g2` | −18%     |              |
| forward `el`         | −11%     |              |

**The release profile** is a separate decision. `lto = "fat"` and `codegen-units = 1`
were worth 21% in #111, but a profile only applies to the workspace being built: it
speeds up the CLI and the benchmarks, not louis-py, which needs its own, nor
`cargo install louis-cli`, as the published package does not carry the workspace
profile.

### Considered and ruled out

- **Dropping `FirstCharIndex` once the prefix exists.** Measured: 2.6 times slower
  forward, 2.5 times for the suite (see [idea 2](#idea-2--index-the-patterns-by-first-character)).
  The index decides which patterns to try, the prefix how quickly a tried one fails.
- **A trie over the literal prefixes, replacing both.** It would never produce the
  candidates the prefix now rejects, but after change 1 that rejection is cheap, and
  the multipass `context` patterns that remain expensive mostly begin with a class, so
  they have no literal prefix to index.
- **A structure for small sets in place of the hash sets** (`CharacterSet`'s bitmap, or
  a `Vec`). After change 4, the hashing left during translation is 4–6% of the samples,
  over about eight call sites, several of them maps rather than sets. At most ~2%, for
  some 50 lookups in 12 files.

### Where this leaves #111

Against liblouis 3.40.0 built with `-O2` (`lou_translate`), on the same 116 000
characters, translation cycles with table loading subtracted, medians of 15 runs:

| louis-rs ÷ liblouis                   | `566df4f`, default profile | + LTO | four changes | four changes + LTO |
|---------------------------------------|----------------------------|-------|--------------|--------------------|
| forward `en-ueb-g2`, long calls       | 2.47                       | 2.10  | 1.41         | 1.20               |
| forward `en-ueb-g2`, 72-char calls    | 2.61                       | 2.17  | 1.48         | 1.26               |
| forward `el`                          | 1.34                       |       |              | 1.06               |
| backward `en-ueb-g2`                  | 30                         |       |              | 21                 |

Loading `en-ueb-g2` takes liblouis 5 ms, louis-rs 48 ms, and 26 ms with the four
changes. The table was measured before change 5. The default profile gives 2.5 times
here rather than #111's 3.4: the text, its emphasis and the liblouis version differ.

Measured again at `ee7b02a`, with changes 1 to 7, the same way:

| louis-rs ÷ liblouis                   | `ee7b02a`, default profile | + LTO |
|---------------------------------------|----------------------------|-------|
| forward `en-ueb-g2`, long calls       | 0.94                       | 0.87  |
| forward `en-ueb-g2`, 72-char calls    | 1.00                       | 0.92  |
| forward `el`                          | 0.92                       | 0.82  |
| backward `en-ueb-g2`                  | 13.0                       | 11.6  |

Forward, louis-rs is now about as fast as liblouis with the default profile, and faster
with LTO; change 8 came after this measurement. Backward is still 13 times as slow.
Loading `en-ueb-g2` takes about 26 ms against liblouis's 3.7 ms on this run, so a short
translation from a cold start is still dominated by loading.

Forward, the remaining cost is mostly allocation (a fresh candidate `Vec` per position,
candidates cloned with their `String`s and rules), the multipass VM and the trie; see
[Smaller items still open](#smaller-items-still-open). Two costs are structural and
deliberate: every candidate at a position is ranked where liblouis takes the first rule
that applies, and the indicators are precomputed over the whole input, which keeps
`trace` free of mutable state. On tables with many `context`, `correct` and
`pass2`–`pass4` rules louis-rs can be the faster of the two, as liblouis tries all of
them at every position (see [idea 1](#idea-1--reject-a-pattern-by-its-first-character)).

Backward was a different problem: about half of its time was `malloc`, `free` and
`memmove`, from cloning `ResolvedTranslation`s out of the trie. A cell sequence matches
far more rules backward than a word does forward. Change 7 took the rules out of those
clones; what is left of them is two `String`s each, 14% of backward translation at
`f16d9c3`, which the parked trie references remove.

### What is left

From the callgrind profile of `f16d9c3`, translation only. Forward `en-ueb-g2` (1.94 G
instructions): the regexp VM 44%, of it `context` patterns 32% and `match` patterns 11%
(idea 4, idea 5); the trie 20%; `malloc` and `free` about 14%; multipass pass-through
translations about 5% (parked). Backward (3.22 G): the trie 33%, of it candidate clones
14% (parked); `malloc` and `free` about 34%; the multipass stages 25%. `el` (0.91 G):
the multipass stages 62%, of it pass-through translations about 17% to make and most of
15% to drop (parked); `FirstCharIndex::candidates` lowercasing non-ASCII characters
through the Unicode tables, 5–7% (change 8). With both parked changes in, the regexp VM is the cost
forward and the trie backward.

## Smaller items still open

Shares are of translation time after ideas 1–3, from the callgrind profile of the
`regexp-prefilter` branch, so they are approximate for `main`.

- **`Thread` carries a redundant consumed span** (4-10%, wall clock rather than a
  profile share). Separating what a regexp captures from what it consumes (`9d9bc2b`)
  put a second `Range<usize>` in `Thread`, growing it from 24 to 40 bytes and cloning
  two ranges per `add_thread` call; the inlined thread list grew with it. `en-ueb-g2`
  word, sentence and paragraph cost 10.0%, 6.9% and 8.4%, backward paragraph 4.3%.
  The field is not needed. Only two pattern shapes exist and neither carries
  per-thread state: `Consume(Capture(x))` -- every `match` rule, and a `context` rule
  whose action has no `*` -- makes the two spans coincide, differing only in unit
  (bytes to slice the input, chars to report offset and length); `Consume(whole test)`
  -- a `context` rule whose action copies -- puts `ConsumeStart` at pc 0, so it opens
  at 0 for every thread and the span is `0..length`, where `length` is already the
  loop counter handed out as `weight`.

  Record the choice as a flag on `CompiledRegexp` during `emit`, drop the
  `ConsumeStart`/`ConsumeEnd` instructions and the `cp` cursor beside `sp`, and
  derive the offset and length once on the winning thread. The byte-to-char
  conversion becomes an O(n) scan per *successful* match instead of per thread
  per step, which is where it sat before `9d9bc2b` moved it into `add_thread`.
  The assumption to guard is that those two shapes stay the only ones -- a span
  that neither coincides with the capture nor spans the whole pattern brings the
  per-thread field back.

``` rust
// on CompiledRegexp, set during emit
enum Consumed { Capture, WholeMatch }

and at match time, once, on the single winning thread:

let (offset, length) = match self.consumed {
    Consumed::WholeMatch => (0, length),
    Consumed::Capture => (input[..captured.start].chars().count(),
                          input[captured.clone()].chars().count()),
};
```

- **Per-position `Vec` churn** (~10%). Each position allocates fresh
  `Vec<ResolvedTranslation>`s for the trie, nocross, `match` and `context` lookups,
  and `partition` doubles them. Thread one reusable buffer through `find` /
  `find_translations` / `trace`.
- **`ResolvedTranslation` is a fat clone.** Its rule is shared since change 7 of #111
  (`f16d9c3`); what a clone still copies is the two `String`s and the `Vec<Effect>`. The
  parked trie references of #111 avoid the clones themselves.
- **VM scratch buffers** (~3%). Two `ThreadList`s are built per `find_anchored` and
  `memset` is still 3.3%. Needs actual reuse across calls; shrinking the inline
  capacity from 64 to 32 was measured as noise. Prerequisite for idea 4. Change 1 of
  #111 skips most of these setups for `match` patterns, so re-measure before building.
- **`translate()` string clones.** Gone: `output()` returns `&str` since `5e41faf`. The
  parked multipass change of #111 goes further and makes no translation for a character
  that passes through.
- **Two-character index key.** Superseded by the literal prefix of
  [#111](#111--en-ueb-g2-against-liblouis), which compares every literal character a
  pattern starts with, not just two.
- **`u16` VM indexes** (2-5%, wall clock). `Split(usize, usize)` makes every
  `Instruction` 24 bytes; with `u16` instruction, class and translation indexes it is 8.
  The longest program the suite compiles has 510 instructions. `en-ueb-g2` word,
  sentence and paragraph measured -3.3%, -2.2% and -1.8%, backward paragraph -3.3%,
  `el` paragraph -5.2%. Parked on branch `regexp-u16-indexes` (`2b86c86`): a checked
  `ix()` conversion in `emit`, the program counter stays `usize`, and a test pins the
  size at 8 bytes. Relative jumps were considered first and add nothing on top: in a
  fixed-width enum they save no space that narrowing doesn't, and they cost an add
  per jump. Jump distances are short anyway (median 3, 35% are 1).

## Measured and rejected

Do not re-attempt these without a reason to think something has changed.

- **An index of the `context`, `correct` and pass rules by first character, on its
  own.** Measured, and deliberately not taken. A `Regexp::first_chars` over the AST
  and a per-character list of rules in `ContextPatterns` cut the YAML suite from 491 s
  to 144 s of user CPU (63 s to 18.7 s wall), with byte-identical output, and
  `de-g0.utb` forward on 40 000 characters from 0.56 s to 0.09 s (`de-g2.ctb` 0.61 s
  to 0.12 s, `en-us-g2.ctb` and backward unchanged). It is idea 2 again, for `context`
  rules only, and `regexp-prefilter` does it on the compiled program for `match` rules
  too. Not taken then; idea 2 has since landed and covers it.
- **FxHash for the maps and sets keyed by `char`.** A `BuildHasherDefault` with
  rustc's multiply-and-rotate hash over the 115 `HashSet<char>` and `HashMap<char, _>`
  saved about 2% of a suite run (491/494/493 s of user CPU against 483/482/485 s), and
  nothing on 40 000 characters. Safe, as these are filled from the table, never from
  the input, but not worth a 21-file change. A lookup in a three-member set costs
  6.6 ns with SipHash, 1.6 ns with Fx and 0.13 ns as a `Vec::contains`, so for a
  class as small as the space characters a `Vec` beats any hash. What did matter:
  `CharacterClasses::is_whitespace` cloned the whole set of space characters at every
  call (fixed in `c73f1e6`).

  **Revisited for #111**, with a reason: those measurements were taken while two costs
  that hash per character dominated, the emphasis classes and
  `CharacterClasses::defines`, and before the noise above was known. With those removed
  it is worth 3–11% of translation cycles and 41% of `en-ueb-g2`'s table loading; see
  [#111](#111--en-ueb-g2-against-liblouis).
- **Splitting the input into words to look for the `compbrl` triggers.** Readable, but
  2.5 times slower than #63's scan: it asks every character whether it is a space,
  and runs `str::contains` for every word and trigger, each of which sets up a
  searcher. `match_indices` over the whole input is both shorter and faster.

- **Sorted `Vec` + `binary_search` for the VM's character classes, with no bitmap.**
  8% *slower* than the `HashSet<char>` it replaced, on forward `en-ueb-g2`. The win in
  idea 3 is the bitmap, not the removal of hashing.
- **A heap range bitmap for character classes.** Replacing `CharacterSet::ascii`
  with a `Box<[u64]>` spanning whatever code point range the members occupy, so that
  any script gets a bitmap, costs **43%** on forward `en-ueb-g2` and gains nothing.
  Of `en-ueb-g2`'s 1587 compiled classes only ~183 span fewer than 256 code points;
  the rest span 8 000 to 973 000, because a class routinely holds ASCII plus accented
  Latin plus virtual dots. So the bitmap usually exceeded any sane cap and was never
  built, leaving the fallback *plus* a new branch — and where it was built, the
  pointer chase outweighed it. A single movable 256-bit window at a build-time base
  fails for the same reason: it covers only those ~183 classes.
- **Narrowing the regexp opcode operands to 32 bits.** `Split` is the widest
  `Instruction` variant, so shrinking `InstructionIndex`, `CharacterClassIndex`,
  `TranslationIndex` and `Thread`'s capture offsets from `usize` to `u32` does halve
  those structs as predicted, and does double how much bytecode and how much of a
  `ThreadList`'s inline thread set fits in a cache line. It bought nothing on
  `benches/translate.rs`.

  The premise didn't hold because the 42–45% the `ThreadList` ADR ([ADR-0011](adr/0011-regexp-find-inline-bitset.org)) once measured came
  from removing heap allocation and from stopping a 1.5 KB *by-value* swap per input
  character. Neither cost scales with the struct size any more: `current` and `next`
  are references, so the per-step swap is two pointers whatever a `ThreadList`
  weighs. (Recorded in full in `TODO.org`.)
- **Shrinking `ThreadList`'s inline capacity** from `SmallVec<[Thread; 64]>` to 32,
  to cut the `memset` cost. Noise in both directions.
- **Handing out references instead of cloning stored translations** (2026-09-03). The
  premise was the fat clone above: 184 of a `ResolvedTranslation`'s 288 bytes are its
  `Option<AnchoredRule>`, cloned per candidate per node in
  `find_translations_from_node`. The experiment was an upper bound — store no origin
  in the trie at all, so a candidate clone skips the rule entirely, which saves
  strictly more than any `Arc` or `Cow` could. Doing *less* work measured 2% **slower**
  (word 188.7 µs → 193.0 µs, sentence 2.127 ms → 2.181 ms, paragraph 13.95 ms →
  14.19 ms) and unchanged on `check da-dk-g28-dictionary_harness.yaml` (6.63/6.82 s →
  6.75/6.68 s). Two workloads on purpose: the criterion bench is regexp-dominated by
  design, the dictionary harness leans on the trie. Neither can see the clone.

  **Reopened for backward translation (#111), and overturned.** Neither workload above
  was backward. Backward `en-ueb-g2` on 116 000 cells spent about half its time in
  `malloc`, `free` and `memmove`. Sharing the rule through an `Arc` (change 7 of #111,
  `f16d9c3`) measured −37% cycles backward and −21% forward, and handing out references
  from the trie (parked) another −21% backward. The verdict above no longer holds.

  The parked change takes this shape: tables keep owning their translations and hand out
  `&ResolvedTranslation`, so the stored type needs no lifetime and cannot self-reference
  — but the candidate list is mixed. Trie and display candidates are stored,
  `match`/`context` ones are built per match from `Translation::Unresolved` via
  `resolve(capture, …)`, and the indicator modules derive theirs per position, so
  `trace` collects them as `Cow<'_, ResolvedTranslation>`.
- **Offset buckets for delayed translations**. Rejected without being built, because the
  list it would index is virtually always empty. `trace` keeps delayed translations in one
  flat `Vec` and rescans it twice per input position — `update_offsets` to decrement each
  offset, `partition_delayed_translations` to split off what has come due — so bucketing
  by offset looks like an obvious win. Instrumenting the length over the whole YAML suite
  says otherwise:

  |                                         |              |
  |-----------------------------------------|--------------|
  | input positions measured                | > 20 000 000 |
  | positions where the list holds anything | 0.84%        |
  | longest it ever gets                    | 8            |

  Note *why*, because the obvious reason is wrong: it is not that pre-patterns are
  rare. 230 of `en-ueb-g2`'s 356 `match` rules carry a real one. A position only gets
  a delayed entry when a pattern actually *matches* there with a non-zero pre-pattern
  length, and matches are rare relative to positions. Scanning up to eight elements
  beats indexing a bucket map, and the empty case already allocates nothing: `collect`
  on an exhausted-length iterator and `partition`'s two `Vec::new()`s never touch the
  heap.

  The idea is a queue keyed by when an entry comes due: deal with the entries at offset 0,
  then pop the ones at offset 1, and so on. This would remove the per-position *rebuild*,
  not just shorten a scan. Measured as an upper bound anyway, by skipping `update_offsets`
  and `partition_delayed_translations` entirely whenever nothing is pending, which is
  strictly better than any queue could manage: no measurable difference on any of the
  three benchmark groups.

  One argument does survive, and it is not about speed. `update_offsets` carries

  ```rust
  .filter(|t| t.offset() >= decrement)   // drop translations where the offet is smaller than the decrement
  ```

  so a pending translation whose due position falls *inside* the span just consumed is
  silently discarded. Keyed by absolute due position, that stops being a filter
  predicate and becomes visible structure — the buckets inside the consumed span are
  simply never visited, and whether that is right has to be decided rather than
  assumed.

## Standing lessons

Both of these cost about 12% of a suite run and neither is visible in the code that
caused it.

- **Keep the values of maps consulted per character small.** When `DisplayTable`
  started storing whole translations, widening `HashMap<char, char>` (4-byte values,
  ~1 KB) to `HashMap<char, ResolvedTranslation>` (288-byte values, ~73 KB for
  `unicode.dis`) turned a per-character lookup into a cache miss, over 2.2M
  assertions. Fixed by boxing the rule inside the value, which is 16 bytes.
  Interleaved four ways: baseline without rules 58.2 s, inline translations 65.3 s,
  small value plus a `Vec` indexed by `usize` 57.9 s, boxed rule 58.7 s. How the value
  is shrunk doesn't matter, only that it is.
- **A purely cosmetic move between modules can cost real time.** Moving
  `DisplayTable` from `translator.rs` into `translator::table::display` (`6e5b591`)
  cost 12% of a suite run for no change in code: 53.1/53.3 s before, 59.5/59.8 s
  after, interleaved. Release builds default to 16 codegen units split per module, so
  `DisplayTable::trace` and `displayed` lost cross-unit inlining with their caller in
  `pipeline.rs`. `#[inline]` on those two recovers all of it (53.3/53.0 s) — measured,
  then dropped, parity first. `codegen-units = 1` or LTO in the release profile would
  make the whole question go away; see the release profile under
  [#111](#the-plan).

## Results

### What landed: idea 3 alone

`cargo bench --bench translate`, against the `HashSet<char>` it replaced:

|                                | before   | after    |           |
|--------------------------------|----------|----------|-----------|
| `en-ueb-g2/word`               | 172.3 µs | 135.4 µs | 1.27×     |
| `en-ueb-g2/sentence`           | 1.999 ms | 1.468 ms | 1.36×     |
| `en-ueb-g2/paragraph`          | 12.71 ms | 9.403 ms | **1.35×** |
| `en-ueb-g2-backward/paragraph` | 13.01 ms | 13.59 ms | 0.96×     |
| `el/paragraph`                 | 1.373 ms | 1.373 ms | 1.00×     |

Table-compile cost is `en-ueb-g2` 19.3 → 20.4 ms (+6%) for building the sorted
fallbacks; `de-g2` and `zh-tw` are within noise. Paid once per table load.

Correctness unchanged: the full YAML summary — 2 224 727 assertions across 70 files,
both directions — is byte-identical to the pre-change baseline, and 271 unit tests pass.

### Ideas 1–3 together, on the branch

Measured on `regexp-prefilter` before idea 2 landed on its own (`50f33f6`); the
branch is gone. `cargo bench --bench translate`, ideas 1–3 against `main` of the time:

|                                | before   | after   |           |
|--------------------------------|----------|---------|-----------|
| `en-ueb-g2/word`               | 173.6 µs | 65.3 µs | 2.66×     |
| `en-ueb-g2/sentence`           | 1.947 ms | 821 µs  | 2.37×     |
| `en-ueb-g2/paragraph`          | 12.55 ms | 5.17 ms | 2.43×     |
| `en-ueb-g2-backward/paragraph` | 13.23 ms | 3.88 ms | **3.41×** |
| `el/paragraph`                 | 1.384 ms | 688 µs  | 2.01×     |

Backward gains most because it starts from the worst case: `context` rules, which
neither implementation prefilters at all.

The cost is at table-compile time, where the first-character sets get built:
`en-ueb-g2` 18.9 → 22.1 ms (+17%), `de-g2` +3%, `zh-tw` −1%. Paid once per table
load.

Correctness is unchanged. The full YAML summary — 2 224 727 assertions across 70
files, both directions — is byte-identical to the pre-change baseline, and the 270
unit tests pass.
