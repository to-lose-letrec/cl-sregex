# Provenance

How this dialect was established, and why it diverges from plan9's where it
does. The source files state the *law*; this file states the *evidence*.

## ssam as an executable oracle

Nothing in `src/regex.lisp` or `src/structural.lisp` was written from memory of
what sam does. Every rule was probed against plan9port's `ssam` — the batch
front end to sam — and written down only after the oracle answered. Where a
probe contradicted the obvious reading, the probe won.

That discipline is not merely historical. It is still enforced, on every CI run,
by `src/regex-checks.lisp` and `src/structural-checks.lisp`: both generate
random inputs, run them through `ssam` as a subprocess, and compare. The
structural battery compares the **whole edited text, byte for byte**.

| Battery | Generates | Compares |
|---|---|---|
| `run-sam-regex-checks` | 60 patterns | match spans, via a wrap oracle |
| `run-sam-structural-checks` | 60 commands | whole edited text |

Both are seeded (`*structural-differential-seed*` = `20260806`,
`*structural-differential-count*` = `60`), so a green run is reproducible rather
than lucky. Both skip loudly — printing `ssam NOT FOUND -- differential
SKIPPED` and still returning `t` — when `ssam` is not on the path. **A green CI
is therefore not by itself proof the differential ran.** Each stage's
`0 divergences` line is the only evidence it did.

Probe rounds: 2026-08-05 (the dialect and the command algebra), 2026-08-06 (the
chain-element addresses, and the seeding law found by source-reading sam's
`regexp.c` after the structural differential caught its shadow), and the brace
rounds BM1–BM11 (blocks, `m`/`t`, and the sequence law).

## Measured facts worth the surprise

These are the probes whose answers a reader arriving from PCRE would guess
wrong. Each is asserted in the directed truth tables.

- **`.` never matches newline**, and neither does a *negated* class. `[^x]+`
  over `"aa\nbb"` yields two matches, not one.
- **Preference is leftmost-longest**, Plan 9's POSIX-style answer, not PCRE's
  leftmost-first. `a|ab` takes `ab`. `aa*` takes the whole run.
- **A pattern can still match across lines** — `\n` is a literal newline, so
  `a\nb` wraps the seam. The newline exclusion is about `.` and classes, not
  about the engine.
- **No submatch semantics at all.** No backreferences, no counted repeats, and
  therefore no capture groups — only the overall span exists. This is the
  dialect, not an omission.
- **The `[]a]` POSIX bracket trick is absent.** A `]` immediately after `[` or
  `[^` closes an empty class. A literal `]` inside a class is backslash-quoted.
- **The x-loop's empty-match rule.** Matches are found leftmost-first from the
  region start; after each match the search resumes at its *end*; an empty
  match is suppressed exactly at the previous match's end position; every empty
  match advances the scan by one. Measured signature: `a*` over `"baaa b"`
  yields empty@0, `"aaa"`, empty@5, empty@6.
- **The seeding law** (sam's `execute()`, `regexp.c`). A match may *start* at
  the scan's end position only when the scan *began* there. This — not any
  anchor guard — is why `x/^/` marks no phantom last line while `x/c*/` does,
  and why `s` inside an empty end-of-text dot sees `^` hold there. Probed as
  B1/B2/B3 and A3.
- **The sequence law** (BM2–BM11). Edits apply in generation order, each
  starting at or after the previous accepted edit's end, zero-width edits
  stacking at a boundary. The first violation silently **aborts the
  remainder**; what was already accepted still applies. This is why `m 0`
  gathers exactly one dot before aborting while `t 0` gathers all — measured,
  and predicted by the model before it was measured.

## Ruled divergences

Four places where this engine deliberately does not match plan9's. Each is a
decision, not a defect, and each is why the differential's generator restricts
itself to the language both engines actually share.

**1. Closures over empty-capable bodies work here.** `(d*|ab)+` and kin match
correctly; plan9's engine silently matches *nothing* — the whole pattern goes
dead, exit 0, no complaint. A Thompson NFA has no empty-loop problem, so there
was nothing to reproduce. The differential filters such patterns out through
the parser's own emptyable walk (`sam-emptyable-p`), which is why that
predicate is public: a caller building its own loop must be able to ask before
it commits.

**2. `^` and `$` are assertions everywhere.** In this engine they are
zero-width position tests wherever they appear. The elder engines — plan9's and
GNU's alike — treat them as literal characters in interior positions, a
parser-era accident nobody should have to remember. This one was *not* measured
into existence; it was ruled. The differential confines itself to edge anchors,
the shared language.

**3. `y` refuses emptyable patterns.** The complement loop over a pattern that
can match the empty string has no coherent reading, so it is refused by name
rather than given an arbitrary one.

**4. Blocks are single-line.** `{ cmd cmd }` must fit on one line. This
restriction was inherited from the editor this library was extracted from,
where the command prompt is a single line; `ssam`'s own one-line braces are
silently inert, so the differential feeds `ssam` the multiline translation
instead. It is the one restriction here that reflects a consumer's shape rather
than the dialect's, and it is a candidate for removal — a standalone caller has
no prompt.

## Not implemented

Recorded so their absence reads as a decision rather than an oversight: `p` and
`!`; explicit line addresses beyond the `m`/`t` atoms `0` and `$`; delimiters
other than `/`. Sequential top-level commands on one line are not a thing
`ssam` itself honours (probed: silently inert), so one command line is one
address and one chain.

## Engine shape

Recursive-descent parser to a tree, Thompson NFA, per-position longest-match
simulation. The simulation is O(positions × states) — a reference-model trade,
exactness first. It has not been optimised, and for the interactive and
rule-matching workloads it was built for it has not needed to be. Anyone
putting it in a hot path should measure first.

## Origin

Extracted from the `vier` editor, where this code shipped as `src/sam-regex.lisp`
and `src/sam-structural.lisp` under that project's `D-21` ruling. The exported
names retain their `sam-` and `structural-` prefixes from that origin; they are
redundant under a package prefix and were kept deliberately, because in vier
those names are contract.

The editor-side applier — which replays an edit list onto buffer primitives —
did **not** come across, and its absence is the boundary's definition. This
library is pure: strings in, spans and edit lists out.
