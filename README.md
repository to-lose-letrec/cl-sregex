# cl-sregex

Structural regular expressions for Common Lisp: the regex dialect of Rob
Pike's `sam` editor, and the `x` / `y` / `g` / `v` command language built on
it.

The library is pure. Strings go in; match spans and edit lists come out.
Nothing here touches a buffer, a file or a stream.

Every rule in it was established by probing plan9port's `ssam` and writing
down what it answered, and a differential test still compares the two on
every run. [PROVENANCE.md](PROVENANCE.md) holds that evidence, and the four
places where this engine deliberately differs.

## Why structural regular expressions

Most regex tools assume the line is the unit of work. Sam's command language
drops that assumption: a command names *pieces* of the text with one pattern,
then narrows, splits or edits those pieces with further patterns.

    ,x/.*\n/ g/^name/ s/old/new/

reads as: over the whole text, take each line; keep the ones that start with
`name`; in each of those, replace `old` with `new`. Each step works on the
pieces the step before it produced.

The idea is from Pike's paper *Structural Regular Expressions* (1987).

## Loading

There are two systems.

- `cl-sregex` is the library. It depends on nothing.
- `cl-sregex/checks` is the test battery. It depends on `uiop`, and uses
  `ssam` from plan9port if it is on the path.

Put the directory where ASDF can find it and load it:

```lisp
(asdf:load-system "cl-sregex")
```

The package is `cl-sregex`, nicknamed `sregex`.

## The regex engine

Compile a pattern once, then search with it. Positions are character offsets
into the string, and every search takes an explicit start and end.

```lisp
(defvar *nfa* (sregex:sam-compile "a|ab"))

(sregex:sam-search *nfa* "xxab" 0 4)
;; => 2, 4          the longest match wins, so "ab" and not "a"

(sregex:sam-x-matches (sregex:sam-compile "[a-z]+") "foo bar  baz" 0 12)
;; => ((0 . 3) (4 . 7) (9 . 12))
```

`sam-search` returns the first match as two values, or `NIL`.
`sam-x-matches` returns every match in order as `(start . end)` pairs, under
sam's rule for where the next search resumes and when an empty match counts.

A malformed pattern signals `sam-regex-error`:

```lisp
(sregex:sam-compile "a(")
;; signals SAM-REGEX-ERROR: unclosed ( in pattern
```

### The dialect

| Syntax | Meaning |
|---|---|
| `.` | any character except newline |
| `*` `+` `?` | zero or more, one or more, optional |
| `[a-z]` `[^a-z]` | character class, negated class |
| `( )` `\|` | grouping, alternation |
| `^` `$` | start of line, end of line |
| `\n` | a newline |
| `\` | quotes the next character |

Things that will surprise a reader coming from PCRE:

- **Matching is leftmost-longest**, not leftmost-first. `a|ab` matches `ab`.
- **There are no capture groups**, no backreferences and no counted repeats.
  A match is one span.
- **A negated class does not match newline.** `[^x]+` over two lines gives
  two matches.
- **`$` holds before a newline, and not at the end of text** that has no
  final newline. `a$` does not match in `"ba"`.
- **A literal `]` in a class is written `\]`.** The POSIX `[]a]` form is not
  supported.

`sam-emptyable-p` answers whether a pattern can match the empty string,
without compiling it:

```lisp
(sregex:sam-emptyable-p "a*")   ; => T
(sregex:sam-emptyable-p "a+")   ; => NIL
```

## The command language

Parse a command line once, then ask for its edits over a text.

```lisp
(defvar *text* (format nil "name = old~%other = old~%"))
(defvar *command* (sregex:parse-structural ",x/.*\\n/ g/^name/ s/old/new/"))

(sregex:structural-edits *command* *text* 0 (length *text*))
;; => ((7 10 . "new")), ((0 . 11))

(sregex:apply-structural-edits *text* '((7 10 . "new")))
;; => "name = new
;;     other = old
;;    "
```

`structural-edits` returns two values: the edit list, and the final set of
pieces (sam calls each one a *dot*). An edit is `(start end . replacement)`.
The list is sorted and its edits never overlap, so a caller with a buffer can
replay it onto its own insert and delete operations.
`apply-structural-edits` does that for a string.

A command with no editing verb is a selection. `structural-dots` returns the
pieces it names:

```lisp
(sregex:structural-dots (sregex:parse-structural ",x/[a-z]+/ g/t/")
                        "one two three" 0 13)
;; => ((4 . 7) (8 . 13))
```

`structural-preview` applies an edit list and also reports where each
replacement landed in the result, which is what an editor needs to show a
change before making it.

A malformed command signals `structural-parse-error`; its text is read with
`structural-parse-error-text`.

### Commands

A command line is an optional address, a chain of loops, and an optional
editing verb.

| Part | Form | Meaning |
|---|---|---|
| Address | `,` | the whole text; without it, the range the caller passed |
| Loop | `x/re/` | each match becomes a piece; bare `x` means each line |
| | `y/re/` | the pieces *between* the matches |
| | `g/re/` | keep a piece if the pattern matches inside it |
| | `v/re/` | keep a piece if it does not |
| Edit | `c/text/` | replace each piece |
| | `a/text/` `i/text/` | append after, insert before |
| | `d` | delete |
| | `s/re/text/` | substitute the first match in each piece; trailing `g` for all; `&` is the matched text |
| | `m addr` `t addr` | move, copy to an address (`0` and `$` are start and end of text) |
| Block | `{ cmd cmd }` | run several commands over the same piece |

After a loop, `/re/`, `.` and `a1,a2` may appear as chain elements; they
reshape each piece in the way a sam address would.

All positions are computed against the original text, and the edits are
applied together at the end. A later step never sees an earlier step's
change.

```lisp
(defun run (line text)
  (let ((command (sregex:parse-structural line)))
    (sregex:apply-structural-edits
     text (sregex:structural-edits command text 0 (length text)))))

(run ",y/ / c/_/" "a b c")            ; => "_ _ _"
(run ",x/a+/ s/a/<&>/g" "caab")       ; => "c<a><a>b"
(run ",x/b/ c/BBB/" "abcabc")         ; => "aBBBcaBBBc"
```

## Where it differs from sam

These are decisions, each argued in [PROVENANCE.md](PROVENANCE.md).

- **A repeat over a body that can match empty works here.** `(d*|ab)+`
  matches; plan9's engine silently matches nothing.
- **`^` and `$` are assertions wherever they appear.** Plan 9 treats them as
  literal characters in interior positions.
- **`y` refuses a pattern that can match empty**, and names the reason.
- **A block must fit on one line.**

Not implemented: `p` and `!`, line-number addresses, and delimiters other
than `/`.

## Performance

The engine is a Thompson NFA simulated from each position, so it costs
positions × states. It was built to be exact, for interactive editing and
rule matching, and has not been optimised. Measure before putting it in a hot
path.

## Tests

```sh
sh scripts/ci.sh
```

This runs directed cases for both layers, then 60 generated patterns and 60
generated commands against `ssam`. The script uses SBCL and Quicklisp.

If `ssam` is not on the path, the comparison is skipped and the run still
passes. Look for the `0 divergences` line in each stage: that line is the
only sign the comparison ran.

## Origin

The code was extracted from the `vier` editor, which is why the exported
names carry `sam-` and `structural-` prefixes that the package name makes
redundant. The editor-side code that applies an edit list to a buffer stayed
behind.

## Licence

MIT. See [LICENSE](LICENSE).
