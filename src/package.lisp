(cl:defpackage #:cl-sregex
  (:nicknames #:sregex)
  (:use #:common-lisp)
  (:documentation
   "Sam's structural regular expressions, lifted VERBATIM out of vier
\(src/sam-regex.lisp, src/sam-structural.lisp) at the point the code
stopped being editor-specific.  Two systems fill this package (see
cl-sregex.asd for load order): #:cl-sregex, the dependency-free core
\(the leftmost-longest NFA dialect in regex.lisp, the x/y/g/v command
algebra over it in structural.lisp), and #:cl-sregex/checks, the
property generators and the differential battery against the ssam
oracle, which pulls in uiop for the subprocess.

Everything here is PURE: strings in, spans and edit lists out.  The
line the library stops at is the buffer -- vier's STRUCTURAL-EXECUTE,
which replays an edit list onto cursor primitives, stays in vier, and
that omission is the boundary's whole definition.  APPLY-STRUCTURAL-EDITS
is the string-side counterpart a non-editor consumer wants instead.

Names are carried over UNCHANGED.  The `sam-' and `structural-'
prefixes are redundant under a package prefix -- SREGEX:SAM-COMPILE
says `sam' twice -- but vier's CHARTER.md rules the D-21 names as
contract, so renaming is a charter amendment, not a lift.")
  (:export
   ;; The dialect engine (regex.lisp, vier's CHARTER.md `D-21'): the
   ;; library's floor and the reason the core system depends on
   ;; NOTHING.  A consumer that wants only leftmost-longest matching
   ;; -- window-title rules, say -- reaches these four and never
   ;; touches the command language above them.  COMPILE once, then
   ;; SEARCH for the first match or X-MATCHES for the whole ordered
   ;; span list under the measured resume/empty-match rule.
   #:sam-compile
   #:sam-search
   #:sam-x-matches
   ;; EMPTYABLE-P is public for the same reason y's restriction is
   ;; ruled rather than internal: a caller building its own loop must
   ;; be able to ASK before it commits, without catching an error.
   #:sam-emptyable-p
   ;; The engine's one condition.  Exported because SAM-COMPILE and
   ;; SAM-EMPTYABLE-P both signal it on a malformed pattern, and a
   ;; caller that cannot NAME the condition cannot handle it -- an
   ;; unexported error class is an error class no one can catch.
   #:sam-regex-error
   ;; The command language (structural.lisp, `D-21'): parse once, then
   ;; ask for dots (the selection) or edits (the diff).  These are the
   ;; functions vier's isearch session and its replay checks call
   ;; across what is now a package boundary, and they are the same
   ;; ones a config.lisp command calls -- the surface was already
   ;; public inside vier, the lift only made it enforceable.
   #:parse-structural
   #:structural-dots
   #:structural-edits
   ;; The two pure appliers over an edit list.  APPLY-STRUCTURAL-EDITS
   ;; is the string half the ssam differential compares against, and
   ;; the whole answer for a caller with no buffer; STRUCTURAL-PREVIEW
   ;; adds the post-edit spans the edit rung's what-you-will-get
   ;; display reads.
   #:apply-structural-edits
   #:structural-preview
   ;; The parser's condition and its reader.  Same argument as
   ;; SAM-REGEX-ERROR, one step further: vier's session catches the
   ;; condition AND prints its text into the echo line
   ;; (isearch-session.lisp:223), so the reader crosses the boundary
   ;; with the class.  A condition whose payload is unreachable
   ;; forces callers into PRINC-TO-STRING on the condition itself.
   #:structural-parse-error
   #:structural-parse-error-text
   ;; STRUCTURAL-COMMAND readers reached from outside the sam files.
   ;; They were absent from vier's D-21 export block only because vier
   ;; is one package and the calls needed no export to work; under a
   ;; real boundary each is a genuine crossing, verified against its
   ;; caller in vier/src/isearch-session.lisp:
   ;;
   ;;   WHOLEP  -- lines 244, 515, 519: the bare `,' address, read to
   ;;              decide region-as-dot versus whole-buffer.
   ;;   HEAD    -- line 245: nil or (:to SIDE), the comma-led compound.
   ;;   EDITOR  -- lines 336, 501, 506: nil for a selection line, an
   ;;              edit form otherwise -- the SELECT/EDIT rung split.
   ;;
   ;; STRUCTURAL-COMMAND-LOOPS stays internal on the same test: its
   ;; only readers are in structural.lisp itself.
   #:structural-command-wholep
   #:structural-command-head
   #:structural-command-editor
   ;; The QA layer's entry points (#:cl-sregex/checks, regex-checks.lisp
   ;; and structural-checks.lisp).  Only the runners are exported --
   ;; the generators and the ssam subprocess plumbing behind them have
   ;; no caller outside this package -- and they are exported at all
   ;; so scripts/ci.sh can invoke the battery without a `::' prefix.
   #:run-sam-regex-checks
   #:run-sam-structural-checks))
