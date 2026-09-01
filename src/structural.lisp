(cl:in-package #:cl-sregex)

;;;; The structural command language -- Sam's algebra over the dialect
;;;; engine.  Every semantic below was probed against ssam before it was
;;;; written down; see PROVENANCE.md for the evidence and the ruled
;;;; restrictions.
;;;;
;;;;   ADDRESS   `,' the whole range, or nothing -- the caller's dot.
;;;;             A caller with a region passes it; a caller without
;;;;             passes the whole text.
;;;;   LOOPS     x/re/ -- each match becomes a dot (bare x defaults
;;;;             to /.*\n/, the lines idiom); y/re/ -- the COMPLEMENT
;;;;             pieces, always matches+1 of them, empties included
;;;;             at the edges and between adjacent matches (,y/a/c/Y/
;;;;             over "aa\n" gives YaYaY); g/re/ keeps a dot the
;;;;             pattern matches somewhere inside, v/re/ the ones it
;;;;             does not.  Loops nest freely; all spans are computed
;;;;             against the FROZEN text (sam's transcript
;;;;             discipline), edits applied at the end.
;;;;   EDITOR    c/text/ replaces each dot; a/text/ appends after
;;;;             it; i/text/ inserts before it; d deletes it;
;;;;             s/re/text/ substitutes the FIRST match inside each
;;;;             dot -- trailing g for all -- with `&' the matched
;;;;             text.  No editor at all is a SELECTION: the dot set
;;;;             stands alone, which is what a caller navigating
;;;;             rather than editing asks for.
;;;;   ADDRESS   `.', `/re/', and the compound `a1,a2' as CHAIN
;;;;   ELEMENTS  ELEMENTS after a loop: each incoming dot is RESHAPED.
;;;;             `.' re-selects the dot; `/re/' selects the first
;;;;             match searching forward from the dot's END --
;;;;             inclusive, a match may begin exactly there --
;;;;             WRAPPING the whole text, never just the caller's
;;;;             range, because sam addresses navigate the file;
;;;;             `a1,a2' evaluates BOTH sides from the incoming dot
;;;;             (comma, not semicolon) and spans a1's start to a2's
;;;;             end, kept iff a2.end >= a1.start -- equality is the
;;;;             empty span, a legal insertion point.  A side with no
;;;;             match after the wrap, or an inverted compound,
;;;;             ABORTS the walk from that dot on.
;;;;             Refused by RULING: an address as the FIRST chain
;;;;             element (sam parses `, /a/' as the compound head
;;;;             `0,/a/', not head-then-element -- the refusal keeps
;;;;             the head unambiguous), empty compound sides, and
;;;;             more than one comma per address.
;;;;   BRACES    `{ cmd cmd }' -- each sub-command runs over the SAME
;;;;             incoming dot, edits accruing in command order against
;;;;             the FROZEN text (an s after a c still searches the
;;;;             original).  A sub-command is chain elements ending in
;;;;             an editor or a nested block; every sub-command must
;;;;             edit -- a selection needs no braces.  Blocks are
;;;;             SINGLE-LINE by ruling (PROVENANCE.md records why, and
;;;;             that it is the one restriction here inherited from a
;;;;             consumer's shape rather than the dialect's).
;;;;   M / T     `m ADDR' moves each dot's text, `t ADDR' copies it:
;;;;             the destination -- the element address grammar plus
;;;;             the atoms `0' and `$', ARGUMENT POSITION ONLY --
;;;;             evaluates from the dot on the frozen text, and the
;;;;             text lands AFTER its end.  m emits delete and insert
;;;;             in sam's branch order; the SEQUENCE LAW then
;;;;             arbitrates globally, so m 0 gathers exactly one dot
;;;;             before aborting while t 0 gathers all.
;;;;   ESCAPES   \n \t \/ \\ in texts; \& for a literal ampersand in
;;;;             an s replacement.
;;;;
;;;; Not implemented, deliberately: p/!; explicit line addresses beyond
;;;; the m/t atoms; delimiters other than `/'.  Sequential top-level
;;;; commands on one line are not a thing ssam itself honors, so one
;;;; command line is ONE address and ONE chain.  Edits obey THE SEQUENCE
;;;; LAW: generation order, each starting at or after the previous
;;;; accepted edit's end, zero-width at the boundary stacking; the first
;;;; violation silently ABORTS the remainder -- what was accepted
;;;; applies.

(defstruct (structural-command (:constructor %make-structural-command))
  "A parsed command line: WHOLEP is the bare `,' address; HEAD nil or
\(:to SIDE) -- the comma-led compound `,ATOM', sam's 0,ATOM (the
2026-08-06 head ruling: THE COMMA IS THE ADDRESS CLAIM -- a leading
slash or dot is never structural, it is a pattern; sam's slash-led
head forms are deferred with that collision as the reason); LOOPS a
list of chain elements in order -- (KIND NFA PATTERN-STRING) with
KIND one of :x :y :g :v, or (:addr SIDE1 SIDE2) with each side
\(:dot) or (:re NFA PATTERN-STRING) and SIDE2 NIL for a bare
address; EDITOR nil or (:c TEXT) (:a TEXT) (:i TEXT) (:d) (:s NFA
PATTERN TEXT ALLP) (:m DEST) (:t DEST) with DEST (:atom :bof|:eof)
or an (:addr ...) element, or (:block SUBS) with each sub
\(LOOPS . EDITOR)."
  wholep
  head
  loops
  editor)

(define-condition structural-parse-error (error)
  ((text :initarg :text :reader structural-parse-error-text))
  (:report (lambda (c s)
             (format s "~a" (structural-parse-error-text c)))))

(defun parse-structural (line)
  "Parse LINE into a STRUCTURAL-COMMAND, or signal
STRUCTURAL-PARSE-ERROR with the malformation named.  This parser
speaks only the structural language: a line that does not even BEGIN
structurally (no `,' and no command letter with its delimiter) is a
bare pattern, and a caller that wants to accept those elaborates them
to ,x/pattern/ itself before calling here."
  (let ((pos 0)
        (len (length line)))
    (labels ((peek () (and (< pos len) (char line pos)))
             (fail (fmt &rest args)
               (error 'structural-parse-error
                      :text (apply #'format nil fmt args)))
             (skip-spaces ()
               (loop while (eql (peek) #\Space) do (incf pos)))
             (delimited-body ()
               ;; Read to the next unescaped `/', which is consumed;
               ;; returns the RAW text, backslashes kept (patterns
               ;; need them; RESOLVE-TEXT strips them for editor
               ;; texts).  The opener has already been consumed --
               ;; which is exactly what lets s/re/text/ share its
               ;; middle slash: re's closer IS text's opener, so the
               ;; second body starts with no opener of its own.
               (with-output-to-string (s)
                 (loop for c = (peek)
                       do (cond ((null c) (fail "unclosed / in command"))
                                ((eql c #\/) (incf pos) (return))
                                ((eql c #\\)
                                 (incf pos)
                                 (let ((q (peek)))
                                   (unless q (fail "command ends after \\"))
                                   (incf pos)
                                   (write-char #\\ s)
                                   (write-char q s)))
                                (t (incf pos) (write-char c s))))))
             (delimited ()
               (unless (eql (peek) #\/)
                 (fail "expected / after the command letter"))
               (incf pos)
               (delimited-body))
             (resolve-text (raw &key ampersandp)
               ;; Editor-text escapes: \n \t \/ \\ (and & handling
               ;; markers when AMPERSANDP -- the s replacement keeps
               ;; & meaningful, so a literal one arrives as \&).
               (with-output-to-string (s)
                 (let ((i 0) (n (length raw)))
                   (loop while (< i n)
                         do (let ((c (char raw i)))
                              (cond ((and (eql c #\\) (< (1+ i) n))
                                     (let ((q (char raw (1+ i))))
                                       (case q
                                         (#\n (write-char #\Newline s))
                                         (#\t (write-char #\Tab s))
                                         (#\& (if ampersandp
                                                  (progn (write-char #\Nul s)
                                                         (write-char #\& s))
                                                  (write-char #\& s)))
                                         (t (write-char q s)))
                                       (incf i 2)))
                                    (t (write-char c s)
                                       (incf i 1))))))))
             (compile-or-fail (pattern)
               (handler-case (sam-compile pattern)
                 (sam-regex-error (e)
                   (fail "~a" (sam-regex-error-text e))))))
      (skip-spaces)
      (let ((wholep nil)
            (head nil)
            (loops '())
            (editor nil))
        (when (eql (peek) #\,)
          (incf pos)
          (setf wholep t)
          ;; THE COMMA-LED HEAD (H6/H8/P15, ssam-measured): `,ATOM'
          ;; -- space optional, sam binds across it -- is the
          ;; compound 0,ATOM, BOF through the atom's end.  Only the
          ;; comma can open an address (the head ruling); an atom
          ;; here is the comma's right side, not a chain element.
          (skip-spaces)
          (let ((c (peek)))
            (when (member c '(#\. #\/))
              (setf wholep nil
                    head
                    (list :to
                          (cond ((eql c #\.) (incf pos) '(:dot))
                                (t (incf pos)
                                   (let ((pattern (delimited-body)))
                                     (list :re
                                           (compile-or-fail pattern)
                                           pattern)))))))))
        (labels
            ((parse-loop-element (c)
               ;; x/y/g/v -- returns (KIND NFA PATTERN).
               (incf pos)
               (let* ((kind (intern (string-upcase (string c))
                                    :keyword))
                      (pattern
                        (if (eql (peek) #\/)
                            (delimited)
                            ;; Bare x: the lines idiom, sam's own
                            ;; default (probed through ,x g/^foo/).
                            (if (eql c #\x)
                                ".*\\n"
                                (fail "~c needs /pattern/" c)))))
                 ;; RULED RESTRICTION: y refuses a pattern that can
                 ;; match empty -- "between adjacent empty matches"
                 ;; has no meaning worth having, and plan9's engine
                 ;; answers with artifacts there (the differential
                 ;; caught the corner).
                 (when (and (eq kind :y)
                            (handler-case (sam-emptyable-p pattern)
                              (sam-regex-error () nil)))
                   (fail "y needs a pattern that cannot match empty"))
                 (list kind (compile-or-fail pattern) pattern)))
             (parse-address-element ()
               ;; `.'/`/re/', optionally `,SIDE' -- (:addr S1 S2).
               (flet ((side ()
                        (cond ((eql (peek) #\.)
                               (incf pos)
                               '(:dot))
                              ((eql (peek) #\/)
                               (incf pos)
                               (let ((pattern (delimited-body)))
                                 (list :re (compile-or-fail pattern)
                                       pattern)))
                              (t (fail "an address side must be ~
                                        . or /pattern/")))))
                 (let ((s1 (side))
                       (s2 nil))
                   (when (eql (peek) #\,)
                     (incf pos)
                     (setf s2 (side))
                     (when (eql (peek) #\,)
                       (fail "one comma per address")))
                   (list :addr s1 s2))))
             (parse-destination ()
               ;; m/t's ARGUMENT address (Stage C): the element
               ;; grammar plus the atoms `0' (BOF) and `$' (EOF) --
               ;; ruled in for ARGUMENT POSITION ONLY, where no
               ;; head-claim ambiguity exists.  Spaces before it
               ;; are the command's own.
               (skip-spaces)
               (let ((c (peek)))
                 (cond
                   ((eql c #\0) (incf pos) '(:atom :bof))
                   ((eql c #\$) (incf pos) '(:atom :eof))
                   ((member c '(#\. #\/))
                    (parse-address-element))
                   (t (fail "m and t need a destination address -- ~
                             ., /pattern/, a compound, 0, or $")))))
             (parse-editor (c)
               ;; c/a/i/d/s/m/t -- the editor form alone; the
               ;; CALLER owns what may follow (end of line at top
               ;; level, further sub-commands inside a block).
               (cond
                 ((member c '(#\c #\a #\i))
                  (incf pos)
                  (list (intern (string-upcase (string c)) :keyword)
                        (resolve-text (delimited))))
                 ((eql c #\d)
                  (incf pos)
                  '(:d))
                 ((member c '(#\m #\t))
                  (incf pos)
                  (list (if (eql c #\m) :m :t)
                        (parse-destination)))
                 (t
                  (incf pos)
                  (let* ((pattern (delimited))
                         (text (delimited-body))
                         (allp (when (eql (peek) #\g)
                                 (incf pos)
                                 t)))
                    (list :s (compile-or-fail pattern) pattern
                          (resolve-text text :ampersandp t)
                          allp)))))
             (parse-sub ()
               ;; One braced sub-command: chain elements ending in
               ;; an editor or a nested block (BM5).  The incoming
               ;; dot is the implicit subject, so an address element
               ;; may come FIRST here -- `{ .,/b/ c/X/ }', probed
               ;; from the first address rounds on.
               (let ((sub-loops '()))
                 (loop
                   (skip-spaces)
                   (let ((c (peek)))
                     (cond
                       ((null c) (fail "unclosed { in command"))
                       ((eql c #\})
                        (fail "a braced command needs an editor -- ~
                               a selection needs no braces"))
                       ((member c '(#\x #\y #\g #\v))
                        (push (parse-loop-element c) sub-loops))
                       ((member c '(#\. #\/))
                        (push (parse-address-element) sub-loops))
                       ((eql c #\{)
                        (incf pos)
                        (return (cons (nreverse sub-loops)
                                      (parse-block))))
                       ((member c '(#\c #\a #\i #\d #\s #\m #\t))
                        (return (cons (nreverse sub-loops)
                                      (parse-editor c))))
                       (t (fail "~c is not a structural command"
                                c)))))))
             (parse-block ()
               ;; The `{' is consumed; sub-commands to the `}'.
               (let ((subs '()))
                 (loop
                   (skip-spaces)
                   (let ((c (peek)))
                     (cond
                       ((null c) (fail "unclosed { in command"))
                       ((eql c #\})
                        (incf pos)
                        (when (null subs)
                          (fail "empty {} block"))
                        (return (list :block (nreverse subs))))
                       (t (push (parse-sub) subs))))))))
          (loop
            (skip-spaces)
            (let ((c (peek)))
              (cond
                ((null c) (return))
                ((member c '(#\x #\y #\g #\v))
                 (push (parse-loop-element c) loops))
                ((member c '(#\. #\/))
                 ;; ADDRESS ELEMENT: only after a loop (constraint:
                 ;; address-follows-a-loop): sam parses `, /a/' as
                 ;; ONE compound head `0,/a/', so an element in
                 ;; head position would mean something else in the
                 ;; oracle's mouth -- refused to keep the head
                 ;; unambiguous.
                 (when (null loops)
                   (fail "an address needs a loop before it -- the ~
                          head is already the address"))
                 (push (parse-address-element) loops))
                ((eql c #\{)
                 ;; BRACES (Stage B): terminal, like an editor.
                 (incf pos)
                 (setf editor (parse-block))
                 (skip-spaces)
                 (when (peek)
                   (fail "text after the } block"))
                 (return))
                ((member c '(#\c #\a #\i #\d #\s #\m #\t))
                 (let ((letter c))
                   (setf editor (parse-editor c))
                   (skip-spaces)
                   (when (peek)
                     (fail "text after the ~c command" letter)))
                 (return))
                (t (fail "~c is not a structural command" c)))))
          (%make-structural-command :wholep wholep
                                    :head head
                                    :loops (nreverse loops)
                                    :editor editor))))))

(defun structural-address-side (side text dot)
  "PURE side evaluation, shared by the chain elements and the
comma-led head (H3/H8: every side evaluates from the same incoming
DOT): (:dot) is DOT itself; (:re NFA _) is the first match
searching forward from DOT's END, inclusive (a match may begin
exactly there), WRAPPING the whole text when the forward half is
dry -- an EMPTY match exactly at the search origin is suppressed
and the search moves one on, the x-loop empty law's shape (P18).
NIL when nothing matches even after the wrap."
  (ecase (first side)
    (:dot dot)
    (:re (let ((nfa (second side))
               (origin (cdr dot)))
           (multiple-value-bind (ms me)
               (sam-search nfa text origin (length text))
             (when (and ms (= ms me origin))
               (if (< origin (length text))
                   (multiple-value-setq (ms me)
                     (sam-search nfa text (1+ origin)
                                 (length text)))
                   (setf ms nil me nil)))
             (if ms
                 (cons ms me)
                 (multiple-value-bind (ws we)
                     (sam-search nfa text 0 (length text))
                   (when ws (cons ws we)))))))))

(defun structural-address-dot (side1 side2 text dot)
  "PURE address law, every clause ssam-probed (2026-08-06 rounds):
the dot the element (:addr SIDE1 SIDE2) selects from DOT over the
frozen TEXT, or NIL to SKIP the dot.  Sides per
STRUCTURAL-ADDRESS-SIDE.  A bare address (SIDE2 NIL) is the side's
own span.  The compound evaluates BOTH sides from DOT -- sam's
comma, not its semicolon -- and spans SIDE1's start to SIDE2's end,
kept iff that is not inverted: A2.END >= A1.START, equality being
the empty span, a legal insertion point."
  (let ((a (structural-address-side side1 text dot)))
    (when a
      (if (null side2)
          a
          (let ((b (structural-address-side side2 text dot)))
            (when (and b (>= (cdr b) (car a)))
              (cons (car a) (cdr b))))))))

(defun structural-dots (command text start end)
  "The FINAL dot set of COMMAND's loops over TEXT[START..END): a list
of (S . E) spans in order.  This is the selection a command names --
what a caller highlights, iterates, or hands to its own editor -- and
the same spans STRUCTURAL-EDITS derives its edit list from.  All
computed against the frozen TEXT."
  (let ((dots
          (let ((head (structural-command-head command)))
            (cond
              ((structural-command-wholep command)
               (list (cons 0 (length text))))
              (head
               ;; The comma-led head 0,ATOM: the atom evaluates from
               ;; the CALLER'S dot [START, END) -- H8's law -- and
               ;; the chain's scope is BOF through its end.  An
               ;; unmatched head is INERT (H7): no dots, no edits,
               ;; the whole line a silent no-op, sam's own answer.
               (let ((b (structural-address-side
                         (second head) text (cons start end))))
                 (if b (list (cons 0 (cdr b))) '())))
              (t (list (cons start end)))))))
    ;; Every initial dot's BASE is the caller's dot -- sam's f->dot
    ;; before any looper runs -- whatever the head or the bare comma
    ;; set the SOURCE range to.
    (structural-chain-dots (structural-command-loops command)
                           text dots
                           (make-list (length dots)
                                      :initial-element
                                      (cons start end)))))

(defun structural-chain-dots (elements text dots &optional bases)
  "(VALUES DOTS ABORTED-P BASES) -- the chain walker, shared by the
top-level dot computation and the braced sub-commands: ELEMENTS --
loops and addresses in order -- over the DOTS list, all against the
frozen TEXT.  An address FAILURE (no match after the wrap, or an
inverted compound) ABORTS: the dots from the failure on are
abandoned, no later element runs, and ABORTED-P tells the CALLER to
stop generating anything further -- BM11/BM11b's law.  The g/v
guards dropping dots is NOT an abort; that is their meaning.

BASES ride parallel to DOTS: each dot's base is the innermost x/y
match it descends from, or the caller's original dot before any
looper -- sam's f->dot, which the m/t destinations evaluate
against (m_cmd reads address(caddr, f->dot); only looper() rebinds
it, so g/v and address elements pass the base THROUGH -- probed:
`,x/D./ /q/,/z/ t .' copies to the MATCH's end, not the
extension's).  NIL BASES defaults each dot to itself."
  (let ((aborted nil)
        (bases (or bases (copy-list dots))))
    (dolist (loop-form elements (values dots aborted bases))
      (when aborted
        (return (values dots t bases)))
      (multiple-value-setq (dots bases)
        (if (eq (first loop-form) :addr)
            (destructuring-bind (s1 s2) (rest loop-form)
              (let ((out '())
                    (out-bases '()))
                (loop for dot in dots
                      for base in bases
                      do (let ((moved (structural-address-dot
                                       s1 s2 text dot)))
                           (cond (moved (push moved out)
                                        (push base out-bases))
                                 (t (setf aborted t)
                                    (return)))))
                (values (nreverse out) (nreverse out-bases))))
            (destructuring-bind (kind nfa pattern) loop-form
              (declare (ignore pattern))
              (let ((out '())
                    (out-bases '()))
                (loop
                  for (s . e) in dots
                  for base in bases
                  do (ecase kind
                       (:x (dolist (m (sam-x-matches nfa text s e))
                             (push m out)
                             ;; A looper output IS its own base.
                             (push m out-bases)))
                       (:y
                        ;; The complement: always matches+1 pieces,
                        ;; empties included (probed); each piece,
                        ;; being a looper output, is its own base.
                        (let ((p s))
                          (dolist (m (sam-x-matches nfa text s e))
                            (push (cons p (car m)) out)
                            (push (first out) out-bases)
                            (setf p (cdr m)))
                          (push (cons p e) out)
                          (push (first out) out-bases)))
                       (:g (when (sam-search nfa text s e)
                             (push (cons s e) out)
                             (push base out-bases)))
                       (:v (unless (sam-search nfa text s e)
                             (push (cons s e) out)
                             (push base out-bases)))))
                (values (nreverse out) (nreverse out-bases)))))))))

(defun structural-edits (command text start end)
  "(VALUES EDITS DOTS): the edit list COMMAND produces over
TEXT[START..END) -- each edit (S E . REPLACEMENT), sorted, and
NON-OVERLAPPING BY CONSTRUCTION (bracelessness; asserted) -- plus
the dot set.  No editor means no edits: the selection case."
  (multiple-value-bind (dots top-aborted bases)
      (structural-dots command text start end)
    (declare (ignore top-aborted))
    (let ((editor (structural-command-editor command))
          (edits '())
          ;; The GLOBAL abort (BM11/BM11b): an address failure
          ;; inside a block kills everything after it -- OUTER dots
          ;; included -- which no per-walk truncation can express.
          ;; Top-level chain failures need no flag: their
          ;; truncation already leaves the editor only the
          ;; surviving dots.
          (aborted nil))
    (labels
        ((looperp (elements)
           ;; Sam's NEST counts only the x/y LOOPERS -- g/v guards
           ;; and addresses leave it alone (source: looper() is the
           ;; sole nest++; s_cmd checks nest==0).
           (loop for el in elements
                 thereis (member (first el) '(:x :y))))
         (generate (editor dot nestp base)
           ;; One editor over one dot, edits pushed in generation
           ;; order.  A block (Stage B) runs each sub-command over
           ;; this same dot -- its chain walked from the dot, its
           ;; editor over each resulting sub-dot, recursion for
           ;; nested blocks (BM5) -- all against the FROZEN text
           ;; (BM9); the sequence law below is what arbitrates the
           ;; combined stream.
           (destructuring-bind (s . e) dot
             (ecase (first editor)
               (:c (push (list* s e (second editor)) edits))
               (:a (push (list* e e (second editor)) edits))
               (:i (push (list* s s (second editor)) edits))
               (:d (push (list* s e "") edits))
               (:s
                (destructuring-bind (nfa pattern template allp)
                    (rest editor)
                  (declare (ignore pattern))
                  (let ((matches
                          (if allp
                              (sam-x-matches nfa text s e)
                              (multiple-value-bind (ms me)
                                  (sam-search nfa text s e)
                                (when ms (list (cons ms me)))))))
                    ;; THE ENOSUB LAW (source: s_cmd's `!didsub &&
                    ;; nest==0`, probed w1-w3): an s that
                    ;; substitutes NOTHING errors -- aborting the
                    ;; remainder, prior edits kept -- unless an x/y
                    ;; looper sits upstream, where it is a silent
                    ;; per-dot skip.  g and v do not nest.
                    (when (and (null matches) (not nestp))
                      (setf aborted t))
                    (dolist (m matches)
                      (push (list* (car m) (cdr m)
                                   (expand-ampersand
                                    template
                                    (subseq text (car m) (cdr m))))
                            edits)))))
               ((:m :t)
                ;; Stage C, straight from sam's move()/copy()
                ;; (sam.c) and the M probes: the destination
                ;; evaluates from the dot on the frozen text; the
                ;; copy lands AFTER its end; m emits delete and
                ;; insert in sam's own branch order -- delete first
                ;; when the source ends at or before the
                ;; destination's end, insert first when it starts
                ;; at or after, Eoverlap (our abort) strictly
                ;; between.  The sequence law then arbitrates
                ;; globally: m 0 gathers ONE dot and aborts (M1),
                ;; t gathers all (M2/M5), exactly as measured.
                (let* ((dest (second editor))
                       (dspan
                         (ecase (first dest)
                           (:atom (if (eq (second dest) :bof)
                                      (cons 0 0)
                                      (cons (length text)
                                            (length text))))
                           ;; The destination evaluates against the
                           ;; BASE -- sam's f->dot, the innermost
                           ;; x/y match or the caller's dot -- not
                           ;; the chain-final dot (the differential
                           ;; caught the difference; the t . probe
                           ;; pinned it).
                           (:addr (structural-address-dot
                                   (second dest) (third dest)
                                   text base)))))
                  (cond
                    ((null dspan)
                     ;; Address failure: the abort law, loopers
                     ;; notwithstanding (M8).
                     (setf aborted t))
                    (t
                     (let ((dend (cdr dspan))
                           (copy (subseq text s e)))
                       (if (eq (first editor) :t)
                           (push (list* dend dend copy) edits)
                           (cond ((<= e dend)
                                  (push (list* s e "") edits)
                                  (push (list* dend dend copy)
                                        edits))
                                 ((>= s dend)
                                  (push (list* dend dend copy)
                                        edits)
                                  (push (list* s e "") edits))
                                 (t (setf aborted t)))))))))
               (:block
                (dolist (sub (second editor))
                  (when aborted (return))
                  (destructuring-bind (sub-loops . sub-editor) sub
                    (multiple-value-bind (sub-dots sub-abort
                                          sub-bases)
                        (structural-chain-dots sub-loops text
                                               (list dot)
                                               (list base))
                      ;; The surviving prefix still edits (BM11:
                      ;; dot 1's S landed); the flag stops
                      ;; everything after.
                      (loop for sub-dot in sub-dots
                            for sub-base in sub-bases
                            do (when aborted (return))
                               (generate sub-editor sub-dot
                                         (or nestp
                                             (looperp sub-loops))
                                         sub-base))
                      (when sub-abort
                        (setf aborted t))))))))))
      (when editor
        (let ((nestp (looperp (structural-command-loops command))))
          (loop for dot in dots
                for base in bases
                do (when aborted (return))
                   (generate editor dot nestp base)))))
    ;; THE SEQUENCE LAW (BM2-BM11, the brace rounds -- SUPERSEDING
    ;; the P11 per-edit-discard reading, which the two-dot fixtures
    ;; could not distinguish): edits accrue in GENERATION order --
    ;; dot-major, command order within a block -- and each must
    ;; start AT OR AFTER the previous accepted edit's end,
    ;; zero-width at the boundary legal (BM2/BM6).  The FIRST
    ;; violation -- overlap, an out-of-order arrival even when
    ;; disjoint (BM10), anything -- silently ABORTS the remainder:
    ;; what was accepted applies, everything after is abandoned,
    ;; sam's own answer with rc 0 and no message.  Acceptance is
    ;; monotone, so the list is sorted by construction.
    (setf edits (nreverse edits))
    (let ((accepted '())
          (last-end 0))
      (dolist (edit edits)
        (if (>= (first edit) last-end)
            (progn (push edit accepted)
                   (setf last-end (second edit)))
            (return)))
      (setf edits (nreverse accepted)))
    ;; The applier's precondition, guaranteed by the law above.
    (loop for (a b) on edits
          while b
          do (assert (<= (second a) (first b)) ()
                     "structural edits overlap: ~s then ~s" a b))
    (values edits dots))))

(defun expand-ampersand (template match)
  "TEMPLATE with each meaningful & (marked by RESOLVE-TEXT's NUL
prefix convention inverted: bare & is meaningful, NUL-& is literal)
replaced by MATCH."
  (with-output-to-string (s)
    (let ((i 0) (n (length template)))
      (loop while (< i n)
            do (let ((c (char template i)))
                 (cond ((eql c #\Nul)
                        ;; The literal-& marker: emit the & alone.
                        (write-char (char template (1+ i)) s)
                        (incf i 2))
                       ((eql c #\&)
                        (write-string match s)
                        (incf i 1))
                       (t (write-char c s)
                          (incf i 1))))))))

(defun structural-preview (text edits)
  "(VALUES PREVIEW-TEXT SPANS): TEXT with EDITS applied, and each
replacement's span in POST-EDIT coordinates -- (S . E) pairs, in
order, each start absorbing the earlier edits' length deltas.  What a
caller needs to show a what-you-will-get preview: the resulting text,
plus where in it each replacement landed.  Pure, like the rest of the
language layer -- nothing is applied to anything."
  (let ((delta 0)
        (spans '()))
    (dolist (edit edits)
      (destructuring-bind (s e . replacement) edit
        (let ((start (+ s delta)))
          (push (cons start (+ start (length replacement))) spans)
          (incf delta (- (length replacement) (- e s))))))
    (values (apply-structural-edits text edits)
            (nreverse spans))))

(defun apply-structural-edits (text edits)
  "TEXT with EDITS (sorted, disjoint) applied.  This is the whole
answer for a caller working in strings, and the half the ssam
differential compares; a caller holding a buffer instead maps the same
edit list onto its own insert/delete primitives."
  (with-output-to-string (s)
    (let ((p 0))
      (dolist (edit edits)
        (destructuring-bind (start end . replacement) edit
          (write-string text s :start p :end start)
          (write-string replacement s)
          (setf p end)))
      (write-string text s :start p))))
