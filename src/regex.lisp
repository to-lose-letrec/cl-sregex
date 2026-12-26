(cl:in-package #:cl-sregex)

;;;; The Sam regex dialect -- the match engine, written to the MEASURED
;;;; law of plan9port's ssam.  Every rule below was probed against that
;;;; oracle, not recalled, and the differential in regex-checks.lisp
;;;; still enforces it on every CI run.  See PROVENANCE.md for the probe
;;;; evidence and the reasons behind the ruled divergences.
;;;;
;;;;   - Literals; `.' any char EXCEPT newline; postfix `*' `+' `?';
;;;;     `[...]' classes with ranges and `^' negation -- a NEGATED
;;;;     class does not match newline either ([^x]+ on "aa\nbb" gives
;;;;     two matches); `(...)' grouping; `|' alternation; `^' `$'
;;;;     line anchors (bol: offset 0 or after a newline; eol: before
;;;;     a newline ONLY -- `$' does not hold at the end of a text with
;;;;     no final newline, so a$ finds nothing in "ba"; sam's EOL case
;;;;     reads the rune AT the position); `\' quotes the next
;;;;     character, with `\n' a literal newline -- so a pattern CAN
;;;;     match across lines (a\nb wraps the seam).
;;;;   - NO backreferences, NO counted repeats -- and therefore no
;;;;     submatch semantics at all: only the OVERALL span exists.
;;;;   - Preference is LEFTMOST-LONGEST (a|ab takes ab; aa* takes the
;;;;     whole run) -- Plan 9's POSIX-style answer, not PCRE's
;;;;     leftmost-first.
;;;;   - The `[]a]' POSIX bracket trick is NOT in the dialect; a
;;;;     literal `]' in a class is backslash-quoted.
;;;;   - RULED DIVERGENCES from plan9's engine: a closure over an
;;;;     EMPTY-CAPABLE body works here where plan9's matches nothing,
;;;;     and `^' `$' are assertions in EVERY position rather than
;;;;     literals in interior ones.  The differential generator
;;;;     confines itself to the language both engines share.
;;;;
;;;; The X-LOOP RULE (sam's x command): matches are found leftmost-first
;;;; from the region start; after each match the search resumes at its
;;;; END; an EMPTY match is SUPPRESSED exactly at the previous match's
;;;; end position (a nonempty match at 4 silences the empty at 4, and
;;;; nothing else); every empty match advances the scan by one.
;;;; Signature: a* over "baaa b" yields empty@0, "aaa", empty@5,
;;;; empty@6.
;;;;
;;;; Engine shape: recursive-descent parser to a tree, Thompson NFA,
;;;; and a per-position longest-match simulation, O(positions x states)
;;;; -- a reference-model trade, exactness first.

(defstruct (sam-nfa (:constructor %make-sam-nfa))
  "A compiled pattern: STATES is a vector of state plists; START and
ACCEPT are state indices.  Each state's transitions are (KIND ARG
TARGET) triples -- :char, :any (not newline), :class (a predicate),
:bol, :eol (zero-width position tests), :eps."
  states
  start
  accept)

(define-condition sam-regex-error (error)
  ((text :initarg :text :reader sam-regex-error-text))
  (:report (lambda (c s)
             (format s "~a" (sam-regex-error-text c)))))

(defun sam-parse (pattern)
  "Parse PATTERN into a tree: (:cat ...) (:alt ...) (:star X) (:plus X)
(:opt X) (:char C) (:any) (:class NEGP ITEMS) (:bol) (:eol) (:empty).
Signals SAM-REGEX-ERROR with the malformation named."
  (let ((pos 0)
        (len (length pattern)))
    (labels ((peek () (and (< pos len) (char pattern pos)))
             (next () (prog1 (char pattern pos) (incf pos)))
             (fail (fmt &rest args)
               (error 'sam-regex-error
                      :text (apply #'format nil fmt args)))
             (parse-alt ()
               (let ((branches (list (parse-cat))))
                 (loop while (eql (peek) #\|)
                       do (next)
                          (push (parse-cat) branches))
                 (if (rest branches)
                     (list* :alt (nreverse branches))
                     (first branches))))
             (parse-cat ()
               (let ((items '()))
                 (loop for c = (peek)
                       while (and c (not (member c '(#\| #\)))))
                       do (push (parse-postfix) items))
                 (cond ((null items) '(:empty))
                       ((null (rest items)) (first items))
                       (t (list* :cat (nreverse items))))))
             (parse-postfix ()
               (let ((atom (parse-atom)))
                 (loop
                   (case (peek)
                     (#\* (next) (setf atom (list :star atom)))
                     (#\+ (next) (setf atom (list :plus atom)))
                     (#\? (next) (setf atom (list :opt atom)))
                     (t (return atom))))))
             (parse-atom ()
               (let ((c (peek)))
                 (case c
                   ((nil) (fail "pattern ends where an atom must start"))
                   (#\( (next)
                        (let ((inner (parse-alt)))
                          (unless (eql (peek) #\))
                            (fail "unclosed ( in pattern"))
                          (next)
                          inner))
                   (#\[ (next) (parse-class))
                   (#\. (next) '(:any))
                   (#\^ (next) '(:bol))
                   (#\$ (next) '(:eol))
                   (#\\ (next)
                        (let ((q (peek)))
                          (unless q (fail "pattern ends after \\"))
                          (next)
                          (list :char (case q
                                        (#\n #\Newline)
                                        (#\t #\Tab)
                                        (t q)))))
                   ((#\* #\+ #\?)
                    (fail "~c has nothing to repeat" c))
                   (t (next) (list :char c)))))
             (parse-class ()
               ;; The measured dialect: no []a] trick -- a ] right
               ;; after [ (or [^) CLOSES an empty class, which can
               ;; match nothing and is refused here by name.
               (let ((negp nil)
                     (items '()))
                 (when (eql (peek) #\^)
                   (next)
                   (setf negp t))
                 (loop for c = (peek)
                       do (cond
                            ((null c) (fail "unclosed [ in pattern"))
                            ((eql c #\])
                             (next)
                             (when (null items)
                               (fail "empty [] class"))
                             (return (list :class negp (nreverse items))))
                            (t
                             (next)
                             (when (eql c #\\)
                               (let ((q (peek)))
                                 (unless q (fail "class ends after \\"))
                                 (next)
                                 (setf c (case q
                                           (#\n #\Newline)
                                           (#\t #\Tab)
                                           (t q)))))
                             (if (and (eql (peek) #\-)
                                      (< (1+ pos) len)
                                      (not (eql (char pattern (1+ pos))
                                                #\])))
                                 (progn
                                   (next) ; the -
                                   (let ((hi (next)))
                                     (when (eql hi #\\)
                                       (setf hi (next)))
                                     (push (cons c hi) items)))
                                 (push c items))))))))
      (let ((tree (parse-alt)))
        (when (< pos len)
          (fail "unbalanced ) in pattern"))
        tree))))

(defun sam-compile (pattern)
  "Compile PATTERN (a string) to a SAM-NFA, or signal SAM-REGEX-ERROR."
  (let ((states (make-array 16 :adjustable t :fill-pointer 0)))
    (labels ((new-state ()
               (vector-push-extend '() states)
               (1- (fill-pointer states)))
             (add-edge (from kind arg to)
               (push (list kind arg to) (aref states from)))
             (build (tree from to)
               ;; Wire TREE between states FROM and TO.
               (ecase (first tree)
                 (:empty (add-edge from :eps nil to))
                 (:char (add-edge from :char (second tree) to))
                 (:any (add-edge from :any nil to))
                 (:bol (add-edge from :bol nil to))
                 (:eol (add-edge from :eol nil to))
                 (:class
                  (destructuring-bind (negp items) (rest tree)
                    (add-edge from :class
                              (lambda (ch)
                                (let ((hit
                                        (loop for item in items
                                              thereis
                                              (if (consp item)
                                                  (char<= (car item) ch
                                                          (cdr item))
                                                  (eql item ch)))))
                                  (if negp
                                      ;; Negation never admits the
                                      ;; newline (measured).
                                      (and (not hit)
                                           (not (eql ch #\Newline)))
                                      hit)))
                              to)))
                 (:cat
                  (let ((parts (rest tree)))
                    (loop for (part . more) on parts
                          for a = from then b
                          for b = (if more (new-state) to)
                          do (build part a b))))
                 (:alt
                  (dolist (branch (rest tree))
                    (build branch from to)))
                 (:star
                  (let ((hub (new-state)))
                    (add-edge from :eps nil hub)
                    (build (second tree) hub hub)
                    (add-edge hub :eps nil to)))
                 (:plus
                  (let ((hub (new-state)))
                    (build (second tree) from hub)
                    (build (second tree) hub hub)
                    (add-edge hub :eps nil to)))
                 (:opt
                  (add-edge from :eps nil to)
                  (build (second tree) from to)))))
      (let* ((tree (sam-parse pattern))
             (start (new-state))
             (accept (new-state)))
        (build tree start accept)
        (%make-sam-nfa :states states :start start :accept accept)))))

(defun sam-match-at (nfa text position end)
  "The LONGEST match of NFA anchored at POSITION within TEXT[..END), or
NIL when none: the leftmost-longest preference's inner half, the outer
being the caller's leftmost scan."
  (let* ((states (sam-nfa-states nfa))
         (n (length states))
         (current (make-array n :element-type 'bit :initial-element 0))
         (pending (make-array n :element-type 'bit :initial-element 0))
         (best nil))
    (labels (;; The anchor truths, read straight out of sam's
             ;; regexp.c: ^ is UNGUARDED -- true at p=0 and after any
             ;; newline, INCLUDING the position past the final one
             ;; (sam's BOL case checks only the preceding rune) --
             ;; while $ checks the rune AT p and so is false at the
             ;; text end.  What keeps x/^/ from marking a phantom
             ;; last line is not the anchor but execute()'s SEEDING
             ;; LAW, carried by SAM-SEARCH: a match may START at the
             ;; scan's end position only when the scan BEGAN there.
             (bolp (p) (or (zerop p)
                           (eql (char text (1- p)) #\Newline)))
             (eolp (p) (and (< p (length text))
                            (eql (char text p) #\Newline)))
             (close-over (set p)
               ;; Epsilon/anchor closure at position P, in place.
               (let ((changed t))
                 (loop while changed
                       do (setf changed nil)
                          (dotimes (s n)
                            (when (= 1 (sbit set s))
                              (dolist (edge (aref states s))
                                (destructuring-bind (kind arg to) edge
                                  (declare (ignore arg))
                                  (when (and (case kind
                                               (:eps t)
                                               (:bol (bolp p))
                                               (:eol (eolp p))
                                               (t nil))
                                             (= 0 (sbit set to)))
                                    (setf (sbit set to) 1
                                          changed t)))))))))
             (step-set (from into p)
               (fill into 0)
               (let ((ch (char text p)))
                 (dotimes (s n)
                   (when (= 1 (sbit from s))
                     (dolist (edge (aref states s))
                       (destructuring-bind (kind arg to) edge
                         (when (case kind
                                 (:char (eql arg ch))
                                 (:any (not (eql ch #\Newline)))
                                 (:class (funcall arg ch))
                                 (t nil))
                           (setf (sbit into to) 1)))))))))
      (fill current 0)
      (setf (sbit current (sam-nfa-start nfa)) 1)
      (close-over current position)
      (loop for p from position
            do (when (= 1 (sbit current (sam-nfa-accept nfa)))
                 (setf best p))
               (when (or (>= p end)
                         (every #'zerop current))
                 (return))
               (step-set current pending p)
               (rotatef current pending)
               (close-over current (1+ p)))
      best)))

(defun sam-tree-emptyable-p (tree)
  "True when the parse TREE can match the empty string somewhere.
Top-level, not a LABELS in its string-facing entry (the 2026-08-06
local-function razor: a lone recursive worker that IS the function
belongs at top level in this language -- traceable, REPL-pokable,
and independently recompilable)."
  (ecase (first tree)
    ((:empty :bol :eol) t)
    ((:char :any :class) nil)
    ((:star :opt) t)
    (:plus (sam-tree-emptyable-p (second tree)))
    (:cat (every #'sam-tree-emptyable-p (rest tree)))
    (:alt (some #'sam-tree-emptyable-p (rest tree)))))

(defun sam-emptyable-p (pattern)
  "True when PATTERN can match the empty string somewhere -- the
predicate y's ruled restriction and the differential's
shared-language filter both read.  Signals SAM-REGEX-ERROR on a
malformed pattern, like SAM-COMPILE.  The string entry over
SAM-TREE-EMPTYABLE-P."
  (sam-tree-emptyable-p (sam-parse pattern)))

(defun sam-search (nfa text start end)
  "The leftmost-longest match of NFA in TEXT[START..END):
\(VALUES MATCH-START MATCH-END) or NIL.  Leftmost by scanning
positions in order, longest by SAM-MATCH-AT.  THE SEEDING LAW
\(sam's execute(), regexp.c -- source-read 2026-08-06 after the
structural differential caught its shadow): a match may START at
END only when START is already there, i.e. the x-loop's advance
reaches the position past the final newline and a fresh search
begins on it; a scan that began earlier never seeds the end
position.  This -- not any anchor guard -- is why x/^/ marks no
phantom last line while x/c*/ does, and why s inside an empty
end-of-text dot sees ^ hold there (all ssam-probed: B1/B2/B3, A3)."
  (let ((limit (if (= start end) end (1- end))))
    (loop for p from start to limit
          for m = (sam-match-at nfa text p end)
          when m
            do (return (values p m))
          finally (return nil))))

(defun sam-x-matches (nfa text start end)
  "Sam's x-loop over TEXT[START..END): the list of (S . E) spans, in
order, under the measured rule -- resume at each match's end, suppress
an empty match exactly at the previous match's end, advance one after
every empty match."
  (let ((spans '())
        (p start)
        (last-end nil))
    (loop
      (multiple-value-bind (s e) (sam-search nfa text p end)
        (unless s (return))
        (cond ((and (= s e)                     ; empty match
                    last-end
                    (= s last-end))
               ;; Suppressed: try again one further on.
               (setf p (1+ s))
               (when (> p end) (return)))
              (t
               (push (cons s e) spans)
               (setf last-end e
                     p (if (= s e) (1+ e) e))
               (when (> p end) (return))))))
    (nreverse spans)))
