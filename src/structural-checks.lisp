(cl:in-package #:cl-sregex)

;;;; The structural language's QA: the probe transcripts as directed
;;;; truth tables, parse refusals by name, and the GENERATED
;;;; command differential against ssam -- whole edited text compared
;;;; byte for byte, the same oracle discipline as the dialect
;;;; engine's wrap differential one layer down.

(defun structural-apply (line text)
  "TEXT after LINE runs over all of it -- the string half the
differential and the directed cases compare."
  (multiple-value-bind (edits dots)
      (structural-edits (parse-structural line) text 0 (length text))
    (declare (ignore dots))
    (apply-structural-edits text edits)))

(defun ssam-apply (line text)
  "ssam's answer to the same LINE, or :ERROR."
  (uiop:with-temporary-file (:pathname script :stream ss :direction :output)
    (format ss "~a~%" line)
    (finish-output ss)
    :close-stream
    (uiop:with-temporary-file (:pathname input :stream is :direction :output)
      (write-string text is)
      (finish-output is)
      :close-stream
      (handler-case
          (uiop:run-program (list "ssam" "-f" (namestring script)
                                  (namestring input))
                            :output '(:string :stripped nil)
                            :error-output nil)
        (uiop:subprocess-error () :error)))))

(defparameter *structural-directed-cases*
  ;; (COMMAND TEXT EXPECTED) -- every ssam probe of the structural
  ;; rounds, transcribed.
  (flet ((nl (s) (format nil "~a~%" s)))
    (list
     (list ",x/two/ c/2/" (nl (format nil "one two three~%four two six"))
           (nl (format nil "one 2 three~%four 2 six")))
     (list ",y/b/ c/[Y]/" (nl "abcba") "[Y]b[Y]b[Y]")
     (list ",x/.*\\n/ g/a/ x/b/ c/X/"
           (nl (format nil "ab z~%bb~%ac"))
           (nl (format nil "aX z~%bb~%ac")))
     (list ",x/a+/ s/a/[&]/" (nl "aaa a aa") (nl "[a]aa [a] [a]a"))
     (list ",x/.*\\n/ s/a/X/g" (nl "aba aba") (nl "XbX XbX"))
     (list ",x/ab/ a/!/" (nl "ab ab") (nl "ab! ab!"))
     (list ",x/ab/ i/>/" (nl "ab ab") (nl ">ab >ab"))
     (list ",x/a*/ d" (nl "baa b") (nl "b b"))
     (list ",x/aa/ x/a/ c/X/" (nl "aaa") (nl "XXa"))
     ;; y's edge law: matches+1 pieces, empties included at the
     ;; edges and between adjacent matches (od-probed).
     (list ",y/a/ c/Y/" (nl "ab ba") "YaYaY")
     (list ",y/a/ c/Y/" (nl "aa") "YaYaY")
     ;; s with no match in a dot: that dot rides through unchanged.
     (list ",x/b+/ s/z/Q/" (nl "abba") (nl "abba"))
     ;; The dollar idiom and the lines idiom, end to end.
     (list ",x/$/ a/!/" (format nil "one~%two~%")
           (format nil "one!~%two!~%"))
     (list ",x g/^f/ c/GONE\\n/" (format nil "foo~%bar~%fen~%")
           (format nil "GONE~%bar~%GONE~%"))
     ;; Escapes: \n in an editor text, \/ for a literal slash, \&.
     (list ",x/ / c/\\n/" (nl "a b") (nl (format nil "a~%b")))
     (list ",x/a/ s/a/[\\&]/" (nl "a") (nl "[&]"))
     ;; Selection alone: no editor, no edits, text untouched.
     (list ",x/ab/" (nl "ab ab") (nl "ab ab"))
     ;; ADDRESS ELEMENTS (probes P1-P18):
     ;; /re/ searches from the dot's END --
     (list ",x/a1/ /b./ c/HIT/" (nl "x1 a1 b1 x2 b2 a2")
           (nl "x1 a1 HIT x2 b2 a2"))
     ;; -- inclusive: a match may BEGIN exactly at the end --
     (list ",x/xa/ /b/ c/S/" (nl "xab") (nl "xaS"))
     ;; -- from the end, so a match INSIDE the dot is passed over --
     (list ",x/a1b1/ /b./ c/S/" (nl "x a1b1 b2") (nl "x a1b1 S"))
     ;; -- wrapping the WHOLE text when the forward half is dry --
     (list ",x/D/ /b./ c/S/" (nl "b0 D") (nl "S D"))
     ;; -- and nothing after the wrap SKIPS the dot silently.
     (list ",x/D/ /zz/ c/S/" (nl "D a1 b1") (nl "D a1 b1"))
     ;; `.' re-selects the dot.
     (list ",x/a1/ . c/DOT/" (nl "x1 a1 b1") (nl "x1 DOT b1"))
     ;; The compound spans a1's start to a2's end...
     (list ",x/^l./ /a/,/b/ c/S/" (nl "l1 a b c") (nl "l1 S c"))
     ;; ...BOTH sides evaluated from the dot (comma, not semicolon):
     ;; /b./ from D finds b1 BEFORE a1, inverted, dot skipped.
     (list ",x/D/ /a1/,/b./ c/S/" (nl "D b1 a1 b2") (nl "D b1 a1 b2"))
     ;; a2 may end inside a1's span (end >= start suffices)...
     (list ",x/D/ /ab/,/b/ c/S/" (nl "D ab x") (nl "D S x"))
     ;; ...equality being the EMPTY span, a legal insertion point.
     (list ",x/D/ /a/,/x/ c/S/" (nl "D xa") (nl "D xSa"))
     ;; The user's own case: dot through the closing-paren line.
     (list ",x/^\\(setf/ .,/\\)$/ c/X/"
           (format nil "(setf *a*~%  12)~%other~%(setf *b*~%  99)~%")
           (format nil "X~%other~%X~%"))
     ;; Extensions do not consume sibling matches...
     (list ",x/a/ .,/b/ c/S/" (nl "a b a b") (nl "S S"))
     ;; ...and when they OVERLAP, the later replacement is DISCARDED
     ;; (dots survive: the insert probes), zero-width edits at a
     ;; shared boundary stacking in dot order.
     (list ",x/a/ .,/b/ c/S/" (nl "a a b") (nl "S"))
     (list ",x/a/ .,/b/ i/</" (nl "a a b") (nl "<a <a b"))
     (list ",x/a/ .,/b/ a/>/" (nl "a a b") (nl "a a b>>"))
     ;; Loops compose after an address.
     (list ",x/^l./ /a/,/b/ x/ / c/_/" (nl "l1 a b c") (nl "l1 a_b c"))
     ;; An EMPTY match exactly at the search origin is suppressed,
     ;; the x-loop empty law's shape (P18/P18b).
     (list ",x/D/ /a*/ c/S/" (nl "D bba") (nl "D Sbba"))
     (list ",x/D/ .,/a*/ c/S/" (nl "D bba") (nl "Sbba"))
     ;; The divergence that unmasked the SEEDING LAW (A3, and sam's
     ;; execute() read in source): the x advance reaches the
     ;; position past the final newline, a fresh search begins
     ;; there, and ^ HOLDS on that empty last dot -- the s edits it.
     (list ",x/c*/ s/^x*/X/g" (nl "c") (format nil "Xc~%X"))
     ;; THE COMMA-LED HEAD (Stage A of the roundout, H-probes):
     ;; `,/re/' is sam's 0,/re/ -- BOF through the first match's
     ;; end, the match found from the caller's dot with the wrap --
     ;; space after the comma optional, sam binds across it (P15).
     (list ",/a/ c/S/" (nl "x a y a") (nl "S y a"))
     (list ", /a/ c/S/" (nl "x a y a") (nl "S y a"))
     ;; An unmatched head is INERT: the whole line a silent no-op.
     (list ",/zz/ c/S/" (nl "x a y a") (nl "x a y a"))
     ;; `,.' -- 0,DOT -- runs BOF through the caller's dot's end;
     ;; over the whole buffer that is the whole buffer.
     (list ",. c/D/" (nl "x a") "D")
     ;; A head scopes the chain that follows it (H5's shape).
     (list ",/y/ x/[xy]/ i/!/" (nl "x a y a") (nl "!x a !y a"))
     ;; BRACES (Stage B, the BM probes): each sub-command over the
     ;; same dot, edits in command order -- same-point zero-widths
     ;; stack (BM2), d-then-append composes (BM6), the wrap idiom.
     (list ",x/a/ { a/1/ a/2/ }" (nl "a b a") (nl "a12 b a12"))
     (list ",x/a/ { d a/!/ }" (nl "a b a") (nl "! b !"))
     (list ",x/a1/ { i/</ a/>/ }" (nl "x a1 b") (nl "x <a1> b"))
     ;; FROZEN TEXT (BM9): the s after the c still searches the
     ;; original dot, finds nothing, and only the c lands.
     (list ",x/a/ { c/xy/ s/x/Z/ }" (nl "a b a") (nl "xy b xy"))
     ;; Nested blocks (BM5) and nested loops (BM4 -- where the
     ;; late i violates the sequence and aborts the remainder).
     (list ",x/a/ { { i/</ a/>/ } }" (nl "a b a") (nl "<a> b <a>"))
     (list ",x/a b/ { x/a/ c/1/ i/</ }" (nl "a b") (nl "1 b"))
     ;; THE SEQUENCE LAW'S ABORT, all three shapes: two
     ;; replacements on one dot (BM3 -- the SECOND DOT is
     ;; abandoned too), a disjoint but out-of-order arrival
     ;; (BM10), and a mid-list address failure (BM11 -- the law
     ;; that corrected an earlier walk-on reading).
     (list ",x/a/ { c/X/ c/Y/ }" (nl "a b a") (nl "X b a"))
     (list ",x/a b/ { x/b/ c/2/ x/a/ c/1/ }" (nl "a b") (nl "a 2"))
     (list ",x/D./ { /q/,/z/ c/S/ }"
           (format nil "D1 q z~%D2 z q~%D3 q z~%")
           (format nil "D1 S~%D2 z q~%D3 q z~%"))
     ;; THE ENOSUB LAW (s_cmd's `!didsub && nest==0', probed): an s
     ;; substituting nothing ERRORS unless an x/y looper is
     ;; upstream -- the error aborts the remainder keeping prior
     ;; edits (w1), a g guard does not nest (w3), and under a
     ;; looper it is a silent per-dot skip (the az probe).
     (list ",{ s/z/Q/ i/X/ }" (nl "ab") (nl "ab"))
     (list ",{ i/X/ s/z/Q/ }" (nl "ab") (nl "Xab"))
     (list ",g/a/ { s/z/Q/ i/X/ }" (nl "ab") (nl "ab"))
     (list ",x/./ s/z/Q/" (nl "az") (nl "aQ"))
     ;; M / T (Stage C, the M probes): m 0 gathers exactly ONE dot
     ;; before the sequence law aborts (M1); m $ likewise moves one
     ;; (M6 -- predicted before probed); t gathers ALL in dot order
     ;; both directions, copies being zero-width (M2/M5); a regex
     ;; destination evaluates from the dot and the text lands after
     ;; its end (M3/M4); m . composes to a no-op (M7); a dead
     ;; destination aborts even under the looper (M8).
     (list ",x/^x a.\\n/ m 0"
           (format nil "h~%x a1~%x a2~%y~%")
           (format nil "x a1~%h~%x a2~%y~%"))
     (list ",x/^x a.\\n/ m $"
           (format nil "h~%x a1~%x a2~%y~%")
           (format nil "h~%x a2~%y~%x a1~%"))
     (list ",x/^x a.\\n/ t $"
           (format nil "h~%x a1~%x a2~%y~%")
           (format nil "h~%x a1~%x a2~%y~%x a1~%x a2~%"))
     (list ",x/a./ t 0"
           (format nil "h~%x a1~%x a2~%y~%")
           (format nil "a1a2h~%x a1~%x a2~%y~%"))
     (list ",x/^x a1\\n/ m /^y/"
           (format nil "h~%x a1~%x a2~%y~%")
           (format nil "h~%x a2~%yx a1~%~%"))
     (list ",x/a./ t /^y/"
           (format nil "h~%x a1~%x a2~%y~%")
           (format nil "h~%x a1~%x a2~%ya1a2~%"))
     (list ",x/a/ m ." (nl "ab") (nl "ab"))
     (list ",x/a./ t /zz/"
           (format nil "h~%x a1~%x a2~%y~%")
           (format nil "h~%x a1~%x a2~%y~%"))
     ;; THE BASE LAW (the differential's catch, source-read in
     ;; m_cmd + probed): a destination evaluates against sam's
     ;; f->dot -- the innermost x/y match, or the CALLER's dot when
     ;; no looper ran -- never the element-reshaped or head-derived
     ;; source.  `t .' after an element copies to the MATCH's end;
     ;; `m .' on a head-addressed source moves to the CALLER-dot's
     ;; end, here the end of text.
     (list ",x/D./ /q/,/z/ t ." (nl "D1 q z") (nl "D1q z q z"))
     (list ",/a/ m ." (nl "x a y") (format nil " y~%x a")))))

(defun check-structural-directed-cases ()
  "The probe transcripts, engine-side; then the refusals by name."
  (dolist (case *structural-directed-cases*)
    (destructuring-bind (line text expected) case
      (let ((got (structural-apply line text)))
        (unless (string= got expected)
          (error "structural: ~s over ~s gave ~s, expected ~s ~
                  (the ssam transcript)"
                 line text got expected)))))
  (dolist (bad '(",x/a/ q" ",c/x/ c/y/" ",x/a" ",s/a/" ",x/(/ c/y/"
                 ",y c/x/" ",x/a/ c/x/ z" ",d extra"
                 ",y/a*/ c/X/" ",y/b*|a+/ i/X/"
                 ;; Address refusals (2026-08-06): an address element
                 ;; needs a loop before it -- `, /a/' itself is now
                 ;; LAW, the comma-led head (see the directed cases)
                 ;; -- sides must be explicit, one comma only, and an
                 ;; atom after a complete head is still refused.
                 ",./a/ c/S/" ",/a/ /b/ c/S/" ",/a/ . c/S/"
                 ",x/a/ .,"  ",x/a/ /b/," ",x/a/ .,.,/c/ c/S/"
                 ",x/a/ .,,/b/ c/S/"
                 ;; Brace refusals (Stage B): unclosed, empty, an
                 ;; editor-less sub-command, text after the block.
                 ",x/a/ {" ",x/a/ { c/1/" ",x/a/ { }"
                 ",x/a/ { x/b/ }" ",x/a/ { c/1/ } z"
                 ;; m/t refusals (Stage C): a destination is
                 ;; required, the atoms are 0 and $ only, and text
                 ;; may not follow.
                 ",x/a/ m" ",x/a/ t" ",x/a/ m 5" ",x/a/ m 0 z"))
    (handler-case (progn (parse-structural bad)
                         (error "structural: ~s parsed; expected a ~
                                 STRUCTURAL-PARSE-ERROR" bad))
      (structural-parse-error () nil)))
  ;; The dot set stands alone for a selection: the caller's
  ;; navigation case, spans exact.
  (let ((dots (structural-dots (parse-structural ",x/b/")
                               (format nil "abcb~%") 0 5)))
    (unless (equal dots '((1 . 2) (3 . 4)))
      (error "structural: selection dots ~s, expected ((1 . 2) (3 . 4))"
             dots)))
  ;; The address as SELECTION -- the C-M-s case that started the
  ;; each (setf form lit from its opener through the
  ;; closing-paren line, spans exact.
  (let* ((text (format nil "(setf *a*~%  12)~%other~%(setf *b*~%  99)~%"))
         (dots (structural-dots
                (parse-structural ",x/^\\(setf/ .,/\\)$/")
                text 0 (length text))))
    (unless (equal dots '((0 . 15) (22 . 37)))
      (error "structural: address selection dots ~s, expected ~
              ((0 . 15) (22 . 37))" dots)))
  ;; The preview: post-edit text AND post-edit spans, each
  ;; start absorbing the earlier deltas -- scroll->noll is
  ;; length-preserving, c/1/ is not, and the second span must slide.
  (let ((text (format nil "one two one~%")))
    (multiple-value-bind (preview spans)
        (structural-preview
         text
         (structural-edits (parse-structural ",x/one/ c/1/")
                           text 0 (length text)))
      (unless (and (string= preview (format nil "1 two 1~%"))
                   (equal spans '((0 . 1) (6 . 7))))
        (error "structural preview: got ~s ~s, expected \"1 two 1\" ~
                with spans ((0 . 1) (6 . 7))" preview spans))))
  t)

(defparameter *structural-differential-seed* 20260806)
(defparameter *structural-differential-count* 60)

(defun structural-generate-command (below)
  "(VALUES LINE SAM-LINE): a random command in the SHARED language --
`,' or comma-led head, 0-2 loops over shared-dialect patterns,
sometimes an ADDRESS ELEMENT after them (sides kept non-emptyable
so the differential stays inside the measured law), and an editor
or a BRACE BLOCK.  The two values differ only for blocks: LINE is
this library's single-line spelling, SAM-LINE the multiline translation
ssam requires.  NIL when a drawn pattern leaves the shared dialect
\(the caller redraws)."
  (labels ((shared-pattern ()
             (let ((p (sam-generate-pattern below)))
               (and p
                    ;; ssam parses patterns inside commands with the
                    ;; same engine; empty-capable closures and edge
                    ;; anchors are already filtered by the
                    ;; generator.  A pattern containing a slash
                    ;; would need quoting -- the generator's
                    ;; alphabet has none.
                    p)))
           (simple-text ()
             (case (funcall below 4)
               (0 "X") (1 "[&]") (2 "Q\\nZ") (t "!"))))
    (let ((loops '())
          (n-loops (funcall below 3)))
      (dotimes (_ n-loops)
        (let ((pattern (shared-pattern))
              (kind (ecase (funcall below 4)
                      (0 #\x) (1 #\y) (2 #\g) (3 #\v))))
          (unless pattern (return-from structural-generate-command nil))
          ;; y's ruled restriction: no empty-capable patterns
          ;; (parse-structural refuses them; the generator redraws).
          (when (and (eql kind #\y) (sam-emptyable-p pattern))
            (return-from structural-generate-command nil))
          (push (format nil "~c/~a/" kind pattern) loops)))
      ;; An address element, only ever AFTER a loop (the ruled
      ;; position), one draw in three when a loop exists.
      (when (and loops (zerop (funcall below 3)))
        (flet ((side ()
                 (if (zerop (funcall below 2))
                     "."
                     (let ((p (shared-pattern)))
                       (when (and p (not (sam-emptyable-p p)))
                         (format nil "/~a/" p))))))
          (let ((s1 (side)))
            (unless s1 (return-from structural-generate-command nil))
            (if (zerop (funcall below 2))
                (let ((s2 (side)))
                  (unless s2
                    (return-from structural-generate-command nil))
                  (push (format nil "~a,~a" s1 s2) loops))
                (push s1 loops)))))
      (flet ((gen-editor (&aux (k (funcall below 7)))
               (ecase k
                 (0 (format nil "c/~a/" (simple-text)))
                 (1 (format nil "a/~a/" (simple-text)))
                 (2 (format nil "i/~a/" (simple-text)))
                 (3 "d")
                 (4 (let ((pattern (shared-pattern)))
                      (unless pattern
                        (return-from structural-generate-command nil))
                      (format nil "s/~a/~a/~@[g~]"
                              pattern (simple-text)
                              (zerop (funcall below 2)))))
                 ;; m/t (Stage C): destinations from the atoms and
                 ;; the shared dialect; the abort laws mean many
                 ;; draws move one dot and stop -- both engines
                 ;; agree, that is the law being tested.
                 ((5 6)
                  (let ((dest
                          (ecase (funcall below 4)
                            (0 "0") (1 "$") (2 ".")
                            (3 (let ((p (shared-pattern)))
                                 (unless (and p
                                              (not (sam-emptyable-p
                                                    p)))
                                   (return-from
                                    structural-generate-command
                                     nil))
                                 (format nil "/~a/" p))))))
                    (format nil "~c ~a" (if (= k 5) #\m #\t)
                            dest))))))
        ;; One draw in four the editor is a BRACE BLOCK (Stage B):
        ;; one or two sub-commands, each an optional x-loop then an
        ;; editor.  Our form is single-line; ssam gets the
        ;; MULTILINE translation (its own one-line braces are
        ;; silently inert), so the two spellings are built together.
        (multiple-value-bind (ours-editor sam-editor)
            (if (zerop (funcall below 4))
                (let ((subs
                        (loop repeat (1+ (funcall below 2))
                              collect
                              (let ((lead
                                      (if (zerop (funcall below 2))
                                          (let ((p (shared-pattern)))
                                            (unless p
                                              (return-from
                                               structural-generate-command
                                                nil))
                                            (format nil "x/~a/ " p))
                                          "")))
                                (format nil "~a~a" lead
                                        (gen-editor))))))
                  (values (format nil "{ ~{~a ~}}" subs)
                          (format nil "{~%~{~a~%~}}" subs)))
                (let ((e (gen-editor)))
                  (values e e)))
          ;; A command whose loops include none of x/y over an
          ;; edit-producing editor still edits (the address is the
          ;; one dot); all shapes are legal.  One draw in four the
          ;; head is comma-LED (`,ATOM' -- Stage A), sides
          ;; non-emptyable like the elements.
          (let ((prefix
                  (if (zerop (funcall below 4))
                      (if (zerop (funcall below 3))
                          ",. "
                          (let ((p (shared-pattern)))
                            (if (and p (not (sam-emptyable-p p)))
                                (format nil ",/~a/ " p)
                                (return-from structural-generate-command
                                  nil))))
                      ","))
                (elements (nreverse loops)))
            (values
             (format nil "~a~{~a ~}~a" prefix elements ours-editor)
             (format nil "~a~{~a ~}~a" prefix elements
                     sam-editor))))))))

(defun run-sam-structural-checks ()
  "The structural language: directed transcripts, refusals, the
selection dots, and the generated command differential against the
ssam oracle -- skipped loudly when ssam is absent."
  (format t "~&sam structural: directed cases and refusals~%")
  (check-structural-directed-cases)
  (if (not (ignore-errors
             (uiop:run-program '("ssam" "-n" "-e" ",p")
                               :input (make-string-input-stream "x")
                               :output nil :error-output nil)
             t))
      (format t "sam structural: ssam NOT FOUND -- differential ~
                 SKIPPED (directed cases still hold)~%")
      (let ((state (ldb (byte 64 0)
                        (logxor *structural-differential-seed*
                                #x9E3779B97F4A7C15)))
            (compared 0)
            (diverged '()))
        (labels ((next32 ()
                   (setf state
                         (ldb (byte 64 0)
                              (+ (* state 6364136223846793005)
                                 1442695040888963407)))
                   (ldb (byte 32 32) state))
                 (below (n) (mod (next32) n)))
          (loop while (< compared *structural-differential-count*)
                do (multiple-value-bind (command sam-form)
                       (structural-generate-command #'below)
                     (let ((text (sam-generate-text #'below)))
                       (when command
                         ;; ssam eats the MULTILINE spelling when a
                         ;; block is aboard; our engine eats the
                         ;; single-line one.  Identical otherwise.
                         (let ((theirs (ssam-apply sam-form text)))
                           (when (eq theirs :error)
                             (error "structural differential: ssam ~
                                     refused generated ~s -- the ~
                                     generator left the language"
                                    sam-form))
                           (incf compared)
                           (let ((ours (structural-apply command
                                                         text)))
                             (unless (string= ours theirs)
                               (push (list command text ours theirs)
                                     diverged))))))))
          (when diverged
            (let ((first (first (last diverged))))
              (error "structural differential: ~d of ~d diverged; ~
                      first: ~s over ~s -- engine ~s, ssam ~s"
                     (length diverged) compared
                     (first first) (second first)
                     (third first) (fourth first))))
          (format t "sam structural: ~d generated commands against ~
                     ssam, 0 divergences~%" compared))))
  t)
