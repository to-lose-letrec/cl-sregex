(cl:in-package #:cl-sregex)

;;;; The Sam dialect's QA: the measured truth tables (every ssam probe
;;;; of 2026-08-05, verbatim) and the GENERATED differential against
;;;; ssam itself -- plan9port's executable oracle, driven the same way
;;;; runner.el drives Emacs.  The wrap encoding is the observable: the
;;;; engine brackets every x-match with < and > and the whole text
;;;; must agree with ssam's `,x/pat/ { i/</ a/>/ }' byte for byte.

(defun sam-wrap (pattern text)
  "TEXT with every x-match of PATTERN bracketed <...> -- the engine's
half of the wrap differential."
  (let* ((nfa (sam-compile pattern))
         (spans (sam-x-matches nfa text 0 (length text))))
    (with-output-to-string (s)
      (let ((p 0))
        (dolist (span spans)
          (write-string text s :start p :end (car span))
          (write-char #\< s)
          (write-string text s :start (car span) :end (cdr span))
          (write-char #\> s)
          (setf p (cdr span)))
        (write-string text s :start p)))))

(defun ssam-wrap (pattern text)
  "ssam's half: the same wrap through the real sam, or :ERROR when
ssam refuses the pattern.  The script goes through a file -- ssam -f
-- because the braced form needs its newlines."
  (uiop:with-temporary-file (:pathname script :stream ss :direction :output)
    (format ss ",x/~a/ {~%i/</~%a/>/~%}~%" pattern)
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

(defparameter *sam-directed-cases*
  ;; (PATTERN TEXT EXPECTED-WRAP) -- the measured probes, expected
  ;; output from the ssam transcripts.  Every text is SAM-CANONICAL
  ;; (newline-terminated), the form ssam itself normalizes to and the
  ;; form every engine caller presents; the raw probes' shapes are
  ;; unchanged by it, only stated honestly.
  (flet ((nl (s) (format nil "~a~%" s)))
    (list
     (list "a|ab" (nl "ab ab") (nl "<ab> <ab>"))
     (list "ab|a" (nl "ab ab") (nl "<ab> <ab>"))
     (list "a*" (nl "baaa b") (format nil "<>b<aaa> <>b<>~%<>"))
     (list "aa*" (nl "baaa b") (nl "b<aaa> b"))
     (list "x?" (nl "axa") (format nil "<>a<x>a<>~%<>"))
     (list "b+" (nl "abbb ab") (nl "a<bbb> a<b>"))
     (list ".*" (nl (format nil "one~%two")) (format nil "<one>~%<two>~%<>"))
     (list "^t" (nl (format nil "one~%two")) (nl (format nil "one~%<t>wo")))
     (list "e$" (nl (format nil "one~%two")) (nl (format nil "on<e>~%two")))
     (list "[a-c]+" (nl "abcd cab") (nl "<abc>d <cab>"))
     (list "[^a-c]+" (nl "abcd cab") (nl "abc<d >cab"))
     (list "a\\.b" (nl "a.b axb") (nl "<a.b> axb"))
     (list "a.b" (nl "a.b axb") (nl "<a.b> <axb>"))
     (list "(ab)+" (nl "ababab x ab") (nl "<ababab> x <ab>"))
     (list "(a|b)*c" (nl "aabbc dc") (nl "<aabbc> d<c>"))
     (list "(a|ab)(c|bc)" (nl "abc") (nl "<abc>"))
     (list "[^x]+" (nl (format nil "aa~%bb")) (nl (format nil "<aa>~%<bb>")))
     (list "a\\nb" (nl (format nil "xa~%by")) (nl (format nil "x<a~%b>y")))
     ;; The od-verified boundary pair: empties record at the
     ;; position past the final newline, and a suppressed empty at a
     ;; nonempty match's end does not block the one after it.
     (list "c*" (nl "ab") (format nil "<>a<>b<>~%<>"))
     (list "a*" (nl "ba") (format nil "<>b<a>~%<>"))
     ;; The dollar-append idiom's match set: line ends only, none at
     ;; the position past the final newline (measured through the
     ;; a/!/ probe and the ^-mirror).
     (list "$" (format nil "one~%two~%") (format nil "one<>~%two<>~%"))
     (list "^" (format nil "one~%two~%") (format nil "<>one~%<>two~%")))))

(defun check-sam-directed-cases ()
  "The measured dialect law, engine-side: every probe transcript
reproduced exactly."
  (dolist (case *sam-directed-cases*)
    (destructuring-bind (pattern text expected) case
      (let ((got (sam-wrap pattern text)))
        (unless (string= got expected)
          (error "sam regex: /~a/ over ~s wrapped to ~s, expected ~s ~
                  (the measured ssam transcript)"
                 pattern text got expected)))))
  ;; Malformations refuse BY NAME -- the command line will echo these.
  (dolist (bad '("(ab" "a)" "[abc" "*a" "[]a]" "a\\"))
    (handler-case (progn (sam-compile bad)
                         (error "sam regex: ~s compiled; expected a ~
                                 SAM-REGEX-ERROR" bad))
      (sam-regex-error () nil)))
  t)

(defparameter *sam-differential-seed* 20260805)
(defparameter *sam-differential-count* 60)

(defun sam-generate-pattern (below)
  "A random well-formed pattern from the dialect's grammar, small and
mean: literals from a tight alphabet so matches actually happen,
operators drawn to nest."
  (labels ((atom* (depth)
             ;; NO mid-pattern anchors: interior ^/$ is where the
             ;; elder engines go literal and ours stays assertive
             ;; (the ruled divergence in sam-regex.lisp's header),
             ;; so the generator keeps to the shared language --
             ;; edge anchors are added below, at the ends only.
             (let ((r (funcall below (if (> depth 2) 6 8))))
               (case r
                 (0 "a") (1 "b") (2 "c") (3 ".")
                 (4 "[ab]") (5 "[^a]")
                 (6 (format nil "(~a)" (alt (1+ depth))))
                 (t "d"))))
           (postfix (depth)
             (let ((a (atom* depth)))
               (case (funcall below 5)
                 (0 (concatenate 'string a "*"))
                 (1 (concatenate 'string a "+"))
                 (2 (concatenate 'string a "?"))
                 (t a))))
           (cat (depth)
             (with-output-to-string (s)
               (dotimes (_ (1+ (funcall below 3)))
                 (write-string (postfix depth) s))))
           (alt (depth)
             (if (zerop (funcall below 3))
                 (format nil "~a|~a" (cat depth) (cat depth))
                 (cat depth))))
    (let ((p (alt 0)))
      ;; Edge anchors only, drawn here: the one place ^ and $ mean
      ;; the same thing to every engine in the room.
      (when (zerop (funcall below 4))
        (setf p (concatenate 'string "^" p)))
      (when (zerop (funcall below 4))
        (setf p (concatenate 'string p "$")))
      (if (or (search "()" p)
              (not (sam-pattern-shares-dialect-p p)))
          nil
          p))))

(defun sam-pattern-shares-dialect-p (pattern)
  "True when PATTERN avoids the ruled-divergence corners -- today,
any closure over an EMPTY-CAPABLE body, where plan9's engine goes
silently dead (sam-regex.lisp's header) -- so the differential
measures only the language both engines speak.  Walks the parse
tree; an unparseable pattern is simply not shared."
  (labels ((emptyable (tree)
             (ecase (first tree)
               ((:empty :bol :eol) t)
               ((:char :any :class) nil)
               ((:star :opt) t)
               (:plus (emptyable (second tree)))
               (:cat (every #'emptyable (rest tree)))
               (:alt (some #'emptyable (rest tree)))))
           (clean (tree)
             (ecase (first tree)
               ((:empty :bol :eol :char :any :class) t)
               ((:star :plus :opt)
                (and (not (emptyable (second tree)))
                     (clean (second tree))))
               ((:cat :alt) (every #'clean (rest tree))))))
    (handler-case (clean (sam-parse pattern))
      (sam-regex-error () nil))))

(defun sam-generate-text (below)
  "SAM-CANONICAL always: newline-terminated, the form ssam normalizes
to -- generating anything else would make the differential compare
ssam's normalization against our raw text."
  (with-output-to-string (s)
    (dotimes (_ (+ 5 (funcall below 30)))
      (let ((r (funcall below 10)))
        (write-char (case r
                      ((0 1 2) #\a) ((3 4) #\b) (5 #\c) (6 #\d)
                      (7 #\Space) (t #\Newline))
                    s)))
    (write-char #\Newline s)))

(defun run-sam-regex-checks ()
  "The dialect: directed truth tables, refusals, and the generated
wrap differential against the ssam ORACLE -- skipped loudly, never
silently, when ssam is not on the path (CI has it; a bare box may
not)."
  (format t "~&sam regex: directed cases and refusals~%")
  (check-sam-directed-cases)
  (if (not (ignore-errors
             (uiop:run-program '("ssam" "-n" "-e" ",p")
                               :input (make-string-input-stream "x")
                               :output nil :error-output nil)
             t))
      (format t "sam regex: ssam NOT FOUND -- differential SKIPPED ~
                 (directed cases still hold)~%")
      (let ((state (ldb (byte 64 0)
                        (logxor *sam-differential-seed*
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
          (loop while (< compared *sam-differential-count*)
                do (let ((pattern (sam-generate-pattern #'below))
                         (text (sam-generate-text #'below)))
                     (when pattern
                       (let ((theirs (ssam-wrap pattern text)))
                         ;; ssam refusing a generated pattern would be
                         ;; a generator bug -- the grammar above is
                         ;; the dialect's own; fail loudly.
                         (when (eq theirs :error)
                           (error "sam differential: ssam refused ~
                                   generated /~a/ -- the generator ~
                                   left the dialect" pattern))
                         (incf compared)
                         (let ((ours (sam-wrap pattern text)))
                           (unless (string= ours theirs)
                             (push (list pattern text ours theirs)
                                   diverged)))))))
          (when diverged
            (let ((first (first (last diverged))))
              (error "sam differential: ~d of ~d diverged; first: ~
                      /~a/ over ~s -- engine ~s, ssam ~s"
                     (length diverged) compared
                     (first first) (second first)
                     (third first) (fourth first))))
          (format t "sam regex: ~d generated patterns against ssam, ~
                     0 divergences~%" compared))))
  t)
