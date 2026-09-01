(asdf:defsystem #:cl-sregex
  :description "Sam's structural regular expressions: a leftmost-longest NFA engine and the x/y/g/v command language over it. Lifted verbatim from vier (src/sam-regex.lisp, src/sam-structural.lisp)."
  :author "James"
  :license "BSD-2-Clause"
  ;; NOTHING.  The core is deliberately dependency-free: a consumer that
  ;; wants only leftmost-longest matching -- window-title rules, say --
  ;; must not drag uiop and the ssam differential harness in with it.
  ;; Those live one system down, in #:cl-sregex/checks.
  :depends-on ()
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "regex")
               ;; structural loads AFTER regex, and that is a real
               ;; dependency rather than a convention: it calls
               ;; SAM-COMPILE, SAM-SEARCH and SAM-X-MATCHES, all three
               ;; defined in regex.lisp.
               (:file "structural")))

(asdf:defsystem #:cl-sregex/checks
  :description "The QA layer for #:cl-sregex: property generators and the differential battery against the ssam oracle. Loading pulls in uiop for the subprocess; the base #:cl-sregex system stays dependency-free."
  :author "James"
  :license "BSD-2-Clause"
  :depends-on (#:cl-sregex #:uiop)
  :pathname "src/"
  :serial t
  :components ((:file "regex-checks")
               ;; structural-checks loads AFTER regex-checks by the same
               ;; direction as the pair above: it calls
               ;; SAM-GENERATE-PATTERN and SAM-GENERATE-TEXT, both
               ;; defined in regex-checks.lisp.
               (:file "structural-checks")))
