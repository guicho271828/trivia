(defsystem "trivia.test"
  :author "Masataro Asai"
  :mailto "guicho2.71828@gmail.com"
  :description "Test system of trivia"
  :depends-on ("fiveam" "trivia"
                        "trivia.ppcre"
                        "trivia.quasiquote"
                        "trivia.cffi"
                        ;; 17 Dec 26: FSet has no locking backend for Miser.
                        (:feature (:not :miser) "trivia.fset")
                        "optima")
  :pathname "test/"
  :components ((:file "base")
               (:file "level0")
               (:file "level1")
               (:file "level2")
               (:file "ppcre")
               (:file "quasiquote")
               (:file "cffi")
               (:file "fset" :if-feature (:not :miser)))
  :serial t
  :perform (test-op (o c) (eval (read-from-string "(5am:run! :trivia)"))))
