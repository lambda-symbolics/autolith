(asdf:defsystem "autolith-lsp"
  :description          "Language server tools and revision-aware edits for Autolith."
  :version              (:read-file-line "../../VERSION")
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :activate             "autolith:lsp-lode-activate"
  :depends-on           ("autolith" "cl-lsp")
  :serial               t
  :components           ((:file "imports")
                         (:file "configuration")
                         (:file "tools")
                         (:file "semantic-proposals")
                         (:file "semantic-tools")
                         (:file "activation"))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-lsp/tests"))))

(asdf:defsystem "autolith-lsp/tests"
  :description "Autolith language server lode boundary checks."
  :depends-on  ("autolith-lsp" "autolith/tests")
  :serial      t
  :components  ((:file "tests/configuration-tests")
                (:file "tests/integration-tests")
                (:file "tests/semantic-tests")
                (:file "tests/presentation-tests")
                (:file "tests/suites"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:autolith '#:run-tests :suites '("lsp" "lsp-semantic"))))
