(asdf:defsystem "autolith-claude-code"
  :description          "Use the local Claude Code CLI for Autolith turns."
  :version              (:read-file-line "../../VERSION")
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :depends-on           ("autolith-cli-provider")
  :activate             "autolith:claude-code-activate"
  :capabilities         ("provider")
  :components           ((:file "claude-code/provider"))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-claude-code/tests"))))

(asdf:defsystem "autolith-claude-code/tests"
  :description "Tests for the Claude Code CLI provider."
  :depends-on  ("autolith-claude-code" "autolith-cli-provider/tests")
  :components  ((:file "claude-code/tests"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:autolith '#:run-tests :suites '("claude-code"))))
