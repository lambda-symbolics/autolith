(asdf:defsystem "autolith-antigravity"
  :description          "Use the local Antigravity CLI for Autolith turns."
  :version              (:read-file-line "../../VERSION")
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :depends-on           ("autolith-cli-provider")
  :activate             "autolith:antigravity-activate"
  :capabilities         ("provider")
  :components           ((:file "antigravity/provider"))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-antigravity/tests"))))

(asdf:defsystem "autolith-antigravity/tests"
  :description "Tests for the Antigravity CLI provider."
  :depends-on  ("autolith-antigravity" "autolith-cli-provider/tests")
  :components  ((:file "antigravity/tests"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:autolith '#:run-tests :suites '("antigravity"))))
