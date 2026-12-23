(asdf:defsystem "autolith-debug"
  :description          "Semantic Debug Adapter Protocol sessions for Autolith."
  :version              (:read-file-line "../../VERSION")
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :activate             "autolith:debug-lode-activate"
  :depends-on           ("autolith" "daphne")
  :serial               t
  :components           ((:file "sessions")
                         (:file "tools")
                         (:file "activation"))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-debug/tests"))))

(asdf:defsystem "autolith-debug/tests"
  :description "Autolith debug lode boundary checks."
  :depends-on  ("autolith-debug" "autolith/tests" "daphne/test-support")
  :components  ((:file "tests/tests"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:autolith '#:run-tests :suites '("debug"))))
