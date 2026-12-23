(asdf:defsystem "autolith-structural"
  :description          "Structural code queries and revision-aware rewrites for Autolith."
  :version              (:read-file-line "../../VERSION")
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :depends-on           ("autolith" "clasted/ast-grep")
  :activate             "autolith:structural-activate"
  :serial               t
  :components           ((:file "workspace")
                         (:file "tools"))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-structural/tests"))))

(asdf:defsystem "autolith-structural/tests"
  :description "Autolith structural tool boundary checks."
  :depends-on  ("autolith-structural" "autolith/tests")
  :components  ((:file "tests"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:autolith '#:run-tests :suites '("structural"))))
