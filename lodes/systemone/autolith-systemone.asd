(asdf:defsystem "autolith-systemone"
  :description          "System One permission decisions through Ollama and OpenRouter."
  :version              (:read-file-line "../../VERSION")
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :depends-on           ("autolith")
  :capabilities         ("permission-classifier")
  :components           ((:file "classifier"))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-systemone/tests"))))

(asdf:defsystem "autolith-systemone/tests"
  :description "Autolith System One classifier checks."
  :depends-on  ("autolith-systemone" "autolith/tests")
  :components  ((:file "tests"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:autolith '#:run-tests :suites '("systemone"))))
