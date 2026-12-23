(asdf:defsystem "autolith-emacs"
  :description          "Emacs buffers, editor actions and Slynk for Autolith."
  :version              (:read-file-line "../../VERSION")
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :depends-on           ("autolith" "lisp-em")
  :activate             "autolith:emacs-activate"
  :serial               t
  :components           ((:file "server")
                         (:file "resource")
                         (:file "tools")
                         (:file "slynk")
                         (:file "activation")
                         (:static-file "autolith.el"))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-emacs/tests"))))

(asdf:defsystem "autolith-emacs/tests"
  :description "Autolith Emacs and Slynk boundary checks."
  :depends-on  ("autolith-emacs" "autolith/tests")
  :serial      t
  :components  ((:file "emacs-tests")
                (:file "slynk-tests")
                (:file "tests"))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:autolith '#:run-tests :suites '("emacs" "slynk"))))
