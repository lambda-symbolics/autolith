(asdf:defsystem "autolith-cli-provider"
  :description "The transport and turn protocol for local CLI providers."
  :version     (:read-file-line "../../VERSION")
  :depends-on  ("autolith")
  :serial      t
  :components  ((:file "cli-process")
                (:file "cli-turn")))

(asdf:defsystem "autolith-cli-provider/tests"
  :description "Fixtures for turns through local CLIs."
  :depends-on  ("autolith-cli-provider" "autolith/tests")
  :components  ((:file "cli-tests")))
