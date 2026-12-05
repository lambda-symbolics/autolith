(asdf:defsystem "lode-dependent"
  :description           "A lode that activates after lode-basic."
  :version               "0.1.0"
  :defsystem-depends-on  ("autolith-asdf")
  :class                 "autolith-asdf:system"
  :activate              "lode-dependent:activate"
  :capabilities          ("tool")
  :activation-depends-on ("lode-basic")
  :components            ((:file "source")))
