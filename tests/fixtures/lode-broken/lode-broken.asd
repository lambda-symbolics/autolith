(asdf:defsystem "lode-broken"
  :description          "Fixture lode whose activation entry point fails."
  :version              "0.1.0"
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :activate             "lode-broken:activate"
  :capabilities         ("skill" "tool")
  :components           ((:file "source")))
