(asdf:defsystem "lode-basic"
  :description          "Fixture lode for the Autolith activation slice."
  :version              "0.1.0"
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :activate             "lode-basic:activate"
  :capabilities         ("skill" "tool")
  :components           ((:file "source")))
