(asdf:defsystem "lode-native"
  :description          "Fixture for an ordinary native tool and resolver registration."
  :defsystem-depends-on ("autolith-asdf")
  :depends-on           ("autolith")
  :class                "autolith-asdf:system"
  :activate             "autolith:lode-native-fixture-activate"
  :components           ((:file "source")))
