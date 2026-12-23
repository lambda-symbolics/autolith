;;;; -- Miser BSD Sockets Compatibility Layer --

(asdf:defsystem #:miser-bsd-sockets
  :description "SB-BSD-SOCKETS protocol shim backed by MISER-SOCKET for Miser."
  :license     "ISC"
  :version     "0.1.0"
  :depends-on  ((:feature :miser #:miser-socket))
  :serial      t
  :components  ((:file "miser-bsd-sockets" :if-feature :miser)))
