;;;; -- Miser BSD Sockets Compatibility Layer --

#+miser
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-socket"))

(asdf:defsystem #:miser-bsd-sockets
  :description "SB-BSD-SOCKETS protocol shim backed by MISER-SOCKET for Miser."
  :license     "ISC"
  :version     "0.1.0"
  :serial      t
  :components  ((:file "miser-bsd-sockets" :if-feature :miser)))
