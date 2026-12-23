(in-package #:autolith)

;;;; -- Language Server Library Symbols --

(eval-when (:compile-toplevel :load-toplevel :execute)
  (import '(cl-lsp:lsp-error
            cl-lsp:lsp-server-configuration
            cl-lsp:lsp-server-configuration-name
            cl-lsp:lsp-server-configuration-extensions
            cl-lsp:lsp-server-configuration-disabled-p
            cl-lsp:lsp-manager
            cl-lsp:lsp-manager-lock
            cl-lsp:lsp-manager-close
            cl-lsp:lsp-client
            cl-lsp:lsp-client-transport
            cl-lsp:lsp-client-capabilities
            cl-lsp:lsp-client-diagnostics
            cl-lsp:lsp-document
            cl-lsp:lsp-document-text
            cl-lsp:lsp-read-configurations
            cl-lsp:lsp-text-position
            cl-lsp:lsp-client-query
            cl-lsp:*lsp-query-operations*
            cl-lsp:lsp-manager-map-file
            cl-lsp:lsp-transport-request)
          '#:autolith))
