(in-package #:autolith)

;;;; -- Language Server Lode Activation --

(-> lsp-register-default-tools (tool-registry (option configuration)) null)
(defun lsp-register-default-tools (registry configuration)
  "Register native LSP tools if CONFIGURATION enables a language server."
  (when (and configuration (lsp-configuration-enabled-p configuration))
    (lsp-register-tools registry))
  nil)

(-> lsp-lode-activate (t) function)
(defun lsp-lode-activate (context)
  "Register native LSP contributions and return cleanup for saved-file diagnostics."
  (declare (ignore context))
  (let ((cleanup    (lsp-install-edit-diagnostics))
        (complete-p nil))
    (unwind-protect
         (progn
           (register-context-contributor "lsp-servers" 'lsp-context-contribution)
           (tool-registry-register-initializer 'lsp #'lsp-register-default-tools)
           (setf complete-p t)
           cleanup)
      (unless complete-p
        (funcall cleanup)))))
