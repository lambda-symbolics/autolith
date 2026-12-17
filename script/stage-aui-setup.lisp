;;;; -- Dependencies for the native AUI image --

(let ((setup (uiop:getenvp "AUI_LOCKED_SETUP")))
  (unless (and setup (uiop:file-exists-p setup))
    (error "AUI_LOCKED_SETUP must name the locked project setup file."))
  (load setup))

(asdf:load-system :cl+ssl/config)

(defun stage-aui-configure-openssl (macro variable)
  "Configure MACRO with the library filename supplied by VARIABLE."
  (let ((name (uiop:getenvp variable)))
    (unless (and name (equal name (file-namestring name))
                 (not (find #\\ name)))
      (error "~A must name a library without a directory." variable))
    (eval (list macro name))))

;; The image reopens the libraries by filename after the release moves.
(stage-aui-configure-openssl 'cl+ssl/config:define-libcrypto-path "AUI_CRYPTO")

(stage-aui-configure-openssl 'cl+ssl/config:define-libssl-path "AUI_SSL")
