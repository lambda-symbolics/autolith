(in-package #:autolith)

;;;; -- Saved Lisp Worker Image Adapters --

(defparameter *lisp-worker-protocol-version* 3
  "The worker protocol version Autolith workers announce and require.

Version 3 sends evaluation requests as a :FORMS list. A saved worker image keeps
its protocol runtime. Images with an incompatible protocol version fail the
handshake before reading requests.")

(-> pristine-lisp-image-identifier () string)
(defun pristine-lisp-image-identifier ()
  "Return the immutable virtual base identifier for fresh Lisp workers."
  +pristine-sbcl-worker-image-identifier+)

(deftype lisp-image ()
  "An immutable saved SBCL worker image managed by sbcl-workers."
  'sbcl-worker-image)

(-> lisp-worker--source-commit (configuration) (option string))
(defun lisp-worker--source-commit (configuration)
  "Return CONFIGURATION's tracked source revision, when available."
  (handler-case
      (let* ((output
               (uiop:run-program
                (list "git"
                      "-C"
                      (namestring (config :source-root configuration))
                      "rev-parse"
                      "HEAD")
                :output       ':string
                :error-output ':output))
             (commit
               (serapeum:trim-whitespace output)))
        (and (non-empty-string-p commit) commit))
    (error ()
      nil)))

(-> lisp-worker--environment (configuration &key (:command (option function))) sbcl-worker-environment)
(defun lisp-worker--environment (configuration &key command)
  "Convert Autolith CONFIGURATION into an sbcl-workers host environment.

Each pristine start recomputes its command, so a worker boots the active core
only while that core still matches the source."
  (sbcl-worker-environment-create
   :sbcl-command                     (sbcl-command)
   :pristine-command                 (or command
                                         (lambda ()
                                           (active-image-process-command configuration '("--worker"))))
   :working-directory                (config :working-directory configuration)
   :image-root                       (configuration-lisp-image-root configuration)
   :evaluation-package               "AUTOLITH"
   :protocol-tag                     ':autolith-worker
   :protocol-version                 *lisp-worker-protocol-version*
   :source-root-environment-variable "AUTOLITH_SBCL_SOURCE_ROOT"
   :source-revision-function         (lambda ()
                                       (lisp-worker--source-commit configuration))
   :context                          configuration))

(-> lisp-image-compatible-p (lisp-image) boolean)
(defun lisp-image-compatible-p (image)
  "Return true when IMAGE can boot under this exact SBCL host."
  (sbcl-worker-image-compatible-p image))

(-> lisp-image-scan (configuration) (values list list))
(defun lisp-image-scan (configuration)
  "Return valid saved images and (PATHNAME . REPORT) failures."
  (sbcl-worker-image-scan (lisp-worker--environment configuration)))

(-> lisp-image-render-inventory (configuration) string)
(defun lisp-image-render-inventory (configuration)
  "Return a concise model-visible inventory of pristine and saved images."
  (multiple-value-bind (images failures)
      (lisp-image-scan configuration)
    (with-output-to-string (stream)
      (format stream "~A  compatible  immutable base~%"
              (pristine-lisp-image-identifier))
      (dolist (image images)
        (format stream "~A  ~A  parent ~A~%  note: ~A~%"
                (sbcl-worker-image-identifier image)
                (if (lisp-image-compatible-p image)
                    "compatible"
                    "incompatible")
                (sbcl-worker-image-parent-identifier image)
                (sbcl-worker-image-note image)))
      (dolist (failure failures)
        (format stream "invalid  ~A~%  error: ~A~%"
                (namestring (first failure))
                (rest failure))))))

(-> lisp-image-prompt-entries (configuration) string)
(defun lisp-image-prompt-entries (configuration)
  "Return prompt rows with notes for compatible images only."
  (multiple-value-bind (images failures)
      (lisp-image-scan configuration)
    (format nil "~{~A~^~%~}"
            (append
             (mapcar
              (lambda (image)
                (let ((identifier (json-encode (sbcl-worker-image-identifier image))))
                  (if (lisp-image-compatible-p image)
                      (format nil "IMAGE=~A; PARENT=~A; COMPATIBLE=true; NOTE=~A"
                              identifier
                              (json-encode (sbcl-worker-image-parent-identifier image))
                              (json-encode (single-line-excerpt (sbcl-worker-image-note image) 100)))
                      (format nil "IMAGE=~A; COMPATIBLE=false" identifier))))
              images)
             (mapcar
              (lambda (failure)
                (format nil "INVALID=~A; ERROR=~A"
                        (json-encode (namestring (first failure)))
                        (json-encode (single-line-excerpt (rest failure) 100))))
              failures)))))
