(in-package #:autolith)

;;;; -- Management REPL Conditions --

(define-condition management-repl-error (configuration-error)
  ((operation
    :initarg       :operation
    :reader        management-repl-error-operation
    :type          keyword
    :documentation "The management endpoint operation that failed.")
   (reason
    :initarg       :reason
    :initform      nil
    :reader        management-repl-error-reason
    :type          (option keyword)
    :documentation "The non-secret failure category."))
  (:documentation "An active-image management endpoint failure."))


;;;; -- Endpoint Ownership --

;;; The management REPL is image-daemon's evaluation endpoint, configured from
;;; the :MANAGEMENT-REPL-* settings, evaluating in the AUTOLITH package, and
;;; owned by one application or one world server at a time.

(defgeneric management-repl-owner-configuration (owner)
  (:documentation "Return the configuration and whether to request a dynamic TCP port."))

(defgeneric management-repl-owner-endpoint (owner)
  (:documentation "Return OWNER's running management endpoint, or NIL."))

(defgeneric (setf management-repl-owner-endpoint) (endpoint owner)
  (:documentation "Record ENDPOINT, or NIL, as OWNER's running management endpoint."))

(defmethod management-repl-owner-configuration ((owner application))
  "An application configures the endpoint from its own configuration."
  (values (application-configuration owner) nil))

(defmethod management-repl-owner-endpoint ((owner application))
  "An application keeps its endpoint in its own slot."
  (application-management-repl-endpoint owner))

(defmethod (setf management-repl-owner-endpoint) (endpoint (owner application))
  "An application keeps its endpoint in its own slot."
  (setf (application-management-repl-endpoint owner) endpoint))

(-> management-repl-start (t) (option eval-endpoint))
(defun management-repl-start (owner)
  "Start OWNER's configured management endpoint and return it."
  (or (management-repl-owner-endpoint owner)
      (multiple-value-bind (configuration dynamic-port-p)
          (management-repl-owner-configuration owner)
        (let ((endpoint (management-repl--call
                         (lambda ()
                           (eval-endpoint-start
                            (management-repl--endpoint configuration dynamic-port-p))))))
          (setf (management-repl-owner-endpoint owner) endpoint)
          (when (and dynamic-port-p (eq (config :management-repl-transport configuration) ':tcp))
            (format *error-output* "~&Pristine management TCP port: ~D~%" (eval-endpoint-tcp-port endpoint))
            (finish-output *error-output*))
          endpoint))))

(-> management-repl-stop (t) null)
(defun management-repl-stop (owner)
  "Stop OWNER's management endpoint, signaling when its threads do not quiesce."
  (when-let ((endpoint (management-repl-owner-endpoint owner)))
    (management-repl--call (lambda () (eval-endpoint-stop endpoint)))
    (setf (management-repl-owner-endpoint owner) nil))
  nil)

(-> management-repl--endpoint (configuration boolean) eval-endpoint)
(defun management-repl--endpoint (configuration dynamic-port-p)
  "Create an endpoint from CONFIGURATION. Request a free TCP port if DYNAMIC-PORT-P is true."
  (eval-endpoint-create
   :transport              (config :management-repl-transport configuration)
   :unix-pathname          (config :management-repl-unix-socket-path configuration)
   :tcp-address            (config :management-repl-tcp-address configuration)
   :tcp-port               (if dynamic-port-p
                               0
                               (config :management-repl-tcp-port configuration))
   :token-pathname         (config :management-repl-token-file-path configuration)
   :package                '#:autolith
   :evaluation-timeout     10
   :authentication-timeout 10
   :maximum-frame-size     1048576
   :maximum-source-size    262144
   :maximum-output-size    262144
   :queue-capacity         64
   :maximum-clients        64
   :error-function         #'management-repl--report))

(-> management-repl--call (function) t)
(defun management-repl--call (function)
  "Call FUNCTION, resignaling endpoint failures as MANAGEMENT-REPL-ERROR."
  (handler-case (funcall function)
    (eval-endpoint-error (condition)
      (error 'management-repl-error
             :message   (daemon-error-message condition)
             :operation (daemon-error-operation condition)
             :reason    (eval-endpoint-error-reason condition)))))

(-> management-repl--report (eval-endpoint-error) null)
(defun management-repl--report (condition)
  "Warn about credential CONDITION met while authenticating a management client."
  (warn "Management authentication configuration failure (~A): ~A"
        (eval-endpoint-error-reason condition)
        (daemon-error-message condition))
  nil)
