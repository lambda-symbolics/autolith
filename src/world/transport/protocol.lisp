(in-package #:autolith)

;;;; -- World-Terminal Protocol Bridge --

(defvar *world-startup-record* nil
  "The validated detached-process handoff record active during startup.")

(define-condition world-terminal-error (image-daemon:daemon-error autolith-error)
  ((retry-p
    :initarg       :retry-p
    :initform      nil
    :reader        world-terminal-error-retry-p
    :type          boolean
    :documentation "Whether the endpoint asked for the request again shortly, as during a checkpoint."))
  (:documentation
   "A world-terminal failure joined to Autolith's condition hierarchy."))

(define-condition world-terminal-client-rejected (world-terminal-error)
  ()
  (:documentation "An authenticated endpoint explicitly refused a structured subscription."))

(define-condition world-terminal-request-interrupted (world-terminal-error)
  ((identifier
    :initarg       :identifier
    :reader        world-terminal-request-interrupted-identifier
    :type          (integer 1)
    :documentation "The transmitted request whose reply was lost.")
   (command
    :initarg       :command
    :reader        world-terminal-request-interrupted-command
    :type          keyword
    :documentation "The command that may have executed before disconnection.")
   (reconnect-id
    :initarg       :reconnect-id
    :initform      nil
    :reader        world-terminal-request-interrupted-reconnect-id
    :type          (option string)
    :documentation "The planned checkpoint transition, or NIL for unexpected closure."))
  (:documentation "A transmitted request lost its reply; its execution outcome is unknown."))


;;;; -- Messages --

(-> world-terminal-message-p (t &key (:request-p boolean)) boolean)
(defun world-terminal-message-p (packet &key request-p)
  "Recognize keyword messages with unique fields and a request's correlation ID."
  (and (consp packet)
       (keywordp (first packet))
       (plist-schema-p (rest packet) :keyword-keys-p t)
       (or (not request-p)
           (and (eq (second packet) ':id)
                (typep (third packet) '(integer 0 *))
                (not (get-properties (rest packet) '(:allow-other-keys)))))))

(-> world-terminal-method-data-p (t) boolean)
(defun world-terminal-method-data-p (value)
  "Recognize bounded trees of proper lists and portable atoms without copying them."
  (let ((nodes 0) (characters 0))
    (labels ((visit (item depth)
               (when (and (<= depth 32) (<= (incf nodes) 16384))
                 (typecase item
                   (cons
                    (loop for tail = item then (rest tail)
                          while (consp tail)
                          always (visit (first tail) (1+ depth))
                          finally (return (null tail))))
                   (string
                    (<= (incf characters (length item)) 262144))
                   (keyword
                    (<= (incf characters (length (symbol-name item))) 262144))
                   ((member t nil)
                    t)
                   (rational
                    (and (<= (integer-length (numerator item)) 256)
                         (<= (integer-length (denominator item)) 256)))
                   (float
                    (<= (- most-positive-double-float) item most-positive-double-float))))))
      (not (null (handler-case (visit value 0)
                   (arithmetic-error () nil)))))))


;;;; -- Client Capabilities --

(defgeneric attachment-evaluates-p (attachment)
  (:documentation "Return true when ATTACHMENT's client evaluates the Common Lisp forms it is sent."))

(defmethod attachment-evaluates-p ((attachment image-daemon:attachment))
  "Answer that a client evaluates nothing unless it said so when it attached."
  (declare (ignore attachment))
  nil)

(defgeneric attachment-cancels-evaluation-p (attachment)
  (:documentation "Return true when ATTACHMENT explicitly supports best-effort evaluation cancellation."))

(defmethod attachment-cancels-evaluation-p ((attachment image-daemon:attachment))
  "Preserve old peers by sending cancellation only to attachments that advertise it."
  (declare (ignore attachment))
  nil)


;;;; -- image-daemon Host Wiring --

(setf image-daemon:*daemon-error-class* 'world-terminal-error)

(-> world-terminal--read-response (stream keyword) list)
(defun world-terminal--read-response (stream operation)
  "Read one required channel response without adding a deadline."
  (daemon-read-response stream operation :deadline-p nil))

(-> world-terminal-call (t t keyword &key (:arguments t)) list)
(defun world-terminal-call (port token operation &key arguments)
  "Send one authenticated channel OPERATION with ARGUMENTS and return its response."
  (daemon-call port token operation
               :arguments           arguments
               :request-tag         ':world-terminal-request
               :response-deadline-p nil))

(-> world-terminal-runtime-notify (image-daemon:daemon-runtime) boolean)
(defun world-terminal-runtime-notify (runtime)
  "Wake RUNTIME's existing listener after a host deadline changes."
  (and (image-daemon:daemon-runtime-live-p runtime)
       (or (eq (image-daemon:daemon-runtime-server-thread runtime) (current-thread))
           (equal (world-terminal-call
                   (image-daemon:daemon-runtime-port runtime)
                   (image-daemon:daemon-runtime-token runtime) ':runtime-notify)
                  '(:runtime-notified)))))
