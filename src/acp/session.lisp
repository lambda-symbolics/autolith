(in-package #:autolith)

;;;; -- ACP Sessions as Channel Clients --

;;; An ACP session is a structured client of one channel in the world server.
;;; The channel runs the agent, its tools, its jobs and its approvals; the
;;; session turns the channel's events into ACP updates for the editor and
;;; the editor's requests into the channel's commands.

(defparameter *acp-session-maximum-count* 32
  "Maximum live editor sessions in one ACP process.")

(defclass acp-service (agentcomms:acp-agent)
  ((connection :initarg :connection :reader acp-service-connection
               :documentation "The world connection for all sessions of this editor.")
   (permission-mode
    :initarg       :permission-mode
    :initform      ':ask
    :reader        acp-service-permission-mode
    :type          (member :ask :auto :sandboxed :full-access)
    :documentation "The permission mode a session asks for when it opens its channel.")
   (sessions
    :initform      (make-hash-table :test #'equal)
    :reader        acp-service-sessions
    :documentation "Live sessions keyed by channel identifier.")
   (lock
    :initform      (make-lock "Autolith ACP service")
    :reader        acp-service-lock
    :documentation "The lock protecting session admission.")
   (open-lock
    :initform      (make-lock "Autolith ACP session setup")
    :reader        acp-service-open-lock
    :documentation "Serializes setup through the protocol library's registration.")
   (closed-p
    :initform      nil
    :accessor      acp-service-closed-p
    :type          boolean
    :documentation "Whether disconnect has stopped further session admission."))
  (:documentation "An ACP endpoint whose sessions are channels of the world server."))

(defclass acp-session (channel-subscription)
  ((service :initarg :service :reader acp-session-service :type acp-service
            :documentation "The endpoint owning this session.")
   (cancellation :initform nil :accessor acp-session-cancellation :type list
                 :documentation "The identity of the last prompt targeted for cancellation and the associated ticket.")
   (mode :initarg :mode :initform ':ask :accessor acp-session-mode
         :documentation "The channel's permission mode as last reported.")
   (modes :initform nil :accessor acp-session-modes :type list
          :documentation "The permission modes advertised by the channel.")
   (plan :initform nil :accessor acp-session-plan :type list
         :documentation "The last plan sent to the editor.")
   (streams :initform (make-hash-table :test #'equal) :reader acp-session-streams
            :documentation "The active transcript streams and their presented offsets.")
   (record-cursor :initform nil :accessor acp-session-record-cursor
                  :documentation "The last durable transcript record presented to the editor.")
   (record-sequence :initform 0 :accessor acp-session-record-sequence :type (integer 0)
                    :documentation "The latest durable sequence already covered by presentation.")
   (source-progress :initform nil :accessor acp-session-source-progress :type list
                    :documentation "The semantic cursor, content revision and delivered offset of an incomplete source.")
   (load-cut :initform nil :accessor acp-session-load-cut :type list
             :documentation "The captured cut whose streams have not yet been presented.")
   (loaded-p :initarg :loaded-p :initform nil :reader acp-session-loaded-p :type boolean
             :documentation "Whether this editor asked for full durable history.")
   (update-lock :initform (make-lock "Autolith ACP updates") :reader acp-session-update-lock
                :documentation "The lock used for appending and flushing editor updates.")
   (update-buffer :initform nil :accessor acp-session-update-buffer
                  :documentation "The ordered buffer for visible thought fragments.")
   (tool-call :initform nil :accessor acp-session-tool-call :type (option string)
              :documentation "The active tool call, if one is visible.")
   (approvals :initform (make-hash-table :test #'equal) :reader acp-session-approvals
              :documentation "The interaction revisions offered to the editor.")
   (turn-sequence :initform 0 :accessor acp-session-turn-sequence :type (integer 0)
                  :documentation "The latest ACP turn epoch.")
   (turn-epochs :initform (make-hash-table :test #'equal) :reader acp-session-turn-epochs
                :documentation "The ACP epoch of each active operation.")
   (extension-lock :initform      (make-lock "Autolith ACP extension events")
                   :reader        acp-session-extension-lock
                   :documentation "Orders extension sequence allocation and wire notification writes.")
   (extension-sequence :initform 0 :accessor acp-session-extension-sequence :type integer
                       :documentation "The last extension notification sequence."))
  (:documentation "One editor session following one channel of the world server."))


;;;; -- Lookup --

(-> acp-service--session (acp-service string) acp-session)
(defun acp-service--session (service identifier)
  "Return the live session IDENTIFIER, or signal Invalid Params."
  (with-lock-held ((acp-service-lock service))
    (when (acp-service-closed-p service)
      (error 'agentcomms:acp-connection-closed))
    (or (gethash identifier (acp-service-sessions service))
        (agentcomms:acp-invalid-params "Unknown session ~A." identifier))))

(defmethod channel-subscription-fields :around ((session acp-session))
  "Request source-bearing settlement if the server advertises support."
  (let ((connection (channel-subscription-connection session)))
    (if (and connection (subsetp '(:transcript-sources :transcript-source-events)
                                 (getf (world-mux-connection-hello connection) :capabilities)))
        (list* :sources-p t (call-next-method))
        (call-next-method))))

(defmethod channel-subscription-call :around ((session acp-session) method &rest fields)
  "Request negotiated transcript sources and translate interrupted ACP requests."
  (handler-case
      (let ((connection (channel-subscription-connection session)))
        (if (and (eq method ':history) connection
                 (member ':transcript-sources (getf (world-mux-connection-hello connection) :capabilities)))
            (apply #'call-next-method session method :sources-p t fields)
            (call-next-method)))
    (world-mux-interrupted (condition)
      (acp-mux-interrupted condition))
    (channel-subscription-unavailable (condition)
      (error 'agentcomms:acp-state-error :message (autolith-error-message condition)))))

(-> acp-mux-interrupted (world-mux-interrupted) nil)
(defun acp-mux-interrupted (condition)
  "Signal the ACP error for an interrupted world request."
  (error 'acp-request-interrupted
         :message (autolith-error-message condition)
         :data    (agentcomms:json-object
                   "outcome" "interrupted"
                   "executionOutcome" (if (world-mux-interrupted-possibly-executed-p condition)
                                          "unknown" "not-executed")
                   "requestId" (world-mux-interrupted-identifier condition)
                   "command" (string-downcase (symbol-name (world-mux-interrupted-method condition)))
                   "reconnectId" (world-mux-interrupted-reconnect-id condition))))

(-> acp-session-await-invocation (acp-session list) list)
(defun acp-session-await-invocation (session fields)
  "Await the presented completion of a native invocation."
  (handler-case (channel-subscription-await-operation session ':invoke :fields fields)
    (world-mux-interrupted (condition)
      (acp-mux-interrupted condition))
    (channel-subscription-unavailable (condition)
      (error 'agentcomms:acp-state-error :message (autolith-error-message condition)))))

(-> acp-session-begin-cancel (acp-session &key (:closing-p boolean)) (option world-mux-ticket))
(defun acp-session-begin-cancel (session &key closing-p)
  "Enqueue cancellation of the exact outstanding prompt and return the cancellation ticket.

If CLOSING-P, stop further admissions first. Ignore refusal or loss of the route."
  (with-lock-held ((channel-subscription-lock session))
    (unless (channel-subscription-closed-p session)
      (when closing-p (setf (channel-subscription-closing-p session) t))
      (let* ((target       (channel-subscription-operation-id session))
             (cell         (gethash target (channel-subscription-settlements session)))
             (cancellation (acp-session-cancellation session)))
        (when (and cell (not (first cell)))
          (if (equal (first cancellation) target)
              (second cancellation)
              (handler-case
                  (let ((ticket (world-mux-begin-call (channel-subscription-connection session) ':cancel
                                                       :channel-id          (channel-subscription-identifier session)
                                                       :route               (channel-subscription-route session)
                                                       :fields              (list :target-operation-id target)
                                                       :wait-for-recovery-p nil)))
                    (setf (acp-session-cancellation session) (list target ticket))
                    ticket)
                ((or world-mux-request-error world-mux-interrupted) () nil))))))))

(-> acp-session-await-cancel (acp-session world-mux-ticket) null)
(defun acp-session-await-cancel (session ticket)
  "Await the native acknowledgment of TICKET, not prompt settlement."
  (handler-case (world-mux-await-call (channel-subscription-connection session) ticket)
    ((or world-mux-request-error world-mux-interrupted) () nil))
  nil)

(-> acp-session-close (acp-session) null)
(defun acp-session-close (session)
  "Try to cancel the editor prompt before leaving the channel."
  (unwind-protect
       (when-let ((ticket (acp-session-begin-cancel session :closing-p t)))
         (acp-session-await-cancel session ticket))
    (channel-subscription-close session)))

(define-condition acp-operation-busy (agentcomms:acp-method-error)
  ()
  (:default-initargs :code -32603 :message "Another primary operation is active.")
  (:documentation "The channel works on something that does not admit this operation now."))

(define-condition acp-request-interrupted (agentcomms:acp-state-error agentcomms:acp-method-error)
  ()
  (:default-initargs :code -32603)
  (:documentation "A channel request lost its reply; DATA identifies its unknown execution outcome."))
