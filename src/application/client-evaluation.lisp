(in-package #:autolith)

;;;; -- Client Evaluation --

(defclass client-evaluation ()
  ((identifier
    :initform      (make-identifier)
    :reader        client-evaluation-identifier
    :documentation "Opaque single-use answer identity.")
   (route
    :initarg       :route
    :reader        client-evaluation-route
    :documentation "The sole route authorized to answer.")
   (operation-id
    :initarg       :operation-id
    :reader        client-evaluation-operation-id
    :documentation "Operation waiting for the result, if known.")
   (turn-token
    :initarg       :turn-token
    :initform      nil
    :reader        client-evaluation-turn-token
    :documentation "The activation that requested this evaluation, if any.")
   (condition-variable
    :initform      (make-condition-variable :name "Autolith client evaluation")
    :reader        client-evaluation-condition-variable
    :documentation "Signaled on answer, cancellation or route retirement.")
   (answer
    :initform      nil
    :accessor      client-evaluation-answer
    :documentation "A successful or failed evaluator reply, for the waiter alone.")
   (reason
    :initform      nil
    :accessor      client-evaluation-reason
    :documentation "Why the request was abandoned instead of answered."))
  (:documentation "One pending invocation in the client image for a native route."))

(-> client-evaluation-sections-p (t) boolean)
(defun client-evaluation-sections-p (sections)
  "Check the two bounded text sections in a successful client reply."
  (and (typep sections '(cons (eql :output) (cons string (cons (eql :values) (cons string null)))))
       (<= (length (second sections)) *evaluation-section-character-limit*)
       (<= (length (fourth sections)) *evaluation-section-character-limit*)))

(-> client-evaluation-reply-p (t) boolean)
(defun client-evaluation-reply-p (packet)
  "Return true when PACKET is a terminal client's answer to an evaluation.

The answer carries text and may include separately bounded evaluation sections."
  (values (record-check packet
                        :tag            ':evaluated
                        :keyword-keys-p t
                        :fields         (list (list :indicator ':evaluation :required t
                                                    :validate  #'non-empty-string-p)
                                              (list :indicator ':succeeded-p :required t
                                                    :validate (lambda (value) (typep value 'boolean)))
                                              (list :indicator ':text :required t
                                                    :validate #'stringp)
                                              (list :indicator ':sections
                                                     :validate #'client-evaluation-sections-p)))))

(-> client-evaluation-request-p (t) boolean)
(defun client-evaluation-request-p (packet)
  "Return true for an identified evaluation envelope with well-formed sources and restart fields."
  (values (record-check packet
                        :tag            ':evaluation
                        :keyword-keys-p t
                        :fields         (list (list :indicator ':id :required t :validate #'non-empty-string-p)
                                              (list :indicator ':forms :required t
                                                    :validate (lambda (sources)
                                                                (and (consp sources) (proper-list-p sources)
                                                                     (every #'stringp sources))))
                                              (list :indicator ':restart :validate #'stringp)
                                              (list :indicator ':restart-value :validate #'stringp)))))


;;;; -- Server Requests --

(-> client-evaluation--fail (keyword string) nil)
(defun client-evaluation--fail (code message)
  "Signal CLIENT-EVALUATION-ERROR with CODE and MESSAGE."
  (error 'client-evaluation-error :code code :message message))

(-> client-evaluation--publish-locked (client-hub t keyword &key (:data list) (:operation-id t)) boolean)
(defun client-evaluation--publish-locked (hub route topic &key data operation-id)
  "Send a private evaluation event to ROUTE without adding a replay row."
  (not (null (world-mux-route-publish route topic :cursor       (incf (client-hub-cursor hub))
                                                  :data         data
                                                  :operation-id operation-id))))

(-> client-evaluation--cancel-locked
    (client-hub &key (:route t) (:operation-id (option string)) (:turn-token (option string))
                     (:reason keyword) (:notify-p boolean))
    boolean)
(defun client-evaluation--cancel-locked (hub &key route operation-id turn-token reason notify-p)
  "Wake callers awaiting matching evaluations so they can fail with REASON.
When NOTIFY-P is true, send a cancellation event to the evaluator for each cancelled request."
  (let ((cancelled-p nil))
    (dolist (evaluation (client-hub-evaluations hub))
      (when (and (or (null route) (eq route (client-evaluation-route evaluation)))
                 (or (null operation-id) (equal operation-id (client-evaluation-operation-id evaluation)))
                 (or (null turn-token) (equal turn-token (client-evaluation-turn-token evaluation)))
                 (null (client-evaluation-answer evaluation))
                 (null (client-evaluation-reason evaluation)))
        (setf cancelled-p t
              (client-evaluation-reason evaluation) reason)
        (condition-notify (client-evaluation-condition-variable evaluation))
        (when notify-p
          (client-evaluation--publish-locked
           hub (client-evaluation-route evaluation) ':evaluation-cancelled
           :data         (list :id (client-evaluation-identifier evaluation))
           :operation-id (client-evaluation-operation-id evaluation)))))
    cancelled-p))

(-> application-client-cancel-evaluations
    (application &key (:operation-id (option string)) (:reason keyword)) boolean)
(defun application-client-cancel-evaluations (application &key operation-id (reason ':cancelled))
  "Cancel client evaluation on the channel without waiting for the evaluator."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (client-evaluation--cancel-locked hub :operation-id operation-id
                                           :reason        reason
                                           :notify-p      t))))

(-> client-evaluation--route-locked (client-hub (option string)) t)
(defun client-evaluation--route-locked (hub owner)
  "Select the initiating route for owned work, or the newest evaluator for unowned work."
  (find-if (lambda (route)
             (and (world-mux-route-evaluates-p route)
                  (not (world-mux-route-watches-p route))
                  (member ':evaluation (world-mux-route-topics route))
                  (cond
                    (*application-client-route*
                     (eq route *application-client-route*))
                    (t
                     (null owner)))))
           (client-hub-routes hub)))

(-> application-evaluate-on-client
    (application list &key (:restart-name (option string)) (:restart-value-source (option string))
                           (:turn-token (option string)))
    (values string list))
(defun application-evaluate-on-client (application sources &key restart-name restart-value-source turn-token)
  "Evaluate SOURCES in an admitted client image and return the rendered result and sections.
When TURN-TOKEN is supplied, admit the request only for that running activation."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (when turn-token
        (multiple-value-bind (state token)
            (application-input-controller-turn-observation (application-input-controller application))
          (unless (and (eq state ':running) (equal token turn-token))
            (client-evaluation--fail ':cancelled "The requesting turn is no longer running."))))
      (let* ((route      (or (client-evaluation--route-locked hub *application-interaction-owner*)
                             (client-evaluation--fail
                               ':no-client
                               "No eligible client is available for Lisp evaluation. In self.eval, pass \"target\": \"server\".")))
             (evaluation (make-instance 'client-evaluation :route        route
                                                           :operation-id *application-interaction-operation-id*
                                                           :turn-token   turn-token)))
        (when (find route (client-hub-evaluations hub) :key #'client-evaluation-route)
          (client-evaluation--fail ':busy "The route already has a pending evaluation."))
        (push evaluation (client-hub-evaluations hub))
        (unwind-protect
             (progn
               (unless (client-evaluation--publish-locked
                        hub route ':evaluation
                        :data         (append (list :id (client-evaluation-identifier evaluation) :forms sources)
                                              (when restart-name (list :restart restart-name))
                                              (when restart-value-source (list :restart-value restart-value-source)))
                        :operation-id (client-evaluation-operation-id evaluation))
                 (client-evaluation--fail ':client-left "The evaluator route is unavailable."))
               ;; Release the hub lock while waiting so the evaluator can answer.
               (destructuring-bind (succeeded-p text &optional sections)
                   (client-evaluation--await-locked hub evaluation)
                 (if succeeded-p
                     (values text sections)
                     (client-evaluation--fail ':failed text))))
          (unless (or (client-evaluation-answer evaluation) (client-evaluation-reason evaluation))
            (client-evaluation--publish-locked
             hub route ':evaluation-cancelled :data (list :id (client-evaluation-identifier evaluation))))
          (setf (client-hub-evaluations hub) (remove evaluation (client-hub-evaluations hub))))))))

(-> client-evaluation--await-locked (client-hub client-evaluation) list)
(defun client-evaluation--await-locked (hub evaluation)
  "Return the answer to EVALUATION or signal cancellation or route loss."
  (loop
    (when-let ((answer (client-evaluation-answer evaluation)))
      (return answer))
    (when-let ((reason (client-evaluation-reason evaluation)))
      (if (eq reason ':cancelled)
          (client-evaluation--fail ':cancelled "The client evaluation was cancelled.")
          (client-evaluation--fail ':client-left "The evaluator route closed before answering.")))
    (condition-wait (client-evaluation-condition-variable evaluation) (client-hub-lock hub))))

(-> application-answer-evaluation
    (application t &key (:route t) (:succeeded-p t) (:text t) (:sections t)) boolean)
(defun application-answer-evaluation
    (application identifier &key route (succeeded-p nil supplied-p) text sections)
  "Accept one well-formed answer from the exact route that received IDENTIFIER."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let ((evaluation (and route (non-empty-string-p identifier) supplied-p
                             (typep succeeded-p 'boolean) (stringp text)
                             (or (null sections) (and succeeded-p (client-evaluation-sections-p sections)))
                             (find identifier (client-hub-evaluations hub)
                                   :key #'client-evaluation-identifier :test #'equal))))
        (when (and evaluation
                   (eq route (client-evaluation-route evaluation))
                   (null (client-evaluation-answer evaluation))
                   (null (client-evaluation-reason evaluation)))
          (setf (client-evaluation-answer evaluation)
                (list succeeded-p (bounded-string text :limit *self-evaluation-character-limit*) sections))
          (condition-notify (client-evaluation-condition-variable evaluation))
          t)))))


;;;; -- Evaluating in a Client --

(-> client-evaluate-request (t) list)
(defun client-evaluate-request (request)
  "Evaluate the forms of the (:evaluation ...) REQUEST in this image and return its answer's fields.

Include the request identifier, status, text, and bounded sections on success."
  (unless (client-evaluation-request-p request)
    (error 'client-evaluation-error :code ':invalid-request
           :message                       "An evaluation requires an identifier, forms as strings, and valid optional restart fields."))
  (let ((arguments (rest request)))
    (multiple-value-bind (succeeded-p text sections)
        (handler-case
            (multiple-value-bind (text sections)
                (self-evaluate-sources (getf arguments :forms)
                                       :restart-name         (getf arguments :restart)
                                       :restart-value-source (getf arguments :restart-value))
              (values t text sections))
          (error (condition)
            (let ((stream (bounded-output-stream-create *self-evaluation-character-limit*)))
              (princ condition stream)
              (values nil (bounded-output-stream-text stream) nil))))
      (list* :evaluation (getf arguments :id) :succeeded-p succeeded-p
             :text (bounded-string text :limit *self-evaluation-character-limit*)
             (when sections (list :sections sections))))))

(defclass client-evaluator ()
  ((work :initform nil :accessor client-evaluator-work
         :documentation "This owner's current work token, or NIL after abandonment.")
   (closed-p :initform nil :accessor client-evaluator-closed-p :type boolean
             :documentation "Whether this attachment stopped accepting evaluation work and replies.")
   (delivery :initarg :delivery :initform nil :accessor client-evaluator-delivery
             :type          (option function)
             :documentation "The bounded transport callback a finished answer is handed to, or NIL without one."))
  (:documentation "Attachment-owned evaluation delivery, independent of an uncooperative worker."))

(defclass client-evaluator-work ()
  ((identifier :initarg :identifier :accessor client-evaluator-work-identifier :type string
               :documentation "The identifier of the latest request admitted on this token.")
   (handoff :initform nil :accessor client-evaluator-work-handoff :type (or list (eql :publishing))
            :documentation "NIL during evaluation, :PUBLISHING while answering, or the one successor request.")
   (owner :initarg :owner :accessor client-evaluator-work-owner :type (option client-evaluator)
          :documentation "The severable delivery owner; NIL means discard any late result."))
  (:documentation "A small token for the one evaluation admitted in this client image."))

(defvar *client-evaluator-lock* (make-lock "Autolith client evaluation admission")
  "Guard shared admission and owner state, never user code or transport writes.")

(defvar *client-evaluator-active* nil
  "The admitted work token, held until its worker really exits, including abandoned work.")

(-> client-evaluator-close (client-evaluator) null)
(defun client-evaluator-close (evaluator)
  "Abandon EVALUATOR without waiting for Lisp code; sever its work and delivery references."
  (with-lock-held (*client-evaluator-lock*)
    (when-let ((work (client-evaluator-work evaluator)))
      (setf (client-evaluator-work-handoff work) nil
            (client-evaluator-work-owner work) nil))
    (setf (client-evaluator-work evaluator) nil
          (client-evaluator-delivery evaluator) nil
          (client-evaluator-closed-p evaluator) t))
  nil)

(-> client-evaluator-cancel (client-evaluator t) null)
(defun client-evaluator-cancel (evaluator identifier)
  "Discard IDENTIFIER's reply and abandon its work without releasing occupied image capacity."
  (with-lock-held (*client-evaluator-lock*)
    (let ((work (client-evaluator-work evaluator)))
      (when (and (stringp identifier) work
                 (equal identifier (client-evaluator-work-identifier work)))
        (setf (client-evaluator-work-owner work) nil
              (client-evaluator-work-handoff work) nil
              (client-evaluator-work evaluator) nil))))
  nil)

(-> client-evaluator--deliver (client-evaluator list &optional (option client-evaluator-work)) null)
(defun client-evaluator--deliver (evaluator packet &optional work)
  "Hand a bounded PACKET to EVALUATOR's delivery callback outside the admission lock.

A closed owner, one without a callback, and one that WORK no longer belongs to get nothing."
  (when-let ((delivery (with-lock-held (*client-evaluator-lock*)
                         (when (and (not (client-evaluator-closed-p evaluator))
                                    (or (null work) (eq evaluator (client-evaluator-work-owner work))))
                           (when work
                             (setf (client-evaluator-work-handoff work) ':publishing))
                           (client-evaluator-delivery evaluator)))))
    (handler-case (funcall delivery packet)
      (error ()
        (client-evaluator-close evaluator))))
  nil)

(-> client-evaluator--finish (client-evaluator-work boolean) list)
(defun client-evaluator--finish (work delivered-p)
  "Claim WORK's single successor or release admission, atomically with respect to new requests."
  (with-lock-held (*client-evaluator-lock*)
    (let ((next  (shiftf (client-evaluator-work-handoff work) nil))
          (owner (client-evaluator-work-owner work)))
      (cond
        ((and delivered-p owner (consp next))
         next)
        (t
         (when owner
           (setf (client-evaluator-work owner) nil
                 (client-evaluator-work-owner work) nil))
         (setf *client-evaluator-active* nil))))))

(-> client-evaluator--run (client-evaluator-work t) null)
(defun client-evaluator--run (work request)
  "Evaluate and deliver serially; an abandoned form holds no delivery owner."
  (loop while request
        do (let ((delivered-p nil))
             (unwind-protect
                  (let* ((packet (cons :evaluated (client-evaluate-request request)))
                         (owner  (with-lock-held (*client-evaluator-lock*)
                                   (client-evaluator-work-owner work))))
                    (when owner
                      (client-evaluator--deliver owner packet work)
                      (setf delivered-p t)))
               (setf request (client-evaluator--finish work delivered-p)))))
  nil)

(-> client-evaluator--launch (client-evaluator-work t) null)
(defun client-evaluator--launch (work request)
  "Start a worker from a scope that cannot capture its attachment owner."
  (make-thread (lambda () (client-evaluator--run work request))
               :name "Autolith client evaluation")
  nil)

(-> client-evaluator-start (client-evaluator t) keyword)
(defun client-evaluator-start (evaluator request)
  "Admit one shared image worker or answer busy; a hung abandoned worker keeps its slot."
  (unless (client-evaluation-request-p request)
    (return-from client-evaluator-start ':invalid))
  (let ((work   nil)
        (status nil))
    (with-lock-held (*client-evaluator-lock*)
      (setf status
            (cond
              ((client-evaluator-closed-p evaluator)
               ':closed)
              ((and (client-evaluator-work evaluator)
                    (eq (client-evaluator-work-handoff (client-evaluator-work evaluator)) ':publishing))
               ;; The peer can see the reply before the writer returns. Let the same worker
               ;; take its next request after delivery, without starting a second writer.
               (setf (client-evaluator-work-handoff (client-evaluator-work evaluator)) request
                     (client-evaluator-work-identifier (client-evaluator-work evaluator)) (getf (rest request) :id))
               ':accepted)
              (*client-evaluator-active*
               ':busy)
              (t
               (setf work (make-instance 'client-evaluator-work
                                         :identifier (getf (rest request) :id) :owner evaluator)
                     *client-evaluator-active* work
                     (client-evaluator-work evaluator) work)
               ':accepted))))
    (cond
      (work
       (handler-case (client-evaluator--launch work request)
         (error (condition)
           (client-evaluator-cancel evaluator (client-evaluator-work-identifier work))
           (with-lock-held (*client-evaluator-lock*)
             (when (eq work *client-evaluator-active*) (setf *client-evaluator-active* nil)))
           (error condition))))
      ((eq status ':busy)
       (client-evaluator--deliver
        evaluator (list :evaluated :evaluation (getf (rest request) :id) :succeeded-p nil
                        :text "Client evaluation is busy; abandoned work retains capacity until it exits."))))
    status))
