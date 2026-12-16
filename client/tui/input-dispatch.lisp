(in-package #:autolith)

;;;; -- Input Dispatch --

;;; Keys are read where the terminal is and the work runs where the agent
;;; is. A terminal UI edits its own composer; what an edit asks of the
;;; session, such as submitting the draft or cancelling the turn, goes to an
;;; input port. A direct session's port is its input controller. A terminal
;;; client's port sends the action to its channel.

(defgeneric input-port-turn-active-p (port)
  (:documentation "Return true while the session behind PORT runs a work item."))

(defgeneric input-port-follow-up-editing-p (port)
  (:documentation "Return true while a queued follow-up of PORT's session sits in the composer for editing."))

(defgeneric input-port-apply (port action &optional payload)
  (:documentation "Have the session behind PORT act on input ACTION and return true when it took it.

ACTION is one of
  :SUBMIT and :QUEUE, with the draft as PAYLOAD,
  :COMMAND, with command text as PAYLOAD, and :DETACH,
  :ESCAPE, which cancels a running turn and is refused when none runs,
  :EDIT-QUEUE, :CYCLE-QUEUE with the current draft, and :CLEARED,
  which move a queued follow-up between the queue and the composer,
  and :END-OF-INPUT, which ends the session."))

(defgeneric input-port-complete-type (port text)
  (:documentation "Return the type of TEXT and whether it is complete as two values."))

(defmethod input-port-complete-type ((port t) text)
  "Use the local Lisp reader to classify the input of a direct terminal."
  (let ((async-p (input-async-lisp-p text)))
    (if (or async-p (input-lisp-p text))
        (values ':lisp
                (not (application-lisp-input-incomplete-p
                      (if async-p (subseq text (input-async-lisp-prefix-length text)) text))))
        (values ':message t))))

(-> terminal-ui-defer-lisp-submission-p (terminal-ui (or string user-message-input) &optional t) boolean)
(defun terminal-ui-defer-lisp-submission-p (ui input &optional port)
  "Return true if submission is deferred. Show a refusal and restore INPUT if
it contains both Lisp and image attachments. Otherwise add a newline to incomplete Lisp."
  (let ((text (user-message-input-text input)))
    (multiple-value-bind (type complete-p) (input-port-complete-type port text)
      (when (eq type ':lisp)
        (cond
          ((user-message-input-image-pathnames input)
           (terminal-ui-append-finalized
            ui (list ':lisp-input-refusal (make-identifier))
            (terminal-failure-line "Lisp input cannot include image attachments."))
           (terminal-ui-set-input ui input)
           t)
          ((not complete-p)
           (terminal-ui-set-input ui (application-lisp-input-with-text
                                      input (concatenate 'string text (string #\Newline))))
           t)
          (t
           nil))))))

(defgeneric terminal-ui-dispatch-event (ui port event)
  (:documentation "Apply terminal EVENT to UI, with PORT for session input.

Extensions may specialize on their action keywords in the terminal process."))

(defmethod terminal-ui-dispatch-event ((ui terminal-ui) port event)
  "Edit the composer and pass requests for session work to PORT."
  (cond
    ((null event)
     nil)
    ((member event '(:detach :interrupt))
     (input-port-apply port ':detach))
    ((terminal-ui-boot-divert-event ui event)
     nil)
    ((channel-command-text event)
     (input-port-apply port ':command (channel-command-text event)))
    ((eq event ':stream-end)
     (input-port-apply port ':end-of-input))
    ((and (eq event ':escape) (terminal-ui-completion-menu-present-p ui))
     (terminal-ui-process-event ui event :queue-editing-p (input-port-follow-up-editing-p port)))
    ((and (eq event ':escape) (input-port-apply port ':escape))
     nil)
    (t
     (multiple-value-bind (action payload)
         (terminal-ui-process-event ui event
                                    :queue-completion-p (input-port-turn-active-p port)
                                    :queue-editing-p    (input-port-follow-up-editing-p port))
       (case action
         ((:cleared :edit-queue :end-of-input)
          (input-port-apply port action))
         ((:submit :queue)
          (handler-case
              (unless (or (terminal-ui-defer-lisp-submission-p ui payload port)
                          (input-port-apply port action payload))
                (terminal-ui-set-input ui payload))
            ((or autolith-error world-protocol-error) (condition)
              (terminal-ui-set-input ui payload)
              (terminal-ui-set-notice ui (autolith-error-message condition) :duration-seconds 4))))
         (:cycle-queue
          (input-port-apply port action payload))))))
  nil)
