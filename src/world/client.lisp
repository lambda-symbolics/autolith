(in-package #:autolith)

;;;; -- World Client --

(-> world-client--open-call (t list (option function)) list)
(defun world-client--open-call (connection fields progress-function)
  "Call :OPEN. If PROGRESS-FUNCTION is supplied, pass it the step and description
of each progress event for this operation."
  (unless progress-function
    (return-from world-client--open-call (world-mux-call connection ':open :fields fields)))
  (let* ((lock      (make-lock "Autolith open progress"))
         (operation nil)
         (route     (world-mux-subscribe
                     connection :topics '(:open-progress)
                                :event-function
                                (lambda (event)
                                  (let* ((message (rest event))
                                         (data    (getf message :data)))
                                    (when (with-lock-held (lock)
                                            (and operation (equal operation (getf message :operation-id))))
                                      (funcall progress-function (getf data :step) (getf data :description))))))))
    (unwind-protect
         (let ((ticket (with-lock-held (lock)
                         (let ((ticket (world-mux-begin-call connection ':open :fields fields)))
                           (setf operation (world-mux-ticket-operation-id ticket))
                           ticket))))
           (world-mux-await-call connection ticket))
      (world-mux-unsubscribe route))))

(-> world-client-open
    (t &key (:directory (or null string pathname)) (:channel (option string))
            (:permission-mode keyword)
            (:launch list) (:new-p boolean) (:mcp-servers list) (:switch-p boolean)
            (:inbox-p boolean) (:latest-p boolean) (:progress-function (option function)))
    (values string boolean string))
(defun world-client-open
    (connection &key directory channel (permission-mode ':ask)
                     launch new-p mcp-servers switch-p inbox-p latest-p progress-function)
  "Open a channel on CONNECTION. Return the channel ID, whether it started and the incarnation."
  (let* ((fields      (append (when channel (list :channel channel))
                              (when directory (list :directory (namestring directory)))
                              (when launch (list :launch launch))
                              (when mcp-servers (list :mcp-servers mcp-servers))
                              (list :permission-mode permission-mode
                                    :new-p           new-p
                                    :switch-p        switch-p
                                    :inbox-p         inbox-p
                                    :latest-p        latest-p)))
         (result      (world-client--open-call connection fields progress-function))
         (channel-id  (getf result :channel-id))
         (incarnation (getf result :incarnation)))
    (unless (and (non-empty-string-p channel-id) (non-empty-string-p incarnation))
      (error 'world-terminal-error :operation ':open
             :message                         "The server returned an invalid channel identity."))
    (values channel-id (not (null (getf result :started-p))) incarnation)))



;;;; -- Tell --

(defclass tell-channel-subscription (channel-subscription)
  ()
  (:documentation "A client that submits one input and approves the channel deletions of that input."))

(defmethod channel-subscription-present-event ((subscription tell-channel-subscription) event)
  "Answer a channel deletion confirmation with the removal if the submission of SUBSCRIPTION opened it."
  (let* ((fields (rest event))
         (data   (getf fields :data)))
    (when (and (eq (getf fields :topic) ':interaction-opened)
               (eq (getf (getf data :content) :kind) ':channel-deletion)
               (equal (getf fields :operation-id) (channel-subscription-operation-id subscription)))
      (channel-subscription-call subscription ':answer-interaction
                                 :interaction-id (getf data :id)
                                 :revision       (getf data :revision)
                                 :action         ':choose
                                 :value          "remove")))
  nil)

(-> world-client-tell (t string string) string)
(defun world-client-tell (connection designator text)
  "Submit TEXT to the channel named by DESIGNATOR and return the channel ID.
Lisp input is awaited until it has run. Other input is only admitted."
  (let* ((opened       (world-mux-call connection ':open :fields (list :channel designator)))
         (channel      (getf opened :channel-id))
         (subscription (make-instance 'tell-channel-subscription
                                      :connection connection
                                      :identifier channel
                                      :topics     '(:work-finished :interaction-opened
                                                    :interaction-updated :interaction-settled)
                                      :fields     (list :incarnation (getf opened :incarnation) :approves-p t))))
    (unwind-protect
         (progn
           (channel-subscription-attach subscription)
           (if (input-lisp-p text)
               (channel-subscription-await-submission subscription text)
               (channel-subscription-submit subscription text :steer-p t)))
      (channel-subscription-close subscription))
    channel))
