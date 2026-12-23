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
