(in-package #:autolith)

;;;; -- World Client --

(-> world-client-sidebar (t) (values t t))
(defun world-client-sidebar (connection)
  "Start a sidebar and subscribe to world changes. Return the sidebar and the subscription route."
  (let ((panel (world-sidebar-create
                (lambda (method fields) (world-mux-call connection method :fields fields))))
        (route nil))
    ;; Wait for the first screen layout before requesting catalogue pages.
    (screen-panel-set-visible panel nil)
    (world-sidebar-start panel)
    (unwind-protect
         (progn
           (setf route
                 (world-mux-subscribe
                  connection :topics           '(:world-changed)
                             :prepare-function (lambda (cut)
                                                 (unless (eq (getf cut :status) ':resumed)
                                                   (world-sidebar-invalidate panel nil)))
                             :event-function   (lambda (event)
                                                 (world-sidebar-invalidate panel (getf (getf (rest event) :data) :domains)))
                             :close-function   (lambda (reason)
                                                 (declare (ignore reason))
                                                 (world-sidebar-disconnected panel))))
           (values panel route))
      (unless route (world-sidebar-stop panel)))))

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
            (:permission-mode keyword) (:pick-channel-p boolean)
            (:launch list) (:new-p boolean) (:mcp-servers list) (:switch-p boolean)
            (:inbox-p boolean) (:latest-p boolean) (:progress-function (option function)))
    (values string boolean string))
(defun world-client-open
    (connection &key directory channel (permission-mode ':ask)
                     pick-channel-p launch new-p mcp-servers switch-p inbox-p latest-p progress-function)
  "Open a channel on CONNECTION. Return the channel ID, whether it started and the incarnation."
  (let* ((fields      (append (when channel (list :channel channel))
                              (when directory (list :directory (namestring directory)))
                              (when launch (list :launch launch))
                              (when mcp-servers (list :mcp-servers mcp-servers))
                              (list :permission-mode permission-mode
                                    :pick-channel-p  pick-channel-p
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


;;;; -- Scripted Input --

;;; A start whose standard input is not a terminal reads its input from it:
;;; each line is one submission, and a line opening a Lisp form continues
;;; until the form closes. The channel runs each submission to its end before
;;; the next, and the transcript goes to standard output as plain text.

(defclass script-channel-subscription (channel-subscription)
  ((output
    :initarg       :output
    :reader        script-channel-subscription-output
    :type          stream
    :documentation "The destination of the plain transcript.")
   (output-lock
    :initform      (make-lock "Autolith script output")
    :reader        script-channel-subscription-output-lock
    :documentation "The lock used to serialize transcript output and input echoes.")
   (streamed-records
    :initform      (make-hash-table :test #'equal)
    :reader        script-channel-subscription-streamed-records
    :documentation "The last printed character offset of each open stream."))
  (:documentation "A client that prints live transcript records and waits for submissions."))

(-> world-client--next-submission (channel-subscription stream) (option string))
(defun world-client--next-submission (subscription stream)
  "Read a nonblank submission from STREAM. Read more lines while the text is incomplete Lisp."
  (loop for line = (read-line stream nil nil)
        while line
        unless (zerop (length (string-trim '(#\Space #\Tab #\Return) line)))
          do (let ((text (string-right-trim '(#\Return) line)))
                 (loop until (nth-value 1 (input-port-complete-type subscription text))
                     do (let ((next (read-line stream nil nil)))
                          (unless next (return))
                          (setf text (format nil "~A~%~A" text (string-right-trim '(#\Return) next)))))
               (return text))))

(-> world-client--script-stream-p (list) boolean)
(defun world-client--script-stream-p (record)
  "Return true if RECORD contains provisional assistant text."
  (and (eq (getf record :kind) ':message)
       (eq (getf (getf record :data) :role) ':assistant)
       (not (null (getf (getf record :data) :active-p)))))

(defmethod channel-subscription-prepare-attachment ((subscription script-channel-subscription) cut &key replay-p)
  "Seed the offsets of preexisting assistant streams without printing them."
  (declare (ignore replay-p))
  (unless (eq (getf cut :status) ':resumed)
    (with-lock-held ((script-channel-subscription-output-lock subscription))
      (let ((offsets (script-channel-subscription-streamed-records subscription)))
        (clrhash offsets)
        (dolist (record (getf (getf cut :snapshot) :streams))
          (when (world-client--script-stream-p record)
            (setf (gethash (getf record :id) offsets) (getf (getf record :data) :end)))))))
  nil)

(-> world-client--script-record (script-channel-subscription list &key (:printed integer)) null)
(defun world-client--script-record (subscription record &key (printed 0))
  "Print RECORD, skipping PRINTED leading characters of already displayed canonical text."
  (let* ((output  (script-channel-subscription-output subscription))
         (offsets (script-channel-subscription-streamed-records subscription))
         (data    (getf record :data))
         (text    (application-client-data-text data))
         (active  (world-client--script-stream-p record)))
    (case (getf record :kind)
      (:tool-call
       (fresh-line output)
       (format output "● ~A~%" (getf data :name)))
      ((:input :output)
       (when (stringp text)
         (let ((entry (terminal-channel-records-lisp-entry record (sanitize-text text))))
           (when (or entry (eq (getf record :kind) ':output))
             (fresh-line output)
             (write-string (if entry (terminal--spans-text entry) text) output)
             (fresh-line output)))))
      ((:message :notice :compaction :tool-result)
       (unless (eq (getf data :role) ':user)
         (when (stringp text)
           (when (zerop printed) (fresh-line output))
           (write-string text output :start (min printed (length text)))
           (unless active (fresh-line output))))))
    (when active
      (setf (gethash (getf record :id) offsets) (getf data :end))))
  nil)

(-> world-client--script-replace (script-channel-subscription list) null)
(defun world-client--script-replace (subscription delta)
  "Apply a settlement DELTA without printing canonical copies of streamed text."
  (let* ((offsets (script-channel-subscription-streamed-records subscription))
         (records (getf delta :records))
         (printed (make-hash-table :test #'equal)))
    (dolist (stream (getf delta :streams))
      (loop with remaining = (gethash (getf stream :id) offsets 0)
            for id in (getf stream :records)
            for record = (find id records :key (lambda (item) (getf item :id)) :test #'equal)
            for data = (getf record :data)
            when (and (eq (getf record :kind) ':message) (eq (getf data :role) ':assistant))
              do (let* ((start (getf data :start 0))
                        (end   (getf data :end start)))
                   (setf (gethash id printed) (max 0 (- remaining start))
                         remaining (max 0 (- remaining end))))))
    (dolist (id (getf delta :remove-ids))
      (remhash id offsets))
    (dolist (record records)
      (world-client--script-record subscription record :printed (gethash (getf record :id) printed 0))))
  nil)

(defmethod channel-subscription-present-event ((subscription script-channel-subscription) event)
  "Print the new text from a live transcript event to the script output stream."
  (when (eq (getf (rest event) :topic) ':transcript)
    (let ((output (script-channel-subscription-output subscription))
          (data   (getf (rest event) :data)))
      (with-lock-held ((script-channel-subscription-output-lock subscription))
        (ecase (getf data :op)
          (:insert
           (dolist (record (getf data :records))
             (world-client--script-record subscription record)))
          (:replace
           (world-client--script-replace subscription data))
          (:append
           (let* ((id      (getf data :id))
                  (offsets (script-channel-subscription-streamed-records subscription))
                  (seen    (gethash id offsets)))
             (when seen
               (let* ((text   (getf data :text))
                      (offset (getf data :offset))
                      (end    (+ offset (length text))))
                 (when (> end seen)
                   (write-string text output :start (max 0 (- seen offset)))
                   (setf (gethash id offsets) end)))))))
        (force-output output))))
  nil)

(-> world-client-run-script
    (t &key (:input stream) (:output stream) (:directory (or null string pathname))
            (:conversation-id (option string)) (:permission-mode keyword) (:launch list) (:latest-p boolean))
    null)
(defun world-client-run-script
    (connection &key (input *standard-input*) (output *standard-output*) directory
                     conversation-id (permission-mode ':ask) launch latest-p)
  "Read submissions from INPUT and print live transcript output to OUTPUT."
  (multiple-value-bind (channel started-p incarnation)
      (world-client-open connection :directory       directory
                                    :channel         conversation-id
                                    :new-p           (and (null conversation-id) (not latest-p))
                                    :latest-p        latest-p
                                    :permission-mode permission-mode
                                    :launch          launch)
    (declare (ignore started-p))
    (let ((subscription (make-instance 'script-channel-subscription
                                       :connection connection
                                       :identifier channel
                                       :topics     '(:transcript :work-finished)
                                       :fields     (list :incarnation incarnation)
                                       :output     output)))
      (unwind-protect
           (progn
             (channel-subscription-attach subscription)
             (loop for text = (world-client--next-submission subscription input)
                   while text
                   do (with-lock-held ((script-channel-subscription-output-lock subscription))
                        (fresh-line output)
                        (format output "› ~A~%" text)
                        (force-output output))
                      (channel-subscription-await-submission subscription text)))
        (channel-subscription-close subscription))))
  nil)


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
                                      :topics     '(:work-finished :navigate :interaction-opened
                                                    :interaction-updated :interaction-settled)
                                      :fields     (list :incarnation (getf opened :incarnation) :approves-p t))))
    (unwind-protect
         (progn
           (channel-subscription-attach subscription)
           (if (input-lisp-p text)
               (channel-subscription-await-submission subscription text)
               (channel-subscription-submit subscription text)))
      (channel-subscription-close subscription))
    channel))
