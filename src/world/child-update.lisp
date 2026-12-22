(in-package #:autolith)

;;;; -- Hosted Child Updates --

(defclass world-child-update-work (client-work)
  ((application-lock
    :initform      (make-lock "Child update application")
    :reader        world-child-update-work-lock
    :documentation "Serializes the decision to apply settings or cancel the job.")
   (applying-p
    :initform      nil
    :accessor      world-child-update-work-applying-p
    :type          boolean
    :documentation "Whether this job crossed the cancellation boundary."))
  (:documentation "A settings update that a hosted child applies between turns."))

(-> world-child-update--make-pool () job-pool)
(defun world-child-update--make-pool ()
  "Create the server pool for pending updates and their recent results."
  (application-clients-make-work-pool "Autolith child updates"
                                      :job-class                'world-child-update-work
                                      :terminal-retention-limit 1024))

(-> world-child-update--credential-digest (string) (simple-array (unsigned-byte 8) (*)))
(defun world-child-update--credential-digest (credential)
  "Hash the listener capability so the server does not keep the bearer itself."
  (ironclad:digest-sequence ':sha256 (ironclad:ascii-string-to-byte-array credential)))

(-> world-child-update--authorized-p ((option (simple-array (unsigned-byte 8) (*))) t) boolean)
(defun world-child-update--authorized-p (expected supplied)
  "Compare the hash of a supplied capability with the listener's stored hash."
  (and expected (stringp supplied)
       (every (lambda (character) (< (char-code character) 128)) supplied)
       (ironclad:constant-time-equal expected (world-child-update--credential-digest supplied))))

(-> world-child-update--arguments (list) json-object)
(defun world-child-update--arguments (fields)
  "Validate the submit fields and return the supplied settings as tool arguments."
  (let ((arguments (json-object)))
    (unless (and (plist-schema-p fields :allowed-keys '(:action :channel-id :parent-channel-id :participant-id
                                                        :model :effort :permissions))
                 (every #'non-empty-string-p
                        (list (getf fields :channel-id) (getf fields :parent-channel-id)
                              (getf fields :participant-id))))
      (world-mux-reject ':invalid-arguments "Invalid child update submission."))
    (loop for (key value) on fields by #'cddr
          when (member key '(:model :effort :permissions))
            do (setf (gethash (string-downcase (symbol-name key)) arguments) value))
    (when (zerop (hash-table-count arguments))
      (world-mux-reject ':invalid-arguments "Supply settings to update."))
    arguments))

(-> world-child-update--authority (world-server list json-object) (values participant (option keyword)))
(defun world-child-update--authority (server fields arguments)
  "Read current direct membership and check permission authority for ARGUMENTS."
  (let* ((parent   (getf fields :parent-channel-id))
         (resident (task-child--require-direct-resident
                    (world-server-configuration server) parent (getf fields :channel-id)
                    :participant-id (getf fields :participant-id))))
    (values resident
            (task-child--validate-update
             arguments (lambda () (world-child-update--parent-mode server parent))))))

(-> world-child-update--parent-mode (world-server string) keyword)
(defun world-child-update--parent-mode (server parent)
  "Read PARENT's live permissions, or its saved mode if it is unhosted."
  (let ((configuration (world-server-configuration server)))
    (if-let ((host (world-server--find-host server parent)))
      (application-permission-mode (world-host-application host))
      (let* ((pathname     (conversation-pathname-for-id configuration parent))
             (conversation (conversation-load-snapshot pathname)))
        (or (permissions-channel-mode configuration pathname
                                      (conversation-created-at conversation))
            ':ask)))))

(-> world-child-update--work-result (world-child-update-work) list)
(defun world-child-update--work-result (work)
  "Project WORK's current state and safe result fields."
  (let* ((snapshot (job-snapshot work))
         (failure  (client-work-failure work)))
    (list* :work-id (job-identifier work)
           (case (getf snapshot :state)
             (:completed
              (list :status ':completed :changes (first (getf snapshot :result))))
             (:aborted
              (list :status ':cancelled :reason (getf snapshot :cancellation-reason)))
             (:failed
              (list :status  ':failed
                    :message (if (typep failure 'task-error)
                                 (autolith-error-message failure)
                                 "The hosted child could not apply the settings.")))
             (otherwise
              (list :status ':pending))))))

(-> world-child-update--cancel (world-child-update-work) list)
(defun world-child-update--cancel (work)
  "Cancel WORK if application has not started, then return its current state."
  (with-lock-held ((world-child-update-work-lock work))
    (unless (world-child-update-work-applying-p work)
      (job-cancel work :reason ':caller-cancelled)))
  (world-child-update--work-result work))

(-> world-child-update--submit (world-server list) list)
(defun world-child-update--submit (server fields)
  "Validate and admit one settings update, or report a child without a host."
  (let* ((arguments (world-child-update--arguments fields))
         (channel   (getf fields :channel-id))
         (target    (world-server-channel-target server channel)))
    (world-child-update--authority server fields arguments)
    (unless target
      (when (or (world-server-stopping-p server) (world-server--find-host server channel))
        (world-mux-reject ':unavailable "The child is changing hosts or the world is stopping."))
      (return-from world-child-update--submit (list :status ':unhosted)))
    (let* ((application (world-channel-target-application target))
           (controller  (application-input-controller application)))
      (when (or (gethash "model" arguments) (gethash "effort" arguments))
        (task-child--updated-configuration (application-configuration application) arguments))
      (multiple-value-bind (work admission)
          (when controller
            (application-input-controller-enqueue-boundary-work
             controller
             (lambda ()
               (application-clients-submit-work
                (world-server-child-update-pool server)
                (lambda (work)
                    (with-lock-held ((application-input-controller-lock controller))
                      (with-lock-held ((world-child-update-work-lock work))
                        (when (or (application-input-controller-stopping-p controller)
                                  (world-server-stopping-p server))
                          (job-cancel work :reason ':shutdown))
                        (job-check-cancellation work)
                        (setf (world-child-update-work-applying-p work) t)))
                  (task-child--apply-hosted-update
                   application arguments
                   (lambda () (world-child-update--authority server fields arguments))))))
             :admission-lock (world-channel-target-lock target)
             :admit-p        (world-channel-target-admit-p target)
             :idle-only-p    (eq (getf fields :action) ':submit-idle)))
        (cond
          (work
           (list :status ':pending :admission admission :work-id (job-identifier work)))
          ((eq admission ':busy)
           (list :status ':busy))
          (t
           (world-mux-reject ':unavailable "The child stopped accepting work.")))))))

(-> world-child-update--request (world-server list) list)
(defun world-child-update--request (server fields)
  "Authenticate and dispatch the private child update request."
  (unless (world-child-update--authorized-p (world-server-child-update-digest server)
                                            (getf fields :credential))
    (world-mux-reject ':unauthorized "The child update capability is invalid."))
  ;; Strip the credential before argument checking, errors, or queued closures.
  (let ((fields (copy-list fields)))
    (remf fields :credential)
    (handler-case
        (case (getf fields :action)
            ((:submit :submit-idle)
             (world-child-update--submit server fields))
          ((:status :cancel)
           (unless (and (plist-schema-p fields :allowed-keys '(:action :work-id))
                      (non-empty-string-p (getf fields :work-id)))
            (world-mux-reject ':invalid-arguments "Invalid child update work reference."))
           (let ((work (find (getf fields :work-id)
                             (job-pool-list-jobs (world-server-child-update-pool server))
                             :key #'job-identifier :test #'equal)))
             (unless work
               (world-mux-reject ':not-found "The child update result is no longer available."))
             (if (eq (getf fields :action) ':cancel)
                 (world-child-update--cancel work)
                 (world-child-update--work-result work))))
          (otherwise
           (world-mux-reject ':invalid-arguments "Invalid child update action.")))
      (task-error (condition)
          (world-mux-reject (case (tool-error-code condition)
                              (:authority
                               ':forbidden)
                              (:unavailable
                               ':unavailable)
                              (otherwise
                               ':invalid-arguments))
                          (autolith-error-message condition)))
      (job-pool-error ()
        (world-mux-reject ':unavailable "The world cannot accept another child update.")))))


;;;; -- Client --

(-> world-child-update-call (configuration list &key (:server-id (option string))) (values list (option string)))
(defun world-child-update-call (configuration fields &key server-id)
  "Send FIELDS once and return the response and server identity.

Return :UNHOSTED only when no world is running or when the world explicitly
reports it. Follow-up requests may only use the original SERVER-ID. If a submission
loses its reply, report the unknown outcome without resubmitting."
  (unless (or server-id (world-server-local configuration) (world-server-running-p configuration))
    (return-from world-child-update-call (values (list :status ':unhosted) nil)))
  (let* ((locator    (world-startup-locator configuration :child-update-p t))
         (identity   (getf locator :server-id))
         (credential (getf locator :child-update-credential))
         (connection nil))
    (unless (and (non-empty-string-p credential) (or (null server-id) (equal identity server-id)))
      (error 'task-error :tool-name "child.update" :code ':unavailable
                         :message "The child update server is unavailable or has changed."))
    (remf locator :child-update-credential)
    (handler-case
        (unwind-protect
             (progn
               (setf connection (world-mux-connect locator))
               (values (world-mux-call connection ':child-update
                                       :fields (list* :credential credential fields))
                       identity))
          (when connection (autolith-protocol:world-mux-begin-close connection)))
      (world-mux-request-error (condition)
        (let ((code (world-mux-request-error-code condition)))
          (error 'task-error :tool-name "child.update" :code code
                             :message (if (member code '(:invalid-arguments :forbidden :not-found :unavailable))
                                          (princ-to-string condition)
                                          "The world refused the child update request."))))
      (error ()
        (error 'task-error :tool-name "child.update" :code ':unavailable
                           :message "The child update connection ended without a confirmed result.")))))

(-> world-child-update-await (configuration string string) list)
(defun world-child-update-await (configuration server-id work-id)
  "Wait for the admitted WORK-ID on SERVER-ID and return its terminal result."
  (loop
    (let ((reply (world-child-update-call configuration (list :action ':status :work-id work-id)
                                        :server-id server-id)))
      (unless (eq (getf reply :status) ':pending)
        (return reply)))
    (sleep *client-work-poll-seconds*)))

(-> world-child-update-cancel (configuration string string) null)
(defun world-child-update-cancel (configuration server-id work-id)
  "Ask the admitting server to cancel WORK-ID, if that server still answers."
  (handler-case
      (world-child-update-call configuration (list :action ':cancel :work-id work-id) :server-id server-id)
    (task-error () nil))
  nil)
