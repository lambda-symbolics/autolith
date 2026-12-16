(in-package #:autolith)

(defvar *world-startup-record* nil
  "The validated detached-process handoff record active during startup.")

;;;; -- Detached Process Handoff --

(defparameter *world-startup-version* 1
  "The detached-process handoff snapshot version.")

(defparameter *world-startup-stop-grace-seconds* 1/5
  "The grace period between terminating and killing a failed replacement.")

(defparameter *world-startup-stop-function*
  (lambda (process handoff-pathname)
    (world-startup--stop-replacement process handoff-pathname))
  "The failed replacement termination boundary used by process handoff.")

(defparameter *world-startup-setsid-function*
  (lambda ()
    (platform-detach-session *platform*))
  "The session-detachment boundary used during replacement startup.")

(defparameter *world-startup-launch-function*
  (lambda (configuration &key session-id handoff-pathname permission-mode
                             immutable-p pristine-p)
    (world-startup--launch-for
     configuration session-id
     :handoff-pathname handoff-pathname
     :permission-mode  permission-mode
     :immutable-p      immutable-p
     :pristine-p       pristine-p))
  "The detached launch boundary used by client-first session starts.")

(defparameter *world-startup-wait-function*
  (lambda (configuration launch-id old-pid &key alive-p)
    (world-startup--wait-for-fresh configuration launch-id old-pid :alive-p alive-p))
  "Function to wait for the new world server. Return the verified locator or NIL.")


;;;; -- Private Records --

(-> world-startup-directory (configuration) pathname)
(defun world-startup-directory (configuration)
  "Return CONFIGURATION's private detached-process handoff directory."
  (merge-pathnames "startups/" (world-endpoint-directory configuration)))

(-> world-startup-log-pathname (configuration string) pathname)
(defun world-startup-log-pathname (configuration session-id)
  "Return the private detached process log for SESSION-ID."
  (merge-pathnames
   (make-pathname :name session-id :type "log")
   (merge-pathnames "logs/" (world-endpoint-directory configuration))))

(-> world-startup--locator-pathname (configuration) pathname)
(defun world-startup--locator-pathname (configuration)
  "Return the private locator file path for the image selection in CONFIGURATION."
  (merge-pathnames "world.locator" (world-endpoint-directory configuration)))

(-> world-startup-publish-endpoint (configuration list) null)
(defun world-startup-publish-endpoint (configuration endpoint)
  "Write the loopback locator record atomically to the private locator file."
  (image-daemon:handoff-ticket-write (world-startup--locator-pathname configuration) endpoint)
  nil)

(-> world-startup-locator (configuration) (option list))
(defun world-startup-locator (configuration)
  "Read and validate the private locator record. This does not check whether the server responds."
  (image-daemon:handoff-ticket-read
   (world-startup--locator-pathname configuration)
   :validate (lambda (record)
               (and (plist-schema-p record :keyword-keys-p t)
                    (equal "127.0.0.1" (getf record :host))
                    (typep (getf record :port) '(integer 1 65535))
                    (non-empty-string-p (getf record :launch-id))
                    (non-empty-string-p (getf record :server-id))))))

;; Remove the 0.76 registry reader and stop request in 0.78.0.
(define-condition world-previous-server (configuration-error)
  ((endpoint :initarg       :endpoint
             :reader        world-previous-server-endpoint
             :documentation "The private endpoint of the older server."))
  (:documentation "An older Autolith server holds the world lease."))

(-> world-startup--running-locator (configuration) list)
(defun world-startup--running-locator (configuration)
  "Return the locator of a running world or report why the client cannot connect."
  (let ((path (image-daemon:daemon-registry-pathname (world-endpoint-directory configuration) "world")))
    (with-open-file (stream path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
      (when stream
        (let* ((endpoint (rest (image-daemon:daemon-registry-read-stream stream)))
               (pid      (getf endpoint :pid)))
          (when (and (equal (getf endpoint :session-id) "world")
                     (platform-process-alive-p *platform* pid))
            (error 'world-previous-server
                   :endpoint endpoint
                   :message  (format nil "An older Autolith server is running (PID ~D). Run autolith stop and try again." pid)))))))
  (or (world-startup-locator configuration)
      (error 'configuration-error :message "The running world has no compatible locator.")))

(-> world-startup-connect
    (configuration &key (:start-p boolean) (:permission-mode keyword) (:immutable-p boolean)
                        (:capabilities list)) t)
(defun world-startup-connect (configuration &key start-p (permission-mode ':ask) immutable-p capabilities)
  "Connect to the local world. Start it only when requested."
  (let ((locator (if start-p
                     (world-startup-ensure-locator configuration :permission-mode permission-mode
                                                                  :immutable-p    immutable-p)
                     (and (world-server-running-p configuration)
                          (world-startup--running-locator configuration)))))
    (when locator (world-mux-connect locator :capabilities capabilities))))

(-> world-startup-call (configuration keyword &key (:fields list)) t)
(defun world-startup-call (configuration method &key fields)
  "Call METHOD on the running local world, or return NIL if there is none."
  (when-let ((connection (world-startup-connect configuration)))
    (unwind-protect (world-mux-call connection method :fields fields)
      (world-mux-close connection))))

(-> world-startup-pristine-warning (configuration) (option string))
(defun world-startup-pristine-warning (configuration)
  "Return a warning if the pristine image is requested and the world server of CONFIGURATION is already running."
  (when (and *world-pristine-p* (world-server-running-p configuration))
    (format nil "A world server is already running. The pristine image was not started. Run ~A stop first if you need the pristine image."
            (product-command-name))))

(-> world-startup-ensure-locator
    (configuration &key (:permission-mode keyword) (:immutable-p boolean)) list)
(defun world-startup-ensure-locator (configuration &key (permission-mode ':ask) immutable-p)
  "Under the bootstrap lock, return the locator for the running server, starting a server if needed.

Print a warning on standard error if the pristine image is requested and a server is already running."
  (configuration-ensure-directories configuration)
  (let ((pathname (merge-pathnames "bootstrap.lock" (world-endpoint-directory configuration))))
    (ensure-directories-exist pathname)
    (ls-flock:with-file-lock (pathname)
      (if (world-server-running-p configuration)
          (progn
            (when-let ((warning (world-startup-pristine-warning configuration)))
              (format *error-output* "~&~A: ~A~%" (product-name) warning)
              (finish-output *error-output*))
            (world-startup--running-locator configuration))
          (world-startup-spawn-fresh configuration :permission-mode permission-mode
                                                   :pristine-p      *world-pristine-p*
                                                   :immutable-p     immutable-p)))))

(-> world-startup--locator-status (list) (option list))
(defun world-startup--locator-status (locator)
  "Return the portable status of the world identified by LOCATOR."
  (handler-case
      (let ((connection (world-mux-connect locator)))
        (unwind-protect (world-mux-call connection ':status)
          (world-mux-close connection)))
    ((or world-terminal-error world-mux-request-error world-mux-interrupted sb-bsd-sockets:socket-error) () nil)))

(-> world-startup--pathname (configuration string) pathname)
(defun world-startup--pathname (configuration session-id)
  "Return a fresh private handoff ticket pathname for SESSION-ID."
  (image-daemon:handoff-ticket-pathname (world-startup-directory configuration)
                                        session-id))

(-> world-startup--timestamp-p (t) boolean)
(defun world-startup--timestamp-p (value)
  "Return true when VALUE is a handoff timestamp."
  (typep value 'timestamp))

(-> world-startup--state-p (t) boolean)
(defun world-startup--state-p (value)
  "Return true when VALUE names a supported handoff state."
  (not (null (member value '(:pending :claimed :cancelled)))))

(-> world-startup--positive-integer-p (t) boolean)
(defun world-startup--positive-integer-p (value)
  "Return true when VALUE is a positive process identifier."
  (typep value '(integer 1)))

(-> world-startup--optional-positive-integer-p (t) boolean)
(defun world-startup--optional-positive-integer-p (value)
  "Return true when VALUE is NIL or a positive process identifier."
  (or (null value) (world-startup--positive-integer-p value)))

(-> world-startup--record-p (t) boolean)
(defun world-startup--record-p (record)
  "Return true when RECORD is one supported world startup ticket."
  (record-check
   record :tag ':world-startup :versions (list *world-startup-version*)
   :allow-other-keys nil :keyword-keys-p t :maximum-length 24
   :fields
   `((:indicator :launch-id :required t :validate non-empty-string-p)
     (:indicator :created-at :required t :validate world-startup--timestamp-p)
     (:indicator :state :required t :validate world-startup--state-p)
     (:indicator :old-pid :required t :validate world-startup--positive-integer-p)
     (:indicator :replacement-pid :validate world-startup--optional-positive-integer-p))))

(-> world-startup--disk-record (list) list)
(defun world-startup--disk-record (record)
  "Return RECORD without its in-memory canonical pathname field."
  (let ((copy (copy-list record)))
    (remf (rest copy) :pathname)
    (remf (rest copy) :pending-pathname)
    copy))

(-> world-startup--write-record (pathname list) null)
(defun world-startup--write-record (pathname record)
  "Atomically write private handoff RECORD to PATHNAME."
  (image-daemon:handoff-ticket-write pathname (world-startup--disk-record record))
  nil)

(-> world-startup--read (configuration pathname) list)
(defun world-startup--read (configuration pathname)
  "Read and validate PATHNAME beneath CONFIGURATION's private handoff root."
  (handler-case
      (let* ((root-pathname (world-startup-directory configuration))
             (root
               (and (probe-file root-pathname)
                    (uiop:ensure-directory-pathname (platform-truename *platform* root-pathname))))
             (canonical     (and (probe-file pathname) (platform-truename *platform* pathname))))
        (unless (and root canonical (uiop:subpathp canonical root))
          (error 'world-terminal-error
                 :message   "The world-terminal handoff path is unavailable or outside private state."
                 :operation ':handoff))
        (multiple-value-bind (record complete-p)
            (snapshot-read canonical)
          (unless (and complete-p (world-startup--record-p record))
            (error 'world-terminal-error
                   :message   "The world-terminal handoff record is malformed."
                   :operation ':handoff))
          (append record (list :pathname canonical))))
    (world-terminal-error (condition)
      (error condition))
    (error (condition)
      (error 'world-terminal-error
             :message   "The world-terminal handoff record could not be read."
             :operation ':handoff
             :cause     condition))))

(-> world-startup-selection (configuration (option string)) (option list))
(defun world-startup-selection (configuration pathname-value)
  "Return the detached-process handoff named by the internal PATHNAME-VALUE."
  (when pathname-value
    (unless (non-empty-string-p pathname-value)
      (error 'world-terminal-error
             :message   "The internal world-terminal handoff option requires a pathname."
             :operation ':arguments))
    (let ((record
            (world-startup--read configuration (pathname pathname-value))))
      (unless (eq (getf (rest record) :state) ':pending)
        (error 'world-terminal-error
               :message    "The world-terminal handoff is no longer pending."
               :operation  ':handoff
               :session-id (getf (rest record) :session-id)))
      record)))

(-> world-startup-begin-startup (list) null)
(defun world-startup-begin-startup (record)
  "Atomically claim RECORD, detach the replacement, and acknowledge its PID."
  (let* ((pending-pathname (getf (rest record) :pathname))
         (claimed-pathname (image-daemon:handoff-ticket-claim pending-pathname)))
    (setf (getf (rest record) :state) ':claimed
          (getf (rest record) :pending-pathname) pending-pathname
          (getf (rest record) :pathname) claimed-pathname
          (getf (rest record) :replacement-pid) (current-process-id))
    (handler-case
        (funcall *world-startup-setsid-function*)
      (error (condition)
        (error 'world-terminal-error
               :message    "The detached world-terminal replacement could not create a new session."
               :operation  ':handoff
               :session-id (getf (rest record) :session-id)
               :cause      condition))))
  nil)

(-> world-startup-assert-startup-active () null)
(defun world-startup-assert-startup-active ()
  "Require the current replacement to retain its claimed handoff record."
  (when *world-startup-record*
    (let* ((expected         (rest *world-startup-record*))
           (pending-pathname (getf expected :pending-pathname))
           (record
             (and pending-pathname
                  (image-daemon:handoff-ticket-owned-record
                   pending-pathname :validate #'world-startup--record-p))))
      (unless (and record
                   (equal (getf (rest record) :launch-id) (getf expected :launch-id)))
        (error 'world-terminal-error
               :message    "The world-terminal handoff was cancelled during startup."
               :operation  ':handoff
               :session-id (getf expected :session-id)))))
  nil)


;;;; -- Replacement Process --


(-> world-startup-permission-string (keyword) string)
(defun world-startup-permission-string (mode)
  "Return permission MODE as the launcher --permissions argument."
  (ecase mode
    (:ask
     "ask")
    (:auto
     "auto")
    (:sandboxed
     "sandbox")
    (:full-access
     "full")))

(-> world-startup--launch-supervised
    (&key (:arguments list)
          (:handoff-pathname pathname)
          (:directory pathname)
          (:output stream))
    t)
(defun world-startup--launch-supervised
    (&key arguments handoff-pathname directory output)
  "Launch ARGUMENTS behind the platform's gated process-tree supervisor.

Signal PLATFORM-CAPABILITY-UNAVAILABLE on hosts without detached sessions
before any shell is involved."
  (unless (platform-supports-p *platform* ':detached-sessions)
    (error 'platform-capability-unavailable
           :capability ':detached-sessions
           :message    "This host cannot supervise a detached session process, so world-terminal handoff is withheld."))
  (platform-launch-detached-process *platform* arguments
                                    :directory directory
                                    :output    output
                                    :ticket    handoff-pathname))

(-> world-startup--arguments
    (configuration pathname &key (:permission-mode keyword) (:immutable-p boolean)
                                 (:pristine-p boolean))
    list)
(defun world-startup--arguments
    (configuration handoff-pathname &key (permission-mode ':ask) immutable-p pristine-p)
  "Return the platform launch command and handoff arguments for CONFIGURATION."
  (append
   (platform-session-launch-command *platform* (config :source-root configuration))
   (list "--permissions" (world-startup-permission-string permission-mode))
   (when (config :model-selection-override-p configuration)
     (append (list "--model" (config :model configuration))
             (when (non-empty-string-p (config :model-provider configuration))
               (list "--provider" (config :model-provider configuration)))))
   (when immutable-p
     (list "--immutable"))
   (when pristine-p
     (list "--pristine"))
   (when-let ((site-config-root (config :site-config-root configuration)))
     (list "--site-config-root" (namestring site-config-root)))
   (list "--world-startup" (namestring handoff-pathname))))

(-> world-startup--launch-for
    (configuration string &key (:handoff-pathname pathname) (:permission-mode keyword)
                               (:immutable-p boolean) (:pristine-p boolean))
    t)
(defun world-startup--launch-for
    (configuration session-id &key handoff-pathname (permission-mode ':ask) immutable-p pristine-p)
  "Launch one detached session process from HANDOFF-PATHNAME."
  (let ((arguments
          (world-startup--arguments
           configuration handoff-pathname
           :permission-mode permission-mode
           :immutable-p     immutable-p
           :pristine-p      pristine-p))
        (log-pathname
          (world-startup-log-pathname configuration session-id)))
    (ensure-directories-exist log-pathname)
    (with-open-file (output log-pathname
                            :direction         ':output
                            :if-exists         ':append
                            :if-does-not-exist ':create
                            :external-format   ':utf-8)
      (platform-make-private *platform* log-pathname)
      (world-startup--launch-supervised
       :arguments        arguments
       :handoff-pathname handoff-pathname
       :directory        (config :working-directory configuration)
       :output           output))))

(-> world-startup-spawn-fresh
    (configuration &key (:permission-mode keyword) (:immutable-p boolean)
                        (:ready-function (option function)) (:pristine-p boolean)) list)
(defun world-startup-spawn-fresh
    (configuration &key (permission-mode ':ask) immutable-p pristine-p ready-function)
  "Start an owned world server and return the locator.

Call READY-FUNCTION before releasing startup ownership. A nonlocal exit from
that callback cancels only the launch started here."
  (let* ((created-at  (get-universal-time))
         (launch-id   (daemon-random-nonce))
         (pathname    (world-startup--pathname configuration launch-id))
         (record      (list :world-startup :version *world-startup-version*
                            :launch-id launch-id :created-at created-at
                            :state ':pending :old-pid (current-process-id) :replacement-pid nil))
         (completed-p nil)
         (process     nil))
    (world-startup--write-record pathname record)
    (unwind-protect
         (progn
           (setf process (funcall *world-startup-launch-function* configuration
                                  :session-id       launch-id
                                  :handoff-pathname pathname
                                  :permission-mode  permission-mode
                                  :immutable-p      immutable-p
                                  :pristine-p       pristine-p))
           (let ((locator (funcall *world-startup-wait-function* configuration launch-id (current-process-id)
                                  :alive-p (lambda () (world-startup--replacement-alive-p process pathname)))))
             (unless locator
               (error 'world-terminal-error
                      :message (format nil "The world server ended before publishing an endpoint. See ~A."
                                       (world-startup-log-pathname configuration launch-id))
                      :operation ':spawn :session-id launch-id))
             (when ready-function (funcall ready-function locator))
             (platform-release-process *platform* process)
             (setf completed-p t)
             locator))
      (unwind-protect
           (when (and process (not completed-p))
             (funcall *world-startup-stop-function* process pathname))
        (image-daemon:handoff-ticket-delete pathname)))))

(-> world-startup--wait-for-fresh
    (configuration string integer &key (:alive-p (option function))) (option list))
(defun world-startup--wait-for-fresh (configuration launch-id old-pid &key alive-p)
  "Wait for a locator matching LAUNCH-ID and a live server with a new PID and no pending shutdown."
  (loop
    (when-let ((locator (world-startup-locator configuration)))
      (when (and (equal launch-id (getf locator :launch-id)) (world-server-running-p configuration))
        (when-let ((status (world-startup--locator-status locator)))
          (unless (or (eql (getf status :pid) old-pid) (getf status :stopping-p))
            (return locator)))))
    (unless (and alive-p (funcall alive-p)) (return nil))
    (sleep 0.05)))

(-> world-startup--signal-pid (integer boolean) null)
(defun world-startup--signal-pid (pid force-p)
  "Best-effort terminate PID or process group -PID, forcibly when FORCE-P."
  (handler-case
      (if (minusp pid)
          (platform-terminate-process-group *platform* (- pid) :force force-p)
          (platform-terminate-process *platform* pid :force force-p))
    (error () nil))
  nil)

(-> world-startup--cancel (pathname) pathname)
(defun world-startup--cancel (pathname)
  "Atomically invalidate PATHNAME's pending or claimed startup ownership."
  (image-daemon:handoff-ticket-cancel pathname :validate #'world-startup--record-p))

(-> world-startup--pid-alive-p (integer) boolean)
(defun world-startup--pid-alive-p (pid)
  "Return true when PID or process group -PID is still alive."
  (handler-case
      (if (minusp pid)
          (platform-process-group-alive-p *platform* (- pid))
          (platform-process-alive-p *platform* pid))
    (error () nil)))

(-> world-startup--process-object-pid (t) (option integer))
(defun world-startup--process-object-pid (process)
  "Return PROCESS's adapter PID."
  (platform-process-object-pid *platform* process))

(-> world-startup--process-object-alive-p (t) boolean)
(defun world-startup--process-object-alive-p (process)
  "Return whether PROCESS is alive through its platform adapter."
  (and (platform-process-object-alive-p *platform* process) t))

(-> world-startup--replacement-alive-p (t pathname) boolean)
(defun world-startup--replacement-alive-p (process handoff-pathname)
  "Return whether PROCESS or its recorded launcher or replacement is alive."
  (or (world-startup--process-object-alive-p process)
      (some (lambda (pid)
              (and pid
                   (or (world-startup--pid-alive-p pid)
                       (world-startup--pid-alive-p (- pid)))))
            (list (image-daemon:handoff-ticket-launcher-pid handoff-pathname)
                  (image-daemon:handoff-ticket-replacement-pid
                   handoff-pathname :validate #'world-startup--record-p)))))

(-> world-startup--terminate-process-object (t t) null)
(defun world-startup--terminate-process-object (process force-p)
  "Terminate PROCESS through its platform adapter, forcefully when FORCE-P."
  (platform-terminate-process-object *platform* process :force force-p)
  nil)

(-> world-startup--stop-replacement (t pathname) boolean)
(defun world-startup--stop-replacement (process handoff-pathname)
  "Cancel, terminate, and positively reap PROCESS and its replacement session."
  (world-startup--cancel handoff-pathname)
  (let* ((root-pid   (world-startup--process-object-pid process))
         (known-pids nil)
         (started-at (get-internal-real-time))
         (kill-at
           (+ started-at
              (* *world-startup-stop-grace-seconds*
                 internal-time-units-per-second)))
         (deadline   (+ started-at (* 5 internal-time-units-per-second))))
    (loop
      (let* ((now     (get-internal-real-time))
             (force-p (>= now kill-at))
             (launcher-pid
               (image-daemon:handoff-ticket-launcher-pid handoff-pathname))
             (replacement-pid
               (image-daemon:handoff-ticket-replacement-pid
                handoff-pathname :validate #'world-startup--record-p)))
        (when root-pid
          (setf known-pids
                (remove-duplicates
                 (append (descendant-process-ids root-pid) known-pids)
                 :test #'=)))
        (when launcher-pid
          (world-startup--signal-pid launcher-pid force-p)
          (world-startup--signal-pid (- launcher-pid) force-p))
        (when replacement-pid
          (world-startup--signal-pid replacement-pid force-p)
          (world-startup--signal-pid (- replacement-pid) force-p))
        (dolist (pid known-pids)
          (world-startup--signal-pid pid force-p))
        (when root-pid
          (world-startup--signal-pid root-pid force-p))
        ;; Discover descendants before forcefully closing the platform object.
        (when (and force-p
                   (world-startup--process-object-alive-p process))
          (world-startup--terminate-process-object process t))
        (setf known-pids
              (remove-if-not #'world-startup--pid-alive-p known-pids))
        (let ((root-alive-p
                  (or (and root-pid (world-startup--pid-alive-p root-pid))
                      (world-startup--process-object-alive-p process)))
              (launcher-alive-p
                (and launcher-pid
                     (or (world-startup--pid-alive-p launcher-pid)
                         (world-startup--pid-alive-p (- launcher-pid)))))
              (replacement-alive-p
                (and replacement-pid
                     (or (world-startup--pid-alive-p replacement-pid)
                         (world-startup--pid-alive-p
                          (- replacement-pid))))))
          (unless (or root-alive-p launcher-alive-p replacement-alive-p
                      known-pids)
                (platform-wait-process *platform* process)
            (return t)))
        (when (>= now deadline)
          (error 'world-terminal-error
                 :message   "The failed detached replacement could not be terminated safely."
                 :operation ':handoff))
        (sleep 0.05)))))

(-> world-startup-finish-startup () null)
(defun world-startup-finish-startup ()
  "Erase the in-memory ticket. The launching process owns the ticket file."
  (setf *world-startup-record* nil)
  nil)
