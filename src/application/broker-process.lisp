(in-package #:autolith)

;;;; -- Broker Command Supervision --

(defclass broker-process ()
  ((monitor
    :accessor      broker-process-monitor
    :documentation "The thread that owns the child and its sandbox until cleanup completes.")
   (cancel-p
    :initform      nil
    :accessor      broker-process-cancel-p
    :documentation "Whether the caller requested termination under the broker lock."))
  (:documentation "A pending command whose result is the return value of its monitor."))

(defgeneric authority-broker-spawn-command (broker channel program arguments)
  (:documentation "Run PROGRAM with ARGUMENTS under the sandbox of CHANNEL.
Return an opaque handle and a list of three descriptors owned by the caller.
Write to the first for stdin and read stdout and stderr from the other two."))

(defgeneric authority-broker-wait-process (broker handle &key no-hang-p)
  (:documentation "Reap HANDLE and return its integer exit status after cleanup.
Return NIL if NO-HANG-P is true and the command has not finished."))

(defgeneric authority-broker-cancel-process (broker handle)
  (:documentation "Terminate the group for HANDLE and return the exit status after cleanup."))

(defmethod authority-broker-spawn-command ((broker in-process-authority-broker) channel program arguments)
  (unless (platform-supports-p *platform* ':fd-passing)
    (error 'platform-capability-unavailable :capability ':fd-passing
                                            :message "Broker commands require descriptor passing."))
  (authority-broker-permission-mode broker channel)
  (let* ((*configuration* (application-configuration (authority-broker-application broker)))
         (workspace       (config :working-directory *configuration*))
         (executable      (broker-process--validate program arguments))
         (handle          (daemon-random-token))
         (entry           (make-instance 'broker-process))
         (descriptors     nil)
         (streams         nil)
         (temporary       nil)
         (plan            nil)
         (process         nil)
         (published-p     nil))
    (flet ((child-end (direction)
             (multiple-value-bind (child guest) (platform-pipe *platform*)
               (when (eq direction ':output)
                 (rotatef child guest))
               (push guest descriptors)
               (push child descriptors)
               (let ((stream (platform-fd-stream *platform* child direction)))
                 (pop descriptors)
                 (push stream streams)
                 stream))))
      (unwind-protect
           (sb-sys:without-interrupts
             (setf temporary (platform-make-temporary-directory
                              *platform* (uiop:temporary-directory) "autolith-command-")
                   plan      (broker-process--plan broker channel :workspace workspace :temporary temporary
                                                                 :program executable :arguments arguments)
                   process   (uiop:launch-program
                              (cons (uiop:native-namestring (cl-exec-sandbox:sandbox-plan-program plan))
                                    (cl-exec-sandbox:sandbox-plan-arguments plan))
                              :environment     (cl-exec-sandbox:sandbox-plan-environment plan)
                              :directory       workspace
                              :element-type    '(unsigned-byte 8)
                              ;; SBCL starts a new process group on the fork path.
                              :use-posix-spawn nil
                              :input           (child-end ':input)
                              :output          (child-end ':output)
                              :error-output    (child-end ':output)))
             (loop while streams do (close (pop streams)))
             (with-lock-held ((authority-broker-lock broker))
               (setf (broker-process-monitor entry)
                     (make-thread
                      (lambda ()
                        (broker-process--supervise broker entry :process process :plan plan :temporary temporary))
                      :name "Broker command supervisor")
                     (gethash handle (authority-broker-processes broker)) entry
                     published-p t))
             (values handle (reverse descriptors)))
        (unless published-p
          (unwind-protect
               (broker-process--close-pipes streams descriptors)
            (unwind-protect
                 (when process (broker-process--reap process))
              (broker-process--release plan temporary))))))))

(defmethod authority-broker-wait-process ((broker in-process-authority-broker) handle &key no-hang-p)
  (broker-process--finish broker handle :no-hang-p no-hang-p))

(defmethod authority-broker-cancel-process ((broker in-process-authority-broker) handle)
  (broker-process--finish broker handle :cancel-p t))

(-> broker-process--validate (t t) pathname)
(defun broker-process--validate (program arguments)
  "Check the command before claiming a grant and return the absolute program path."
  (flet ((argument-p (value)
           (and (stringp value) (not (find #\Null value)))))
    (unless (and (argument-p program) (proper-list-p arguments) (every #'argument-p arguments)
                 (uiop:absolute-pathname-p (uiop:parse-native-namestring program)))
      (error 'tool-error :tool-name "broker.spawn" :message "Use an absolute program path and string arguments.")))
  (tool-path-blacklist-check (uiop:parse-native-namestring program) :tool-name "broker.spawn"))

(-> broker-process--plan
    (in-process-authority-broker string &key (:workspace pathname) (:temporary pathname)
                                            (:program pathname) (:arguments list))
    cl-exec-sandbox:sandbox-plan)
(defun broker-process--plan (broker channel &key workspace temporary program arguments)
  "Compile the channel grants and private scratch root into a filtered launch plan."
  (let* ((scratch     (platform-truename *platform* temporary))
         (directory   (uiop:native-namestring scratch))
         (environment (list "PATH=/usr/bin:/bin" "LANG=C" (format nil "HOME=~A" directory)
                            (format nil "TMPDIR=~A" directory)))
         (policy      (platform--command-policy
                       :workspace workspace :temporary scratch
                       :grants (authority-broker-grants broker channel :consume-once-p t)
                       :backend (authority-broker-sandbox-backend broker)))
         (proxy       (when (eq (cl-exec-sandbox:sandbox-policy-network policy) ':proxy-only)
                        (platform-proxy-environment policy (sandbox-proxy-port broker channel)))))
    ;; The launcher supplies the entire environment. Preserve the proxy routes
    ;; that the Linux helper adds before it starts Bubblewrap.
    (cl-exec-sandbox:sandbox-build-plan program arguments
                                        :working-directory   workspace
                                        :policy              policy
                                        :environment         (append proxy environment)
                                        :clear-environment-p (null proxy))))

(-> broker-process--close-pipes (list list) null)
(defun broker-process--close-pipes (streams descriptors)
  "Close every outstanding pipe end before reporting any failure."
  (let ((failure nil))
    (dolist (stream streams)
      (handler-case (close stream :abort t)
        (error (condition) (setf failure condition))))
    (dolist (descriptor descriptors)
      (handler-case (platform-close-fd *platform* descriptor)
        (error (condition) (setf failure condition))))
    (when failure (error failure)))
  nil)

(-> broker-process--supervise
    (in-process-authority-broker broker-process &key (:process t) (:plan cl-exec-sandbox:sandbox-plan)
                                                    (:temporary pathname)) (or integer error))
(defun broker-process--supervise (broker entry &key process plan temporary)
  "Return the child status or an error for the caller to signal after cleanup."
  (handler-case
      (let ((status nil))
        (unwind-protect
             (unwind-protect
                  (loop while (uiop:process-alive-p process)
                        until (with-lock-held ((authority-broker-lock broker))
                                (broker-process-cancel-p entry))
                        do (sleep 0.02))
               (setf status (broker-process--reap process)))
          (broker-process--release plan temporary))
        status)
    (error (condition) condition)))

(-> broker-process--release (t (option pathname)) null)
(defun broker-process--release (plan temporary)
  "Release PLAN and delete the private TEMPORARY directory even after a failed launch."
  (unwind-protect
       (when plan (cl-exec-sandbox:sandbox-plan-cleanup plan))
    (when temporary
      (platform-delete-directory-tree *platform* temporary :validate t :if-does-not-exist ':ignore)))
  nil)

(-> broker-process--reap (t) integer)
(defun broker-process--reap (process)
  "Stop any remaining members of the group and return the status of PROCESS."
  (let ((group (uiop:process-info-pid process)))
    (when (platform-process-group-alive-p *platform* group)
      (handler-case (platform-terminate-process-group *platform* group :force t)
        (platform-error (condition)
          (when (platform-process-group-alive-p *platform* group)
            (error condition)))))
    (when (uiop:process-alive-p process)
      (uiop:terminate-process process :urgent t))
    (uiop:wait-process process)))

(-> broker-process--finish
    (in-process-authority-broker string &key (:cancel-p boolean) (:no-hang-p boolean)) (option integer))
(defun broker-process--finish (broker handle &key cancel-p no-hang-p)
  "Optionally cancel HANDLE and collect its result without blocking other broker calls."
  (let* ((processes (authority-broker-processes broker))
         (monitor   (with-lock-held ((authority-broker-lock broker))
                      (let ((entry (gethash handle processes)))
                        (unless entry
                          (error 'tool-error :tool-name "broker.wait" :message "Unknown broker command handle."))
                        (when cancel-p
                          (setf (broker-process-cancel-p entry) t))
                        (broker-process-monitor entry)))))
    (unless (and no-hang-p (bt:thread-alive-p monitor))
      (let ((result (bt:join-thread monitor)))
        (with-lock-held ((authority-broker-lock broker))
          (remhash handle processes))
        (when (typep result 'error)
          (error result))
        result))))
