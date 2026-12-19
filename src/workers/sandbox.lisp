(in-package #:autolith)

;;;; -- Worker Launch Authority --

(defvar *lisp-worker-context* nil
  "The tool context of the current worker operation, including in job threads.")

(defclass scoped-lisp-worker (sbcl-worker)
  ((scope
    :initarg :scope :reader scoped-lisp-worker-scope
    :documentation "The permission snapshot for this REPL.")
   (core
    :initarg :core :reader scoped-lisp-worker-core
    :documentation "The validated saved core, or NIL for pristine launches.")
   (retired-p
    :initform nil :accessor scoped-lisp-worker-retired-p
    :documentation "Whether this worker has been removed from its pool.")
   (temporary
    :initform nil :accessor scoped-lisp-worker-temporary
    :documentation "The private output root of the current launch.")
   (plan
    :initform nil :accessor scoped-lisp-worker-plan
    :documentation "The pending plan before the process monitor takes ownership.")
   (monitor
    :initform nil :accessor scoped-lisp-worker-monitor
    :documentation "The thread that releases this launch after process exit."))
  (:documentation "A worker with a fixed launch scope across protocol restarts."))

;; The pinned sbcl-workers version has no exit callback. Its process writer
;; runs before the handshake. Track that specific process, not the REPL name,
;; because cancellation detaches it before the asynchronous reap.
(defmethod (setf sbcl-workers::worker--process) :after (process (worker scoped-lisp-worker))
  (when (and process (scoped-lisp-worker-plan worker))
    (let ((plan      (scoped-lisp-worker-plan worker))
          (temporary (scoped-lisp-worker-temporary worker)))
      (setf (scoped-lisp-worker-monitor worker)
            (make-thread
             (lambda ()
               (loop while (uiop:process-alive-p process) do (sleep 0.05))
               (lisp-worker--release-plan plan temporary))
             :name "Lisp sandbox cleanup")
            (scoped-lisp-worker-plan worker) nil))))

(-> lisp-worker--release-plan (t pathname) null)
(defun lisp-worker--release-plan (plan temporary)
  "Release PLAN and its private TEMPORARY tree, including on launch failure."
  (unwind-protect
       (when plan (cl-exec-sandbox:sandbox-plan-cleanup plan))
    (platform-delete-directory-tree *platform* temporary :validate t :if-does-not-exist ':ignore))
  nil)

(-> lisp-worker--finish-launch (scoped-lisp-worker) null)
(defun lisp-worker--finish-launch (worker)
  "Wait for the detached process or release an unlaunched plan for WORKER."
  (when-let ((temporary (scoped-lisp-worker-temporary worker)))
    (if-let ((monitor (scoped-lisp-worker-monitor worker)))
      (bt:join-thread monitor)
      (lisp-worker--release-plan (scoped-lisp-worker-plan worker) temporary))
    (setf (scoped-lisp-worker-temporary worker) nil
          (scoped-lisp-worker-monitor worker) nil
          (scoped-lisp-worker-plan worker) nil))
  nil)

(-> lisp-worker--scope (configuration) list)
(defun lisp-worker--scope (configuration)
  "Snapshot the current channel authority without consuming one-shot shell grants."
  (let* ((*configuration* configuration)
         (context         *lisp-worker-context*)
         (broker          (and context (agent-observer-authority-broker (tool-context-observer context))))
         (channel         (and broker (conversation-identifier (tool-context-conversation context))))
         (mode            (if broker
                              (authority-broker-permission-mode broker channel)
                             (or (config :permission-mode configuration) ':ask)))
         (grants          (when broker
                            (remove-if-not (lambda (grant) (eq (getf grant :scope) ':session))
                                           (authority-broker-grants broker channel))))
         (network         (unless (eq mode ':full-access) (platform--sandbox-network grants))))
    (list :mode mode :channel channel :workspace (config :working-directory configuration)
          :writable-roots (when context (task-worktree-command-writable-roots context))
          :denied (unless (eq mode ':full-access) (platform-command-sandbox-deny-roots *platform*))
          :network network
          :proxy-port (when (and broker (eq network ':proxy-only)) (sandbox-proxy-port broker channel))
          :grants (if network (platform-session-grants grants) grants)
          :backend (when broker (authority-broker-sandbox-backend broker)))))

(-> lisp-worker--check-scope (sbcl-worker) null)
(defun lisp-worker--check-scope (worker)
  "Reject a stale or unscoped WORKER before a tool sends any protocol request."
  (when (and (typep worker 'scoped-lisp-worker)
             (or (scoped-lisp-worker-retired-p worker)
                 (not (equal (getf (scoped-lisp-worker-scope worker) :workspace)
                             (sbcl-workers:sbcl-worker-environment-working-directory
                              (sbcl-workers::worker--environment worker))))))
    (error 'worker-error :tool-name "lisp.worker" :message "The REPL was moved or stopped. Use lisp.reset."))
  (when (and *lisp-worker-context*
             (not (and (typep worker 'scoped-lisp-worker)
                       (equal (scoped-lisp-worker-scope worker)
                              (lisp-worker--scope (tool-context-configuration *lisp-worker-context*))))))
    (error 'worker-error :tool-name "lisp.worker"
                         :message "Lisp REPL permissions or workspace changed. Use lisp.reset."))
  nil)

(-> lisp-worker--launch-command (scoped-lisp-worker configuration (option pathname)) list)
(defun lisp-worker--launch-command (worker configuration core)
  "Prepare one launch of WORKER from CORE or the current pristine runtime."
  (lisp-worker--check-scope worker)
  (lisp-worker--finish-launch worker)
  (let* ((scope   (scoped-lisp-worker-scope worker))
         (command (if core
                      (list (sbcl-command) "--noinform" "--core" (namestring core) "--end-runtime-options")
                      (active-image-process-command configuration '("--worker")))))
    (if (eq (getf scope :mode) ':full-access)
        command
        (let ((temporary (platform-make-temporary-directory
                          *platform* (uiop:temporary-directory) "autolith-repl-")))
          (setf (scoped-lisp-worker-temporary worker) temporary
                (scoped-lisp-worker-plan worker)
                (platform-worker-plan :configuration  configuration
                                      :command        command
                                      :temporary      temporary
                                      :image-root     (configuration-lisp-image-root configuration)
                                      :writable-roots (getf scope :writable-roots)
                                      :grants         (getf scope :grants)
                                      :proxy-port     (getf scope :proxy-port)
                                      :backend        (getf scope :backend)))
          (platform-worker-plan-command (scoped-lisp-worker-plan worker))))))

;; The manager replaces the environment on workspace changes and rollback.
(defmethod (setf sbcl-workers::worker--environment) :around (environment (worker scoped-lisp-worker))
  (let ((configuration (sbcl-workers:sbcl-worker-environment-context environment)))
    (call-next-method
     (lisp-worker--environment
      configuration :command (lambda ()
                               (lisp-worker--launch-command worker configuration (scoped-lisp-worker-core worker))))
     worker)))

(-> lisp-worker--bind-scope (sbcl-worker configuration list) scoped-lisp-worker)
(defun lisp-worker--bind-scope (worker configuration scope)
  "Route both saved and pristine starts through the computed argv hook."
  ;; The library validates a saved image in SBCL-WORKER-CREATE but launches
  ;; its core directly. Retain the checked path and the handshake identity.
  (let ((core (if (typep worker 'scoped-lisp-worker)
                  (scoped-lisp-worker-core worker)
                  (sbcl-workers:sbcl-worker-core-pathname worker))))
    (change-class worker 'scoped-lisp-worker :scope scope :core core)
    (setf (sbcl-workers::worker--core-pathname worker) nil
          (sbcl-workers::worker--environment worker) (lisp-worker--environment configuration))
    worker))

(-> lisp-worker--initialize-scratch (scoped-lisp-worker) null)
(defun lisp-worker--initialize-scratch (worker)
  "Replace UIOP and ASDF paths cached in the heap with the current launch paths."
  (let* ((form  "(progn
                   (uiop:setup-temporary-directory)
                   (let ((cache (uiop:ensure-directory-pathname (uiop:getenv \"AUTOLITH_ASDF_CACHE\"))))
                     (setf (asdf/output-translations:output-translations)
                           (append (remove-if (lambda (rule) (eq (first rule) t))
                                              (asdf/output-translations:output-translations))
                                   (list (list t (merge-pathnames uiop:*wild-path* cache))))))
                   nil)")
         (reply (sbcl-worker-request worker ':eval (list :forms (list form)))))
    (unless (eq (getf (rest reply) :status) ':ok)
      (error 'worker-error :tool-name "lisp.worker"
                           :message (or (getf (rest reply) :message) "Cannot initialize private worker paths."))))
  nil)

(-> lisp-worker--start-scoped (scoped-lisp-worker) scoped-lisp-worker)
(defun lisp-worker--start-scoped (worker)
  "Start WORKER and release any failed launch before propagating its error."
  (with-recursive-lock-held ((sbcl-workers::worker--lock worker))
    (lisp-worker--check-scope worker)
    (unless (sbcl-worker-running-p worker)
      (let ((started-p nil))
        (unwind-protect
             (progn
               (sbcl-worker-start worker)
               (when (scoped-lisp-worker-temporary worker)
                 (lisp-worker--initialize-scratch worker))
               (setf started-p t))
          (unless started-p
            (sbcl-worker-stop worker)
            (lisp-worker--finish-launch worker)))))
    worker))

(-> lisp-worker--pool-start (sbcl-worker-pool string (option string)) sbcl-worker)
(defun lisp-worker--pool-start (pool name image)
  "Install the launch hook before the library can start NAME, including from IMAGE."
  (sbcl-workers::worker--validate-name name)
  (let ((worker
          (with-lock-held ((sbcl-workers::worker-pool--lock pool))
            (let* ((workers       (sbcl-workers::worker-pool--workers pool))
                   (environment   (sbcl-workers:sbcl-worker-pool-environment pool))
                   (configuration (if *lisp-worker-context*
                                      (tool-context-configuration *lisp-worker-context*)
                                      (sbcl-workers:sbcl-worker-environment-context environment))))
              (or (gethash name workers)
                  (setf (gethash name workers)
                        (lisp-worker--bind-scope
                         (sbcl-worker-create (lisp-worker--environment configuration) :name name
                                             :image-identifier (or image (pristine-lisp-image-identifier)))
                         configuration (lisp-worker--scope configuration))))))))
    (when (and image (not (equal image (sbcl-worker-used-image-identifier worker))))
      (error 'worker-error :tool-name "lisp.start" :message "Use lisp.reset to switch images."))
    (lisp-worker--start-scoped worker)))

(-> lisp-worker--retire (scoped-lisp-worker) null)
(defun lisp-worker--retire (worker)
  "Prevent further starts of WORKER and release its launch outside the pool lock."
  (with-recursive-lock-held ((sbcl-workers::worker--lock worker))
    (setf (scoped-lisp-worker-retired-p worker) t)
    (lisp-worker-stop worker)))

(-> lisp-worker--pool-stop (sbcl-worker-pool string &key (:if-missing keyword)) null)
(defun lisp-worker--pool-stop (pool name &key (if-missing ':error))
  "Stop NAME and wait for its sandbox cleanup before returning."
  (let ((worker (with-lock-held ((sbcl-workers::worker-pool--lock pool))
                  (let ((workers (sbcl-workers::worker-pool--workers pool)))
                    (prog1 (gethash name workers)
                      (remhash name workers))))))
    (cond
      (worker
       (lisp-worker--retire worker))
      ((eq if-missing ':error)
       (error 'worker-error :tool-name "lisp.stop" :message "No such Lisp REPL."))))
  nil)

(-> lisp-worker--single (sbcl-worker &key (:reset-image (option string))) sbcl-worker)
(defun lisp-worker--single (worker &key reset-image)
  "Bind a single stopped WORKER to the caller, or validate its existing scope."
  (with-recursive-lock-held ((sbcl-workers::worker--lock worker))
    (when reset-image
      (unless (equal reset-image (sbcl-worker-used-image-identifier worker))
        (error 'worker-error :tool-name "lisp.reset" :message "A single worker cannot switch images."))
      (lisp-worker-stop worker))
    (when (and *lisp-worker-context* (or reset-image (not (typep worker 'scoped-lisp-worker)))
               (not (sbcl-worker-running-p worker)))
      (let ((configuration (tool-context-configuration *lisp-worker-context*)))
        (lisp-worker--bind-scope worker configuration (lisp-worker--scope configuration))))
    (lisp-worker--check-scope worker)
    (cond
      ((typep worker 'scoped-lisp-worker)
       (lisp-worker--start-scoped worker))
      (reset-image
       (sbcl-worker-start worker))
      (t
       worker))))

(-> lisp-worker--stop-manager (t) null)
(defun lisp-worker--stop-manager (manager)
  "Stop MANAGER and wait for cleanup of its active plans."
  (typecase manager
    (sbcl-worker-pool
     (let ((workers (with-lock-held ((sbcl-workers::worker-pool--lock manager))
                     (let ((table (sbcl-workers::worker-pool--workers manager)))
                       (prog1 (loop for worker being the hash-values of table collect worker)
                         (clrhash table))))))
       (cleanup-each #'lisp-worker--retire workers)))
    (sbcl-worker
     (lisp-worker-stop manager))
    (t
     (sbcl-worker-manager-stop manager)))
  nil)


;;;; -- Host Publication of Worker Images --

(-> lisp-worker--probe-image (scoped-lisp-worker string pathname) null)
(defun lisp-worker--probe-image (worker identifier core)
  "Check the identity and protocol of CORE in a fresh sandbox before publication."
  (let* ((environment   (sbcl-workers::worker--environment worker))
         (configuration (sbcl-workers:sbcl-worker-environment-context environment))
         (probe (lisp-worker--bind-scope
                 (sbcl-workers::worker--create-record environment :name "image-probe"
                                                       :image-identifier identifier :core-pathname core)
                 configuration (scoped-lisp-worker-scope worker))))
    (unwind-protect
         (progn
           (lisp-worker--start-scoped probe)
           (let ((response (rest (sbcl-worker-request probe ':eval '(:forms ("(+ 20 22)"))))))
             (unless (and (eq (getf response :status) ':ok) (equal (getf response :values) '("42")))
               (error 'lisp-image-error :tool-name "lisp.save-image" :stage ':probe :pathname core
                                        :message "The saved worker failed its protocol probe."))))
      (lisp-worker-stop probe)))
  nil)

(-> lisp-worker--save-scoped
    (scoped-lisp-worker &key (:environment sbcl-worker-environment) (:identifier string) (:note string))
    sbcl-worker-image)
(defun lisp-worker--save-scoped (worker &key environment identifier note)
  "Save in private scratch and publish a host-owned copy after a sandboxed probe."
  (let* ((staging (sbcl-workers:sbcl-worker-image-staging-directory environment identifier))
         (core    (merge-pathnames "worker.core" staging))
         (parent  (sbcl-worker-used-image-identifier worker))
         (source  (merge-pathnames (format nil "~A.core" (make-identifier))
                                   (scoped-lisp-worker-temporary worker))))
    (sbcl-workers::worker-image--validate-publication parent note core)
    (unwind-protect
         (let ((reply (sbcl-worker-request worker ':save-image
                                           (list :pathname (namestring source) :identifier identifier))))
           (unless (eq (getf (rest reply) :status) ':ok)
             (error 'lisp-image-error :tool-name "lisp.save-image" :stage ':save :pathname source
                                      :message (or (getf (rest reply) :message) "The worker could not save its heap.")))
           (ensure-directories-exist core)
           (with-open-stream (input (platform-open-regular-file *platform* source :follow-links-p nil))
             (with-open-file (output core :direction ':output :if-exists ':error :element-type '(unsigned-byte 8))
               (uiop:copy-stream-to-stream input output :element-type '(unsigned-byte 8))))
           (lisp-worker--probe-image worker identifier core)
           (sbcl-workers::worker-image--publish-saved-core
            environment :identifier identifier :parent-identifier parent :note note :staging-directory staging))
      (when (probe-file source) (platform-delete-file *platform* source))
      (platform-delete-directory-tree *platform* staging :validate t :if-does-not-exist ':ignore))))
