(in-package #:autolith)

;;;; -- Connection Pool and Discovery State --

(defstruct (mcp-discovery (:constructor mcp-discovery--create (pool key)))
  "Discovery bookkeeping. Never hold LOCK during network operations."
  (pool nil :type (option mcp-manager-pool))
  (key nil :type list)
  (lock (make-lock "MCP discovery state"))
  (startup-lock (make-lock "MCP required discovery"))
  (required-ready-p nil :type boolean)
  (entries nil :type list)
  (workers nil :type list)
  (worker-count 0 :type (integer 0 4))
  (refreshing-p nil :type boolean)
  (leases 0 :type (integer 0))
  (stopped-p nil :type boolean))

(defstruct (mcp-discovery-entry (:constructor mcp-discovery-entry--create (runtime)))
  "One runtime, its last completed observation, and its pending work."
  runtime
  (lock (make-lock "MCP discovery operation"))
  snapshot
  instructions
  client
  (schema-bytes 0 :type (integer 0))
  (pending-p nil :type (member nil t :running)))

(-> mcp-manager-pooled-p (mcp-manager) boolean)
(defun mcp-manager-pooled-p (manager)
  "Return whether MANAGER is leased to independent tool registries."
  (let ((discovery (mcp-manager-discovery manager)))
    (and discovery (mcp-discovery-pool discovery) t)))

(-> mcp-manager--discovery-observations (mcp-manager) list)
(defun mcp-manager--discovery-observations (manager)
  "Copy published (RUNTIME SNAPSHOT INSTRUCTIONS CLIENT) tuples without waiting for I/O."
  (let ((discovery (mcp-manager-discovery manager)))
    (with-lock-held ((mcp-discovery-lock discovery))
      (loop for entry in (mcp-discovery-entries discovery)
            collect
            (list (mcp-discovery-entry-runtime entry)
                  (mcp-discovery-entry-snapshot entry)
                  (mcp-discovery-entry-instructions entry)
                  (mcp-discovery-entry-client entry))))))

(-> mcp-discovery--entry (mcp-discovery mcp-server-runtime) mcp-discovery-entry)
(defun mcp-discovery--entry (discovery runtime)
  "Return DISCOVERY's immutable entry identity for RUNTIME."
  (or (find runtime (mcp-discovery-entries discovery) :key #'mcp-discovery-entry-runtime)
      (mcparen:mcp-managed-error runtime nil "Missing discovery entry for an MCP runtime.")))

(-> mcp-discovery--reserve-schema (mcp-manager mcp-server-runtime (integer 0)) null)
(defun mcp-discovery--reserve-schema (manager runtime bytes)
  "Reserve BYTES atomically against all other published or in-flight schemas."
  (let* ((discovery (mcp-manager-discovery manager))
         (entry     (mcp-discovery--entry discovery runtime))
         (limit     (or (mcparen:mcp-manager-maximum-schema-bytes manager)
                        *mcp-maximum-retained-input-schema-bytes*)))
    (with-lock-held ((mcp-discovery-lock discovery))
      (let ((allocated (loop for other in (mcp-discovery-entries discovery)
                             unless (eq entry other)
                               sum (mcp-discovery-entry-schema-bytes other))))
        (when (> (+ allocated bytes) limit)
          (mcparen:mcp-managed-budget-error runtime
                                           :resource  ':input-schema-bytes
                                           :allocated allocated
                                           :requested bytes
                                           :limit     limit))
        ;; A retry must not release space still charged to the previous snapshot.
        (setf (mcp-discovery-entry-schema-bytes entry)
              (max bytes (mcp-discovery-entry-schema-bytes entry))))))
  nil)

(-> mcp-discovery--publish (mcp-discovery mcp-discovery-entry) null)
(defun mcp-discovery--publish (discovery entry)
  "Publish one completed observation. The caller owns ENTRY's operation lock."
  (multiple-value-bind (snapshot client)
      (mcp-tools--runtime-observation (mcp-discovery-entry-runtime entry))
    (let ((instructions (and (eq (mcparen:mcp-discovery-snapshot-state snapshot) ':ready)
                             (mcp-client-instructions client))))
      (with-lock-held ((mcp-discovery-lock discovery))
        (unless (mcp-discovery-stopped-p discovery)
          (setf (mcp-discovery-entry-schema-bytes entry)
                (mcparen:mcp-discovery-snapshot-schema-bytes snapshot)
                (mcp-discovery-entry-snapshot entry) snapshot
                (mcp-discovery-entry-instructions entry) instructions
                (mcp-discovery-entry-client entry) client)))))
  nil)

(-> mcp-discovery--connect (mcp-discovery mcp-discovery-entry &key (:signal-p boolean)) null)
(defun mcp-discovery--connect (discovery entry &key signal-p)
  "Connect only ENTRY, sharing its attempt with explicit users of that server."
  (with-lock-held ((mcp-discovery-entry-lock entry))
    (let ((runtime (mcp-discovery-entry-runtime entry)))
      (unwind-protect
           (handler-case
               (progn
                 (when (mcp-discovery-stopped-p discovery)
                   (mcparen:mcp-managed-error runtime nil "The MCP manager is retired."))
                 (when (and (eq (mcp-server-runtime-state runtime) ':failed)
                            (not (mcp-server-runtime-tools-stale-p runtime)))
                   (error (mcparen:mcp-managed-cached-error runtime)))
                 (mcparen:mcp-server-runtime--connect runtime))
             (mcparen:mcp-managed-server-error (condition)
               (when signal-p (error condition))))
        (mcp-discovery--publish discovery entry))))
  nil)

(-> mcp-manager--start-required (mcp-manager) null)
(defun mcp-manager--start-required (manager)
  "Synchronously discover required servers once before exposing MANAGER."
  (let ((discovery (mcp-manager-discovery manager)))
    (with-lock-held ((mcp-discovery-startup-lock discovery))
      (unless (mcp-discovery-required-ready-p discovery)
        (dolist (entry (mcp-discovery-entries discovery))
          (when (mcparen:mcp-managed-required-p (mcp-discovery-entry-runtime entry))
            (mcp-discovery--connect discovery entry :signal-p t)))
        (setf (mcp-discovery-required-ready-p discovery) t))))
  nil)

(-> mcp-discovery--worker (mcp-discovery) null)
(defun mcp-discovery--worker (discovery)
  "Discover queued entries until no work is available or the manager retires."
  (loop for entry = (with-lock-held ((mcp-discovery-lock discovery))
                      (let ((next (unless (or (mcp-discovery-stopped-p discovery)
                                              (mcp-discovery-refreshing-p discovery))
                                    (find t (mcp-discovery-entries discovery)
                                          :key #'mcp-discovery-entry-pending-p))))
                        (if next
                            (setf (mcp-discovery-entry-pending-p next) ':running)
                            (decf (mcp-discovery-worker-count discovery)))
                        next))
        while entry
        do (unwind-protect
               (handler-case (mcp-discovery--connect discovery entry)
                 (serious-condition () nil))
             (with-lock-held ((mcp-discovery-lock discovery))
               (setf (mcp-discovery-entry-pending-p entry) nil))))
  nil)

(-> mcp-manager--schedule-discovery (mcp-manager) null)
(defun mcp-manager--schedule-discovery (manager)
  "Queue optional untouched or notification-dirty entries without taking a runtime lock."
  (let ((discovery (mcp-manager-discovery manager)))
    (with-lock-held ((mcp-discovery-lock discovery))
      (unless (or (mcp-discovery-stopped-p discovery) (mcp-discovery-refreshing-p discovery))
        (dolist (entry (mcp-discovery-entries discovery))
          (let ((runtime  (mcp-discovery-entry-runtime entry))
                (snapshot (mcp-discovery-entry-snapshot entry)))
            (when (and (not (mcparen:mcp-managed-required-p runtime))
                       (not (mcp-discovery-entry-pending-p entry))
                       (or (null snapshot)
                           (< (mcparen:mcp-discovery-snapshot-discovered-version snapshot)
                              (mcp-server-runtime-tools-change-version runtime))))
              (setf (mcp-discovery-entry-pending-p entry) t))))
        (let ((workers (remove-if-not #'thread-alive-p (mcp-discovery-workers discovery))))
          (setf (mcp-discovery-workers discovery) workers)
          (dotimes (index (min (- 4 (mcp-discovery-worker-count discovery))
                              (count t (mcp-discovery-entries discovery)
                                     :key #'mcp-discovery-entry-pending-p)))
            (push (make-thread (lambda () (mcp-discovery--worker discovery))
                               :name "MCP discovery")
                  (mcp-discovery-workers discovery))
            (incf (mcp-discovery-worker-count discovery)))))))
  nil)

(-> mcp-manager--stop-discovery (mcp-manager) null)
(defun mcp-manager--stop-discovery (manager)
  "Stop queued work, wait for bounded in-flight exchanges, then close clients."
  (let* ((discovery (mcp-manager-discovery manager))
         (workers   (with-lock-held ((mcp-discovery-lock discovery))
                      (setf (mcp-discovery-stopped-p discovery) t)
                      (mcp-discovery-workers discovery))))
    (unwind-protect
         (progn
           (dolist (worker workers)
             (join-thread worker))
           (with-lock-held ((mcp-discovery-startup-lock discovery))
             (mcp-manager-close manager)))
      (with-lock-held ((mcp-discovery-lock discovery))
        (setf (mcp-discovery-workers discovery) nil)
        (dolist (entry (mcp-discovery-entries discovery))
          (setf (mcp-discovery-entry-pending-p entry) nil
                (mcp-discovery-entry-snapshot entry) nil
                (mcp-discovery-entry-instructions entry) nil
                (mcp-discovery-entry-client entry) nil
                (mcp-discovery-entry-schema-bytes entry) 0)))))
  nil)

(-> mcp-manager-pool--retire (mcp-manager-pool mcp-manager) null)
(defun mcp-manager-pool--retire (pool manager)
  "Mark MANAGER retired and enqueue bounded close without network under POOL's lock."
  (let ((discovery (mcp-manager-discovery manager)))
    (with-lock-held ((mcp-discovery-lock discovery))
      (setf (mcp-discovery-stopped-p discovery) t))
    (push (make-thread (lambda ()
                         (handler-case (mcp-manager--stop-discovery manager)
                            (serious-condition (condition) condition)))
                       :name "MCP connection cleanup")
          (mcp-manager-pool-retired pool)))
  nil)

(-> mcp-manager-pool-drain (mcp-manager-pool) null)
(defun mcp-manager-pool-drain (pool)
  "Join retired MCP managers before checkpointing; leave POOL reusable."
  (let ((retired (with-lock-held ((mcp-manager-pool-lock pool))
                   (copy-list (mcp-manager-pool-retired pool))))
        (failure nil))
    (dolist (thread retired)
      (let ((condition (join-thread thread)))
        (when condition (setf failure (or failure condition)))))
    (with-lock-held ((mcp-manager-pool-lock pool))
      (setf (mcp-manager-pool-retired pool)
            (set-difference (mcp-manager-pool-retired pool) retired :test #'eq)))
    (when failure (error failure)))
  nil)

(-> mcp-manager-pool-close (mcp-manager-pool) null)
(defun mcp-manager-pool-close (pool)
  "Reject further acquisitions and drain all connections owned by POOL."
  (with-lock-held ((mcp-manager-pool-lock pool))
    (unless (mcp-manager-pool-closed-p pool)
      (setf (mcp-manager-pool-closed-p pool) t)
      (maphash (lambda (key manager)
                 (declare (ignore key))
                 (mcp-manager-pool--retire pool manager))
               (mcp-manager-pool-managers pool))
      (clrhash (mcp-manager-pool-managers pool))))
  (mcp-manager-pool-drain pool))

(-> mcp-manager-pool--release (mcp-manager) null)
(defun mcp-manager-pool--release (manager)
  "Release one lease and retire MANAGER on the final release."
  (let* ((discovery (mcp-manager-discovery manager))
         (pool      (mcp-discovery-pool discovery)))
    (with-lock-held ((mcp-manager-pool-lock pool))
      (when (and (zerop (decf (mcp-discovery-leases discovery)))
                 (not (mcp-manager-pool-closed-p pool)))
        (remhash (mcp-discovery-key discovery) (mcp-manager-pool-managers pool))
        (setf (mcp-manager-pool-retired pool)
              (remove-if (lambda (thread)
                           (and (not (thread-alive-p thread)) (null (join-thread thread))))
                         (mcp-manager-pool-retired pool)))
        (mcp-manager-pool--retire pool manager))))
  nil)

(-> mcp-tools--call-runtime (mcp-server-runtime function) t)
(defun mcp-tools--call-runtime (runtime function)
  "Use a deferred manager's one target runtime, not a manager-wide connection scan."
  (let* ((manager   (mcp-server-runtime-manager runtime))
         (discovery (and (typep manager 'mcp-manager) (mcp-manager-discovery manager))))
    (if discovery
        (mcparen:mcp-managed-call-with-scope
         runtime (lambda ()
                   (mcp-discovery--connect discovery (mcp-discovery--entry discovery runtime)
                                           :signal-p t)
                   (funcall function (mcp-server-runtime-client runtime))))
        (mcparen:mcp-server-runtime-call runtime function))))


;;;; -- Registry Leases and Publication --

(-> mcp-tools--environment-binding-key (list) list)
(defun mcp-tools--environment-binding-key (bindings)
  "Compare credential references, never resolved credentials."
  (mapcar (lambda (binding)
            (list (mcp-environment-binding-target binding)
                  (mcp-environment-binding-source binding)))
          bindings))

(-> mcp-tools--transport-key (mcp-transport-configuration) list)
(defun mcp-tools--transport-key (transport)
  "Compare native transport policy structurally; unknown subclasses compare by identity."
  (case (type-of transport)
    (mcp-stdio-transport-configuration
     (list ':stdio (mcp-stdio-configuration-command transport)
           (mcp-stdio-configuration-arguments transport)
           (mcp-stdio-configuration-directory transport)
           (mcp-tools--environment-binding-key (mcp-stdio-configuration-environment-bindings transport))))
    (mcp-http-transport-configuration
     (list ':http (mcp-http-configuration-url transport)
           (mcp-http-configuration-connect-timeout-seconds transport)
           (mcp-tools--environment-binding-key (mcp-http-configuration-header-bindings transport))))
    (otherwise
     (list transport))))

(-> mcp-manager--pool-key (configuration list) list)
(defun mcp-manager--pool-key (configuration registrations)
  "Compare the workspace and its ordered effective server policies."
  (cons (config :working-directory configuration)
        (mapcar (lambda (registration)
                  (let ((server (mcp-server-registration-configuration registration)))
                    (list (mcp-server-registration-source registration)
                          (mcp-server-configuration-name server)
                          (mcp-tools--transport-key (mcp-server-configuration-transport server))
                          (mcp-server-configuration-required-p server)
                          (mcp-server-configuration-startup-timeout-seconds server)
                          (mcp-server-configuration-tool-timeout-seconds server)
                          (mcp-server-configuration-approval-policy server)
                          (mcp-server-configuration-trusted-read-only-tools server))))
                registrations)))

(-> mcp-manager-pool--acquire
    (mcp-manager-pool configuration &key (:registrations list) (:key list)) mcp-manager)
(defun mcp-manager-pool--acquire (pool configuration &key registrations key)
  "Publish one lazy manager under POOL's lock, then satisfy the required barrier."
  (let ((manager
          (with-lock-held ((mcp-manager-pool-lock pool))
            (when (mcp-manager-pool-closed-p pool)
              (error 'tool-error :message "The MCP connection pool is closed." :tool-name "mcp"))
            (let ((manager (gethash key (mcp-manager-pool-managers pool))))
              (unless manager
                (let* ((discovery (mcp-discovery--create pool key))
                       (runtimes  (mapcar #'funcall (mcp-manager--server-factories configuration registrations))))
                  (setf manager (make-instance 'mcp-manager :configuration configuration
                                                           :discovery discovery :runtimes runtimes)
                        (mcp-discovery-entries discovery) (mapcar #'mcp-discovery-entry--create runtimes)
                        (gethash key (mcp-manager-pool-managers pool)) manager)))
              (incf (mcp-discovery-leases (mcp-manager-discovery manager)))
              manager))))
    (let ((completed-p nil))
      (unwind-protect
           (progn (mcp-manager--start-required manager)
                  (setf completed-p t)
                  manager)
        (unless completed-p (mcp-manager-pool--release manager))))))

(-> mcp-registry-binding-release (mcp-registry-binding) null)
(defun mcp-registry-binding-release (binding)
  "Release this registry's lease once, even if both quiesce and close run."
  (when (mcp-registry-binding-lease-active-p binding)
    (setf (mcp-registry-binding-lease-active-p binding) nil)
    (mcp-manager-pool--release (mcp-registry-binding-manager binding)))
  nil)

(-> mcp-tool-registry-drain (tool-registry) null)
(defun mcp-tool-registry-drain (registry)
  "Wait for all retired MCP work associated with REGISTRY before checkpointing."
  (when-let ((manager (mcp-tool-registry-manager registry)))
    (when (mcp-manager-pooled-p manager)
      (mcp-manager-pool-drain (mcp-discovery-pool (mcp-manager-discovery manager)))))
  nil)

(-> mcp-tool-registry--install-lease (tool-registry mcp-manager) tool-registry)
(defun mcp-tool-registry--install-lease (registry manager)
  "Transfer the acquired lease to REGISTRY or release it on failed installation."
  (let ((binding nil) (completed-p nil))
    (unwind-protect
         (progn
           (setf binding (mcp-tool-registry-bind-manager registry manager)
                 (mcp-registry-binding-lease-active-p binding) t)
           (mcp-tool-registry-register-manager registry manager :binding binding)
           (mcp-manager--schedule-discovery manager)
           (setf completed-p t)
           registry)
      (unless completed-p
        (if binding (mcp-registry-binding-release binding) (mcp-manager-pool--release manager))))))

(-> mcp-tool-registry--augment-deferred
    (tool-registry configuration mcp-manager-pool) (values tool-registry mcp-manager))
(defun mcp-tool-registry--augment-deferred (registry configuration pool)
  "Bind a scoped shared manager, deferring optional server network work."
  (let* ((registrations (mcp-server-registrations))
         (manager       (mcp-manager-pool--acquire pool configuration :registrations registrations
                                                  :key                               (mcp-manager--pool-key configuration registrations))))
    (values (mcp-tool-registry--install-lease registry manager) manager)))

(-> mcp-tool-registry--resume-lease (tool-registry) null)
(defun mcp-tool-registry--resume-lease (registry)
  "Restore a quiesced registry's exact registration snapshot, not ambient globals."
  (let* ((binding   (mcp-tool-registry-binding registry))
         (old       (mcp-registry-binding-manager binding))
         (discovery (mcp-manager-discovery old)))
    (unless (mcp-registry-binding-lease-active-p binding)
      (let* ((registrations
               (mapcar (lambda (runtime)
                         (make-instance 'mcp-server-registration
                                        :configuration (mcp-server-runtime-configuration runtime)
                                        :source        (mcp-server-runtime-registration-source runtime)))
                       (mcp-manager-runtimes old)))
             (manager (mcp-manager-pool--acquire (mcp-discovery-pool discovery)
                                                (mcp-manager-configuration old)
                                                :registrations registrations
                                                :key           (mcp-discovery-key discovery))))
        (unwind-protect
             (mcp-tool-registry--replace-dynamic-tools registry old nil)
          (mcp-tool-registry--install-lease registry manager)))))
  nil)

(-> mcp-manager--instruction-observations (mcp-manager) list)
(defun mcp-manager--instruction-observations (manager)
  "Read instructions without waiting for background discovery."
  (if (mcp-manager-discovery manager)
      (loop for (runtime snapshot instructions) in (mcp-manager--discovery-observations manager)
            when snapshot collect (list runtime instructions))
      (loop for runtime in (mcp-manager-runtimes manager)
            append (with-lock-held ((mcp-server-runtime-lock runtime))
                     (when (eq (mcp-server-runtime-state runtime) ':ready)
                       (list (list runtime (mcp-client-instructions (mcp-server-runtime-client runtime)))))))))

(-> mcp-tool-registry--reconcile-published (tool-registry mcp-registry-binding) boolean)
(defun mcp-tool-registry--reconcile-published (registry binding)
  "Update REGISTRY on its owning thread from completed, immutable observations."
  (let* ((manager      (mcp-registry-binding-manager binding))
         (observations (mcp-manager--discovery-observations manager))
         (revisions    (mapcar (lambda (observation)
                                 (when-let ((snapshot (second observation)))
                                   (mcparen:mcp-discovery-snapshot-revision snapshot)))
                               observations)))
    (unless (equal revisions (mcp-registry-binding-reconciled-revisions binding))
      (mcp-tool-registry--replace-dynamic-tools
       registry manager
       (loop for (runtime snapshot nil client) in observations
             append (mcp-tools--project-runtime-tools runtime manager snapshot :client client :binding binding)))
      (setf (mcp-registry-binding-reconciled-revisions binding) revisions)
      t)))

(-> mcp-discovery--refresh-ordered (mcp-manager mcp-discovery list) null)
(defun mcp-discovery--refresh-ordered (manager discovery entries)
  "Hold each entry's operation lock while McParen applies required-first budgets."
  (if entries
      (with-lock-held ((mcp-discovery-entry-lock (first entries)))
        (mcp-discovery--refresh-ordered manager discovery (rest entries)))
      (let ((*mcp-serialized-discovery-manager* manager))
        (unwind-protect
             (with-lock-held ((mcp-manager-lock manager))
               (dolist (entry (mcp-discovery-entries discovery))
                 (mcp-server-runtime-request-tool-refresh (mcp-discovery-entry-runtime entry)))
               (mcp-manager--connect-runtimes manager))
          (dolist (entry (mcp-discovery-entries discovery))
            (mcp-discovery--publish discovery entry)))))
  nil)

(-> mcp-manager--refresh-deferred (mcp-manager) null)
(defun mcp-manager--refresh-deferred (manager)
  "Run explicit rediscovery without overlap with the background queue."
  (let ((discovery (mcp-manager-discovery manager)))
    (with-lock-held ((mcp-discovery-startup-lock discovery))
      (let ((workers (with-lock-held ((mcp-discovery-lock discovery))
                       (setf (mcp-discovery-refreshing-p discovery) t)
                       (mcp-discovery-workers discovery))))
        (unwind-protect
             (progn
               (dolist (worker workers) (join-thread worker))
               (unless (mcp-discovery-stopped-p discovery)
                 (mcp-discovery--refresh-ordered manager discovery (mcp-discovery-entries discovery))))
          (with-lock-held ((mcp-discovery-lock discovery))
            (dolist (entry (mcp-discovery-entries discovery))
              (setf (mcp-discovery-entry-pending-p entry) nil))
            (setf (mcp-discovery-refreshing-p discovery) nil))))))
  nil)

(-> mcp-manager--required-refresh-p (mcp-manager) boolean)
(defun mcp-manager--required-refresh-p (manager)
  "Signal cached required failures and detect required runtimes needing rediscovery."
  (let ((refresh-p nil))
    (dolist (entry (mcp-discovery-entries (mcp-manager-discovery manager)))
      (let ((runtime (mcp-discovery-entry-runtime entry)))
        (when (mcparen:mcp-managed-required-p runtime)
          (with-lock-held ((mcp-discovery-entry-lock entry))
            (let ((state (with-lock-held ((mcp-server-runtime-lock runtime))
                           (mcp-server-runtime-state runtime))))
              (cond
                ((eq state ':failed)
                 (error (mcparen:mcp-managed-cached-error runtime)))
                ((or (not (eq state ':ready)) (mcp-server-runtime-tools-stale-p runtime))
                 (setf refresh-p t))))))))
    refresh-p))

(-> mcp-tool-registry--refresh-deferred
    (tool-registry mcp-registry-binding &key (:only-dirty-p boolean)) boolean)
(defun mcp-tool-registry--refresh-deferred (registry binding &key only-dirty-p)
  "Reconcile completed data, synchronously refreshing only on explicit or required demand."
  (let ((manager (mcp-registry-binding-manager binding)))
    (when (mcp-registry-binding-lease-active-p binding)
      (if (and only-dirty-p (not (mcp-manager--required-refresh-p manager)))
          (mcp-manager--schedule-discovery manager)
          (mcp-manager--refresh-deferred manager))
      (mcp-tool-registry--reconcile-published registry binding))))

(-> mcp-tools--collect (mcp-manager &key (:server-name (option string)) (:list-function function))
    (values list list))
(defun mcp-tools--collect (manager &key server-name list-function)
  "List metadata through the explicitly selected servers, without unrelated discovery."
  (if (mcp-manager-discovery manager)
      (let ((selected  (if server-name
                           (list (mcp-manager--runtime-required manager server-name))
                           (mcp-manager-runtimes manager)))
            (successes nil)
            (failures  nil))
        (dolist (runtime selected)
          (handler-case
              (push (cons runtime
                          (mcp-tools--call-runtime
                           runtime (lambda (client)
                                     (mcparen:mcp-managed-project-result runtime
                                                                         (funcall list-function client)))))
                    successes)
            (mcparen:mcp-managed-server-error (condition)
              (push (cons runtime (mcparen:mcp-managed-failure runtime condition)) failures))))
        (values (nreverse successes) (nreverse failures)))
      (mcparen:mcp-manager-collect manager :server-name server-name :list-function list-function)))
