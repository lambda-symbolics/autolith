(in-package #:autolith)

;;;; -- Catalogue and Sidebar Freshness Tests --

(-> world-sidebar-tests--await (world-sidebar function) boolean)
(defun world-sidebar-tests--await (sidebar predicate)
  "Apply staged observations until PREDICATE recognizes the desired presentation."
  (not (null (task-tests--wait-until (lambda () (screen-panel-refresh sidebar) (funcall predicate)) 5))))

(-> test-world-sidebar-freshness () null)
(defun test-world-sidebar-freshness ()
  "Test that the sidebar marks rows stale after a malformed page and retries once.
Test that the sidebar recovers when shown again."
  (with-test-configuration (configuration)
    (world-tests--persisted-conversation configuration "bfirst1" 1000)
    (world-server--reconcile configuration)
    (let* ((clock     0)
           (requests  0)
           (retry     (sb-thread:make-semaphore))
           (catalogue (world-catalogue-create
                       configuration :statuses-function
                       (lambda () '((:session-id "bfirst1" :state :idle :terminal-attached-p t :message-count 5)))))
           (sidebar   (world-sidebar-create
                       (lambda (operation arguments)
                         (ecase operation
                           (:catalogue
                             (case (incf requests)
                               (2
                                '(:kind :full :revision 2 :topology-revision 2 :offset 0
                                  :records ((:kind :workspace :key "invalid" :name 42 :path "/workspace"))))
                               (3
                                (sb-thread:wait-on-semaphore retry)
                                (error "private response payload"))
                               (otherwise
                                (apply #'world-catalogue-page catalogue arguments))))))
                       :clock-function (lambda () clock))))
      (world-sidebar-start sidebar)
      (unwind-protect
           (progn
             (world-sidebar-invalidate sidebar nil)
             (test-assert (world-sidebar-tests--await
                           sidebar (lambda () (world-sidebar-tests--entry sidebar "bfirst1")))
                          "A successful full read exposes a durable channel.")
             (let* ((position (position "bfirst1" (world-sidebar-tests--keys sidebar) :test #'equal))
                    (topology (sidebar-index-topology (world-sidebar-index sidebar))))
               (setf (world-sidebar-selected sidebar) position)
               (world-sidebar-invalidate sidebar '(:status))
               (test-assert (world-sidebar-tests--await sidebar (lambda () (world-sidebar-failure sidebar)))
                            "The sidebar reports a failure if the reply contains a non-string workspace name.")
               (let ((row (world-sidebar-tests--entry sidebar "bfirst1")))
                 (test-assert (and (eq (sidebar-channel-state row) ':unknown)
                                   (not (sidebar-channel-attached-p row))
                                   (= position (world-sidebar-selected sidebar))
                                   (= 0 (world-sidebar-last-success-at sidebar))
                                   (not (search "payload" (world-sidebar-failure sidebar))))
                              "Stale rows keep their selection without claiming live attachment or exposing error payloads."))
               (let ((first-failure (world-sidebar-failure sidebar)))
                 (sb-thread:signal-semaphore retry)
                 (test-assert (world-sidebar-tests--await
                               sidebar (lambda () (let ((failure (world-sidebar-failure sidebar)))
                                                    (and failure (not (equal failure first-failure))))))
                              "One automatic retry failed and published its own stale observation."))
               (test-assert (= requests 3) "The gatherer stopped requesting pages after the retry failed.")
               (setf clock 12)
               (world-catalogue-invalidate catalogue '(:status))
               (screen-panel-set-visible sidebar nil)
               (screen-panel-set-visible sidebar t)
               (test-assert (world-sidebar-tests--await
                             sidebar (lambda () (eql clock (world-sidebar-last-success-at sidebar))))
                            "Showing the stale sidebar recovers without a new client invalidation.")
               (test-assert (and (not (world-sidebar-failure sidebar))
                                 (sidebar-channel-attached-p (world-sidebar-tests--entry sidebar "bfirst1"))
                                 (eq topology (sidebar-index-topology (world-sidebar-index sidebar))))
                            "A status update restores runtime observations using the existing topology.")
               (world-sidebar-disconnected sidebar)
               (test-assert (world-sidebar-tests--await
                             sidebar (lambda () (eq (sidebar-channel-state
                                                     (world-sidebar-tests--entry sidebar "bfirst1")) ':unknown)))
                            "Disconnection marks existing rows unknown without contacting the server.")))
        (sb-thread:signal-semaphore retry)
        (world-sidebar-stop sidebar))))
  nil)

(-> test-world-sidebar-first-failure () null)
(defun test-world-sidebar-first-failure ()
  "Test that an initial read failure exposes no successful observation."
  (let ((sidebar (world-sidebar-create (lambda (&rest arguments)
                                        (declare (ignore arguments))
                                        (error "unavailable")))))
    (world-sidebar-start sidebar)
    (unwind-protect
         (progn
           (world-sidebar-invalidate sidebar nil)
           (test-assert (and (world-sidebar-tests--await sidebar (lambda () (world-sidebar-failure sidebar)))
                             (null (world-sidebar-entries sidebar))
                             (null (world-sidebar-last-success-at sidebar)))
                        "The first failure appears without successful rows or timestamp."))
      (world-sidebar-stop sidebar)))
  nil)

(-> test-world-sidebar-gathers-apart () null)
(defun test-world-sidebar-gathers-apart ()
  "Test that expired continuations restart without publishing partial rows."
  (let* ((arrived (sb-thread:make-semaphore))
         (resume  (sb-thread:make-semaphore))
         (trace   nil)
         (sidebar (world-sidebar-create
                   (lambda (operation arguments)
                     (assert (eq operation ':catalogue))
                     (push arguments trace)
                     (ecase (length trace)
                       (1
                        '(:kind :full :revision 1 :topology-revision 1 :offset 0 :next-offset 1
                          :records ((:kind :home :channel-id "expired"))))
                       (2
                        (sb-thread:signal-semaphore arrived)
                        (sb-thread:wait-on-semaphore resume)
                        '(:kind :full :revision 2 :topology-revision 2 :offset 1 :stale-p t))
                       (3
                        '(:kind :full :revision 2 :topology-revision 2 :offset 0
                          :records ((:kind :home :channel-id "current")))))))))
    (world-sidebar-start sidebar)
    (unwind-protect
         (progn
           (world-sidebar-invalidate sidebar nil)
           (test-assert (sb-thread:wait-on-semaphore arrived :timeout 5)
                        "The worker starts a continuation before publishing any rows.")
           (screen-panel-refresh sidebar)
           (test-assert (null (world-sidebar-entries sidebar)) "A pending RPC does not block or expose an incomplete snapshot.")
           (sb-thread:signal-semaphore resume)
           (test-assert (world-sidebar-tests--await sidebar (lambda () (world-sidebar-tests--entry sidebar "current")))
                        "The fresh complete catalogue replaces the expired partial pages.")
           (test-assert (and (equal (mapcar (lambda (arguments) (getf arguments :offset)) trace) '(0 1 0))
                             (null (getf (first trace) :revision))
                             (null (getf (first trace) :status-only-p))
                             (equal (world-sidebar-tests--keys sidebar) '("current")))
                        "The restart is unconditional and excludes the expired row."))
      (sb-thread:signal-semaphore resume)
      (world-sidebar-stop sidebar)))
  nil)

(-> test-world-catalogue-pages () null)
(defun test-world-catalogue-pages ()
  "Test that bounded pages retain one revision across live status changes."
  (with-test-configuration (configuration)
    (let* ((home      (world-ensure-inbox configuration))
           (workspace (channel-workspace home))
           (title     (make-string 1024 :initial-element #\λ))
           (statuses  (loop for index below 45
                            collect (list :session-id (format nil "host-~D" index) :state ':idle
                                           :cwd workspace :conversation-title title :message-count index
                                           :model "host-model")))
           (reads     0)
           (catalogue (world-catalogue-create configuration :statuses-function
                                              (lambda () (incf reads) statuses)))
           (first     (world-catalogue-page catalogue :details-p t))
           (revision  (getf first :revision))
           (topology  (getf first :topology-revision)))
      (test-assert (and (getf first :next-offset) (eq (getf first :kind) ':full))
                   "Multibyte labels require a continuation before reaching the record limit.")
      (test-assert (getf (world-catalogue-page catalogue :revision revision) :unchanged-p)
                   "An unchanged conditional read skips observation.")
      (setf (getf (first statuses) :state) ':working)
      (world-catalogue-invalidate catalogue '(:status) :channel-id "host-0")
      (let ((seen nil))
        (loop for page = first then (world-catalogue-page catalogue :offset offset :revision revision
                                                                   :topology-revision topology :details-p t)
              for offset = (getf page :next-offset)
              do (test-assert (and (<= (world-catalogue--record-bytes page) *world-catalogue-page-bytes*)
                                   (<= (length (getf page :records)) *world-catalogue-page-limit*))
                              "Each page fits both limits.")
                 (let ((reply (list ':reply :id 1 :result page)))
                   (test-assert (equal reply (world-frame-decode (world-frame-encode reply)))
                                "The native reply codec round-trips the page vocabulary and multibyte text."))
                 (loop for record in (getf page :records) do (push record seen))
              while offset)
        (test-assert (and (= reads 1)
                          (= 45 (count ':channel seen :key (lambda (record) (getf record :kind))))
                          (= 45 (count-if (lambda (record)
                                            (and (getf record :live-p)
                                                 (equal (getf record :model) "host-model")
                                                 (integerp (getf record :created-at))
                                                 (>= (getf record :last-activity-at) (getf record :created-at))))
                                          seen))
                          (= 45 (count ':idle seen :key (lambda (record) (getf record :state))))
                          (find ':participant seen :key (lambda (record) (getf record :kind))))
                     "Continuations retain the original hosted state while changes arrive."))
      (test-call-with-function-replacements
       (list (list 'world-catalogue--topology (lambda (&rest arguments)
                                               (declare (ignore arguments))
                                               (error "A status refresh rebuilt topology."))))
       (lambda ()
         (let* ((page    (world-catalogue-page catalogue :revision          revision
                                                         :topology-revision topology
                                                         :status-only-p     t))
                (limited (world-catalogue-page catalogue :topology-revision topology :status-only-p t :limit 2)))
           (test-assert (and (eq (getf page :kind) ':status)
                             (eql topology (getf page :topology-revision))
                             (= 2 (length (getf limited :records)) (getf limited :next-offset))
                             (= 2 reads)
                             (find ':working (getf page :records) :key (lambda (record) (getf record :state))))
                        "A fresh status page observes the changed hosted state and honors a smaller requested limit."))))
      (loop repeat (1- *world-catalogue-retained-snapshots*)
            do (world-catalogue-invalidate catalogue '(:status) :channel-id "host-0")
               (world-catalogue-page catalogue :topology-revision topology :status-only-p t))
      (let ((expired (world-catalogue-page catalogue :revision revision :topology-revision topology
                                                     :offset (getf first :next-offset))))
        (test-assert (and (getf expired :stale-p) (not (eql revision (getf expired :revision))))
                     "A continuation expires once enough later snapshots have been read.")))
    (let* ((first     (world-tests--persisted-conversation configuration "bfirst1" 1000))
           (second    (world-tests--persisted-conversation configuration "bsecnd2" 1000))
           (catalogue (world-catalogue-create configuration))
           (initial   (world-catalogue-page catalogue))
           (reads     nil)
           (load      (symbol-function 'conversation-load-snapshot)))
      (declare (ignore second))
      (flet ((status (page identifier)
               "Find the status entry for IDENTIFIER on PAGE."
               (find-if (lambda (record)
                          (and (eq (getf record :kind) ':status) (equal (getf record :channel-id) identifier)))
                        (getf page :records))))
        (test-assert (and (eql 1 (getf (status initial "bfirst1") :message-count))
                          (null (getf (status initial "bfirst1") :state)))
                     "A channel with no runtime or pending delivery exposes its durable message total.")
        (conversation-append-user-message first "one more message")
        (world-catalogue-invalidate catalogue '(:history :status) :channel-id "bfirst1")
        (test-call-with-function-replacements
         (list (list 'conversation-load-snapshot (lambda (pathname) (push pathname reads) (funcall load pathname))))
         (lambda ()
           (let ((page (world-catalogue-page catalogue :topology-revision (getf initial :topology-revision)
                                                       :status-only-p     t)))
             (test-assert (and (eq (getf page :kind) ':status) (= (length reads) 1)
                               (eql 2 (getf (status page "bfirst1") :message-count))
                               (eql 1 (getf (status page "bsecnd2") :message-count)))
                          "Scoped history invalidation reads one unloaded channel without rebuilding topology.")))))
      (let* ((offset        (position-if (lambda (record)
                                          (and (eq (getf record :kind) ':channel)
                                               (equal (getf record :channel-id) "bfirst1")))
                                        (getf initial :records)))
             (read-sidecar  (symbol-function 'conversation-picker-metadata-read))
             (sidecar-reads nil))
        (conversation-picker-metadata-publish first)
        (test-assert (and offset (plusp offset)) "The ordinary page locates the durable detail fixture.")
        (let ((first-details (world-catalogue-page catalogue :details-p t :limit offset)))
          (test-assert (eql offset (getf first-details :next-offset))
                       "The detail page stops before the target of the bounded continuation.")
          (test-call-with-function-replacements
           (list (list 'conversation-picker-metadata-read
                       (lambda (pathname)
                         (push pathname sidecar-reads)
                         (funcall read-sidecar pathname)))
                 (list 'conversation-load-snapshot
                       (lambda (pathname)
                         (error "Detail paging replayed conversation ~S." pathname))))
           (lambda ()
             (let* ((page   (world-catalogue-page catalogue :details-p t :limit 1 :offset offset
                                                             :revision (getf first-details :revision)))
                    (record (first (getf page :records))))
               (test-assert (and (= 1 (length sidecar-reads) (length (getf page :records)))
                                 (equal (getf record :channel-id) "bfirst1")
                                 (stringp (getf record :preview))
                                 (eql 2 (getf record :user-turn-count))
                                 (null (getf record :live-p))
                                 (null (getf record :model)))
                            "A one-row continuation reads only its durable sidecar without replaying history."))))))))
  nil)

(-> test-world-catalogue-resolve-context () null)
(defun test-world-catalogue-resolve-context ()
  "Test that contextual mentions and exact participant clicks return canonical channel paths."
  (with-test-configuration (configuration root)
    (let ((workspace (world-workspace-name root)))
      (world-channel-register configuration "bparent" :workspace workspace :name "keeper")
      (world-channel-register configuration "bchild1" :workspace workspace :name "helper"
                                                     :parent "bparent" :subscribe-parent-p t))
    (let* ((catalogue (world-catalogue-create
                       configuration :statuses-function
                       (lambda () (list (list :session-id "bhosted" :state ':idle
                                             :cwd (world-workspace-name root))))))
           (page      (world-catalogue-page catalogue)))
      (test-assert (and (equal (world-catalogue-resolve catalogue "@parent" :channel-id "bchild1")
                              '(:channel-id "bparent" :path ":/keeper"))
                        (equal (world-catalogue-resolve catalogue nil :participant-id "bchild1")
                              '(:channel-id "bchild1" :path ":/keeper/helper"))
                        (equal (getf (world-catalogue-resolve catalogue "bhosted") :channel-id) "bhosted"))
                   "Context determines the parent and a resolved participant names its own channel.")
      (test-assert (= 3 (count ':participant (getf page :records) :key (lambda (record) (getf record :kind))))
                   "The catalogue includes the person and both agents.")
      (test-assert (handler-case (progn (world-catalogue-resolve catalogue nil :participant-id "helper") nil)
                     (world-mux-request-error (condition)
                       (eq (world-mux-request-error-code condition) ':not-found)))
                   "An unmatched participant identifier returns :NOT-FOUND rather than resolving a nickname.")))
  nil)
