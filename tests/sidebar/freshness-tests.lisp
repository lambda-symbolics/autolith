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
                             (zerop (length (world-sidebar-result sidebar)))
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
           (test-assert (zerop (length (world-sidebar-result sidebar)))
                        "A pending RPC does not block or expose an incomplete snapshot.")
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

(-> world-sidebar-tests--catalogue-progress (configuration) null)
(defun world-sidebar-tests--catalogue-progress (configuration)
  "Test that retained pages and current topology are available during a status build."
  (let* ((workspace       (channel-workspace (world-ensure-inbox configuration)))
         (identifier      (copy-seq "bhosted"))
         (statuses        (list (list :session-id identifier :cwd workspace :state ':idle :message-count 1)))
         (on-gather       nil)
         (catalogue       (world-catalogue-create configuration :statuses-function
                                                  (lambda ()
                                                    (when-let ((callback (shiftf on-gather nil)))
                                                      (funcall callback))
                                                    statuses)))
         (first           (world-catalogue-page catalogue :limit 1))
         (revision        (getf first :revision))
         (topology        (getf first :topology-revision))
         (status          (world-catalogue-page catalogue :topology-revision topology :status-only-p t :limit 1))
         (arguments       (list :revision revision :topology-revision topology :offset (getf first :next-offset)))
         (status-args     (list :revision revision :topology-revision topology :offset (getf status :next-offset)
                                :status-only-p t))
         (expected        (apply #'world-catalogue-page catalogue arguments))
         (expected-status (apply #'world-catalogue-page catalogue status-args))
         (address         (world-catalogue-resolve catalogue "bhosted")))
    (assert (and (getf first :next-offset) (getf status :next-offset)))
    (let* ((page (apply #'world-catalogue-page catalogue arguments))
           (row  (find identifier (getf page :records) :test #'equal :key (lambda (record) (getf record :channel-id)))))
      (setf (getf row :kind) ':changed
            (char (getf row :channel-id) 0) #\!
            (char (getf (world-catalogue-resolve catalogue "bhosted") :channel-id) 0) #\!
            (char identifier 0) #\!))
    (world-catalogue-invalidate catalogue '(:status))
    (setf on-gather
          (lambda ()
            (test-assert (and (equal expected (apply #'world-catalogue-page catalogue arguments))
                              (equal expected-status (apply #'world-catalogue-page catalogue status-args))
                              (equal address (world-catalogue-resolve catalogue "bhosted"))
                              (getf (world-catalogue-page catalogue :revision (1+ revision)) :unchanged-p))
                         "During a status build, retained and unchanged replies and resolution need no build lock.")
            (setf statuses (list (list :session-id "bnewhost" :cwd workspace :state ':working :message-count 2)))
            (world-catalogue-invalidate catalogue '(:catalogue :status))))
    (let* ((sampled (world-catalogue-page catalogue :revision revision))
           (address (world-catalogue-resolve catalogue "bnewhost"))
           (next    (world-catalogue-page catalogue)))
      (test-assert (and (= (getf sampled :revision) (1+ revision)) (= (getf sampled :topology-revision) topology)
                        (= (getf next :topology-revision) (getf next :revision) (+ revision 2))
                        (equal "bnewhost" (getf address :channel-id)))
                   "An invalidation during a gather takes effect on the next request.")))
  nil)

(-> world-sidebar-tests--catalogue-status (list string) list)
(defun world-sidebar-tests--catalogue-status (page identifier)
  "Find the status entry for IDENTIFIER on PAGE."
  (find-if (lambda (record)
             (and (eq (getf record :kind) ':status) (equal (getf record :channel-id) identifier)))
           (getf page :records)))

(-> world-sidebar-tests--catalogue-activity () null)
(defun world-sidebar-tests--catalogue-activity ()
  "Test that messages count as new even if the channel opens and closes between sidebar reads."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (let ((identifier "bwatched"))
       (world-tests--persisted-conversation configuration identifier 1000)
       (flet ((activity ()
                "Return the counts of messages and mentions and whether the channel is open."
                (let* ((page   (world-catalogue-page (world-server-catalogue server)))
                       (status (world-sidebar-tests--catalogue-status page identifier)))
                  (list (getf status :message-count) (getf status :mention-count) (not (null (getf status :state))))))

              (resume ()
                "Open the channel and return the host."
                (world-server-open server (list :channel identifier))
                (world-server--find-host server identifier)))
         (test-assert (equal '(0 0 nil) (activity)) "The message saved before the first open is excluded.")
         (let* ((host        (resume))
                (application (world-host-application host))
                (person      (application-world-human-identifier application)))
           (conversation-append-user-message (application-conversation application) "mention"
                                             :operation-request (list :message (list :mentions (list person))))
           (world-server-close server identifier)
           (sb-thread:join-thread (world-host-thread host)))
         (test-assert (equal '(1 1 nil) (activity)) "After closure the counts include one new message and one mention.")
         (let ((application (world-host-application (resume))))
           (test-assert (equal '(1 1 t) (activity)) "After reopening the counts exclude replayed messages and mentions.")
           (conversation-append-user-message (application-conversation application) "another message")
           (world-catalogue-invalidate (world-server-catalogue server) '(:history) :channel-id identifier)
           (test-assert (equal '(2 1 t) (activity)) "After another message the counts are two messages and one mention.")))))))

(-> test-world-catalogue-agent-waits () null)
(defun test-world-catalogue-agent-waits ()
  "Test that direct working peers produce an idle wait indicator and subscription changes refresh it."
  (with-test-configuration (configuration root)
    (let* ((workspace (workspace-directory-name root))
           (waiter    (nth-value 1 (world-channel-register configuration "bwaiter" :name      "waiter"
                                                                                   :workspace workspace)))
           (peer      (nth-value 1 (world-channel-register configuration "bpeer" :name      "peer"
                                                                                 :workspace workspace)))
           (indirect  (nth-value 1 (world-channel-register configuration "bindirect" :name      "indirect"
                                                                                     :workspace workspace)))
           (home      (world-ensure-inbox configuration))
           (channel   (participant-residence waiter))
           (target    (participant-residence peer))
           (statuses  (list (list :session-id channel :state ':idle :waiting-for-input-p t)
                            (list :session-id target :state ':active)
                            (list :session-id (participant-residence indirect) :state ':active)
                            (list :session-id (channel-identifier home) :state ':active)))
           (catalogue (world-catalogue-create configuration :statuses-function (lambda () statuses)))
           (listener  (world-change-listen configuration
                                           (lambda (domains) (world-catalogue-invalidate catalogue domains)))))
      (unwind-protect
           (progn
             (world-participant-subscribe configuration (participant-identifier waiter) target)
             (world-participant-subscribe configuration (participant-identifier waiter) channel)
             (world-participant-subscribe configuration (participant-identifier waiter) (channel-identifier home))
             (world-participant-subscribe configuration (participant-identifier indirect) channel)
             (world-participant-subscribe configuration (participant-identifier peer) (participant-residence indirect))
             (dolist (case '((:active t) (:working t) (:idle nil) (:paused nil) (:failed nil) (:cancelling nil)))
               (destructuring-bind (state expected) case
                 (setf (getf (second statuses) :state) state)
                 (world-catalogue-invalidate catalogue '(:status) :channel-id target)
                 (let* ((page    (world-catalogue-page catalogue))
                        (status  (world-sidebar-tests--catalogue-status page channel))
                        (sidebar (world-sidebar-create (constantly nil))))
                   (test-assert (and (eq (getf status :state) ':idle)
                                     (eql (getf status :waiting-for-agents-p) expected))
                                "Only direct active or working peers imply an agent wait.")
                   (world-sidebar--take
                    sidebar (list :topology (remove ':status (getf page :records) :key (lambda (row) (getf row :kind)))
                                  :statuses (remove-if-not (lambda (row) (eq (getf row :kind) ':status))
                                                           (getf page :records))))
                   (test-assert (eql expected (sidebar-channel-waiting-for-agents-p
                                               (world-sidebar-tests--entry sidebar channel)))
                                "The projected idle sidebar entry includes the separate agent-wait flag."))))
             (setf (getf (second statuses) :state) ':active)
             (world-participant-unsubscribe configuration (participant-identifier waiter) target)
             (test-assert (not (getf (world-sidebar-tests--catalogue-status (world-catalogue-page catalogue) channel)
                                     :waiting-for-agents-p))
                          "Unsubscription invalidates the cached topology and removes the wait.")
             (world-participant-subscribe configuration (participant-identifier waiter) target)
             (test-assert (getf (world-sidebar-tests--catalogue-status (world-catalogue-page catalogue) channel)
                               :waiting-for-agents-p)
                          "Subscription invalidates the cached topology and restores the wait.")
             (let* ((server (make-instance 'world-server :configuration configuration))
                    (hosts  (loop for identifier in (list channel target (participant-residence indirect))
                                  collect (make-instance 'world-host :application
                                                         (make-instance 'application :configuration configuration
                                                                        :conversation
                                                                        (world-tests--persisted-conversation
                                                                         configuration identifier 1000 :register-p nil))))))
               (setf (world-server-catalogue server) catalogue
                     (world-server-hosts server) hosts)
               (test-call-with-function-replacements
                (list (list 'world-server--channel-snapshots
                            (lambda (queried-server selected)
                              (test-assert (and (eq queried-server server) (equal selected (list (second hosts))))
                                           "The yield snapshot samples only subscribed peers outside the current channel.")
                              (list (second statuses)))))
                (lambda ()
                  (test-assert (= 1 (world-server-awaited-agent-count server channel))
                               "The historical count excludes self, humans, indirect peers and unrelated hosts.")))))
        (world-change-unlisten listener))))
  nil)

(-> test-world-catalogue-pages () null)
(defun test-world-catalogue-pages ()
  "Test that bounded pages retain one revision across live status changes."
  (world-sidebar-tests--catalogue-activity)
  (with-test-configuration (configuration)
    (world-sidebar-tests--catalogue-progress configuration)
    (test-call-with-function-replacements
     (list (list 'clockfree:make-snapshot-cell (lambda (value)
                                                (declare (ignore value))
                                                (error 'clockfree:unsupported-backend :info nil))))
     (lambda () (world-sidebar-tests--catalogue-progress configuration)))
    (let* ((home      (world-ensure-inbox configuration))
           (workspace (channel-workspace home))
           (title     (make-string 4096 :initial-element #\λ))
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
                                                 (equal (getf record :title) title)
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
           (workspace (channel-workspace (world-ensure-inbox configuration)))
           (gathers   0)
           (catalogue (world-catalogue-create configuration :statuses-function
                                              (lambda ()
                                                (incf gathers)
                                                (list (list :session-id "bhosted" :cwd workspace)))))
           (initial   nil))
      (declare (ignore second))
      (test-call-with-function-replacements
       (list (list 'conversation-load-snapshot
                   (lambda (pathname) (error "Catalogue paging replayed conversation ~S." pathname))))
       (lambda ()
         (test-assert (and (equal "bfirst1" (getf (world-catalogue-resolve catalogue "bfirst1") :channel-id))
                           (equal "bhosted" (getf (world-catalogue-resolve catalogue "bhosted") :channel-id))
                           (= 1 gathers))
                      "Both channel lookups require a single status query.")
         (setf initial (world-catalogue-page catalogue))
         (test-assert (eql 0 (getf (world-sidebar-tests--catalogue-status initial "bfirst1") :message-count))
                      "The initial count of new messages is zero for a dormant channel.")
         (conversation-append-user-message first "one more message")
         (dolist (identifier '("bfirst1" nil))
           (world-catalogue-invalidate catalogue '(:history) :channel-id identifier)
           (let ((page (world-catalogue-page catalogue :topology-revision (getf initial :topology-revision)
                                                       :status-only-p     t)))
             (test-assert (and (eq (getf page :kind) ':status)
                               (eql 0 (getf (world-sidebar-tests--catalogue-status page "bfirst1") :message-count))
                               (eql 0 (getf (world-sidebar-tests--catalogue-status page "bsecnd2") :message-count)))
                          "After history invalidation both dormant channels have zero new messages.")))))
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
      (test-assert (handler-case
                       (progn (world-catalogue-resolve catalogue nil :participant-id (make-string 4097 :initial-element #\a)) nil)
                     (world-mux-request-error (condition)
                       (eq (world-mux-request-error-code condition) ':not-found)))
                   "The resolution of an unknown long designator returns :NOT-FOUND.")
      (test-assert (handler-case (progn (world-catalogue-resolve catalogue nil :participant-id "helper") nil)
                     (world-mux-request-error (condition)
                       (eq (world-mux-request-error-code condition) ':not-found)))
                   "An unmatched participant identifier returns :NOT-FOUND rather than resolving a nickname.")))
  nil)
