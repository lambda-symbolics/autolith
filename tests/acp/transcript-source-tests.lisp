(in-package #:autolith)

;;;; -- ACP Transcript Source Windows --

(-> acp-source-tests--replace-body (conversation string) null)
(defun acp-source-tests--replace-body (conversation text)
  "Atomically replace the fixture segment after changing its second record body."
  (let* ((path      (conversation-log-pathname conversation))
         (temporary (make-pathname :name (make-identifier) :defaults path))
         (records   nil))
    (conversation--map-storage-records (conversation-pathname conversation) (lambda (record) (push record records)))
    (setf records (nreverse records)
          (getf (rest (find 2 records :key #'application--record-sequence)) :content) text)
    (with-open-file (stream temporary :direction ':output :if-exists ':error :external-format ':utf-8)
      (with-standard-io-syntax
        (write (conversation-peek-header path) :stream stream :readably t)
        (terpri stream)
        (dolist (record records)
          (write record :stream stream :readably t)
          (terpri stream))))
    (uiop:rename-file-overwriting-target temporary path))
  nil)

(-> acp-source-tests--windows () null)
(defun acp-source-tests--windows ()
  "Test scoped source windows and ACP progress across an interrupted read."
  (with-test-configuration (configuration)
    (let* ((channel      "source-windows")
           (conversation (world-tests--persisted-conversation configuration channel 1000))
           (other        (world-tests--persisted-conversation configuration "other-source" 1001))
           (text         (format nil "first~C~C```lisp~%(λ \\\"quoted\\\")~%```~%~A"
                                 #\Return #\Newline (make-string 9000 :initial-element #\λ))))
      (conversation-append-record other (list :message :role ':assistant :content (make-string 5000 :initial-element #\a)))
      (conversation-append-record conversation (list :message :role ':assistant :content text))
      (world-server-tests--call-with-server
       configuration
       (lambda (server)
         (world-server-tests--call-with-mux
          server
          (lambda (connection)
            (let* ((page       (world-mux-call connection ':history :channel-id channel :fields '(:limit 1 :sources-p t)))
                   (record     (first (getf page :records)))
                   (reference  (getf (getf record :data) :source-reference))
                   (identifier (getf reference :source-id))
                   (cursor     (getf record :cursor))
                   (scope      (second cursor))
                   (session    (make-instance 'acp-session :identifier channel :connection connection :loaded-p t))
                   (output     nil)
                   (reads      0)
                   (fail-p     t)
                   (call       (symbol-function 'world-mux-call)))
              (let ((ordinary (getf (world-mux-call connection ':history
                                                     :channel-id (conversation-identifier other)
                                                     :fields     '(:sources-p t)) :records)))
                (test-assert (and (= 2 (length ordinary))
                                  (every (lambda (item) (not (getf (getf item :data) :source-reference))) ordinary))
                             "Ordinary multi-record pages fit without source requests."))
              (test-assert (and reference (eql (length text) (getf reference :length)))
                           "The history page contains a source reference for the complete body.")
              (let ((chunks nil) (before (length text)))
                (loop while (plusp before)
                      do (let* ((window (world-mux-call connection ':source-read :channel-id channel
                                                       :fields                               (list :source-id identifier :record-cursor cursor
                                                                                                   :before before :limit 257)))
                                (start  (getf window :start)))
                           (test-assert (and (< start before) (= before (getf window :end))
                                             (string= (getf window :text) text :start2 start :end2 before))
                                        "Backward windows are adjacent exact source ranges.")
                           (push (getf window :text) chunks)
                           (setf before start)))
                (test-assert (string= text (apply #'concatenate 'string chunks))
                             "Tail paging reconstructs CRLF, Markdown and a giant line exactly."))
              (dolist (fields (list (list :source-id identifier :record-cursor cursor :after -1)
                                   (list :source-id identifier :record-cursor cursor :before 1 :after 0)
                                   (list :source-id identifier :record-cursor cursor :after (1+ (length text)))))
                (test-assert
                 (eq ':invalid-arguments
                     (client-recovery-tests--request-error
                      (lambda () (world-mux-call connection ':source-read :channel-id channel :fields fields))))
                 "Invalid offsets fail before a source window is copied."))
              (test-assert
               (eq ':stale-source
                   (client-recovery-tests--request-error
                    (lambda ()
                      (world-mux-call connection ':source-read :channel-id (conversation-identifier other)
                                      :fields                              (list :source-id identifier :record-cursor cursor)))))
               "A source reference cannot be read in another channel.")
              (test-call-with-function-replacements
               (list (list 'world-mux-call
                           (lambda (candidate method &rest arguments)
                             (when (eq method ':source-read)
                               (incf reads)
                               (when (and fail-p (= reads 2))
                                 (setf fail-p nil)
                                 (conversation-append-record conversation (list :message :role ':assistant :content "later"))
                                 (world-mux-reject ':stale-source "Synthetic source interruption.")))
                             (apply call candidate method arguments)))
                     (list 'acp-session--send
                           (lambda (recipient update)
                             (declare (ignore recipient))
                             (when-let ((content (agentcomms:json-get update "content")))
                               (push (agentcomms:acp-content-text content) output))
                             nil)))
               (lambda ()
                 (test-assert
                  (eq ':stale-source
                      (client-recovery-tests--request-error (lambda () (acp-session--replay-through session 2))))
                  "An interrupted body read has an explicit failure.")
                 (test-assert (= 1 (acp-session-record-sequence session))
                              "The durable receipt excludes an incomplete source.")
                 (acp-session--replay-through session 2)
                 (acp-session--replay-through session 2)
                 (test-assert (string= (concatenate 'string "hello from source-windows" text)
                                       (apply #'concatenate 'string (reverse output)))
                              "ACP emits the missing source suffix once after recovery.")))
              (test-assert
               (eq ':permission-denied
                   (client-recovery-tests--request-error
                    (lambda ()
                      (world-server-request server ':history (list :channel-id channel :sources-p t)
                                            :connection (make-world-mux-connection)))))
               "Source references require explicit negotiation.")
              (let ((changed (make-string (length text) :initial-element #\x)))
                (acp-source-tests--replace-body conversation changed)
                (test-assert
                 (eq ':stale-source
                     (client-recovery-tests--request-error
                      (lambda () (world-mux-call connection ':source-read :channel-id channel
                                                :fields                               (list :source-id identifier :record-cursor cursor)))))
                 "A replaced durable segment invalidates the old source token.")
                (let* ((replacement (first (getf (world-mux-call connection ':history :channel-id channel
                                                                :fields                           (list :after (list ':durable scope 1)
                                                                                                        :through-record-sequence 2 :sources-p t)) :records)))
                       (new-source  (getf (getf (getf replacement :data) :source-reference) :source-id))
                       (window      (world-mux-call connection ':source-read :channel-id channel
                                                    :fields                              (list :source-id new-source :record-cursor cursor :after 0))))
                  (test-assert (and (not (equal identifier new-source))
                                    (string= changed (getf window :text) :end1 (getf window :end)))
                               "Reusing a semantic cursor after replacement returns only the new body.")
                  (let ((interrupted (make-instance 'acp-session :identifier channel :connection connection)))
                    (setf (acp-session-record-sequence interrupted) 1
                          (acp-session-source-progress interrupted) (list cursor (getf reference :revision) 1))
                    (test-call-with-function-replacements
                     (list (list 'acp-session--send
                                 (lambda (recipient update) (declare (ignore recipient update)) nil)))
                     (lambda ()
                       (test-assert
                        (handler-case (progn (acp-session--record interrupted replacement) nil)
                          (channel-subscription-unavailable () t))
                        "An incomplete receipt cannot join text from different body revisions."))))
                  (setf identifier new-source)))
              (dotimes (index 128)
                (application-transcript-source-retain scope (list ':durable scope (+ 100 index)) "eviction"))
              (test-assert
               (eq ':stale-source
                   (client-recovery-tests--request-error
                    (lambda () (world-mux-call connection ':source-read :channel-id channel
                                              :fields                               (list :source-id identifier :record-cursor cursor)))))
               "An evicted source fails explicitly.")))
          :capabilities '(:transcript-sources))))))
  nil)

(-> test-acp-transcript-source-windows () null)
(defun test-acp-transcript-source-windows ()
  "Test source windows with a small page target in history and source workers."
  (let ((collect      (symbol-function 'application-client-history--collect))
        (window-limit (symbol-function 'application-transcript-source-window-limit)))
    (test-call-with-function-replacements
     (list (list 'application-client-history--collect
                 (lambda (&rest arguments)
                   (let ((*application-client-page-byte-target* 8192))
                     (apply collect arguments))))
           (list 'application-transcript-source-window-limit
                 (lambda ()
                   (let ((*application-client-page-byte-target* 8192))
                     (funcall window-limit)))))
     #'acp-source-tests--windows))
  nil)


;;;; -- Live Settlement --

(-> acp-source-tests--drain (world-mux-connection) list)
(defun acp-source-tests--drain (connection)
  "Prepare and decode queued frames, then release the physical and route charges."
  (loop for item = (with-lock-held ((world-mux-connection-lock connection))
                    (first (world-mux-queue-head (world-mux-connection-output connection))))
        for prepared = (when item
                         (if (world-mux-item-prepare item) (funcall (world-mux-item-prepare item)) item))
        while item
        when prepared collect (world-frame-decode (world-mux-item-payload prepared))
        do (with-lock-held ((world-mux-connection-lock connection))
             (world-mux--queue-pop (world-mux-connection-output connection)))
           (when-let ((after (world-mux-item-after item)))
             (funcall after))))

(-> acp-source-tests--route (application world-mux-connection string &key (:sources-p boolean)) world-mux-route)
(defun acp-source-tests--route (application connection identifier &key sources-p)
  "Create a transcript route on CONNECTION with an explicit source-event choice."
  (let ((route (make-world-mux-route :connection connection :identifier identifier :request-id (parse-integer identifier)
                                   :channel-id (conversation-identifier (application-conversation application))
                                   :topics '(:transcript) :fields (list :sources-p sources-p))))
    (setf (gethash identifier (world-mux-connection-routes connection)) route)
    (autolith-protocol::world-mux--check-channel-subscription route (world-mux-route-fields route))
    route))

(-> acp-source-tests--replacement (list string) list)
(defun acp-source-tests--replacement (packets identifier)
  "Return the last transcript replacement delivered to IDENTIFIER."
  (getf (rest (find-if (lambda (packet)
                        (and (eq (first packet) ':event)
                             (equal identifier (getf (rest packet) :subscription-id))
                             (eq ':replace (getf (getf (rest packet) :data) :op))))
                      packets :from-end t))
        :data))

(-> acp-source-tests--source-stale-p (list string) boolean)
(defun acp-source-tests--source-stale-p (cursor identifier)
  "Return true when the source at CURSOR is no longer available to a client."
  (handler-case
      (progn (application-transcript-source-read (second cursor) identifier cursor :after 0 :limit 1) nil)
    (world-mux-request-error (condition)
      (eq ':stale-source (world-mux-request-error-code condition)))))

(-> acp-source-tests--live-settlement () null)
(defun acp-source-tests--live-settlement ()
  "Test that mixed subscriptions receive exact settlements and independent follow-up traffic."
  (with-test-configuration (configuration)
    (let* ((*application-transcript-source-byte-limit* 32768)
           (*application-transcript-local-byte-limit*  4096)
           (*application-transcript-sources*           (application-transcript-source--make-cache))
           (*application-transcript-pending-source*    nil)
           (conversation                               (conversation-create configuration))
           (application                                (make-instance 'application :configuration configuration :conversation conversation))
           (connection                                 (make-world-mux-connection :server       (world-mux-server-create nil :identity nil)
                                                                                  :capabilities '(:transcript-sources)))
           (capable                                    (acp-source-tests--route application connection "1" :sources-p t))
           (legacy                                     (acp-source-tests--route application connection "2"))
           (session                                    (make-instance 'acp-session :identifier (conversation-identifier conversation)))
           (updates                                    nil)
           (references                                 nil))
      (test-assert (and (application-client-subscribe application :route capable)
                        (application-client-subscribe application :route legacy))
                   "Both subscriptions are admitted on one connection.")
      (acp-source-tests--drain connection)
      (test-call-with-function-replacements
       (list (list 'acp-session--send (lambda (recipient update) (declare (ignore recipient)) (push update updates))))
       (lambda ()
         (dolist (text (list (make-string 1500 :initial-element #\a) (make-string 10000 :initial-element #\λ)))
           (application-transcript-delta application ':message text)
           (dolist (packet (acp-source-tests--drain connection))
             (when (and (eq (first packet) ':event) (equal "1" (getf (rest packet) :subscription-id)))
               (let ((data (getf (rest packet) :data)))
                 (ecase (getf data :op)
                   (:insert
                    (dolist (record (getf data :records)) (acp-session--record session record)))
                   (:append
                    (acp-session--append session data))))))
           (let ((delivered (length updates)))
             (application-transcript-finish application)
             (let* ((packets     (acp-source-tests--drain connection))
                    (replacement (acp-source-tests--replacement packets "1"))
                    (record      (first (getf replacement :records)))
                    (reference   (getf (getf record :data) :source-reference))
                    (cursor      (getf record :cursor)))
              (test-assert (and (equal (getf replacement :remove-ids) (list (getf record :id)))
                                (equal (getf replacement :streams)
                                       (list (list :id (getf record :id) :records (list (getf record :id))))))
                           "The replacement preserves the exact seed-to-record association.")
              (test-assert (if (= (length text) 1500) (null reference) (not (null reference)))
                           "Fitting settlements are inline and oversized settlements contain a source reference.")
              (acp-session--replace-records session replacement nil)
              (test-assert (= delivered (length updates)) "ACP skips text already delivered through the live seed.")
              (test-assert
               (string= text (getf (getf (first (getf (acp-source-tests--replacement packets "2") :records)) :data) :text))
               "The inline subscriber receives the complete settlement.")
              (loop for status in '(:fresh :reset-required :resumed)
                    for identifier in (if (= (length text) 1500) '("3" "4" "5") '("6" "7" "8"))
                    for route = (acp-source-tests--route application connection identifier :sources-p t)
                    do (test-assert
                        (application-client-subscribe application :route route
                                                      :epoch             (case status
                                                                           (:reset-required
                                                                            "old")
                                                                           (:resumed
                                                                            (client-hub-epoch (application-client-hub application))))
                                                      :cursor            (case status
                                                                           (:reset-required
                                                                            0)
                                                                           (:resumed
                                                                            (client-hub-cursor (application-client-hub application)))))
                        "A source-capable route is admitted after settlement.")
                       (let ((cut (getf (rest (first (acp-source-tests--drain connection))) :result)))
                         (test-assert (eq status (getf cut :status)) "The requested attachment mode is preserved.")
                         (unless (eq status ':resumed)
                           (let* ((attached (first (getf (getf (getf cut :snapshot) :history) :records)))
                                  (captured (getf (getf attached :data) :source-reference))
                                  (source   (gethash (list (second cursor) cursor) *application-transcript-owned-sources*))
                                  (retained (first (deque-ref (application-transcript-local-records application) 0))))
                             (test-assert (and captured source (equal cursor (getf attached :cursor))
                                               (or (null reference) (equal reference captured))
                                               (or (/= (length text) 1500)
                                                   (eq (getf (getf retained :data) :text)
                                                       (application-transcript-source-text source))))
                                        "The source identity and retained body are shared across reconnect snapshots.")
                             (setf reference captured)))))
              (push (cons cursor (getf reference :source-id)) references)
              (dolist (fields (list '(:after 0 :limit 17) (list :before (length text) :limit 19)))
                (let ((window (apply #'application-transcript-source-read (second cursor)
                                     (getf reference :source-id) cursor fields)))
                  (test-assert (string= (getf window :text) text :start2 (getf window :start) :end2 (getf window :end))
                               "The reconnected singleton is readable from either end."))))))))
      (application-transcript-delta application ':message "follow-up")
      (acp-source-tests--drain connection)
      (application-transcript-finish application)
      (test-assert (acp-source-tests--replacement (acp-source-tests--drain connection) "1")
                   "Follow-up settlement is delivered to the surviving subscription.")
      (test-assert (every (lambda (entry) (acp-source-tests--source-stale-p (first entry) (rest entry))) references)
                   "Local eviction invalidates prior volatile sources.")
      (test-assert (and (zerop (world-mux-route-outstanding-frames capable))
                        (zerop (world-mux-route-outstanding-octets capable))
                        (zerop (world-mux-queue-octets (world-mux-connection-output connection))))
                   "Preparation and refusal release the physical and route charges exactly once.")
      (application-client-hub-close application ':closed)))
  nil)

(-> acp-source-tests--source-lifecycle () null)
(defun acp-source-tests--source-lifecycle ()
  "Test source invalidation, preparation recovery and writer cleanup across reset, refusal and disconnect."
  (with-test-configuration (configuration)
    (dolist (mode '(:reset :refusal :preparation-error :disconnect))
      (let* ((*application-transcript-source-byte-limit*   32768)
             (*application-transcript-local-byte-limit*    4096)
             (*application-transcript-source-leases*       (make-hash-table :test 'equal))
             (*application-transcript-source-lease-weight* 0)
             (conversation                                 (conversation-create configuration))
             (application                                  (make-instance 'application :configuration configuration :conversation conversation))
             (connection                                   (make-world-mux-connection :server (world-mux-server-create nil :identity nil)))
             (route                                        (acp-source-tests--route application connection "1"))
             (text                                         (make-string 1500 :initial-element #\λ)))
        (test-assert (application-client-subscribe application :route route) "The legacy lifecycle fixture is subscribed.")
        (acp-source-tests--drain connection)
        (application-transcript-delta application ':message text)
        (acp-source-tests--drain connection)
        (when (eq mode ':refusal)
          (setf (world-mux-connection-draining-p connection) t))
        (let* ((record     (application-transcript-source-live-record
                            (application-transcript--stream-record (getf (application-transcript-streams application) :message) :owned-p t)
                            :lock (application-transcript-lock application) :application application))
               (identifier (getf record :id)))
          ;; Exercise writer leases with an explicitly source-bearing, physically fitting record.
          (setf (application-transcript-streams application) nil)
          (application-transcript--retain application record)
          (application-transcript--publish
           application (list :op ':replace :remove-ids (list identifier) :records (list record)
                             :streams (list (list :id identifier :records (list identifier))))))
        (unless (eq mode ':refusal)
          (test-assert (plusp *application-transcript-source-lease-weight*) "Queued legacy preparation retains its body."))
        (ecase mode
          (:reset
           (let* ((snapshot   (application-client-history-snapshot application :sources-p t))
                  (record     (first (last (getf (getf snapshot :history) :records))))
                  (cursor     (getf record :cursor))
                  (identifier (getf (getf (getf record :data) :source-reference) :source-id)))
             (application-transcript-reset application)
             (test-assert (acp-source-tests--source-stale-p cursor identifier)
                          "Reset invalidates public source reads while a writer lease is outstanding.")
             (let* ((replacement (acp-source-tests--replacement (acp-source-tests--drain connection) "1"))
                    (delivered   (getf (getf (first (getf replacement :records)) :data) :text)))
               (test-assert (equal text delivered) "A queued legacy frame retains its exact body after reset."))))
          (:refusal
           (setf (world-mux-connection-draining-p connection) nil))
          (:preparation-error
           (let* ((failure  (make-condition 'world-frame-error :reason ':encoding
                                                             :message  "Injected transcript encoding failure."))
                  (reported nil)
                  (*world-mux-failure-reporter*
                    (lambda (context condition)
                      (declare (ignore context))
                      (setf reported condition))))
             (test-call-with-function-replacements
              (list (list 'application-transcript-source--inline-packet
                          (lambda (packet) (declare (ignore packet)) (error failure))))
              (lambda ()
                (acp-source-tests--drain connection)
                (let* ((item  (application-transcript-source--legacy-item '(:reply :id 7)))
                       (reply (world-frame-decode (world-mux-item-payload item))))
                  (test-assert (and (eql 7 (getf (rest reply) :id)) (getf (rest reply) :error))
                               "A failed subscription reply retains its request identifier."))))
             (test-assert (and (eq failure reported) (null (world-mux-route-close-reason route)))
                          "A failed preparation reports its original condition without retiring the route.")
             (application-transcript-local application :kind ':notice
                                                       :data (application-transcript--text ':plain "follow-up"))
             (let* ((packet (first (acp-source-tests--drain connection)))
                    (record (first (getf (getf (rest packet) :data) :records))))
               (test-assert (equal "follow-up" (getf (getf record :data) :text))
                            "The same subscription delivers the next whole record."))))
          (:disconnect
           (autolith-protocol::world-mux--finish-io connection)))
        (test-assert (and (zerop *application-transcript-source-lease-weight*)
                          (zerop (hash-table-count *application-transcript-source-leases*))
                          (zerop (world-mux-route-outstanding-frames route))
                          (zerop (world-mux-route-outstanding-octets route))
                          (zerop (world-mux-queue-octets (world-mux-connection-output connection))))
                     "Reset delivery, refused publication and disconnect release all writer charges.")
        (application-transcript-reset application)
        (application-client-hub-close application ':closed))))
  nil)

(-> test-acp-live-transcript-settlement () null)
(defun test-acp-live-transcript-settlement ()
  "Test that live settlement supports mixed subscribers with a small application page target."
  (let ((*application-client-page-byte-target* 8192))
    (acp-source-tests--live-settlement)
    (acp-source-tests--source-lifecycle))
  nil)

(-> acp-source-tests--locks-free-p (list) boolean)
(defun acp-source-tests--locks-free-p (locks)
  "Return true if another thread can acquire all LOCKS without waiting."
  (join-thread
   (make-thread
    (lambda ()
      (every (lambda (lock)
               (when (bordeaux-threads:acquire-lock lock nil)
                 (bordeaux-threads:release-lock lock)
                 t))
             locks)))))

(-> acp-source-tests--durable-settlement () null)
(defun acp-source-tests--durable-settlement ()
  "Test that prepared durable bodies preserve append identity and canonical stream mappings."
  (with-test-configuration (configuration)
    (let* ((*application-transcript-source-byte-limit* 32768)
           (*application-transcript-sources*           (application-transcript-source--make-cache))
           (*application-transcript-pending-source*    nil)
           (conversation                               (conversation-create configuration))
           (application                                (make-instance 'application :configuration configuration :conversation conversation))
           (connection                                 (make-world-mux-connection :server       (world-mux-server-create nil :identity nil)
                                                                                  :capabilities '(:transcript-sources)))
           (route                                      (acp-source-tests--route application connection "1" :sources-p t))
           (outer                                      (make-string 10000 :initial-element #\a))
           (inner                                      (make-string 10001 :initial-element #\λ))
           (prepare                                    nil)
           (hash                                       (symbol-function 'application-transcript-source--revision))
           (resolve                                    (symbol-function 'application-transcript-source--resolve))
           (locks                                      (list (conversation-append-lock conversation) (application-transcript-lock application)
                                                             (client-hub-lock (application-client-hub application))
                                                             (world-mux-connection-lock connection) *application-transcript-source-lock*))
           (nested-p                                   nil))
      (test-assert (application-client-subscribe application :route route) "The durable fixture has a live route.")
      (acp-source-tests--drain connection)
      (setf prepare (conversation-record-preparer conversation))
      (check-type prepare function)
      (application-transcript-delta application ':message (concatenate 'string inner outer))
      (acp-source-tests--drain connection)
      (test-call-with-function-replacements
       (list (list 'application-transcript-source--revision
                   (lambda (text)
                     (test-assert (acp-source-tests--locks-free-p locks) "Body hashing runs outside shared locks.")
                     (funcall hash text)))
             (list 'application-transcript-source--resolve
                   (lambda (source)
                     (test-assert (acp-source-tests--locks-free-p locks) "Storage validation runs outside shared locks.")
                     (funcall resolve source))))
       (lambda ()
         (unwind-protect
              (progn
                (setf (conversation-record-preparer conversation)
                      (lambda (raw)
                        (let ((prepared (funcall prepare raw)))
                          (unless nested-p
                            (setf nested-p t)
                            (conversation-append-record conversation (list :message :role ':assistant :content inner)))
                          prepared)))
                (conversation-append-record conversation (list :message :role ':assistant :content outer)))
           (setf (conversation-record-preparer conversation) prepare))
         (test-assert (null *application-transcript-pending-source*)
                      "Consecutive durable bodies are retained as bounded prepared regions.")
         (application-transcript-finish application)
         (let* ((replacement (acp-source-tests--replacement (acp-source-tests--drain connection) "1"))
                (records     (getf replacement :records))
                (association (first (getf replacement :streams))))
           (test-assert (and (= 2 (length records))
                             (equal (getf association :records) (mapcar (lambda (record) (getf record :id)) records)))
                        "One seed maps to both consecutive canonical records in order.")
           (loop for record in records
                 for text in (list inner outer)
                 for reference = (getf (getf record :data) :source-reference)
                 for cursor = (getf record :cursor)
                 do (let ((page (application-transcript-source-read (second cursor) (getf reference :source-id) cursor :after 0 :limit 31)))
                      (test-assert (and (= (length text) (getf page :length))
                                        (string= text (getf page :text) :end1 31))
                                   "Each nested append retains the exact prepared body."))))
         (conversation-append-user-message conversation outer)
         (conversation-append-provider-item
          conversation (json-object "type" "message" "role" "assistant"
                                    "content" (vector (json-object "type" "output_text" "text" inner))))
         (application-transcript-finish application)
         (acp-source-tests--drain connection)
         (let ((count (fifo-cache-count *application-transcript-sources*)))
           (test-call-with-function-replacements
            (list (list 'log-append (lambda (&rest arguments) (declare (ignore arguments))
                                     (error 'file-error :pathname (conversation-log-pathname conversation)))))
            (lambda ()
              (test-assert (handler-case
                               (progn (conversation-append-record conversation (list :message :role ':assistant :content outer)) nil)
                             (conversation-invariant-error () t))
                           "The injected append failure is reported.")))
           (test-assert (= count (fifo-cache-count *application-transcript-sources*))
                        "A failed append publishes no source descriptor."))))
      (setf (conversation-record-preparer conversation)
            (lambda (raw) (declare (ignore raw)) (error 'simple-error)))
      (let ((sequence (conversation-next-sequence conversation)))
        (conversation-append-record conversation (list :message :role ':assistant :content outer))
        (test-assert (= (1+ sequence) (conversation-next-sequence conversation))
                     "A preparation failure does not prevent persistence.")
        (let ((source *application-transcript-pending-source*))
          (test-assert (and source (> (application-transcript-source-retained-weight)
                                      *application-transcript-source-byte-limit*))
                       "The unresolved fallback singleton is charged at its actual retained weight.")
          (application-transcript-source-read (application-transcript-source-scope source)
                                              (application-transcript-source-identifier source)
                                              (application-transcript-source-cursor source) :after 0 :limit 7)
          (test-assert (null *application-transcript-pending-source*)
                       "Storage validation replaces the pending body with a bounded region.")))
      (conversation-append-record conversation (list :message :role ':assistant :content outer))
      (application-client-hub-close application ':closed)
      (test-assert (null *application-transcript-pending-source*) "Channel teardown releases its pending singleton.")))
  nil)

(-> test-acp-durable-source-settlement () null)
(defun test-acp-durable-source-settlement ()
  "Test that durable preparation and source validation preserve the append boundary."
  (let ((*application-client-page-byte-target* 8192))
    (acp-source-tests--durable-settlement))
  nil)
