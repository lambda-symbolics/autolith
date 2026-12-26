(in-package #:autolith)

;;;; -- ACP Tool Presentation Tests --

(-> test-acp-observer-tool-title-previews () null)
(defun test-acp-observer-tool-title-previews ()
  "Preview principal arguments without control characters or unbounded titles."
  (dolist (case (list (list "lisp.eval" (json-object "compile" t "forms" #("(load-it)" "(+ 1 2)")) "(load-it) (+ 1 2)")
                     (list "shell.run" (json-object "async" t "command" "git status") "git status")
                     (list "resource.read" (json-object "uri" "channel:current") "channel:current")
                     (list "custom" (json-object "z" 9 "a" #(1 2)) "2 items")
                     (list "custom" (json-object "flag" (argo:json-false)) "false")))
    (destructuring-bind (name arguments preview) case
      (test-assert (search preview (acp-tool-title name arguments))
                   "the title previews the principal argument")))
  (dolist (arguments (list nil (json-object) (json-object "form" "")))
    (test-assert (string= "lisp.eval" (acp-tool-title "lisp.eval" arguments))
                 "empty arguments use the canonical tool name"))
  (let ((title (acp-tool-title "lisp.eval"
                               (json-object "form" (format nil "~C[31m~A~%tail"
                                                            #\Esc (make-string 100 :initial-element #\界))))))
    (test-assert (<= (text-cell-width title) (+ (text-cell-width "lisp.eval") 3 48))
                 "argument previews are bounded in display cells")
    (test-assert (not (find-if (lambda (character)
                                (or (< (char-code character) 32)
                                    (= (char-code character) 127)))
                              title))
                 "titles contain no control characters"))
  nil)

(-> acp-observer-test-message (string &key (:sequence integer) (:role keyword) (:id (option string))
                                          (:active-p boolean)) list)
(defun acp-observer-test-message (text &key (sequence 1) (role ':assistant) id active-p)
  "Return a protocol message record with durable or active stream coordinates."
  (list :id (or id (format nil "r~D" sequence)) :order (list sequence (if active-p 1 0))
        :cursor (unless active-p sequence) :kind ':message
        :data (list :role role :text text :active-p active-p :start 0 :end (length text))))

(-> test-acp-observer-submission-provenance () null)
(defun test-acp-observer-submission-provenance ()
  "Test that only the editor's correlated prompt is suppressed as a live echo."
  (let* ((service (make-instance 'acp-service))
         (session (make-instance 'acp-session :service service :identifier "channel"))
         (updates nil))
    (setf (channel-subscription-operation-id session) "editor:1")
    (test-call-with-function-replacements
     (list (list 'acp-session--send (lambda (recipient update)
                                     (declare (ignore recipient))
                                     (push update updates)
                                     nil)))
     (lambda ()
       (loop for operation in '("editor:1" "terminal:1")
             for sequence from 1
             do (channel-subscription-event
                 session (list :event :topic ':transcript :operation-id operation
                               :data (list :op ':insert :records
                                           (list (acp-observer-test-message "same" :role ':user :sequence sequence))))))
       (test-assert (equal (mapcar #'agentcomms:acp-update-kind updates) '(:user-message-chunk))
                    "the other client's identical message is visible"))))
  nil)

(-> test-acp-attachment-history-boundary () null)
(defun test-acp-attachment-history-boundary ()
  "Test that the client reads initial history outside subscription delivery and processes replay or a reset without repeating text."
  (dolist (status '(:resumed :reset-required))
    (let* ((service   (make-instance 'acp-service))
           (session   (make-instance 'acp-session :service service :identifier "channel" :topics '(:transcript)
                                     :connection nil :loaded-p t))
           (prepare-p nil)
           (calls     nil)
           (withdrawn nil)
           (output    nil)
           (seed      (acp-observer-test-message "part" :sequence 1 :id "stream" :active-p t)))
      (test-call-with-function-replacements
       (list (list 'world-mux-subscribe
                    (lambda (connection &key channel-id topics epoch cursor fields prepare-function ready-function
                                             event-function close-function delivery-error-function unhandled-event-function)
                      (declare (ignore connection channel-id fields close-function
                                       delivery-error-function unhandled-event-function))
                     (if (null topics)
                         (values nil (list :status ':fresh :epoch "first" :cursor 11 :record-sequence 1
                                           :snapshot (list :streams (list seed))))
                         (let* ((cut (list :status status :epoch "first" :cursor 11 :record-sequence 2
                                           :snapshot (when (eq status ':reset-required) '(:state nil)))))
                           (test-assert (and withdrawn (equal (list epoch cursor) '("first" 11)))
                                        "attachment resumes from the withdrawn cut")
                           (setf prepare-p t)
                           (unwind-protect (funcall prepare-function cut)
                             (setf prepare-p nil))
                           (when (eq status ':resumed)
                             (funcall event-function
                                      '(:event :topic :transcript
                                        :data (:op :append :id "stream" :offset 4 :text "ial")))
                             (funcall event-function
                                      (list :event :topic ':transcript
                                            :data  (list :op ':replace :remove-ids (list "stream")
                                                         :streams '((:id "stream" :records ("r2" "r3")))
                                                         :records (list (acp-observer-test-message "par" :sequence 2)
                                                                        (acp-observer-test-message "tial reply" :sequence 3))))))
                           (funcall ready-function nil cut "wire")
                           (values nil cut)))))
             (list 'world-mux-unsubscribe (lambda (route) (declare (ignore route)) (setf withdrawn t) nil))
             (list 'world-mux-call
                    (lambda (connection method &key channel-id route fields)
                      (declare (ignore connection channel-id route))
                     (test-assert (and withdrawn (eq method ':history)) "the cut-only route is withdrawn before history")
                     (let ((after   (getf fields :after :missing))
                           (through (getf fields :through-record-sequence)))
                       (push (list after through prepare-p) calls)
                       (list :records (list (if after
                                                (acp-observer-test-message "partial reply" :sequence 2)
                                                (acp-observer-test-message "question" :role ':user)))
                              :more-p nil :through-record-sequence through))))
             (list 'acp-session--send
                   (lambda (recipient update)
                     (declare (ignore recipient))
                     (when-let ((content (agentcomms:json-get update "content")))
                       (push (agentcomms:acp-content-text content) output))
                     nil)))
       (lambda ()
         (acp-session--attach-load session)
         (if (eq status ':resumed)
             (progn
               (test-assert (equal calls '((nil 1 nil))) "initial history runs outside the prepare barrier")
               (test-assert (equal (reverse output) '("question" "part" "ial" " reply"))
                            "canonical replacement does not repeat either streamed prefix"))
             (progn
               (test-assert (equal (reverse calls) '((nil 1 nil) (1 2 t)))
                            "a reset fetches only the missing durable tail through the reset cut")
               (test-assert (equal (reverse output) '("question" "partial reply"))
                            "The editor receives no provisional text after the reset.")))))))
  nil)

(-> test-acp-observer-recovery-gap () null)
(defun test-acp-observer-recovery-gap ()
  "Test that a reset reports a lost stream instead of repeating an uncertain prefix."
  (let* ((service (make-instance 'acp-service))
         (session (make-instance 'acp-session :service service :identifier "channel"))
         (updates nil))
    (test-call-with-function-replacements
     (list (list 'acp-session--send (lambda (recipient update)
                                     (declare (ignore recipient))
                                     (push update updates)
                                     nil)))
     (lambda ()
       (acp-session--record session (acp-observer-test-message "shown" :id "active" :active-p t))
       (test-assert (handler-case
                        (progn (channel-subscription-prepare-attachment
                                session '(:status :reset-required :record-sequence 2 :snapshot (:streams nil)))
                               nil)
                      (channel-subscription-unavailable () t))
                    "the route cannot present a reset with an unknown overlap")
       (test-assert (= 2 (length updates)) "the editor sees a recovery notice after the original prefix"))))
  nil)

(-> acp-observer-test--drain-transcript (world-mux-connection list) list)
(defun acp-observer-test--drain-transcript (connection sessions)
  "Deliver queued transcript packets to SESSIONS and return their data in order."
  (let ((events nil))
    (loop for item = (with-lock-held ((world-mux-connection-lock connection))
                       (first (world-mux-queue-head (world-mux-connection-output connection))))
          while item
          for prepared = (if (autolith-protocol:world-mux-item-prepare item)
                             (funcall (autolith-protocol:world-mux-item-prepare item))
                             item)
          do (when prepared
               (let ((packet (world-frame-decode (world-mux-item-payload prepared))))
                 (when (eq (getf (rest packet) :topic) ':transcript)
                   (push (getf (rest packet) :data) events)
                   (dolist (session sessions)
                     (channel-subscription-event session packet)))))
             (with-lock-held ((world-mux-connection-lock connection))
               (world-mux--queue-pop (world-mux-connection-output connection)))
             (when (autolith-protocol:world-mux-item-after item)
               (funcall (autolith-protocol:world-mux-item-after item))))
    (nreverse events)))

(-> acp-observer-test--split-settlement
    (&key (:target integer) (:first-size integer) (:second-size integer) (:mode keyword)) null)
(defun acp-observer-test--split-settlement (&key target first-size second-size mode)
  "Test split settlement and a fresh subscriber with TARGET, text sizes and MODE."
  (with-test-configuration (configuration)
    (let* ((*application-client-page-byte-target* target)
           (conversation                          (conversation-create configuration))
           (application                           (make-instance 'application :configuration configuration :conversation conversation
                                                                 :world-server  (test-world-server configuration)))
           (connection                            (make-world-mux-connection :server (world-mux-server-create nil :identity nil)))
           (route                                 (make-world-mux-route :connection connection :identifier "1" :request-id 1
                                                                        :channel-id (conversation-identifier conversation)
                                                                        :topics '(:transcript) :fields nil))
           (service                               (make-instance 'acp-service))
           (early                                 (make-instance 'acp-session :service service :identifier "channel"))
           (late                                  (make-instance 'acp-session :service service :identifier "channel"))
           (sessions                              (list early))
           (updates                               (make-hash-table :test #'eq))
           (events                                nil)
           (first-text                            (make-string first-size :initial-element #\a))
           (stream-tail                           (make-string second-size :initial-element #\b))
           (extra                                 " unseen")
           (second-text                           (if (eq mode ':mismatch)
                                                      (make-string second-size :initial-element #\c)
                                                      (concatenate 'string stream-tail extra)))
           (appended-p                            nil))
      (unwind-protect
           (test-call-with-function-replacements
            (list (list 'acp-session--send
                        (lambda (recipient update)
                          (let* ((content (gethash "content" update))
                                 (text    (and (hash-table-p content) (gethash "text" content))))
                            (when (stringp text)
                              (push text (gethash recipient updates))))
                          nil)))
            (lambda ()
              (labels ((drain ()
                         "Deliver the current native packets."
                         (setf events (nconc events (acp-observer-test--drain-transcript connection sessions))))

                       (append-message (text)
                         "Append TEXT as one durable assistant record."
                         (conversation-append-record conversation (list :message :role ':assistant :content text))
                         (drain))

                       (output (session)
                         "Return the text presented to SESSION."
                         (apply #'concatenate 'string (reverse (gethash session updates)))))
                (setf (gethash "1" (world-mux-connection-routes connection)) route)
                (autolith-protocol::world-mux--check-channel-subscription route (world-mux-route-fields route))
                (test-assert (application-client-subscribe application :route route) "The native route subscribes.")
                (drain)
                (dolist (text (list first-text stream-tail))
                  (loop for start from 0 below (length text) by 65536
                        do (application-transcript-delta application ':message
                                                         (subseq text start (min (length text) (+ start 65536))))
                           (drain)))
                (append-message first-text)
                (unless (or (member mode '(:finish :mixed)) (find ':replace events :key (lambda (event) (getf event :op))))
                  (append-message second-text)
                  (setf appended-p t))
                (let* ((replacement (find ':replace events :key (lambda (event) (getf event :op))))
                       (association (first (getf replacement :streams))))
                  (test-assert (and association (getf association :more-p) (zerop (getf association :offset -1)))
                               "The first bounded replacement explicitly leaves a continuation."))
                (multiple-value-bind (snapshot cut) (application-client-history-snapshot application)
                  (test-assert (null (getf snapshot :streams)) "A fresh snapshot has no already-settled stream.")
                  (channel-subscription-prepare-attachment
                   late (list :status ':fresh :record-sequence cut :snapshot snapshot)))
                (setf (gethash late updates) nil)
                (push late sessions)
                (unless (or appended-p (member mode '(:finish :mixed)))
                  (append-message second-text))
                (when (eq mode ':mixed)
                  (application-transcript-delta application ':thought "explanation")
                  (drain))
                (let ((previous (length events)))
                  (if (eq mode ':mixed)
                      (test-call-with-function-replacements
                       (list (list 'application-client-history--frame-size (lambda (frame) (declare (ignore frame)) nil)))
                       (lambda () (application-transcript-finish application)))
                      (application-transcript-finish application))
                  (drain)
                  (when (eq mode ':mixed)
                    (let ((packets (nthcdr previous events)))
                      (test-assert (and (= (length packets) 2)
                                        (null (getf (first packets) :records))
                                        (getf (first packets) :streams)
                                        (eq (getf (first (getf (second packets) :records)) :kind) ':thought))
                                   "A physical split publishes both the close-only link and unmatched thought."))))
                (test-assert (and (null (application-transcript-streams application))
                                  (null (getf (application-client-history-snapshot application) :streams))
                                  (zerop (hash-table-count (acp-session-streams early))))
                             "Finishing closes the producer continuation and the presented stream.")
                (when (member mode '(:mismatch :finish))
                  (append-message stream-tail))
                (let* ((extra-output (case mode
                                       (:partial
                                        extra)
                                       (:mismatch
                                        (concatenate 'string second-text stream-tail))
                                       (:finish
                                        stream-tail)
                                       (:mixed
                                        "explanation")))
                       (late-output  (case mode
                                       (:partial
                                        second-text)
                                       (:mismatch
                                        (concatenate 'string second-text stream-tail))
                                       (:finish
                                        stream-tail)
                                       (:mixed
                                        "explanation")))
                       (expected     (concatenate 'string first-text stream-tail extra-output)))
                  (test-assert (string= (output early) expected)
                               "The original subscriber sees each streamed character once and every unseen suffix.")
                  (test-assert (string= (output late) late-output)
                               "The later subscriber receives subsequent durable text in full.")))))
        (application-client-hub-close application ':closed))))
  nil)

(-> test-acp-observer-split-settlement () null)
(defun test-acp-observer-split-settlement ()
  "Test bounded stream continuations, partial overlap, snapshots, mismatch and finish."
  (dolist (case (list (list :target 8192 :first-size 10000 :second-size 10001 :mode ':partial)
                      (list :target (* 8 1024 1024) :first-size 4300000 :second-size 4300001 :mode ':partial)
                      (list :target 8192 :first-size 10000 :second-size 10001 :mode ':mismatch)
                      (list :target 8192 :first-size 10000 :second-size 10001 :mode ':mixed)
                      (list :target 8192 :first-size 10000 :second-size 10001 :mode ':finish)))
    (apply #'acp-observer-test--split-settlement case))
  nil)

(-> test-client-transcript-singleton-preflight () null)
(defun test-client-transcript-singleton-preflight ()
  "Test that a complete singleton uses only its actual association at the frame boundary."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (application  (make-instance 'application :configuration configuration :conversation conversation
                                        :world-server  (test-world-server configuration)))
           (text         (make-string 20000 :initial-element #\x)))
      (application-transcript-delta application ':message text)
      (let* ((stream  (getf (application-transcript-streams application) :message))
             (id      (getf (application-transcript-stream-record stream) :id))
             (record  (application-transcript--record
                       (application-client-history--scope conversation) :order '(1 0) :kind ':message :time 1
                       :data (application-transcript--text ':markdown text :role ':assistant)))
             (link    (list :id id :records (list (getf record :id))))
             (packet  (list :op ':replace :remove-ids (list id) :records (list record) :streams (list link)))
             (limit   (world-frame-size (application-transcript--event application packet)))
             (prepare (symbol-function 'application-transcript--prepare)))
        (test-call-with-function-replacements
         (list (list 'application-transcript--prepare
                     (lambda (app data &key attribution)
                       (when (> (world-frame-size (application-transcript--event app data :attribution attribution)) limit)
                         (world-frame--fail ':size))
                       (funcall prepare app data :attribution attribution))))
         (lambda ()
           (test-assert (not (handler-case
                                 (progn (application-transcript--preflight-singleton application record :kind ':message) nil)
                               (world-frame-error () t)))
                        "A singleton that exactly fits its real frame passes the preflight.")))))
    nil))
