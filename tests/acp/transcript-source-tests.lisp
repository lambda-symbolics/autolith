(in-package #:autolith)

;;;; -- ACP Transcript Source Windows --

(-> acp-source-tests--replace-body (conversation string) null)
(defun acp-source-tests--replace-body (conversation text)
  "Atomically replace the fixture segment after changing its second record body."
  (let* ((path      (conversation-log-pathname conversation))
         (temporary (make-pathname :name (make-identifier) :defaults path))
         (records   nil))
    (conversation-map-records conversation (lambda (record) (push record records)))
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
              (world-server-tests--call-with-mux
               server
               (lambda (legacy)
                 (test-assert
                  (eq ':permission-denied
                      (client-recovery-tests--request-error
                       (lambda () (world-mux-call legacy ':history :channel-id channel :fields '(:sources-p t)))))
                  "Source references require explicit negotiation.")))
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
  "Test source windows at a small physical frame limit."
  (test-call-with-function-replacements
   (list (list 'world-frame--octet-limit (lambda () 8192)))
   #'acp-source-tests--windows)
  nil)
