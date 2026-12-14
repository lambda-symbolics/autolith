(in-package #:autolith)

;;;; -- Fullscreen Outcome Transactions --

(-> tool-outcome-test--call (t string) list)
(defun tool-outcome-test--call (identifier call-id)
  "Return a clickable pending invocation presentation."
  (list identifier
        (list (termdown:make-widget ':tool "▸ (probe " '(:copy "original call"))
              (terminal-span ':tool (format nil "~S)" call-id)))
        (list :kind ':call :call-key (list :call "owner" call-id) :state ':pending :entry-kind ':tool-call :group "probe")))

(-> tool-outcome-test--result
    (t string &key (:state keyword) (:body list) (:job-id (option string))) list)
(defun tool-outcome-test--result (identifier call-id &key (state ':success) body job-id)
  "Return an outcome with independently controllable retained BODY and job identity."
  (list identifier nil
        (list :kind ':result :call-key (list :call "owner" call-id)
              :state state :body body :retain-output-p (not (null body))
              :job-key (and job-id (list :job "owner" job-id)))))

(-> tool-outcome-test--text (fullscreen-terminal-ui) string)
(defun tool-outcome-test--text (ui)
  "Return all resident committed text in append order."
  (let ((viewport (fullscreen-terminal-ui-viewport ui)))
    (with-output-to-string (output)
      (loop for index below (clinedi:transcript-viewport-chunk-count viewport)
            do (write-string (clinedi:transcript-viewport-chunk-text viewport index) output)))))

(-> test-fullscreen-outcome-batch () null)
(defun test-fullscreen-outcome-batch ()
  "Replace interleaved invocations without losing their clickable arguments."
  (with-terminal-ui (ui (fullscreen-test--ui
                         (make-instance 'recording-terminal :columns 80 :rows 20)))
    (fullscreen-test--present
     ui (list (tool-outcome-test--call 1 "first")
              (tool-outcome-test--call 2 "second")
              (tool-outcome-test--result 3 "second" :state ':failure
                                                    :body  (list (terminal-span ':plain
                                                                                (format nil "~%  │ error"))))
              (tool-outcome-test--result 4 "first")))
    (test-assert (and (= (fullscreen-test--chunk-count ui) 2)
                      (search "✓ (probe \"first\")" (tool-outcome-test--text ui))
                      (search "! (probe \"second\")" (tool-outcome-test--text ui))
                      (search "  │ error" (tool-outcome-test--text ui)))
                 "outcomes replace their own original invocations")
    (test-assert (equal '(:copy "original call")
                        (terminal-ui-fullscreen--click-action ui 4 1))
                 "replacing a header preserves its widget action")
    (fullscreen-test--present ui (list (tool-outcome-test--result 4 "first")))
    (test-assert (= (fullscreen-test--chunk-count ui) 2)
                 "completed record identities deduplicate"))
  nil)

(-> test-fullscreen-annotation-restoration () null)
(defun test-fullscreen-annotation-restoration ()
  "Restore an annotation's call, deduplicate it, and preserve it through completion."
  (with-terminal-ui (ui (fullscreen-test--ui (make-instance 'recording-terminal :columns 80)))
    (let* ((origin (tool-outcome-test--call 1 "restored"))
           (entry  (append (second origin)
                           (list (terminal-span ':dim (format nil "~%operation 1: edit"))
                                 (terminal-span ':dim (format nil "~%operation 2: edit")))))
           (annotation
             (list 2 "verdict for original command"
                   (list :kind ':annotation :call-key '(:call "owner" "restored")
                         :annotations (list (terminal-span ':annotation (format nil "~%permission verdict")))
                          :origin     origin))))
      (setf (second origin) entry
            (getf (third origin) :entry-layout) (lambda (width) (declare (ignore width)) entry))
      (fullscreen-test--present ui (list annotation))
      (test-assert (and (= 1 (fullscreen-test--chunk-count ui))
                        (search "restored" (tool-outcome-test--text ui))
                        (search "permission verdict" (tool-outcome-test--text ui)))
                   "A judgment restores its original invocation in one chunk.")
      (fullscreen-test--present ui (list annotation))
      (test-assert (= 1 (fullscreen-test--chunk-count ui))
                   "Repeated annotation identities do not duplicate the verdict.")
      (let ((result (tool-outcome-test--result
                     3 "restored" :state ':failure :body (list (terminal-span ':plain (format nil "~%output"))))))
        (setf (getf (third result) :entry-transform) #'application--resource-edit-failure-entry)
        (fullscreen-test--present ui (list result)))
      (dolist (width '(40 80))
        (terminal-ui-resize ui width :rows 20)
        (let* ((text     (tool-outcome-test--text ui))
               (position (search "permission verdict" text)))
          (test-assert (and position
                            (not (search "permission verdict" text :start2 (1+ position)))
                            (search "output" text))
                       "Per-operation failure bodies and relayout retain one call-owned judgment.")))
      (fullscreen-test--present
       ui (list (list 4 "verdict for missing command in /workspace"
                      (list :kind ':annotation :call-key '(:call "owner" "missing")
                             :origin nil))))
      (test-assert (and (= 2 (fullscreen-test--chunk-count ui))
                        (search "missing command in /workspace" (tool-outcome-test--text ui)))
                   "A missing origin displays the self-identifying fallback atomically."))))

(-> test-fullscreen-outcome-retag () null)
(defun test-fullscreen-outcome-retag ()
  "Keep replacement identity valid through job reassignment."
  (let ((ui (fullscreen-test--ui (make-instance 'recording-terminal :columns 80))))
    (fullscreen-test--present ui (list (tool-outcome-test--call 1 "tagged")))
    (fullscreen-test--present ui (list (tool-outcome-test--result 3 "tagged")))
    (fullscreen-test--present
     ui (list (tool-outcome-test--result 4 "tagged" :state ':pending :job-id "old")
              (tool-outcome-test--result 5 "tagged" :state ':pending :job-id "new")))
    (fullscreen-test--present
     ui (list (list 6 nil (list :kind ':completion :job-key '(:job "owner" "old")
                                :state ':failure))))
    (test-assert (and (= 3 (hash-table-count (fullscreen-terminal-ui-presentation-records ui)))
                      (search "▸ (probe" (tool-outcome-test--text ui)))
                 "job reassignment drops obsolete aliases and ignores their later completion")
    (fullscreen-test--present
     ui (list (list 7 nil (list :kind ':completion :job-key '(:job "owner" "new")
                                :state ':success))))
    (test-assert (search "✓ (probe" (tool-outcome-test--text ui))
                 "the current job completes its invocation"))
  nil)

(-> test-fullscreen-outcome-eviction-and-reset () null)
(defun test-fullscreen-outcome-eviction-and-reset ()
  "Forget semantic aliases and associated result identities at the residency boundary."
  (let* ((*fullscreen-transcript-character-limit* 1000)
         (ui                                      (fullscreen-test--ui (make-instance 'recording-terminal :columns 80))))
    (fullscreen-test--present
     ui (list (tool-outcome-test--call '(:conversation "owner" 1) "old")
              (tool-outcome-test--result '(:conversation "owner" 2) "old" :job-id "job")))
    (loop for sequence from 3 to 40
          do (terminal-ui-append-finalized ui (list :conversation "owner" sequence)
                                           (make-string 80 :initial-element #\x)))
    (test-assert (and (zerop (hash-table-count (fullscreen-terminal-ui-presentation-records ui)))
                      (not (terminal-ui--finalized-p ui '(:conversation "owner" 1)))
                      (not (terminal-ui--finalized-p ui '(:conversation "owner" 2))))
                 "eviction removes call and job aliases together with their outcomes")
    (fullscreen-test--present ui (list (tool-outcome-test--call 100 "new")))
    (terminal-ui-reset-transcript ui)
    (test-assert (and (zerop (fullscreen-test--chunk-count ui))
                      (zerop (hash-table-count (fullscreen-terminal-ui-presentation-records ui))))
                 "reset clears resident aliases"))
  nil)

(-> test-transcript-entry-semantics () null)
(defun test-transcript-entry-semantics ()
  "Use explicit groups regardless of glyphs, styles, or widget representation."
  (dolist (fullscreen-p '(nil t))
    (let* ((terminal (make-instance 'recording-terminal :columns 100 :rows 24))
           (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p))
           (entries  (list
                      (list 1 (list (terminal-span ':failure "first"))
                            '(:entry-kind :tool-call :group "same"))
                      (list 2 (list (termdown:make-widget ':notice "second" '(:copy "value")))
                            '(:entry-kind :tool-call :group "same"))
                      (list 3 (list (terminal-span ':tool "▸ (fake.call)"))
                            '(:entry-kind :message :group nil)))))
      (with-terminal-ui (ui ui)
        (recording-terminal-reset terminal)
        (setf (terminal-interactive-p terminal) nil)
        (if fullscreen-p
            (fullscreen-test--present ui entries)
            (loop for (identifier entry metadata) in entries
                  do (terminal-ui-append-finalized ui identifier entry :group (getf metadata :group))))
        (let ((text (if fullscreen-p (tool-outcome-test--text ui)
                        (clinedi:ansi-strip (recording-terminal-output terminal)))))
          (test-assert (string= text (format nil "first~%second~%~%▸ (fake.call)~%~%"))
                       "explicit groups, including NIL, determine transcript spacing"))
        (when fullscreen-p
          (test-assert (equal '(:copy "value")
                              (terminal-ui-fullscreen--click-action ui 1 2))
                       "semantic grouping preserves widget actions"))
        (let ((entry (list (terminal-span ':success "✓ qualified.tool"))))
          (test-assert
           (and (string= (terminal-ui--finalized-content ui entry :group nil)
                         (format nil "✓ qualified.tool~%~%"))
                (string= (terminal-ui--finalized-content ui entry :group ':success)
                         (format nil "✓ qualified.tool~%")))
           "explicit NIL is a block even when the entry looks compact")))))
  (dolist (group '(nil "probe" :call))
    (let* ((ui   (fullscreen-test--ui (make-instance 'recording-terminal :columns 100)))
           (call (tool-outcome-test--call 2 "spacing"))
           (key  '(:call "owner" "spacing")))
      (setf (getf (third call) :group) group)
      (fullscreen-test--present
       ui (list (list 1 "before" '(:entry-kind :message :group "before")) call))
      (fullscreen-test--present
       ui (list (tool-outcome-test--result 3 "spacing" :state ':pending :job-id "job")))
      (fullscreen-test--present
       ui (list (list 4 nil (list :kind ':completion :job-key '(:job "owner" "job")
                                 :state ':failure :retain-output-p t
                                 :body (list (terminal-span ':plain (format nil "~%  │ completed")))))))
      (let ((resident (gethash key (fullscreen-terminal-ui-presentation-records ui))))
        (test-assert (and (equal group (getf resident :group))
                          (eq (getf resident :entry-kind) ':tool-call)
                          (eq (getf resident :state) ':failure)
                          (string= (getf resident :prefix) (string #\Newline))
                          (uiop:string-suffix-p
                           (tool-outcome-test--text ui)
                           (format nil "  │ completed~%~:[~%~;~]" group)))
                     "job completion preserves the invocation's group, prefix, and entry kind"))))
  nil)

(-> test-tool-outcome-selection-metadata () null)
(defun test-tool-outcome-selection-metadata ()
  "Select lifecycle metadata without decoding a supplied item or formatting failure bodies."
  (with-test-configuration (configuration)
    (let* ((application (application-tool-outcome-tests--application configuration))
           (call        (application-tool-outcome-tests--call 1 "raw"))
           (item        (json-decode (getf (rest call) :wire-json)))
           (completion  (application-tool-outcome-tests--completion 2 "exec:raw" :outcome ':failure)))
      (test-call-with-function-replacements
       (list (list 'json-decode
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error "Selection decoded a supplied provider item.")))
             (list 'application--failure-result-rows
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error "Selection formatted an unselected failure body."))))
       (lambda ()
         (let ((metadata (application--record-tool-outcome-basic
                          application call nil :item item :metadata-only-p t)))
           (test-assert (equal (getf metadata :call-key)
                               (application--tool-outcome-key application ':call "raw"))
                        "raw provider metadata uses the decoded item"))
         (let ((metadata (application--record-tool-outcome-basic
                          application completion nil :metadata-only-p t)))
           (test-assert (and (eq (getf metadata :state) ':failure)
                             (null (getf metadata :body)))
                        "raw completion metadata retains lifecycle state without a body"))))))
  nil)
