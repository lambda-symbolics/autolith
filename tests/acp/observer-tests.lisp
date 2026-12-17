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
