(in-package #:autolith)

;;;; -- Pending Work Recovery --

(-> test-pending-native--state (&key (:work list) (:active (option list)) (:prefix (integer 0))) list)
(defun test-pending-native--state (&key work active (prefix 0))
  "Return identified pending state with steering and optional native WORK."
  (list :snapshot-identifier             "native-snapshot"
        :active-work active :active-work-identifier (and active "active-id")
        :steering-in-flight-items
        (list (agent-steering-input-create :identifier "flight-id" :content "flight"))
        :steering-items '("steer") :work-items work
        :vault-capture-identifiers       '("capture-id")
        :steering-promotion-prefix-count prefix))

(-> test-pending-native--projection (list) list)
(defun test-pending-native--projection (state)
  "Return the observable payload and identities of normalized STATE."
  (list (getf state :active-work) (getf state :active-work-identifier)
        (mapcar (lambda (entry)
                  (list (agent-steering-input-identifier entry)
                        (agent-steering-input-content entry)))
                (getf state :steering-in-flight-items))
        (getf state :steering-items) (getf state :work-items)
        (getf state :vault-capture-identifiers)
        (getf state :steering-promotion-prefix-count)))

(-> test-pending-native--lifecycle
    (&key (:native-active-p boolean) (:empty-p boolean))
    null)
(defun test-pending-native--lifecycle (&key native-active-p empty-p)
  "Test that recovered inputs are published inline."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "c"))
           (application  (make-instance 'application :configuration configuration
                                       :conversation                conversation))
           (path         (configuration-pending-inputs-path configuration (conversation-pathname conversation)))
           (state        (if empty-p
                             (list :snapshot-identifier "empty" :active-work nil :work-items '((:native-lisp "never"))
                                   :steering-promotion-prefix-count 1)
                             (test-pending-native--state
                              :active (if native-active-p '(:native-lisp "active-native") '(:message "active"))
                              :work '((:native-lisp "head") (:message "keep") (:native-lisp "tail")) :prefix 1)))
           (form         (input-state->form state "c"))
           (expected     (cond
                           (empty-p
                            '((:native-lisp "never")))
                           (native-active-p
                            '((:native-lisp "head") (:native-lisp "active-native")
                              (:message "keep") (:native-lisp "tail")))
                           (t
                            '((:native-lisp "head") (:message "active") (:message "keep") (:native-lisp "tail")))))
           (controller   nil))
      (conversation-append-user-message conversation "seed")
      (snapshot-write path form)
      (unwind-protect
            (progn
              (setf controller (application-input-controller-create application))
              (let ((work (application-input-controller--state controller :work-items)))
                (test-assert
                 (equal (mapcar (lambda (item) (list (first item) (user-message-input-text (second item)))) work)
                        expected)
                 "The promoted prefix precedes interrupted and ordinary work after recovery."))
              (multiple-value-bind (saved complete-p) (snapshot-read path)
                (test-assert complete-p "A complete checksummed snapshot is published after recovery.")
                (test-assert (equal (mapcar #'first (getf (rest saved) :work)) (mapcar #'first expected))
                             "Every recovered work item is written inline in queue order.")
                (test-assert (= (getf (rest saved) :steering-promotion-prefix-count) 1)
                             "The full promoted prefix is preserved after recovery."))
              (unless empty-p
                (let ((entries (application-input-controller--take-steering controller)))
                  (test-assert
                   (and (equal (mapcar #'agent-steering-input-content entries) '("flight" "steer"))
                        (equal (agent-steering-input-identifier (first entries)) "flight-id"))
                   "The steering order and reserved receipt are preserved after recovery."))))
        (when controller (application-input-controller-stop controller)))))
  nil)

(-> test-pending-native-work-lifecycle () null)
(defun test-pending-native-work-lifecycle ()
  "Test that inputs from snapshots are recovered."
  (dolist (native-active-p '(nil t))
    (test-pending-native--lifecycle :native-active-p native-active-p))
  (test-pending-native--lifecycle :empty-p t)
  nil)

(-> test-pending-native-work-vault () null)
(defun test-pending-native-work-vault ()
  "Test that native work in vault captures is preserved."
  (with-test-configuration (configuration)
    (let ((application (recovery-input-vault-tests--application configuration "c")))
      (dolist (active '(nil (:native-lisp "active-native")))
        (let* ((state   (test-pending-native--state
                         :active active :work '((:message "keep") (:native-lisp "never")) :prefix 1))
               (capture (append (list :id "capture" :captured-at 1) state)))
          (setf (getf state :vault-capture-identifiers) nil)
          (application-recovery-input-vault--write-captures application (list capture))
          (let ((restored (first (application-recovery-input-vault-captures application))))
            (test-assert restored "The current capture payload can be decoded after restart.")
            (test-assert (equal (test-pending-native--projection restored)
                                (test-pending-native--projection state))
                         "The active identity and full payload are preserved in the saved capture."))))))
  nil)

(-> test-pending-native-work-identities () null)
(defun test-pending-native-work-identities ()
  "Test that omitted work and native receipts are handled."
  (let* ((state   (test-pending-native--state
                   :work '((:ignored "omit") (:native-lisp "native") (:message "keep")) :prefix 2))
         (form    (input-state->form state "c"))
         (decoded (input-state-from-form form "c")))
    (test-assert (equal (getf decoded :work-items) '((:native-lisp "native") (:message "keep")))
                 "Only restorable work is included in the inline queue.")
    (test-assert (= (getf decoded :steering-promotion-prefix-count) 1)
                 "full prefix is projected through omitted non-restorable work"))
  (let* ((state (test-pending-native--state
                 :active '(:message "promoted") :work '((:message "companion") (:native-lisp "queued")) :prefix 1)))
    (setf (getf state :active-promoted-steering-p) t)
    (let ((decoded (input-state-from-form (input-state->form state "c") "c")))
      (multiple-value-bind (promoted ordinary) (input-state-queued-work decoded)
        (test-assert (and (equal (user-message-input-pending-input-identifier (second (first promoted))) "active-id")
                          (equal (mapcar (lambda (item) (user-message-input-text (second item))) promoted)
                                 '("promoted" "companion"))
                          (equal ordinary '((:native-lisp "queued"))))
                     "An active promoted receipt and queued native work survive the same snapshot."))))
  (with-test-configuration (configuration root)
    (declare (ignore root))
    (let* ((application  (recovery-input-vault-tests--application configuration "c"))
           (conversation (application-conversation application))
           (state        (test-pending-native--state :active '(:native-lisp "active")
                                                      :work '((:message "keep")) :prefix 1))
           (form         (input-state->form state "c"))
           (path         (configuration-recovery-input-vault-path
                          configuration (conversation-pathname conversation))))
      (conversation-append-user-message conversation "already committed"
                                        :pending-input-identifier "active-id")
      (let ((filtered (input-state-filter-persisted
                       (input-state-from-form form "c") conversation)))
        (test-assert (null (getf filtered :active-work))
                     "restored native active identity is filtered after durable acknowledgement"))
      (let* ((capture  '(:id "native-only" :captured-at 1
                         :active-work (:native-lisp "only-active") :active-work-identifier "native-id"
                         :work-items nil :steering-promotion-prefix-count 0))
             (saved    (application-recovery-input-vault--capture-form capture))
             (restored (application-recovery-input-vault--capture-from-form saved path)))
        (test-assert (and (equal (getf restored :active-work) '(:native-lisp "only-active"))
                          (equal (getf restored :active-work-identifier) "native-id")
                          (null (getf restored :work-items)))
                     "native-active-only captures retain their identity without an ordinary payload"))))
  nil)
