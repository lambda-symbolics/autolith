(in-package #:autolith)

;;;; -- Pending Work Recovery --

(-> test-pending-native--state (&key (:work list) (:active (option list)) (:prefix (integer 0))) list)
(defun test-pending-native--state (&key work active (prefix 0))
  "Return identified pending state with steering and optional native WORK."
  (list :snapshot-identifier       "native-snapshot"
        :active-work active :active-work-identifier (and active "active-id")
        :steering-in-flight-items
        (list (agent-steering-input-create :identifier "flight-id" :content "flight"))
        :steering-items '("steer") :work-items work
        :vault-capture-identifiers '("capture-id")
        :steering-promotion-prefix-count prefix :legacy-p nil))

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

(-> test-pending-native--extended-form () list)
(defun test-pending-native--extended-form ()
  "Return a historical v2 fixture with a positional native extension."
  '(:pending-inputs :version 2 :snapshot-identifier "snapshot" :conversation-id "c"
    :active-work nil :steering-in-flight nil :steering nil :work ((:message "keep"))
    :vault-capture-identifiers nil :steering-promotion-prefix-count 0
    :native-work (:active-work nil :items ((:position 1 :work (:native-lisp "never")))
                  :steering-promotion-prefix-count 0)))

(-> test-pending-native-work-form-rejections () null)
(defun test-pending-native-work-form-rejections ()
  "Test finite strict extension records, conflicts, positions and prefix projection."
  (test-assert (input-state-from-form
                (test-pending-native--extended-form) "c")
               "valid proposed format is accepted before malformed controls")
  (dolist (extension
           '(nil () (:items nil) (:active-work nil :items nil :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position -1 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 0.5 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 2 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 0 :work (:message "x")))
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 0 :position 1 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 0 :work (:native-lisp "x" "extra")))
              :steering-promotion-prefix-count 0)
             (:active-work (:identifier "" :work (:native-lisp "x")) :items nil
              :steering-promotion-prefix-count 0)
             (:active-work (:identifier "id" :work (:native-lisp 42)) :items nil
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 1 :work (:native-lisp "x"))
                                       (:position 0 :work (:native-lisp "y")))
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 0 :work (:native-lisp "x"))
                                       (:position 0 :work (:native-lisp "y")))
              :steering-promotion-prefix-count 0)
             (:active-work nil :items ((:position 1 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 3)
             (:active-work nil :items ((:position 1 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 1)
             (:active-work nil :items ((:position 1 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 0 :unknown t)
             (:active-work nil :items ((:position 1 :work (:native-lisp "x")))
              :steering-promotion-prefix-count 0 :items nil)))
    (let ((form (copy-tree (test-pending-native--extended-form))))
      (setf (getf (rest form) :native-work) extension)
      (test-assert (null (input-state-from-form form "c"))
                   "malformed native metadata rejects the entire snapshot")))
  nil)

(-> test-pending-native--lifecycle
    (&key (:legacy-p boolean) (:native-active-p boolean) (:empty-p boolean) (:extended-p boolean))
    null)
(defun test-pending-native--lifecycle (&key legacy-p native-active-p empty-p extended-p)
  "Test that recovered inputs are published inline."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "c"))
           (ui           (terminal-ui-create :terminal (make-instance 'waiting-recording-terminal :columns 60)))
           (application  (make-instance 'application :configuration configuration
                                       :conversation conversation :ui ui))
           (path         (configuration-pending-inputs-path configuration (conversation-pathname conversation)))
           (legacy       (configuration-legacy-pending-inputs-path configuration))
           (state        (if empty-p
                             (list :snapshot-identifier "empty" :active-work nil :work-items '((:native-lisp "never"))
                                   :steering-promotion-prefix-count 1)
                             (test-pending-native--state
                              :active (if native-active-p '(:native-lisp "active-native") '(:message "active"))
                              :work '((:native-lisp "head") (:message "keep") (:native-lisp "tail")) :prefix 1)))
           (form
             (if extended-p
                 '(:pending-inputs :version 2 :snapshot-identifier "native-snapshot" :conversation-id "c"
                   :active-work nil :steering-in-flight ((:identifier "flight-id" :input "flight"))
                   :steering ("steer") :work ((:message "keep"))
                   :vault-capture-identifiers ("capture-id") :steering-promotion-prefix-count 0
                   :native-work (:active-work                     (:identifier "active-id" :work (:native-lisp "active-native"))
                                 :items                           ((:position 0 :work (:native-lisp "head"))
                                                                   (:position 2 :work (:native-lisp "tail")))
                                 :steering-promotion-prefix-count 1))
                 (input-state->form state "c")))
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
      (snapshot-write (if legacy-p legacy path) form)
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
               (test-assert (input-state-form-shape-p saved) "The recovered snapshot has a supported vault shape.")
               (test-assert (equal (mapcar #'first (getf (rest saved) :work)) (mapcar #'first expected))
                            "Every recovered work item is written inline in queue order.")
               (test-assert (= (getf (rest saved) :steering-promotion-prefix-count) 1)
                            "The full promoted prefix is preserved after recovery."))
             (unless empty-p
               (let ((entries (application-input-controller--take-steering controller)))
                 (test-assert
                  (and (equal (mapcar #'agent-steering-input-content entries) '("flight" "steer"))
                       (equal (agent-steering-input-identifier (first entries)) "flight-id"))
                  "The steering order and reserved receipt are preserved after recovery.")))
             (when legacy-p
               (test-assert (not (probe-file legacy))
                            "The legacy file is removed after canonical publication.")))
        (when controller (application-input-controller-stop controller)))))
  nil)

(-> test-pending-native-work-lifecycle () null)
(defun test-pending-native-work-lifecycle ()
  "Test that inputs from current and historical snapshots are recovered."
  (dolist (legacy-p '(nil t))
    (dolist (native-active-p '(nil t))
      (test-pending-native--lifecycle :legacy-p legacy-p :native-active-p native-active-p))
    (test-pending-native--lifecycle :legacy-p legacy-p :empty-p t)
    (test-pending-native--lifecycle :legacy-p legacy-p :native-active-p t :extended-p t))
  nil)

(-> test-pending-native-work-vault () null)
(defun test-pending-native-work-vault ()
  "Test that current and historical vault captures are republished inline."
  (with-test-configuration (configuration)
    (let* ((application (recovery-input-vault-tests--application configuration "c"))
           (path        (application-recovery-input-vault--path application))
           (old-form    '(:id "capture" :captured-at 1 :active-work nil
                          :steering-in-flight nil :steering nil :work ((:message "keep"))
                          :steering-promotion-prefix-count 0
                          :native-work (:active-work nil :items ((:position 1 :work (:native-lisp "never")))
                                        :steering-promotion-prefix-count 0))))
      (ensure-directories-exist path)
      (snapshot-write path (recovery-input-vault-tests--vault-form
                             (application-conversation application) (list old-form)))
      (let ((captures (application-recovery-input-vault-captures application)))
        (test-assert (equal (getf (first captures) :work-items) '((:message "keep") (:native-lisp "never")))
                     "Both ordinary and native work are read from the historical vault.")
        (application-recovery-input-vault--write-captures application captures)
        (multiple-value-bind (saved complete-p) (snapshot-read path)
          (test-assert (and complete-p
                            (equal (getf (first (getf (rest saved) :captures)) :work)
                                   '((:message "keep") (:native-lisp "never"))))
                       "Historical vault work is republished inline in its original order.")))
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

(-> test-pending-native-work-finite-and-legacy () null)
(defun test-pending-native-work-finite-and-legacy ()
  "Test finite parsing, duplicate/conflicting records, and historical input formats."
  (dolist (location '(:outer :native :items :item :source))
    (let* ((form   (copy-tree (test-pending-native--extended-form)))
           (native (getf (rest form) :native-work))
           (cycle  (list :cycle)))
      (setf (rest cycle) cycle)
      (ecase location
        (:outer
         (setf (rest (last form)) form))
        (:native
         (setf (getf (rest form) :native-work) cycle))
        (:items
         (setf (getf native :items) cycle))
        (:item
         (setf (getf native :items) (list cycle)))
        (:source
         (setf (getf (first (getf native :items)) :work) cycle)))
      (test-assert (null (input-state-from-form form "c"))
                   "circular extension structures reject without traversal hangs")))
  (dolist (kind '(:duplicate :conflict :inline :improper :wrong-conversation))
    (let ((form (copy-tree (test-pending-native--extended-form))))
      (ecase kind
        (:duplicate
         (setf form (append form '(:work nil))))
        (:conflict
         (setf (getf (rest form) :active-work) '(:identifier "a" :work (:message "ordinary"))
               (getf (getf (rest form) :native-work) :active-work)
               '(:identifier "b" :work (:native-lisp "native"))))
        (:inline
         (setf (getf (rest form) :work) '((:native-lisp "ambiguous"))))
        (:improper
         (setf (getf (rest form) :native-work) '(:items . :bad)))
        (:wrong-conversation
         (setf (getf (rest form) :conversation-id) "other")))
      (test-assert (null (input-state-from-form form "c"))
                   "conflicting and wrong-identity extensions reject")))
  (test-assert
   (equal (getf (input-state-from-form
                 '(:pending-inputs :version 1 :conversation-id "c" :steering ("s")
                   :work ((:message "m"))) "c") :work-items)
          '((:message "m")))
   "v1 restore keeps its historical behavior")
  (test-assert
   (equal (getf (input-state-from-form
                 '(:pending-inputs :version 2 :snapshot-identifier "old" :conversation-id "c"
                   :active-work (:identifier "id" :work (:native-lisp "old-active"))
                   :steering-in-flight nil :steering nil :work ((:native-lisp "old-inline"))) "c")
               :work-items) '((:native-lisp "old-inline")))
   "historical inline-native v2 input is readable without an extension")
  nil)

(-> test-pending-native-work-identities () null)
(defun test-pending-native-work-identities ()
  "Test that omitted work, native receipts and foreign legacy identities are handled."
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
           (legacy       (configuration-legacy-pending-inputs-path configuration)))
      (conversation-append-user-message conversation "already committed"
                                        :pending-input-identifier "active-id")
      (let ((filtered (input-state-filter-persisted
                       (input-state-from-form form "c") conversation)))
        (test-assert (null (getf filtered :active-work))
                     "restored native active identity is filtered after durable acknowledgement"))
      (setf (getf (rest form) :conversation-id) "foreign")
      (snapshot-write legacy form)
      (let ((before     (read-file-into-byte-vector legacy))
            (controller (make-instance 'application-input-controller :application application :main-thread nil)))
        (application-input-controller--load-pending controller)
        (test-assert (null (application-input-controller--state controller :work-items))
                     "legacy input belonging to another conversation is never adopted")
        (test-assert (equalp before (read-file-into-byte-vector legacy))
                     "failed legacy identity validation preserves the foreign bytes"))
      (let* ((capture  '(:id "native-only" :captured-at 1
                         :active-work (:native-lisp "only-active") :active-work-identifier "native-id"
                         :work-items nil :steering-promotion-prefix-count 0))
             (saved    (application-recovery-input-vault--capture-form capture))
             (restored (application-recovery-input-vault--capture-from-form saved legacy)))
        (test-assert (and (equal (getf restored :active-work) '(:native-lisp "only-active"))
                          (equal (getf restored :active-work-identifier) "native-id")
                          (null (getf restored :work-items)))
                     "native-active-only captures retain their identity without an ordinary payload"))
      (let ((capture '(:id "capture" :captured-at 1 :active-work nil
                       :steering-in-flight nil :steering nil :work ((:message "keep"))
                       :native-work nil)))
        (test-assert (null (application-recovery-input-vault--capture-from-form capture legacy))
                     "capture reconstruction preserves present NIL metadata for rejection"))))
  nil)
