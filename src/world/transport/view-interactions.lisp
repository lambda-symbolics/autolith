(in-package #:autolith)

(defstruct (channel-view-interaction (:constructor channel-view-interaction--make))
  "The client state for one semantic interaction across revisions."
  descriptor hidden-input (top 0) anchor notice waiting-p picker revising-p fact-manager onboarding
  ui composer-p composer-active-p saved-input saved-lisp-input-p)

(defstruct (channel-view-interactions (:constructor channel-view-interactions-create (ui answer-function)))
  "The terminal dialogs for one channel view. ANSWER-FUNCTION takes ID, REVISION, ACTION and VALUE."
  ui answer-function entries owns-display-p saved-cursor-visible-p showing-picker-p saved-program-status)

(-> channel-view-interactions-open-p (channel-view-interactions) boolean)
(defun channel-view-interactions-open-p (controller)
  "Return true if CONTROLLER has an open dialog."
  (not (null (channel-view-interactions-entries controller))))

(-> channel-view-interaction--action-schema (list (option keyword)) list)
(defun channel-view-interaction--action-schema (descriptor action)
  "Return the schema of the advertised ACTION in DESCRIPTOR, or NIL."
  (and (find action (getf descriptor :actions) :key (lambda (item) (getf item :id)))
       (getf (find action (getf descriptor :answer-schema) :key (lambda (item) (getf item :action)))
             :schema)))

(-> channel-view-interaction--picker (list) clinedi:selection-session)
(defun channel-view-interaction--picker (descriptor)
  "Restore the selected choice and search query for a complete list or a page."
  (let* ((content (getf descriptor :content))
         (query   (getf content :query))
         (items   (loop for choice in (getf content :choices)
                        for spans = (getf choice :description-spans)
                        collect (let ((item (copy-list choice)))
                                  (setf (getf item :name) (getf choice :label)
                                        (getf item :value) (getf choice :id))
                                  (when spans
                                    (setf (getf item :description-spans)
                                          (terminal-channel-records--notice-spans
                                           (getf spans :text) (getf spans :details))))
                                  item)))
         (session (terminal-ui--picker-session
                   items :initial-value (getf content :default-id)
                         :search-p      (and (null query)
                                             (getf content :search-p
                                                   (not (null (channel-view-interaction--action-schema
                                                               descriptor ':search))))))))
    (when query
      (setf (clinedi:selection-session-query session) query))
    session))

(-> channel-view-interaction--create
    (list &optional (option terminal-ui) (option channel-view-interaction)) channel-view-interaction)
(defun channel-view-interaction--create (descriptor &optional ui previous)
  "Create the client state for DESCRIPTOR. Restore the selected picker identity from PREVIOUS if present."
  (when (eq (getf descriptor :kind) ':fact-manager)
    (return-from channel-view-interaction--create
      (channel-view-interaction--make :descriptor descriptor :fact-manager (fact-manager-create ui descriptor))))
  (when (eq (getf descriptor :kind) ':onboarding)
    (return-from channel-view-interaction--create
      (channel-view-interaction--make :descriptor descriptor :onboarding (onboarding-client-create ui descriptor))))
  (when (and (eq (getf descriptor :kind) ':restart)
             (channel-view-interaction--action-schema descriptor ':submit))
    (return-from channel-view-interaction--create
      (channel-view-interaction--make :descriptor descriptor :ui ui :composer-p t)))
  (when (member (getf descriptor :kind) '(:picker :approval :restart))
    (let* ((picker  (channel-view-interaction--picker descriptor))
           (session (and previous (channel-view-interaction-picker previous)))
           (id      (and session (clinedi:selection-session-selected-id session)))
           (query   (and session
                         (null (getf (getf descriptor :content) :query))
                         (null (getf (getf (channel-view-interaction-descriptor previous) :content) :query))
                         (clinedi:selection-session-query session))))
      (when (and query (plusp (length query)))
        (clinedi:selection-session-handle-event picker (list ':insert query))
        (when (and id (null (selector-items (clinedi:selection-session-selector picker)))
                   (not (find id (getf (getf descriptor :content) :choices)
                              :test #'equal :key (lambda (choice) (getf choice :id)))))
          (setf picker (channel-view-interaction--picker descriptor))))
      (when (find id (selector-items (clinedi:selection-session-selector picker))
                  :test #'equal :key (lambda (item) (getf item :id)))
        (clinedi:selection-session-select-id picker id))
      (return-from channel-view-interaction--create
        (channel-view-interaction--make :descriptor descriptor :picker picker))))
  (channel-view-interaction--make
   :descriptor descriptor :ui ui
   :hidden-input (if (eq (getf descriptor :kind) ':form)
                     (make-array 64 :element-type 'character :initial-element #\Null :fill-pointer 0))))

(-> channel-view-interaction--update (channel-view-interaction list) null)
(defun channel-view-interaction--update (entry descriptor)
  "Update the specialized client state of ENTRY from DESCRIPTOR."
  (when-let ((manager (channel-view-interaction-fact-manager entry)))
    (fact-manager--update manager descriptor))
  (when-let ((client (channel-view-interaction-onboarding entry)))
    (onboarding-client--update client descriptor))
  (setf (channel-view-interaction-descriptor entry) descriptor
        (channel-view-interaction-waiting-p entry) nil
        (channel-view-interaction-revising-p entry) nil
        (channel-view-interaction-notice entry) nil)
  nil)

(-> channel-view-interaction--clear-buffer (string) null)
(defun channel-view-interaction--clear-buffer (buffer)
  "Overwrite the full capacity of the private BUFFER."
  (dotimes (index (array-total-size buffer))
    (setf (row-major-aref buffer index) #\Null))
  (setf (fill-pointer buffer) 0)
  nil)

(-> channel-view-interaction--clear (channel-view-interaction &key (:release-p boolean)) null)
(defun channel-view-interaction--clear (entry &key (release-p t))
  "Clear private input. If RELEASE-P is true, restore the saved draft."
  (when (and release-p (channel-view-interaction-composer-active-p entry))
    (let ((ui (channel-view-interaction-ui entry)))
      (terminal-ui-set-input ui (channel-view-interaction-saved-input entry))
      (terminal-ui-set-lisp-input ui (channel-view-interaction-saved-lisp-input-p entry))
      (setf (channel-view-interaction-composer-active-p entry) nil)))
  (when-let ((buffer (channel-view-interaction-hidden-input entry)))
    (channel-view-interaction--clear-buffer buffer))
  nil)

(-> channel-view-interactions-close (channel-view-interactions) null)
(defun channel-view-interactions-close (controller)
  "Close all dialogs, clear masked fields and restore the transcript."
  (mapc #'channel-view-interaction--clear (channel-view-interactions-entries controller))
  (setf (channel-view-interactions-entries controller) nil)
  (channel-view-interactions-paint controller))

(-> channel-view-interactions-reset (channel-view-interactions list) null)
(defun channel-view-interactions-reset (controller descriptors)
  "Replace the open dialogs with the supported DESCRIPTORS from a snapshot."
  (let ((previous (channel-view-interactions-entries controller)))
    (setf (channel-view-interactions-entries controller)
          (loop for descriptor in descriptors
                when (channel-view-interaction--supported-p descriptor)
                  collect (let ((entry (find (getf descriptor :id) previous :test #'equal
                                            :key                                  (lambda (item) (getf (channel-view-interaction-descriptor item) :id)))))
                            (if (and entry (or (channel-view-interaction-fact-manager entry)
                                               (channel-view-interaction-onboarding entry)
                                               (and (or (channel-view-interaction-picker entry)
                                                        (channel-view-interaction-composer-p entry))
                                                    (eql (getf descriptor :revision)
                                                         (getf (channel-view-interaction-descriptor entry) :revision)))))
                                (progn
                                  (when (> (getf descriptor :revision)
                                           (getf (channel-view-interaction-descriptor entry) :revision))
                                    (channel-view-interaction--update entry descriptor))
                                  entry)
                                (channel-view-interaction--create descriptor (channel-view-interactions-ui controller) entry)))))
    (dolist (entry previous)
      (unless (member entry (channel-view-interactions-entries controller)) (channel-view-interaction--clear entry))))
  (channel-view-interactions-paint controller))

(-> channel-view-interaction--supported-p (list) boolean)
(defun channel-view-interaction--supported-p (descriptor)
  "Return true if the terminal can render the kind and actions in DESCRIPTOR."
  (not (null (and (getf descriptor :actions)
                  (or (member (getf descriptor :kind) '(:picker :approval :restart :onboarding :fact-manager))
                      (and (getf descriptor :protected-p)
                           (member (getf descriptor :kind) '(:form :page))))))))

(-> channel-view-interactions-apply (channel-view-interactions keyword list) null)
(defun channel-view-interactions-apply (controller topic data)
  "Apply one ordered interaction event to CONTROLLER."
  (let* ((entries  (channel-view-interactions-entries controller))
         (id       (getf data :id))
         (revision (getf data :revision))
         (entry    (find id entries :test #'equal
                         :key             (lambda (item) (getf (channel-view-interaction-descriptor item) :id))))
         (previous (and entry (getf (channel-view-interaction-descriptor entry) :revision))))
    (case topic
      ((:interaction-opened :interaction-updated)
       (when (and (channel-view-interaction--supported-p data) (or (null previous) (> revision previous)))
         (if (and entry (or (and (channel-view-interaction-fact-manager entry) (eq (getf data :kind) ':fact-manager))
                            (and (channel-view-interaction-onboarding entry) (eq (getf data :kind) ':onboarding))))
             (channel-view-interaction--update entry data)
            (progn
              (when entry (channel-view-interaction--clear entry))
             (let ((next (channel-view-interaction--create data (channel-view-interactions-ui controller) entry)))
               (if (and entry (channel-view-interaction-revising-p entry))
                   ;; Leave nested approvals above an updated picker.
                   (setf (first (member entry entries)) next)
                   (setf (channel-view-interactions-entries controller) (cons next (remove entry entries)))))))))
      (:interaction-settled
       ;; The acceptance of a page request precedes the new revision.
       (when (and entry (eql revision previous)
                  (not (and (channel-view-interaction-revising-p entry) (eq (getf data :status) ':accepted))))
         (channel-view-interaction--clear entry)
         (setf (channel-view-interactions-entries controller) (remove entry entries))))))
  (channel-view-interactions-paint controller))

;;;; -- Display --

(-> channel-view-interaction--frame (channel-view-interaction (integer 1) (integer 1))
    (values list integer integer boolean))
(defun channel-view-interaction--frame (entry columns height)
  "Lay out ENTRY at COLUMNS by HEIGHT. Return rows, cursor row and column, and cursor visibility."
  (when (channel-view-interaction-fact-manager entry)
    (return-from channel-view-interaction--frame (fact-manager--frame (channel-view-interaction-fact-manager entry))))
  (when (channel-view-interaction-onboarding entry)
    (return-from channel-view-interaction--frame
      (onboarding-client--frame (channel-view-interaction-onboarding entry)
                                :notice    (channel-view-interaction-notice entry)
                                :waiting-p (channel-view-interaction-waiting-p entry))))
  (let* ((content (getf (channel-view-interaction-descriptor entry) :content))
         (body    (getf content :body-spans))
         (spans   (or (and body (terminal-channel-records--notice-spans (getf body :text) (getf body :details)))
                      (list (terminal-span ':plain (sanitize-text (or (getf content :body) ""))))))
         (notice  (channel-view-interaction-notice entry))
         (ui      (channel-view-interaction-ui entry)))
    (if notice
        (push (terminal-span ':failure (format nil "~A~%" (sanitize-text notice))) spans))
    (let* ((plain   (terminal--spans-text spans))
           (display (if ui (terminal--render-spans (terminal-ui-terminal ui) spans) plain)))
      (multiple-value-bind (pairs cursor-row column)
          (clinedi:wrap-styled-editor-rows plain display :columns columns)
        (let* ((rows    (mapcar #'second pairs))
               (input-p (not (null (channel-view-interaction-hidden-input entry))))
               (top     (min (max 0 (- (length rows) height)) (channel-view-interaction-top entry))))
          (if (and input-p (not (eql cursor-row (channel-view-interaction-anchor entry))))
              (setf top (max 0 (- (1+ cursor-row) height))
                    (channel-view-interaction-anchor entry) cursor-row))
          (setf (channel-view-interaction-top entry) top)
          (values (subseq rows top (min (+ top height) (length rows)))
                  (min (1- height) (max 0 (- cursor-row top))) column
                  (and input-p (<= top cursor-row) (< cursor-row (+ top height))
                       (not (channel-view-interaction-waiting-p entry)))))))))

(-> channel-view-interaction--show-picker (terminal-ui channel-view-interaction) null)
(defun channel-view-interaction--show-picker (ui entry)
  "Display the current picker page at the available height."
  (let* ((descriptor (channel-view-interaction-descriptor entry))
         (content    (getf descriptor :content)))
    (terminal-ui--show-picker
     ui (channel-view-interaction-picker entry)
     :title         (getf descriptor :title)
     :visible-count (or (getf content :visible-count) *terminal-ui-visible-completions*)
     :match-count   (and (getf content :query) (not (channel-view-interaction-revising-p entry)) (getf content :count))
     :hint          (or (channel-view-interaction-notice entry)
                        (when-let ((spans (getf content :hint-spans)))
                          (terminal-channel-records--notice-spans (getf spans :text) (getf spans :details)))
                        (getf content :hint)
                        (and (getf content :search-p
                                   (channel-view-interaction--action-schema descriptor ':search))
                             *terminal-ui-picker-search-hint*)))))

(-> channel-view-interaction--show-composer (terminal-ui channel-view-interaction) null)
(defun channel-view-interaction--show-composer (ui entry)
  "Set aside the draft and display the native Lisp composer for ENTRY."
  (unless (channel-view-interaction-composer-active-p entry)
    (setf (channel-view-interaction-ui entry) ui
          (channel-view-interaction-saved-input entry)
          (terminal-ui--submission-input ui (line-editor-text (terminal-ui-editor ui)))
          (channel-view-interaction-saved-lisp-input-p entry) (terminal-ui-lisp-input-p ui)
          (channel-view-interaction-composer-active-p entry) t)
    (terminal-ui-set-input ui "")
    (terminal-ui-set-lisp-input ui t))
  (terminal-ui-append-finalized
   ui (format nil "debugger-input/~A/~D" (getf (channel-view-interaction-descriptor entry) :id)
                                       (getf (channel-view-interaction-descriptor entry) :revision))
   (application-hint-line (getf (getf (channel-view-interaction-descriptor entry) :content) :message)))
  (when-let ((notice (channel-view-interaction-notice entry)))
    (terminal-ui-append-finalized ui (list "debugger-input-notice" (getf (channel-view-interaction-descriptor entry) :id) notice)
                                 (terminal-failure-line notice)))
  (terminal-ui--paint-live ui)
  nil)

(-> channel-view-interactions-paint (channel-view-interactions) null)
(defun channel-view-interactions-paint (controller)
  "Paint the active dialog unless the boot screen owns the display."
  (let* ((ui           (channel-view-interactions-ui controller))
         (entry        (first (channel-view-interactions-entries controller)))
         (picker       (and entry (channel-view-interaction-picker entry)))
         (restore      (channel-view-interactions-showing-picker-p controller))
         (previous     (channel-view-interactions-saved-program-status controller))
         (blocked-kind (and picker (not (terminal-ui-boot-waiting-p ui))
                            (if (eq (getf (channel-view-interaction-descriptor entry) :kind) ':approval)
                                ':permission
                                ':question))))
    (cond
      (blocked-kind
       (unless previous
         (setf (channel-view-interactions-saved-program-status controller) (copy-list (terminal-ui-program-status ui))))
       (when (or (null previous) (not (equal (terminal-ui-program-status ui) (list ':blocked blocked-kind))))
         (terminal-ui-report-program-status ui ':blocked :kind blocked-kind)))
      (previous
       (setf (channel-view-interactions-saved-program-status controller) nil)
       (terminal-ui-report-program-status ui (first previous) :kind (second previous))))
    (unless (terminal-ui-boot-waiting-p ui)
      (when (and restore (not picker))
        (terminal-ui--hide-picker ui)
        (setf (channel-view-interactions-showing-picker-p controller) nil))
      (cond
        ((and entry (not picker) (not (channel-view-interaction-composer-p entry)))
         (unless (channel-view-interactions-owns-display-p controller)
           (unless (terminal-ui-live-output-suspended-p ui)
             (setf (channel-view-interactions-saved-cursor-visible-p controller)
                   (fullscreen-terminal-ui-cursor-visible-p ui)
                   (channel-view-interactions-owns-display-p controller) t
                   (terminal-ui-live-output-suspended-p ui) t)))
         (when-let ((manager (channel-view-interaction-fact-manager entry)))
           (when (and (null (channel-view-interaction-notice entry))
                      (or (channel-view-interaction-waiting-p entry)
                          (fact-manager--window-request manager)))
             (return-from channel-view-interactions-paint nil)))
         (when (channel-view-interactions-owns-display-p controller)
           (let ((terminal (terminal-ui-terminal ui)))
             (multiple-value-bind (rows row column visible-p)
                 (channel-view-interaction--frame entry (max 1 (terminal-columns terminal)) (max 1 (terminal-rows terminal)))
               (setf (fullscreen-terminal-ui-cursor-visible-p ui) visible-p)
               (terminal-ui-fullscreen-paint ui :rows rows :cursor-row row :cursor-column column)))))
        (t
         (when (channel-view-interactions-owns-display-p controller)
           (setf (fullscreen-terminal-ui-cursor-visible-p ui)
                 (channel-view-interactions-saved-cursor-visible-p controller)
                 (channel-view-interactions-owns-display-p controller) nil
                 (terminal-ui-live-output-suspended-p ui) nil
                 restore t)
           (terminal-ui-fullscreen-invalidate ui))
         (when (and entry (eq (getf (channel-view-interaction-descriptor entry) :kind) ':restart))
           (when-let ((notice (getf (getf (channel-view-interaction-descriptor entry) :content) :description-spans)))
             (terminal-ui-append-finalized
              ui (format nil "debugger-condition/~A" (getf (channel-view-interaction-descriptor entry) :id))
              (terminal-channel-records--notice-spans (getf notice :text) (getf notice :details)))))
         (when (and entry (channel-view-interaction-composer-p entry))
           (channel-view-interaction--show-composer ui entry))
         (when picker
           (channel-view-interaction--show-picker ui entry)
           (setf (channel-view-interactions-showing-picker-p controller) t))
         (when (or picker restore)
           (terminal-ui--paint-live ui))))))
  nil)


;;;; -- Answers and Input --

(-> channel-view-interaction--answer (channel-view-interaction (option keyword) t) list)
(defun channel-view-interaction--answer (entry action value)
  "Return the identified answer if ENTRY advertises ACTION."
  (let ((descriptor (channel-view-interaction-descriptor entry)))
    (when (and action (channel-view-interaction--action-schema descriptor action))
      (list (getf descriptor :id) (getf descriptor :revision) action value))))

(-> channel-view-interaction--valueless-answer (channel-view-interaction (option keyword)) list)
(defun channel-view-interaction--valueless-answer (entry action)
  "Return a null answer only if ACTION has the null schema."
  (when (eq (getf (channel-view-interaction--action-schema
                   (channel-view-interaction-descriptor entry) action) :type) ':null)
    (channel-view-interaction--answer entry action ':null)))

(-> channel-view-interaction--edit-hidden (channel-view-interaction t) null)
(defun channel-view-interaction--edit-hidden (entry event)
  "Edit the private input of ENTRY and overwrite discarded storage."
  (let ((buffer (channel-view-interaction-hidden-input entry)))
    (cond
      ((and (consp event) (member (first event) '(:insert :paste :line)) (stringp (second event)))
       (let ((required (+ (length buffer) (length (second event)))))
         (if (> required (array-total-size buffer))
             (let ((grown (make-array (max required (* 2 (array-total-size buffer)))
                                     :element-type    'character
                                     :initial-element #\Null
                                     :fill-pointer    (length buffer))))
               (replace grown buffer)
               (channel-view-interaction--clear-buffer buffer)
               (setf buffer grown
                     (channel-view-interaction-hidden-input entry) grown))))
       (loop for character across (second event)
             unless (or (< (char-code character) 32) (<= 127 (char-code character) 159))
               do (vector-push character buffer)))
      ((eq event ':backspace)
       (when (plusp (length buffer))
         (decf (fill-pointer buffer))
         (setf (aref buffer (fill-pointer buffer)) #\Null)))
      ((member event '(:kill-line :kill-to-end))
       (channel-view-interaction--clear-buffer buffer))))
  nil)

(-> channel-view-interaction--picker-event (channel-view-interaction t) list)
(defun channel-view-interaction--picker-event (entry event)
  "Filter complete lists locally and request a new page when a paged query changes."
  (let* ((session     (channel-view-interaction-picker entry))
         (descriptor  (channel-view-interaction-descriptor entry))
         (content     (getf descriptor :content))
         (query       (clinedi:selection-session-query session))
         (next-query  (if (and (getf content :query)
                               (channel-view-interaction--action-schema descriptor ':search))
                          (terminal-ui--picker-query query event)
                          query))
         (page-action (case event
                        (:page-up
                         ':previous)
                        (:page-down
                         ':next))))
    (cond
      ((not (equal query next-query))
       (channel-view-interaction--answer entry ':search next-query))
      ((and (eq event ':delete) (channel-view-interaction--action-schema descriptor ':remove))
       (when-let ((id (clinedi:selection-session-selected-id session)))
         (channel-view-interaction--answer entry ':remove id)))
      ((and page-action (channel-view-interaction--action-schema descriptor page-action))
       (channel-view-interaction--valueless-answer entry page-action))
      (t
       (multiple-value-bind (action item) (clinedi:selection-session-handle-event session event)
         (case action
           (:accept
             (if (getf item :action)
                 (channel-view-interaction--valueless-answer entry (getf item :action))
                 (channel-view-interaction--answer entry ':choose (getf item :value))))
           (:cancel
             (channel-view-interaction--valueless-answer
              entry (if (channel-view-interaction--action-schema descriptor ':cancel-diagnosis)
                        ':cancel-diagnosis
                        ':cancel)))))))))

(-> channel-view-interactions-waiting-p (channel-view-interactions) boolean)
(defun channel-view-interactions-waiting-p (controller)
  "Return true while the active dialog awaits a new revision or settlement."
  (let ((entry (first (channel-view-interactions-entries controller))))
    (and entry (channel-view-interaction-waiting-p entry)
         (null (channel-view-interaction-notice entry)))))

(-> channel-view-interaction--event (channel-view-interaction t &key (:height (integer 1)) (:columns (integer 1))) list)
(defun channel-view-interaction--event (entry event &key height columns)
  "Handle EVENT locally. Return an identified answer if one was chosen."
  (declare (ignore columns))
  (let ((buffer (channel-view-interaction-hidden-input entry)))
    (when (channel-view-interaction-waiting-p entry)
      (return-from channel-view-interaction--event nil))
    (setf (channel-view-interaction-notice entry) nil)
    (cond
      ((channel-view-interaction-fact-manager entry)
       (fact-manager--event (channel-view-interaction-fact-manager entry) event))
      ((channel-view-interaction-onboarding entry)
       (onboarding-client--event (channel-view-interaction-onboarding entry) event))
      ((channel-view-interaction-picker entry)
       (channel-view-interaction--picker-event entry event))
      ((member event '(:escape :interrupt :end-of-input))
       (channel-view-interaction--valueless-answer entry ':cancel))
      ((and buffer (eq event ':submit))
       (if (find-if-not (lambda (character) (find character *line-whitespace*)) buffer)
           (channel-view-interaction--answer entry ':submit (copy-seq buffer))
           (progn (setf (channel-view-interaction-notice entry) "Enter an API key.") nil)))
      ((or (member event '(:page-up :page-down :scroll-up :scroll-down))
           (and (consp event) (eq (first event) ':scroll) (integerp (second event))))
       (let ((delta (case event
                      (:page-up
                       (- height))
                      (:page-down
                       height)
                      (:scroll-up
                       -1)
                      (:scroll-down
                       1)
                      (otherwise
                       (second event)))))
         (setf (channel-view-interaction-top entry) (max 0 (+ (channel-view-interaction-top entry) delta)))
         nil))
      (buffer
       (channel-view-interaction--edit-hidden entry event)))))

(-> channel-view-interaction--composer-answer (channel-view-interaction keyword t) list)
(defun channel-view-interaction--composer-answer (entry action payload)
  "Return a restart answer from native input, or retain rejected attachments for correction."
  (case action
    (:submit
     (multiple-value-bind (text images)
         (etypecase payload
           (user-message-input
            (values (user-message-input-text payload)
                    (user-message-input-image-pathnames payload)))
           (string
            (values payload nil)))
       (terminal-ui-set-input (channel-view-interaction-ui entry) payload)
       (cond
         (images
          (setf (channel-view-interaction-notice entry) "restart argument input cannot include image attachments")
          nil)
         ((non-empty-string-p text)
          (channel-view-interaction--answer entry ':submit text))
         (t
          (channel-view-interaction--valueless-answer entry ':cancel)))))
    ((:escape :interrupt :end-of-input)
     (channel-view-interaction--valueless-answer entry ':cancel))))

(-> channel-view-interactions-dispatch (channel-view-interactions t) boolean)
(defun channel-view-interactions-dispatch (controller event)
  "Handle EVENT if a dialog owns input. Send an answer without the UI lock."
  (let* ((ui       (channel-view-interactions-ui controller))
         (terminal (terminal-ui-terminal ui))
         (entry    nil)
         (revision nil)
         (native-p nil)
         (action   nil)
         (payload  nil)
         (answer   nil)
         (secret   nil))
    (unwind-protect
         (progn
           (with-terminal-ui-locked (ui)
             (when (or (terminal-ui-boot-waiting-p ui)
                       (null (setf entry (first (channel-view-interactions-entries controller))))
                       (member event '(:stream-end :resize)))
               (return-from channel-view-interactions-dispatch nil))
             (when (channel-view-interaction-waiting-p entry)
               (return-from channel-view-interactions-dispatch t))
             (setf revision (getf (channel-view-interaction-descriptor entry) :revision)
                   native-p (channel-view-interaction-composer-p entry))
             (when native-p (setf (channel-view-interaction-notice entry) nil))
             (if native-p
                 (if (member event '(:escape :interrupt :end-of-input))
                     (setf action event)
                     (multiple-value-setq (action payload) (terminal-ui--process-locked-event ui event)))
                 (progn
                   (setf answer (channel-view-interaction--event entry event
                                                               :height  (max 1 (- (terminal-rows terminal) 2))
                                                               :columns (max 1 (terminal-columns terminal))))
                   (when (and answer (channel-view-interaction-hidden-input entry) (eq (third answer) ':submit))
                     (setf secret (fourth answer))))))
           (when native-p
             (when-let ((submission (terminal-ui--run-pending-action ui)))
               (setf action ':submit payload submission)))
           (with-terminal-ui-locked (ui)
             (unless (and (eq entry (first (channel-view-interactions-entries controller)))
                          (eql revision (getf (channel-view-interaction-descriptor entry) :revision))
                          (not (channel-view-interaction-waiting-p entry)))
               (return-from channel-view-interactions-dispatch t))
             (when native-p
               (setf answer (channel-view-interaction--composer-answer entry action payload)))
             (when answer
               (when-let ((manager (channel-view-interaction-fact-manager entry)))
                 (setf (fact-manager-pending-action manager) (third answer)))
               (when-let ((client (channel-view-interaction-onboarding entry)))
                 (setf (onboarding-client-demo-running-p client) (eq (third answer) ':demo)))
               (channel-view-interaction--clear entry :release-p nil)
               (setf (channel-view-interaction-waiting-p entry) t
                     (channel-view-interaction-revising-p entry)
                     (application-interaction-revises-p (channel-view-interaction-descriptor entry) (third answer))))
             (channel-view-interactions-paint controller))
           (when answer
             (multiple-value-bind (notice uncertain-p)
                 (handler-case
                     (progn (apply (channel-view-interactions-answer-function controller) answer) (values nil nil))
                   (world-mux-request-error ()
                     (values "The server did not accept the answer." nil))
                   (error ()
                     (values "The outcome is unknown. Wait for the interaction to update." t)))
               (when notice
                 (with-terminal-ui-locked (ui)
                   (when (and (member entry (channel-view-interactions-entries controller))
                              (eql (second answer) (getf (channel-view-interaction-descriptor entry) :revision)))
                     (when (and (channel-view-interaction-picker entry)
                                (channel-view-interaction-revising-p entry) (not uncertain-p))
                       (setf (channel-view-interaction-revising-p entry) nil
                             (channel-view-interaction-picker entry)
                             (channel-view-interaction--picker (channel-view-interaction-descriptor entry))))
                     (when-let ((manager (channel-view-interaction-fact-manager entry)))
                       (unless uncertain-p
                         (fact-manager--update manager (channel-view-interaction-descriptor entry))
                         (setf (channel-view-interaction-revising-p entry) nil))
                       (when (and (not uncertain-p) (eq (third answer) ':window))
                         (setf (fact-manager-window-rejected-size manager)
                               (list (terminal-columns terminal) (terminal-rows terminal))))
                       (fact-manager--notice manager ':failure notice))
                     (when-let ((client (channel-view-interaction-onboarding entry)))
                       (unless uncertain-p
                         (setf (onboarding-client-demo-running-p client) nil
                               (channel-view-interaction-revising-p entry) nil)))
                     (setf (channel-view-interaction-waiting-p entry) uncertain-p
                           (channel-view-interaction-notice entry) notice)
                     (channel-view-interactions-paint controller))))))
           t)
      (when secret
        (fill secret #\Null)))))
