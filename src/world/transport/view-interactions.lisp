(in-package #:autolith)

(defstruct (channel-view-interaction (:constructor channel-view-interaction--make))
  "The client state for one semantic interaction across revisions."
  descriptor controls (focus 0) (top 0) anchor notice waiting-p discard-action picker revising-p fact-manager onboarding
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

(-> channel-view-interaction--text-control (list) list)
(defun channel-view-interaction--text-control (field)
  "Return a field control with a private editor or a masked buffer."
  (if (getf field :masked-p)
      (list* ':buffer (make-array (getf field :max-length) :element-type  'character
                                                         :initial-element #\Null
                                                         :fill-pointer    0)
             field)
      (list* ':editor (line-editor-create :text (or (getf field :initial-value) "")) field)))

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
  "Create the local controls for DESCRIPTOR. Restore the selected picker identity from PREVIOUS if present."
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
  (let* ((content       (getf descriptor :content))
         (kind          (getf descriptor :kind))
         (choices       (getf content :choices))
         (choice-action (or (getf content :choice-action) ':choose))
         (form-action   (getf content :form-action))
         (submit-schema (channel-view-interaction--action-schema descriptor ':submit))
         (input         (or (getf content :input)
                            (cond
                              ((and (member kind '(:form :restart)) (eq (getf submit-schema :type) ':string))
                               (list ':action ':submit :label (or (getf content :label) "Answer")
                                     :max-length              (getf submit-schema :max-length)
                                     :masked-p                (or (getf descriptor :protected-p) (getf content :masked-p))))
                              ((channel-view-interaction--action-schema descriptor ':search)
                               (list ':action ':search :label "Search")))))
         (controls
           (append
            (loop for choice in choices
                  collect (list* ':kind ':choice :action choice-action choice))
            (when input
              (list (channel-view-interaction--text-control
                     (list* ':kind ':input input))))
            (loop for field in (getf content :fields)
                  collect (channel-view-interaction--text-control (list* ':kind ':field field)))
            (loop for action in (getf descriptor :actions)
                  for id = (getf action :id)
                  unless (or (eq id (getf input :action))
                             (and choices (member id (list choice-action ':remove))))
                    collect (list ':kind ':action :action id :label (getf action :label)))))
         (default       (or (getf content :default-id) ':next)))
    (channel-view-interaction--make
     :descriptor descriptor :controls controls
     :focus (or (and default (position default controls :test #'equal
                                       :key                   (lambda (item) (or (getf item :id) (getf item :action)))))
                (and form-action (position ':field controls :key (lambda (item) (getf item :kind))))
                0))))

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
  "Overwrite the occupied characters in a masked BUFFER."
  (fill buffer #\Null)
  (setf (fill-pointer buffer) 0)
  nil)

(-> channel-view-interaction--clear (channel-view-interaction &key (:release-p boolean)) null)
(defun channel-view-interaction--clear (entry &key (release-p t))
  "Clear masked fields. If RELEASE-P is true, restore the saved draft."
  (when (and release-p (channel-view-interaction-composer-active-p entry))
    (let ((ui (channel-view-interaction-ui entry)))
      (terminal-ui-set-input ui (channel-view-interaction-saved-input entry))
      (terminal-ui-set-lisp-input ui (channel-view-interaction-saved-lisp-input-p entry))
      (setf (channel-view-interaction-composer-active-p entry) nil)))
  (dolist (control (channel-view-interaction-controls entry))
    (when-let ((buffer (getf control :buffer)))
      (channel-view-interaction--clear-buffer buffer)))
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
                  (member (getf descriptor :kind)
                          '(:picker :approval :restart :form :page :onboarding :fact-manager))))))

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

(-> channel-view-interaction--wrap (string (integer 1)) list)
(defun channel-view-interaction--wrap (text columns)
  "Wrap sanitized TEXT to COLUMNS terminal cells."
  (let ((safe (sanitize-text text)))
    (mapcar #'second (clinedi:wrap-styled-text safe safe columns))))

(-> channel-view-interaction--control-text (list) (values string integer boolean))
(defun channel-view-interaction--control-text (control)
  "Return the display text, cursor offset and cursor visibility for CONTROL."
  (let* ((label  (sanitize-text (getf control :label) :single-line-p t))
         (editor (getf control :editor))
         (buffer (getf control :buffer)))
    (cond
      ((or editor buffer)
       (let* ((prefix (concatenate 'string label ": "))
              (text   (if buffer
                          (make-string (length buffer) :initial-element #\*)
                          (sanitize-text (line-editor-text editor))))
              (cursor (if buffer
                          (length text)
                          (length (sanitize-text (subseq (line-editor-text editor) 0 (line-editor-cursor editor)))))))
         (values (concatenate 'string prefix text) (+ (length prefix) cursor) t)))
      ((getf control :description)
       (values (format nil "~A~%  ~A" label (getf control :description)) 0 nil))
      (t
       (values label 0 nil)))))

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
  (let* ((descriptor (channel-view-interaction-descriptor entry))
         (content    (getf descriptor :content))
         (heading    (first (channel-view-interaction--wrap (getf descriptor :title) columns)))
         (footer     (first (channel-view-interaction--wrap
                             (cond
                               ((channel-view-interaction-discard-action entry)
                                "Discard changes? Enter confirms. Esc continues editing.")
                               ((channel-view-interaction-notice entry))
                               ((channel-view-interaction-waiting-p entry)
                                "Waiting for the interaction to update.")
                               ((channel-view-interaction--action-schema descriptor ':remove)
                                "Enter: select   Delete: remove   Tab: move")
                               (t
                                "Tab: move   Enter: select   PgUp/PgDn: scroll"))
                             columns)))
         (rows       nil)
         (row        0)
         (column     0)
         (cursor-p   nil)
         (focus-row  0)
         (room       (max 1 (- height 2))))
    (dolist (key '(:introduction :message :body :hint :result))
      (when-let ((text (getf content key)))
        (dolist (line (channel-view-interaction--wrap text columns))
          (push line rows))))
    (loop for control in (channel-view-interaction-controls entry)
          for index from 0
          for focused-p = (= index (channel-view-interaction-focus entry))
          for prefix = (if focused-p "> " "  ")
          do (multiple-value-bind (text cursor editable-p)
                 (channel-view-interaction--control-text control)
               (let* ((plain (sanitize-text (concatenate 'string prefix text)))
                      (point (+ (length prefix) cursor)))
                 (multiple-value-bind (wrapped display offset)
                     (wrap-styled-editor-text plain plain :cursor point :columns columns :prompt-width 0)
                   (declare (ignore display))
                   (when focused-p
                     (let ((start (position #\Newline wrapped :end offset :from-end t)))
                       (setf focus-row (+ (length rows) (count #\Newline wrapped :end offset))
                             column    (min (1- columns) (text-cell-width wrapped :start (if start (1+ start) 0) :end offset))
                             cursor-p  editable-p)))
                   (dolist (line (uiop:split-string wrapped :separator '(#\Newline)))
                     (push line rows))))))
    (let* ((rows (nreverse rows))
           (top  (min (max 0 (- (length rows) room)) (channel-view-interaction-top entry))))
      (unless (eql focus-row (channel-view-interaction-anchor entry))
        (setf top (min focus-row (max top (- (1+ focus-row) room)))
              (channel-view-interaction-anchor entry) focus-row))
      (setf (channel-view-interaction-top entry) top
            row (- focus-row top))
      (values (case height
                (1
                 (list (or (nth top rows) heading)))
                (2
                 (list heading (or (nth top rows) footer)))
                (otherwise
                 (append (list heading) (subseq rows top (min (+ top room) (length rows))) (list footer))))
              (if (= height 1) 0 (1+ (max 0 row))) column
              (and cursor-p (<= 0 row) (< row room)
                   (not (or (channel-view-interaction-discard-action entry)
                            (channel-view-interaction-waiting-p entry))))))))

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

(-> channel-view-interaction--form-values (channel-view-interaction) hash-table)
(defun channel-view-interaction--form-values (entry)
  "Return the native object for the edited fields of ENTRY."
  (let ((values (make-hash-table :test #'equal)))
    (dolist (control (channel-view-interaction-controls entry) values)
      (when (eq (getf control :kind) ':field)
        (setf (gethash (getf control :id) values)
              (copy-seq (line-editor-text (getf control :editor))))))))

(-> channel-view-interaction--dirty-p (channel-view-interaction) boolean)
(defun channel-view-interaction--dirty-p (entry)
  "Return true if a form field differs from the initial value."
  (not (null (some (lambda (control)
                     (and (eq (getf control :kind) ':field)
                          (not (equal (line-editor-text (getf control :editor))
                                      (or (getf control :initial-value) "")))))
                   (channel-view-interaction-controls entry)))))

(-> channel-view-interaction--leave (channel-view-interaction keyword) list)
(defun channel-view-interaction--leave (entry action)
  "Return the answer for ACTION, or ask locally before discarding edited fields."
  (let ((answer (channel-view-interaction--valueless-answer entry action)))
    (if (and answer (channel-view-interaction--dirty-p entry))
        (progn (setf (channel-view-interaction-discard-action entry) action) nil)
        answer)))

(-> channel-view-interaction--activate (channel-view-interaction list) list)
(defun channel-view-interaction--activate (entry control)
  "Return the answer associated with CONTROL."
  (let* ((action  (getf control :action))
         (content (getf (channel-view-interaction-descriptor entry) :content))
         (form    (getf content :form-action)))
    (case (getf control :kind)
      (:choice
       (channel-view-interaction--answer entry action (getf control :id)))
      (:input
       (let ((text   (or (getf control :buffer) (line-editor-text (getf control :editor))))
             (schema (channel-view-interaction--action-schema (channel-view-interaction-descriptor entry) action)))
         (when schema
           (channel-view-interaction--answer entry action (copy-seq text)))))
      (:field
       (channel-view-interaction--answer entry form (channel-view-interaction--form-values entry)))
      (:action
       (cond
         ((eq action form)
          (channel-view-interaction--answer entry action (channel-view-interaction--form-values entry)))
         ((member action '(:back :cancel))
          (channel-view-interaction--leave entry action))
         (t
          (channel-view-interaction--valueless-answer entry action)))))))

(-> channel-view-interaction--edit-masked (string t) (option string))
(defun channel-view-interaction--edit-masked (buffer event)
  "Edit BUFFER without history. Return a public message if the input exceeds the limit."
  (cond
    ((and (consp event) (member (first event) '(:insert :paste :line)) (stringp (second event)))
     (loop for character across (second event)
           unless (or (< (char-code character) 32) (<= 127 (char-code character) 159))
             do (unless (vector-push character buffer)
                  (channel-view-interaction--clear-buffer buffer)
                  (return-from channel-view-interaction--edit-masked "The input is too long. Enter it again."))))
    ((eq event ':backspace)
     (when (plusp (length buffer))
       (decf (fill-pointer buffer))
       (setf (aref buffer (fill-pointer buffer)) #\Null)))
    ((member event '(:kill-line :kill-to-end))
     (channel-view-interaction--clear-buffer buffer)))
  nil)

(-> channel-view-interaction--edit (list t) (option string))
(defun channel-view-interaction--edit (control event)
  "Edit the local field in CONTROL and return an optional public message."
  (cond
    ((getf control :buffer)
     (channel-view-interaction--edit-masked (getf control :buffer) event))
    ((getf control :editor)
     (let* ((editor  (getf control :editor))
            (safe    (terminal-ui--safe-editor-event event))
            (command (clinedi:line-editor-command-for-event editor safe)))
       (when (or (member command '(:insert :paste :left :right :home :end :backspace :delete
                                   :kill-line :kill-to-end :kill-word :kill-word-right :word-left :word-right))
                 (and (eq command ':insert-newline)
                      (or (getf control :multiline-p) (eq (getf control :kind) ':exercise))))
         (clinedi:line-editor-execute-command editor command safe)))
     nil)))

(-> channel-view-interaction--move (channel-view-interaction integer) null)
(defun channel-view-interaction--move (entry delta)
  "Move focus by DELTA among the controls in ENTRY."
  (let ((count (length (channel-view-interaction-controls entry))))
    (when (plusp count)
      (setf (channel-view-interaction-focus entry) (mod (+ (channel-view-interaction-focus entry) delta) count)
            (channel-view-interaction-anchor entry) nil)))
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
  (let* ((descriptor (channel-view-interaction-descriptor entry))
         (control    (nth (channel-view-interaction-focus entry) (channel-view-interaction-controls entry))))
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
      ((channel-view-interaction-discard-action entry)
       (case event
         (:submit
          (channel-view-interaction--valueless-answer
           entry (shiftf (channel-view-interaction-discard-action entry) nil)))
         ((:escape :interrupt)
          (setf (channel-view-interaction-discard-action entry) nil))))
      ((eq event ':submit)
       (channel-view-interaction--activate entry control))
      ((eq event ':escape)
       (or (channel-view-interaction--valueless-answer entry ':refuse)
           (if (getf (getf descriptor :content) :fields)
               (channel-view-interaction--leave entry ':back)
               (or (channel-view-interaction--valueless-answer entry ':cancel)
                   (channel-view-interaction--leave entry ':back)))))
      ((member event '(:interrupt :end-of-input))
       (if (channel-view-interaction--action-schema descriptor ':cancel)
           (channel-view-interaction--leave entry ':cancel)
           (channel-view-interaction--leave entry ':back)))
      ((member event '(:complete :complete-previous))
       (channel-view-interaction--move entry (if (eq event ':complete) 1 -1)))
      ((member event '(:up :down))
       (let ((delta (if (eq event ':up) -1 1)))
         (unless (and (getf control :multiline-p)
                      (line-editor-move-vertical (getf control :editor) delta :columns columns :prompt-width 0))
           (channel-view-interaction--move entry delta))))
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
      ((and (eq (getf control :kind) ':choice) (eq event ':delete))
       (channel-view-interaction--answer entry ':remove (getf control :id)))
      (t
       (setf (channel-view-interaction-notice entry) (channel-view-interaction--edit control event))
       nil))))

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
                 (setf answer (channel-view-interaction--event entry event
                                                              :height  (max 1 (- (terminal-rows terminal) 2))
                                                              :columns (max 1 (terminal-columns terminal))))))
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
               (let ((control (nth (channel-view-interaction-focus entry) (channel-view-interaction-controls entry))))
                 (when (and (getf control :buffer) (eq (third answer) (getf control :action)))
                   (setf secret (fourth answer))))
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
