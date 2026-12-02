(in-package #:autolith)

;;;; -- Fullscreen Fact Manager --

(defclass fact-manager ()
  ((application :initarg :application :reader fact-manager-application
                :documentation "The application whose visible facts are managed.")
   (items :initform nil :accessor fact-manager-items
          :documentation "The complete captured inventory, before local filtering.")
   (session :initarg :session :reader fact-manager-session
            :documentation "Clinedi's stable-identity search and selection state.")
   (scope :initform ':all :accessor fact-manager-scope
          :documentation "The selected fact scope, or all visible scopes.")
   (focus :initform ':list :accessor fact-manager-focus
          :documentation "Whether navigation applies to the list, search, or detail pane.")
   (mode :initform ':browse :accessor fact-manager-mode
         :documentation "The current browser, editor, or confirmation state.")
   (detail-item :initform nil :accessor fact-manager-detail-item
                :documentation "The captured item whose explanation is cached.")
   (detail :initform nil :accessor fact-manager-detail
           :documentation "The selected item's terminal-safe explanation spans.")
   (scroll :initform 0 :accessor fact-manager-scroll
           :documentation "The first visible physical detail row.")
   (detail-height :initform 1 :accessor fact-manager-detail-height
                  :documentation "The detail pane's most recently rendered height.")
   (message :initform nil :accessor fact-manager-message
            :documentation "A short styled result or recoverable error.")
   (edit-item :initform nil :accessor fact-manager-edit-item
              :documentation "The captured fact being edited, or NIL for a new fact.")
   (editors :initform nil :accessor fact-manager-editors
            :documentation "Independent title, tags, and body editors for the fact form.")
   (field :initform 0 :accessor fact-manager-field
          :documentation "The active title, tags, scope, or body form field.")
   (edit-scope :initform ':workspace :accessor fact-manager-edit-scope
               :documentation "The fact form's selected persistence scope.")
   (initial-form :initform nil :accessor fact-manager-initial-form
                 :documentation "The initial form values used to detect unsaved changes."))
  (:documentation "A temporary fullscreen fact workspace, separate from the transcript."))

(-> fact-manager--selected (fact-manager) (option fact-manager-item))
(defun fact-manager--selected (manager)
  "Return MANAGER's selected captured item, or NIL for an empty result."
  (clinedi:selector-selected-item
   (clinedi:selection-session-selector (fact-manager-session manager))))

(-> fact-manager--filter (fact-manager) null)
(defun fact-manager--filter (manager)
  "Apply scope without discarding the query or selected identity."
  (clinedi:selection-session-replace-items
   (fact-manager-session manager)
   (remove-if-not (lambda (item)
                    (or (eq (fact-manager-scope manager) ':all)
                        (eq (fact-manager-scope manager) (fact-manager-item-scope item))))
                  (fact-manager-items manager))
   :reset-query-p nil)
  (setf (fact-manager-detail-item manager) nil
        (fact-manager-detail manager) nil
        (fact-manager-scroll manager) 0)
  nil)

(-> fact-manager--reload (fact-manager &key (:selected-id (option string))) null)
(defun fact-manager--reload (manager &key selected-id)
  "Reload durable state, preserving local filters and the selected identity."
  (setf (fact-manager-items manager)
        (application-fact-manager-items (fact-manager-application manager)))
  (fact-manager--filter manager)
  (when selected-id
    (clinedi:selection-session-select-id (fact-manager-session manager) selected-id))
  nil)

(-> fact-manager--notice (fact-manager keyword string) null)
(defun fact-manager--notice (manager style text)
  "Present a safe one-line result inside the manager."
  (setf (fact-manager-message manager)
        (list (terminal-span style (sanitize-text text :single-line-p t))))
  nil)

(-> fact-manager--cycle (keyword list) keyword)
(defun fact-manager--cycle (current choices)
  "Return the choice following CURRENT, wrapping at the end of CHOICES."
  (or (second (member current choices)) (first choices)))


;;;; -- Screen Composition --

(-> fact-manager--wrap (terminal list integer) list)
(defun fact-manager--wrap (terminal spans width)
  "Wrap safe SPANS into display rows bounded by WIDTH cells."
  (mapcar #'second
          (clinedi:wrap-styled-text (terminal--spans-text spans)
                                   (terminal--render-spans terminal spans)
                                   (max 1 width))))

(-> fact-manager--line (terminal string integer &key (:style keyword)) string)
(defun fact-manager--line (terminal text width &key (style ':plain))
  "Render one padded, terminal-safe TEXT row with STYLE."
   (terminal--render-spans
    terminal (list (terminal-span style
                                  (termdown:fit-text (sanitize-text text :single-line-p t)
                                                    (max 1 width))))))

(-> fact-manager--pad (string integer) string)
(defun fact-manager--pad (display width)
  "Pad one trusted DISPLAY row to WIDTH terminal cells."
  (concatenate 'string display
               (make-string (max 0 (- width (text-cell-width (clinedi:ansi-strip display))))
                            :initial-element #\Space)))

(-> fact-manager--legend (fact-manager terminal integer) list)
(defun fact-manager--legend (manager terminal width)
  "Return a pinned legend with distinct key labels for the current mode."
  (let ((hints
          (case (fact-manager-mode manager)
            (:edit
             '(("Tab" "field") ("Space" "scope") ("Enter" "save")
               ("Shift-Enter" "newline") ("Esc" "cancel")))
            (:confirm-delete
             '(("y" "forget") ("n/Esc" "cancel")))
            (:confirm-discard
             '(("y" "discard changes") ("n/Esc" "keep editing")))
            (otherwise
             (case (fact-manager-focus manager)
               (:search
                '(("Type" "to search") ("↑↓" "select") ("Ctrl-U" "clear")
                  ("Enter" "done") ("Esc" "back")))
               (:detail
                '(("↑↓/PgUp/PgDn" "scroll") ("←→" "item") ("e" "edit")
                  ("d" "forget") ("r" "reload") ("Esc" "list")))
               (otherwise
                '(("↑↓" "select") ("Enter" "read") ("/" "search") ("Tab" "scope")
                  ("n" "new") ("e" "edit") ("d" "forget")
                  ("r" "reload") ("Esc" "close"))))))))
    (fact-manager--wrap
     terminal
     (loop for (key description) in hints for first-p = t then nil
           append (append (unless first-p (list (terminal-span ':hint "  ")))
                          (list (terminal-span ':code key)
                                (terminal-span ':hint (format nil " ~A" description)))))
     width)))

(-> fact-manager--query-line (fact-manager integer) string)
(defun fact-manager--query-line (manager width)
  "Show the query's editable tail without splitting a grapheme."
  (let* ((query     (clinedi:selection-session-query (fact-manager-session manager)))
         (available (max 1 (- width 9)))
         (shown     query))
    (when (> (text-cell-width query) available)
      (let ((start (length query)))
        (loop while (plusp start)
              for previous = (clinedi:grapheme-previous-boundary query start)
              while (<= (text-cell-width (subseq query previous)) (1- available))
              do (setf start previous))
        (setf shown (concatenate 'string "…" (subseq query start)))))
    (format nil "Search ~A ~A" (if (eq (fact-manager-focus manager) ':search) ">" "/") shown)))

(-> fact-manager--detail-rows (fact-manager terminal &key (:width integer) (:height integer)) list)
(defun fact-manager--detail-rows (manager terminal &key width height)
  "Return a bounded, scrollable explanation of the selected captured item."
  (let ((item (fact-manager--selected manager)))
    (unless (eq item (fact-manager-detail-item manager))
      (setf (fact-manager-detail-item manager) item
            (fact-manager-scroll manager) 0
            (fact-manager-detail manager)
            (when item
              (application-fact-manager-detail
               (fact-manager-application manager) item))))
    (let* ((rows        (fact-manager--wrap
                         terminal
                         (or (fact-manager-detail manager)
                             (list (terminal-span ':hint "No matching facts.
Use / to search, Tab to change scope, or n to create a fact.")))
                         width))
           (body-height (max 1 (1- height)))
           (offset      (min (max 0 (fact-manager-scroll manager))
                             (max 0 (- (length rows) body-height)))))
      (setf (fact-manager-scroll manager) offset
            (fact-manager-detail-height manager) body-height)
      (cons (fact-manager--line
             terminal
             (if item
                 (format nil "~A  ~D-~D/~D"
                         (if (eq (fact-manager-focus manager) ':detail) "DETAILS" "PREVIEW")
                         (1+ offset) (min (length rows) (+ offset body-height)) (length rows))
                 "DETAILS")
             width :style ':brand)
            (subseq rows offset (min (length rows) (+ offset body-height)))))))

(-> fact-manager--list-rows (fact-manager terminal &key (:width integer) (:height integer)) list)
(defun fact-manager--list-rows (manager terminal &key width height)
  "Render a window of compact two-row items, not a transcript dump."
  (let* ((selector (clinedi:selection-session-selector (fact-manager-session manager)))
         (visible  (max 1 (floor (1- height) 2))))
    (unless (= visible (selector-visible-count selector))
      (reinitialize-instance selector :visible-count visible))
    (multiple-value-bind (items start selected) (clinedi:selector-window selector)
      (declare (ignore start))
      (append
       (list (fact-manager--line
              terminal
              (format nil "~D~:[~;/~D~] matching"
                      (length (selector-items selector))
                      (/= (length (selector-items selector)) (length (fact-manager-items manager)))
                      (length (fact-manager-items manager)))
              width :style ':brand))
       (if items
           (loop for item in items for index from 0
                 append
                 (list
                  (fact-manager--line
                   terminal
                   (format nil "~A ~A" (if (eql index selected) "›" " ")
                           (fact-manager-item-title item))
                   width :style (if (eql index selected) ':selected ':strong))
                  (fact-manager--line
                   terminal
                   (format nil "  ~(~A~)  ~(~A~)"
                           (fact-manager-item-scope item) (fact-manager-item-status item))
                   width :style (case (fact-manager-item-status item)
                                  ((:current :supported)
                                   ':dim)
                                  ((:stale :conflicted :expired)
                                   ':notice)
                                  (otherwise
                                   ':hint)))))
           (list (fact-manager--line terminal "No matches" width :style ':hint)))))))

(-> fact-manager--browse-frame (fact-manager terminal &key (:width integer) (:height integer)) list)
(defun fact-manager--browse-frame (manager terminal &key width height)
  "Compose a split browser on wide screens and a list/detail stack on narrow ones."
  (let* ((legend      (fact-manager--legend manager terminal width))
         (header
           (list
            (fact-manager--line
             terminal
              (format nil "FACT MANAGER  ~D fact~:P" (length (fact-manager-items manager)))
              width :style ':brand)
            (fact-manager--line
             terminal (format nil "Scope  ~A" (string-downcase (symbol-name (fact-manager-scope manager))))
             width :style ':dim)
            (fact-manager--line
             terminal
             (fact-manager--query-line manager width)
             width :style (if (eq (fact-manager-focus manager) ':search) ':code ':dim))))
         (body-height (max 1 (- height (length header) (length legend) 1)))
         (split-p     (>= width 76))
         (list-width  (min 40 (floor (* width 0.4))))
         (body
           (if split-p
              (let ((left  (fact-manager--list-rows manager terminal :width list-width :height body-height))
                    (right (fact-manager--detail-rows manager terminal :width (- width list-width 3) :height body-height)))
                 (loop for index below body-height
                       collect (concatenate 'string
                                            (fact-manager--pad (or (nth index left) "") list-width)
                                            (terminal--render-spans terminal (list (terminal-span ':dim " │ ")))
                                            (or (nth index right) ""))))
              (let ((rows (if (eq (fact-manager-focus manager) ':detail)
                             (fact-manager--detail-rows manager terminal :width width :height body-height)
                             (fact-manager--list-rows manager terminal :width width :height body-height))))
                (loop for index below body-height collect (or (nth index rows) ""))))))
    (append header body
            (list (if (fact-manager-message manager)
                      (first (fact-manager--wrap terminal (fact-manager-message manager) width))
                      (fact-manager--line
                       terminal
                       (cond
                         ((eq (fact-manager-focus manager) ':detail)
                          "Esc to return to the list")
                         (split-p
                          "Enter to focus details")
                         (t
                          "Enter to read the selected item"))
                       width :style ':dim)))
            legend)))


;;;; -- Fact Form --

(-> fact-manager--form-values (fact-manager) list)
(defun fact-manager--form-values (manager)
  "Return the current form's exact values for saving and dirty detection."
  (append (mapcar #'line-editor-text (fact-manager-editors manager))
          (list (fact-manager-edit-scope manager))))

(-> fact-manager--begin-edit (fact-manager &key (:new-p boolean)) null)
(defun fact-manager--begin-edit (manager &key new-p)
  "Open a fact form without touching the conversation composer."
  (let* ((item (unless new-p (fact-manager--selected manager)))
         (fact (and item (fact-manager-item-data item))))
    (cond
      ((and item (not (application-fact-manager-editable-p item)))
       (fact-manager--notice manager ':notice "This fact is derived. Inspect its premises or rule."))
      ((or new-p item)
       (setf (fact-manager-edit-item manager) item
             (fact-manager-editors manager)
             (mapcar (lambda (text) (line-editor-create :text text))
                     (if fact
                        (list (or (fact-title fact) "") (format nil "~{~A~^, ~}" (fact-tags fact))
                              (or (fact-content fact) ""))
                        (list "" "" "")))
             (fact-manager-edit-scope manager) (if fact (fact-scope fact) ':workspace)
             (fact-manager-field manager) 0
             (fact-manager-mode manager) ':edit
             (fact-manager-message manager) nil
             (fact-manager-initial-form manager) (fact-manager--form-values manager)))))
  nil)

(-> fact-manager--form-frame (fact-manager terminal &key (:width integer) (:height integer)) (values list integer integer))
(defun fact-manager--form-frame (manager terminal &key width height)
  "Render the fact form, scrolling its fields to keep the active editor visible."
  (let ((rows nil) (cursor-row 0) (cursor-column 0)
        (legend (fact-manager--legend manager terminal width)))
    (push (fact-manager--line terminal
                                (if (fact-manager-edit-item manager) "EDIT FACT" "NEW FACT")
                                width :style ':brand) rows)
    (loop for field from 0 below 4
          for label in '("Title" "Tags (comma separated)" "Scope (Space to change)" "Content")
          do (push (fact-manager--line terminal label width
                                         :style (if (= field (fact-manager-field manager)) ':brand ':dim)) rows)
             (if (= field 2)
                 (progn
                   (when (= field (fact-manager-field manager))
                     (setf cursor-row (length rows) cursor-column 0))
                   (push (fact-manager--line terminal
                                              (string-downcase (symbol-name (fact-manager-edit-scope manager)))
                                              width :style ':code) rows))
                 (let* ((editor  (nth (if (= field 3) 2 field) (fact-manager-editors manager)))
                        (text    (sanitize-text (line-editor-text editor)))
                        (display (terminal--render-spans terminal (list (terminal-span ':code text)))))
                   (multiple-value-bind (wrapped row column)
                       (clinedi:wrap-styled-editor-rows text display
                                                       :cursor  (min (length text) (line-editor-cursor editor))
                                                       :columns width)
                     (when (= field (fact-manager-field manager))
                       (setf cursor-row (+ (length rows) row) cursor-column column))
                     (dolist (line wrapped) (push (second line) rows))))))
    (let* ((ordered   (nreverse rows))
           (available (max 1 (- height (length legend) 1)))
           (offset    (max 0 (- cursor-row (1- available))))
           (visible   (subseq ordered offset (min (length ordered) (+ offset available)))))
      (values
       (append visible (make-list (max 0 (- available (length visible))) :initial-element "")
               (list (if (fact-manager-message manager)
                         (first (fact-manager--wrap terminal (fact-manager-message manager) width)) ""))
               legend)
       (- cursor-row offset) cursor-column))))

(-> fact-manager--save (fact-manager) null)
(defun fact-manager--save (manager)
  "Save the fact, keeping the draft on any recoverable failure."
  (destructuring-bind (title tags content scope) (fact-manager--form-values manager)
    (let* ((arguments (list :title   (and (non-empty-string-p title) title)
                            :content (and (non-empty-string-p content) content)
                            :tags    (remove "" (mapcar (lambda (tag) (string-trim '(#\Space #\Tab) tag))
                                                        (uiop:split-string tags :separator '(#\,)))
                                             :test #'string=)
                            :scope   scope))
           (fact      (if (fact-manager-edit-item manager)
                          (apply #'application-fact-manager-save
                                 (fact-manager-application manager) (fact-manager-edit-item manager) arguments)
                          (apply #'application-fact-manager-create (fact-manager-application manager) arguments))))
      (setf (fact-manager-mode manager) ':browse
            (fact-manager-focus manager) ':list
            (fact-manager-scope manager) (fact-scope fact))
      (clinedi:selection-session-replace-items (fact-manager-session manager) nil)
      (fact-manager--reload manager :selected-id (resource-item-uri "fact" (node-identifier fact)))
      (fact-manager--notice manager ':success "Fact saved.")))
  nil)


;;;; -- Interaction and Ownership --

(-> fact-manager--scroll (fact-manager t) null)
(defun fact-manager--scroll (manager event)
  "Apply line or page movement to the detail pane."
  (let ((page (fact-manager-detail-height manager)))
    (case event
      ((:up :scroll-up)
       (decf (fact-manager-scroll manager) 1))
      ((:down :scroll-down)
       (incf (fact-manager-scroll manager) 1))
      (:page-up
       (decf (fact-manager-scroll manager) page))
      (:page-down
       (incf (fact-manager-scroll manager) page))
      (:home
       (setf (fact-manager-scroll manager) 0))
      (:end
       (setf (fact-manager-scroll manager) most-positive-fixnum))))
  nil)

(-> fact-manager--edit-event (fact-manager t) null)
(defun fact-manager--edit-event (manager event)
  "Apply a form event without exposing draft text to the application composer."
  (cond
    ((eq event ':escape)
     (setf (fact-manager-mode manager)
           (if (equal (fact-manager-initial-form manager) (fact-manager--form-values manager))
               ':browse ':confirm-discard)))
    ((member event '(:complete :complete-previous))
     (setf (fact-manager-field manager)
           (mod (+ (fact-manager-field manager) (if (eq event ':complete) 1 -1)) 4)))
    ((eq event ':submit)
     (fact-manager--save manager))
    ((= (fact-manager-field manager) 2)
     (when (and (not (eq (fact-manager-edit-scope manager) ':personal))
                (or (member event '(:left :right)) (equal event '(:insert " "))))
       (setf (fact-manager-edit-scope manager)
             (fact-manager--cycle (fact-manager-edit-scope manager) '(:workspace :global)))))
    ((or (not (eq event ':insert-newline)) (= (fact-manager-field manager) 3))
     (line-editor-handle-event
      (nth (if (= (fact-manager-field manager) 3) 2 (fact-manager-field manager))
           (fact-manager-editors manager)) event)))
  nil)

(-> fact-manager--browse-event (fact-manager t) boolean)
(defun fact-manager--browse-event (manager event)
  "Handle browser navigation and actions; return NIL only when closing."
  (let ((session (fact-manager-session manager))
        (focus   (fact-manager-focus manager)))
    (cond
      ((eq focus ':search)
       (if (member event '(:escape :submit))
           (setf (fact-manager-focus manager) ':list)
           (clinedi:selection-session-handle-event session event)))
      ((eq event ':escape)
       (if (eq focus ':detail)
           (setf (fact-manager-focus manager) ':list)
           (return-from fact-manager--browse-event nil)))
      ((member event '(:complete :complete-previous))
       (let* ((scopes  (if (find ':personal (fact-manager-items manager) :key #'fact-manager-item-scope)
                           '(:all :workspace :global :personal)
                           '(:all :workspace :global)))
              (choices (if (eq event ':complete) scopes (reverse scopes))))
         (setf (fact-manager-scope manager) (fact-manager--cycle (fact-manager-scope manager) choices)))
       (fact-manager--filter manager))
      ((eq event ':submit)
       (when (fact-manager--selected manager)
         (setf (fact-manager-focus manager) ':detail)))
      ((and (consp event) (eq (first event) ':insert))
       (cond
         ((string= (second event) "/")
          (setf (fact-manager-focus manager) ':search))
         ((string-equal (second event) "n")
          (fact-manager--begin-edit manager :new-p t))
         ((string-equal (second event) "e")
          (fact-manager--begin-edit manager))
         ((string-equal (second event) "r")
          (fact-manager--reload manager)
          (fact-manager--notice manager ':success "Facts reloaded."))
         ((string-equal (second event) "d")
          (when-let ((item (fact-manager--selected manager)))
            (if (application-fact-manager-deletable-p item)
                (setf (fact-manager-mode manager) ':confirm-delete)
                (fact-manager--notice manager ':notice "This fact is derived. Inspect its premises or retire its rule."))))))
      ((and (eq focus ':detail) (member event '(:left :right)))
       (clinedi:selection-session-handle-event session (if (eq event ':left) ':up ':down)))
      ((or (eq focus ':detail) (member event '(:scroll-up :scroll-down)))
       (fact-manager--scroll manager event))
      (t
       (clinedi:selection-session-handle-event session event))))
  t)

(-> fact-manager--event (fact-manager t) boolean)
(defun fact-manager--event (manager event)
  "Handle one event, showing typed recoverable failures inside the manager."
  (when (eq event ':stream-end)
    (return-from fact-manager--event nil))
  (when (member event '(:interrupt :end-of-input))
    (if (member (fact-manager-mode manager) '(:edit :confirm-discard))
        (setf event ':escape)
        (return-from fact-manager--event nil)))
  (when (and (eq (fact-manager-mode manager) ':browse)
             (consp event) (eq (first event) ':scroll) (member (second event) '(-1 1)))
    (let ((movement (if (minusp (second event)) ':up ':down)))
      (loop repeat 3
            do (if (eq (fact-manager-focus manager) ':detail)
                   (fact-manager--scroll manager movement)
                   (clinedi:selection-session-handle-event (fact-manager-session manager) movement))))
    (return-from fact-manager--event t))
  (handler-case
      (case (fact-manager-mode manager)
        (:edit
         (fact-manager--edit-event manager event)
         t)
        ((:confirm-delete :confirm-discard)
         (cond
           ((equalp event '(:insert "y"))
            (when (eq (fact-manager-mode manager) ':confirm-delete)
              (let ((result (application-fact-manager-forget
                             (fact-manager-application manager) (fact-manager--selected manager))))
                (fact-manager--reload manager)
                (setf (fact-manager-message manager) result)))
            (setf (fact-manager-mode manager) ':browse))
           ((or (eq event ':escape) (equalp event '(:insert "n")))
            (setf (fact-manager-mode manager)
                  (if (eq (fact-manager-mode manager) ':confirm-discard) ':edit ':browse))))
         t)
        (otherwise
         (fact-manager--browse-event manager event)))
    (autolith-error (condition)
      (fact-manager--notice manager ':failure (princ-to-string condition))
      (when (eq (fact-manager-mode manager) ':confirm-delete)
        (setf (fact-manager-mode manager) ':browse))
      t)))

(-> fact-manager--frame (fact-manager) (values list integer integer boolean))
(defun fact-manager--frame (manager)
  "Return a bounded manager frame and its cursor without changing the transcript."
  (let* ((terminal (terminal-ui-terminal (application-ui (fact-manager-application manager))))
         (width    (max 1 (terminal-columns terminal)))
         (height   (max 1 (terminal-rows terminal))))
    (cond
      ((or (< width 24) (< height 12))
       (let ((rows (fact-manager--wrap
                    terminal
                     (list (terminal-span ':notice (format nil "Fact manager~%Enlarge the terminal.~%Esc to close."))) width)))
         (values (subseq rows 0 (min height (length rows))) 0 0 nil)))
      ((eq (fact-manager-mode manager) ':edit)
       (multiple-value-bind (rows row column) (fact-manager--form-frame manager terminal :width width :height height)
         (values rows row column (/= (fact-manager-field manager) 2))))
      ((member (fact-manager-mode manager) '(:confirm-delete :confirm-discard))
       (let* ((legend (fact-manager--legend manager terminal width))
              (rows   (fact-manager--wrap
                       terminal
                       (if (eq (fact-manager-mode manager) ':confirm-delete)
                           (list (terminal-span
                                  ':failure
                                  (format nil "FORGET ~A?~2%"
                                          (sanitize-text
                                           (fact-manager-item-title (fact-manager--selected manager))
                                           :single-line-p t)))
                                 (terminal-span ':plain "Dependencies may become stale or stop holding."))
                           (list (terminal-span ':notice "Discard unsaved fact changes?")))
                       width)))
         (values (append (subseq rows 0 (min (length rows) (max 1 (- height (length legend) 1))))
                         (list "") legend)
                 0 0 nil)))
      (t
       (values (fact-manager--browse-frame manager terminal :width width :height height)
               2 (min (1- width)
                     (text-cell-width (fact-manager--query-line manager width)))
               (eq (fact-manager-focus manager) ':search))))))

(-> application-fact-manager (application &key (:query (option string)) (:identifier (option string))) null)
(defun application-fact-manager (application &key query identifier)
  "Manage visible facts in a temporary fullscreen workspace.

The transcript, scroll anchor, composer, attachments, and pending input are not
used as manager state. The workspace takes the session's frame, so a client
keeps its side panel beside it. Restore the ordinary frame on every exit."
  (let* ((ui       (application-ui application))
         (terminal (terminal-ui-terminal ui))
         (manager  (make-instance
                    'fact-manager :application application
                    :session                   (clinedi:make-selection-session
                                                :identity-key #'fact-manager-item-key :identity-test #'string=
                                                :search-key #'fact-manager-item-search-text :search-p t :visible-count 8))))
    (fact-manager--reload manager)
    (when (non-empty-string-p query)
      (clinedi:selection-session-handle-event (fact-manager-session manager) (list ':insert query)))
    (when identifier
      (multiple-value-bind (fact status)
          (application-fact--resolve (application-configuration application) identifier)
        (if (eq status ':found)
            (let ((key (resource-item-uri "fact" (node-identifier fact))))
              (when (find key (fact-manager-items manager) :key #'fact-manager-item-key :test #'string=)
                (clinedi:selection-session-select-id (fact-manager-session manager) key)
                (setf (fact-manager-focus manager) ':detail)))
            (progn
              (clinedi:selection-session-handle-event (fact-manager-session manager) (list ':insert identifier))
              (fact-manager--notice manager ':notice
                                    (if (eq status ':ambiguous) "Ambiguous ID. Use / to enter more characters."
                                        "No fact matches this ID."))))))
    (terminal-ui-call-with-exclusive-input
     ui
     (lambda ()
       (let ((suspended-p      (terminal-ui-live-output-suspended-p ui))
             (cursor-visible-p (fullscreen-terminal-ui-cursor-visible-p ui)))
         (unwind-protect
              (progn
                (with-terminal-ui-locked (ui)
                  (setf (terminal-ui-live-output-suspended-p ui) t))
                (loop
                  (terminal-ui-refresh-size ui nil)
                  ;; A channel without a terminal sends its clients these rows as a
                  ;; page, which they show beside their side panels.
                  (with-terminal-ui-locked (ui)
                    (multiple-value-bind (rows row column visible-p) (fact-manager--frame manager)
                      (setf (fullscreen-terminal-ui-cursor-visible-p ui) visible-p)
                      (terminal-ui-fullscreen-paint ui :rows rows :cursor-row row :cursor-column column)))
                  (let ((event (if (terminal-input-ready-p terminal)
                                   (terminal-read-event terminal)
                                   (progn (sleep *terminal-ui-picker-poll-interval*) ':poll))))
                    (cond
                      ((and (consp event) (eq (first event) ':resize))
                       (terminal-ui-resize ui (second event) :rows (third event)))
                      ((eq event ':clear-screen)
                       (terminal-ui-fullscreen-invalidate ui))
                      ((not (fact-manager--event manager event))
                       (return))))))
           (with-terminal-ui-locked (ui)
             (setf (terminal-ui-live-output-suspended-p ui) suspended-p
                   (fullscreen-terminal-ui-cursor-visible-p ui) cursor-visible-p)
             (terminal-ui-fullscreen-invalidate ui)
             (when (and (terminal-ui-started-p ui) (not suspended-p))
               (terminal-ui--paint-live ui))))))))
  nil)
