(in-package #:autolith)

;;;; -- Fact Manager Client --

(defclass fact-manager ()
  ((ui :initarg :ui :reader fact-manager-ui
       :documentation "The terminal UI used to present the manager.")
   (descriptor :initarg :descriptor :accessor fact-manager-descriptor
               :documentation "The current server revision and its advertised actions.")
   (pending-action :initform nil :accessor fact-manager-pending-action
                   :documentation "The submitted action awaiting a server revision.")
   (window-rejected-size :initform nil :accessor fact-manager-window-rejected-size
                         :documentation "The terminal size at a rejected automatic window request.")
   (items :initform nil :accessor fact-manager-items
          :documentation "The filtered rows in the current server window.")
   (session :initarg :session :reader fact-manager-session
            :documentation "The stable selection state for the current window.")
   (query :initform "" :accessor fact-manager-query
          :documentation "The query sent to the server for filtering.")
   (scope :initform ':all :accessor fact-manager-scope
          :documentation "The selected fact scope, or all visible scopes.")
   (focus :initform ':list :accessor fact-manager-focus
          :documentation "Whether navigation applies to the list, search, or detail pane.")
   (mode :initform ':browse :accessor fact-manager-mode
         :documentation "The current browser, editor, or confirmation state.")
   (browse-legend-width :initform nil :accessor fact-manager-browse-legend-width
                        :documentation "The width used for the cached browse legend.")
   (browse-legend-focus :initform nil :accessor fact-manager-browse-legend-focus
                        :documentation "The focus used for the cached browse legend.")
   (browse-legend :initform nil :accessor fact-manager-browse-legend
                  :documentation "The rendered browse legend reused for layout and capacity checks.")
   (detail-item :initform nil :accessor fact-manager-detail-item
                :documentation "The key of the selected fact whose explanation is cached.")
   (detail :initform nil :accessor fact-manager-detail
           :documentation "The semantic explanation spans for the selected fact.")
   (scroll :initform 0 :accessor fact-manager-scroll
           :documentation "The first visible physical detail row.")
   (detail-height :initform 1 :accessor fact-manager-detail-height
                  :documentation "The height used in the latest detail frame.")
   (message :initform nil :accessor fact-manager-message
            :documentation "A short styled result or recoverable error.")
   (edit-item :initform nil :accessor fact-manager-edit-item
              :documentation "The captured row being edited, or NIL for a new fact.")
   (editors :initform nil :accessor fact-manager-editors
            :documentation "Independent title, tags, and body editors for the fact form.")
   (field :initform 0 :accessor fact-manager-field
          :documentation "The active title, tags, scope, or body form field.")
   (edit-scope :initform ':workspace :accessor fact-manager-edit-scope
               :documentation "The persistence scope selected in the form.")
   (initial-form :initform nil :accessor fact-manager-initial-form
                 :documentation "The initial form values used to detect unsaved changes."))
  (:documentation "The local fact workspace for one revisioned interaction."))

(-> fact-manager--selected (fact-manager) list)
(defun fact-manager--selected (manager)
  "Return the selected captured row, or NIL for an empty result."
  (clinedi:selector-selected-item (clinedi:selection-session-selector (fact-manager-session manager))))

(-> fact-manager--notice (fact-manager keyword string) null)
(defun fact-manager--notice (manager style text)
  "Present a safe one-line result inside the manager."
  (setf (fact-manager-message manager) (list (terminal-span style (sanitize-text text :single-line-p t))))
  nil)

(-> fact-manager--cycle (keyword list) keyword)
(defun fact-manager--cycle (current choices)
  "Return the choice following CURRENT, with wraparound."
  (or (second (member current choices)) (first choices)))

(-> fact-manager--decode-spans (list) list)
(defun fact-manager--decode-spans (spans)
  "Restore the styles and exact text of semantic SPANS."
  (mapcar (lambda (span)
            (if (getf span :action)
                (termdown:make-widget (getf span :style) (getf span :text) (getf span :action))
                (terminal-span (getf span :style) (getf span :text)))) spans))

(-> fact-manager--update (fact-manager list &key (:initial-p boolean)) null)
(defun fact-manager--update (manager descriptor &key initial-p)
  "Apply DESCRIPTOR to MANAGER without replacing local navigation or editor state."
  (let* ((content       (getf descriptor :content))
         (mode          (getf content :mode))
         (previous-mode (fact-manager-mode manager))
         (detail        (getf content :detail))
         (selected      (getf content :default-id)))
    (unless (eql (getf descriptor :revision) (getf (fact-manager-descriptor manager) :revision))
      (setf (fact-manager-window-rejected-size manager) nil))
    (setf (fact-manager-descriptor manager) descriptor
          (fact-manager-message manager) (fact-manager--decode-spans (getf content :message)))
    (case mode
      (:browse
       (setf (fact-manager-items manager) (getf content :choices)
             (fact-manager-query manager) (getf content :query)
             (fact-manager-scope manager) (getf content :scope)
             (fact-manager-mode manager) ':browse)
       (clinedi:selection-session-replace-items (fact-manager-session manager) (fact-manager-items manager)
                                                :selected-id selected)
       (reinitialize-instance (clinedi:selection-session-selector (fact-manager-session manager))
                              :visible-count (fact-manager--visible-count manager))
       (unless (and (equal (getf detail :id) (fact-manager-detail-item manager))
                    (not (member (fact-manager-pending-action manager) '(:refresh :save))))
         (setf (fact-manager-scroll manager) 0))
       (setf (fact-manager-detail-item manager) (getf detail :id)
             (fact-manager-detail manager) (fact-manager--decode-spans (getf detail :spans)))
       (when (or initial-p (and (member previous-mode '(:edit :confirm-discard))
                                (eq (fact-manager-pending-action manager) ':save)))
         (setf (fact-manager-focus manager) (if initial-p (getf content :focus ':list) ':list))))
      (:edit
       (unless (member previous-mode '(:edit :confirm-discard))
         (let ((fields (getf content :fields)))
           (flet ((value (id)
                    "Return the advertised initial field value."
                    (getf (find id fields :test #'equal :key (lambda (field) (getf field :id))) :initial-value)))
             (setf (fact-manager-edit-item manager) (and (getf content :default-id) (fact-manager--selected manager))
                   (fact-manager-editors manager) (mapcar (lambda (text) (line-editor-create :text text))
                                                         (list (value "title") (value "tags") (value "content")))
                   (fact-manager-edit-scope manager) (find (value "scope") '(:workspace :global :personal)
                                                          :test #'string-equal :key #'symbol-name)
                   (fact-manager-field manager) 0
                   (fact-manager-initial-form manager) (fact-manager--form-values manager)))))
       (unless (eq previous-mode ':confirm-discard) (setf (fact-manager-mode manager) ':edit)))
      (:forget
       (setf (fact-manager-mode manager) ':confirm-delete))))
  nil)

(-> fact-manager-create (terminal-ui list) fact-manager)
(defun fact-manager-create (ui descriptor)
  "Create the local manager for DESCRIPTOR."
  (let ((manager (make-instance 'fact-manager :ui ui :descriptor descriptor
                                :session (clinedi:make-selection-session
                                          :identity-key (lambda (row) (getf row :id)) :identity-test #'equal
                                          :visible-count 8))))
    (fact-manager--update manager descriptor :initial-p t)
    manager))


;;;; -- Screen Composition --

(-> fact-manager--wrap (terminal list integer) list)
(defun fact-manager--wrap (terminal spans width)
  "Wrap safe SPANS into display rows bounded by WIDTH cells."
  (mapcar #'second (clinedi:wrap-styled-text (terminal--spans-text spans)
                                           (terminal--render-spans terminal spans) (max 1 width))))

(-> fact-manager--line (terminal string integer &key (:style keyword)) string)
(defun fact-manager--line (terminal text width &key (style ':plain))
  "Render one padded, terminal-safe TEXT row with STYLE."
  (terminal--render-spans terminal (list (terminal-span style
                                                      (termdown:fit-text (sanitize-text text :single-line-p t)
                                                                        (max 1 width))))))

(-> fact-manager--pad (string integer) string)
(defun fact-manager--pad (display width)
  "Pad one trusted DISPLAY row to WIDTH terminal cells."
  (concatenate 'string display (make-string (max 0 (- width (text-cell-width (clinedi:ansi-strip display))))
                                          :initial-element #\Space)))

(-> fact-manager--legend (fact-manager terminal integer) list)
(defun fact-manager--legend (manager terminal width)
  "Return a pinned legend with distinct key labels for the current mode."
  (when (and (eq (fact-manager-mode manager) ':browse)
             (eql width (fact-manager-browse-legend-width manager))
             (eq (fact-manager-focus manager) (fact-manager-browse-legend-focus manager)))
    (return-from fact-manager--legend (fact-manager-browse-legend manager)))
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
                '(("Type" "to search") ("↑↓" "select") ("Ctrl-U" "clear") ("Enter" "done") ("Esc" "back")))
               (:detail
                '(("↑↓/PgUp/PgDn" "scroll") ("←→" "item") ("e" "edit")
                  ("d" "forget") ("r" "reload") ("Esc" "list")))
               (otherwise
                '(("↑↓" "select") ("Enter" "read") ("/" "search") ("Tab" "scope")
                  ("n" "new") ("e" "edit") ("d" "forget") ("r" "reload") ("Esc" "close"))))))))
    (let ((rows (fact-manager--wrap
                 terminal
                 (loop for (key description) in hints for first-p = t then nil
                       append (append (unless first-p (list (terminal-span ':hint "  ")))
                                      (list (terminal-span ':code key)
                                            (terminal-span ':hint (format nil " ~A" description))))) width)))
      (when (eq (fact-manager-mode manager) ':browse)
        (setf (fact-manager-browse-legend-width manager) width
              (fact-manager-browse-legend-focus manager) (fact-manager-focus manager)
              (fact-manager-browse-legend manager) rows))
      rows)))

(-> fact-manager--query-line (fact-manager integer) string)
(defun fact-manager--query-line (manager width)
  "Show the editable query tail without splitting a grapheme."
  (let* ((query (fact-manager-query manager)) (available (max 1 (- width 9))) (shown query))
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
  (let* ((item        (fact-manager--selected manager))
         (rows        (fact-manager--wrap
                       terminal (or (fact-manager-detail manager)
                                    (list (terminal-span ':hint "No matching facts.
Use / to search, Tab to change scope, or n to create a fact."))) width))
         (body-height (max 1 (1- height)))
         (offset      (min (max 0 (fact-manager-scroll manager)) (max 0 (- (length rows) body-height)))))
    (setf (fact-manager-scroll manager) offset (fact-manager-detail-height manager) body-height)
    (cons (fact-manager--line terminal
                              (if item
                                  (format nil "~A  ~D-~D/~D"
                                          (if (eq (fact-manager-focus manager) ':detail) "DETAILS" "PREVIEW")
                                          (1+ offset) (min (length rows) (+ offset body-height)) (length rows))
                                  "DETAILS") width :style ':brand)
          (subseq rows offset (min (length rows) (+ offset body-height))))))

(-> fact-manager--list-rows (fact-manager terminal &key (:width integer) (:height integer)) list)
(defun fact-manager--list-rows (manager terminal &key width height)
  "Render a window of compact two-row items."
  (let* ((selector (clinedi:selection-session-selector (fact-manager-session manager)))
         (content  (getf (fact-manager-descriptor manager) :content))
         (visible  (max 1 (floor (1- height) 2))))
    (unless (= visible (selector-visible-count selector)) (reinitialize-instance selector :visible-count visible))
    (multiple-value-bind (items start selected) (clinedi:selector-window selector)
      (declare (ignore start))
      (append
       (list (fact-manager--line terminal
                                 (format nil "~D~:[~;/~D~] matching" (getf content :count)
                                         (/= (getf content :count) (getf content :total)) (getf content :total))
                                 width :style ':brand))
       (if items
           (loop for item in items for index from 0
                 append (list (fact-manager--line terminal
                                                  (format nil "~A ~A" (if (eql index selected) "›" " ") (getf item :label))
                                                  width :style (if (eql index selected) ':selected ':strong))
                              (fact-manager--line terminal (format nil "  ~(~A~)  ~(~A~)" (getf item :scope) (getf item :status))
                                                  width :style (case (getf item :status)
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
         (header      (list (fact-manager--line terminal
                                                (format nil "FACT MANAGER  ~D fact~:P"
                                                        (getf (getf (fact-manager-descriptor manager) :content) :total))
                                                width :style ':brand)
                            (fact-manager--line terminal (format nil "Scope  ~A" (string-downcase (symbol-name (fact-manager-scope manager))))
                                                width :style ':dim)
                            (fact-manager--line terminal (fact-manager--query-line manager width) width
                                                :style (if (eq (fact-manager-focus manager) ':search) ':code ':dim))))
         (body-height (max 1 (- height (length header) (length legend) 1)))
         (split-p     (>= width 76))
         (list-width  (min 40 (floor (* width 0.4))))
         (body
           (if split-p
               (let ((left  (fact-manager--list-rows manager terminal :width list-width :height body-height))
                     (right (fact-manager--detail-rows manager terminal :width (- width list-width 3) :height body-height)))
                 (loop for index below body-height
                       collect (concatenate 'string (fact-manager--pad (or (nth index left) "") list-width)
                                            (terminal--render-spans terminal (list (terminal-span ':dim " │ ")))
                                            (or (nth index right) ""))))
               (let ((rows (if (eq (fact-manager-focus manager) ':detail)
                               (fact-manager--detail-rows manager terminal :width width :height body-height)
                               (fact-manager--list-rows manager terminal :width width :height body-height))))
                 (loop for index below body-height collect (or (nth index rows) ""))))))
    (append header body
            (list (if (fact-manager-message manager)
                      (first (fact-manager--wrap terminal (fact-manager-message manager) width))
                      (fact-manager--line terminal
                                          (cond
                                            ((eq (fact-manager-focus manager) ':detail)
                                             "Esc to return to the list")
                                            (split-p
                                             "Enter to focus details")
                                            (t
                                             "Enter to read the selected item")) width :style ':dim))) legend)))


;;;; -- Fact Form --

(-> fact-manager--form-values (fact-manager) list)
(defun fact-manager--form-values (manager)
  "Return the exact form values used for saving and dirty detection."
  (append (mapcar #'line-editor-text (fact-manager-editors manager)) (list (fact-manager-edit-scope manager))))

(-> fact-manager--form-frame (fact-manager terminal &key (:width integer) (:height integer)) (values list integer integer))
(defun fact-manager--form-frame (manager terminal &key width height)
  "Render the fact form and scroll the fields to keep the active editor visible."
  (let ((rows nil) (cursor-row 0) (cursor-column 0) (legend (fact-manager--legend manager terminal width)))
    (push (fact-manager--line terminal (if (fact-manager-edit-item manager) "EDIT FACT" "NEW FACT") width :style ':brand) rows)
    (loop for field from 0 below 4
          for label in '("Title" "Tags (comma separated)" "Scope (Space to change)" "Content")
          do (push (fact-manager--line terminal label width :style (if (= field (fact-manager-field manager)) ':brand ':dim)) rows)
             (if (= field 2)
                 (progn
                   (when (= field (fact-manager-field manager)) (setf cursor-row (length rows) cursor-column 0))
                   (push (fact-manager--line terminal (string-downcase (symbol-name (fact-manager-edit-scope manager)))
                                             width :style ':code) rows))
                 (let* ((editor  (nth (if (= field 3) 2 field) (fact-manager-editors manager)))
                        (text    (sanitize-text (line-editor-text editor)))
                        (display (terminal--render-spans terminal (list (terminal-span ':code text)))))
                   (multiple-value-bind (wrapped row column)
                       (clinedi:wrap-styled-editor-rows text display :cursor (min (length text) (line-editor-cursor editor))
                                                                  :columns   width)
                     (when (= field (fact-manager-field manager))
                       (setf cursor-row (+ (length rows) row) cursor-column column))
                    (dolist (line wrapped) (push (second line) rows))))))
    (let* ((ordered   (nreverse rows))
           (available (max 1 (- height (length legend) 1)))
           (offset    (max 0 (- cursor-row (1- available))))
           (visible   (subseq ordered offset (min (length ordered) (+ offset available)))))
      (values (append visible (make-list (max 0 (- available (length visible))) :initial-element "")
                      (list (if (fact-manager-message manager)
                                (first (fact-manager--wrap terminal (fact-manager-message manager) width)) "")) legend)
              (- cursor-row offset) cursor-column))))

(-> fact-manager--frame (fact-manager) (values list integer integer boolean))
(defun fact-manager--frame (manager)
  "Return a bounded manager frame and cursor without changing the transcript."
  (let* ((terminal (terminal-ui-terminal (fact-manager-ui manager)))
         (width (max 1 (terminal-columns terminal))) (height (max 1 (terminal-rows terminal))))
    (cond
      ((or (< width 24) (< height 12))
       (let ((rows (fact-manager--wrap terminal
                                       (list (terminal-span ':notice (format nil "Fact manager~%Enlarge the terminal.~%Esc to close."))) width)))
         (values (subseq rows 0 (min height (length rows))) 0 0 nil)))
      ((eq (fact-manager-mode manager) ':edit)
       (multiple-value-bind (rows row column) (fact-manager--form-frame manager terminal :width width :height height)
         (values rows row column (/= (fact-manager-field manager) 2))))
      ((member (fact-manager-mode manager) '(:confirm-delete :confirm-discard))
       (let* ((legend (fact-manager--legend manager terminal width))
              (rows   (fact-manager--wrap terminal
                                          (if (eq (fact-manager-mode manager) ':confirm-delete)
                                              (list (terminal-span ':failure
                                                                   (format nil "FORGET ~A?~2%"
                                                                           (sanitize-text (getf (fact-manager--selected manager) :label)
                                                                                          :single-line-p t)))
                                                    (terminal-span ':plain "Dependencies may become stale or stop holding."))
                                              (list (terminal-span ':notice "Discard unsaved fact changes?"))) width)))
         (values (append (subseq rows 0 (min (length rows) (max 1 (- height (length legend) 1)))) (list "") legend) 0 0 nil)))
      (t
       (values (fact-manager--browse-frame manager terminal :width width :height height)
               2 (min (1- width) (text-cell-width (fact-manager--query-line manager width)))
               (eq (fact-manager-focus manager) ':search))))))


;;;; -- Input and Revision Requests --

(-> fact-manager--answer (fact-manager keyword &optional t) list)
(defun fact-manager--answer (manager action &optional (value ':null))
  "Return an identified answer for an advertised ACTION."
  (let ((descriptor (fact-manager-descriptor manager)))
    (when (find action (getf descriptor :actions) :key (lambda (item) (getf item :id)))
      (list (getf descriptor :id) (getf descriptor :revision) action value))))

(-> fact-manager--visible-count (fact-manager) (integer 1))
(defun fact-manager--visible-count (manager)
  "Return the list capacity for the current terminal size and legend."
  (let* ((terminal    (terminal-ui-terminal (fact-manager-ui manager)))
         (width       (max 1 (terminal-columns terminal)))
         (height      (max 1 (terminal-rows terminal)))
         (legend      (fact-manager--legend manager terminal width))
         (body-height (max 1 (- height 3 (length legend) 1))))
    (max 1 (floor (1- body-height) 2))))

(-> fact-manager--move (fact-manager integer) list)
(defun fact-manager--move (manager delta)
  "Move by DELTA in the global filtered order and retain the visible anchor."
  (let* ((content  (getf (fact-manager-descriptor manager) :content))
         (count    (getf content :count))
         (offset   (getf content :offset))
         (visible  (fact-manager--visible-count manager))
         (selector (clinedi:selection-session-selector (fact-manager-session manager))))
    (unless (= visible (selector-visible-count selector))
      (reinitialize-instance selector :visible-count visible))
    (when (plusp count)
      (let* ((index (mod (+ offset (clinedi:selector-selection selector) delta) count))
             (top   (max 0 (- (1+ index) visible)))
             (row   (when (>= index offset) (nth (- index offset) (fact-manager-items manager)))))
        (if (and row (>= top offset) (<= (min count (+ top visible)) (+ offset (length (fact-manager-items manager)))))
            (unless (equal (getf row :id) (getf (fact-manager--selected manager) :id))
              (fact-manager--answer manager ':inspect (getf row :id)))
            (fact-manager--answer manager ':window
                                  (json-object "index" index "top" (max 0 (- top visible))
                                               "limit" (max *fact-manager-page-size* (* 3 visible)))))))))

(-> fact-manager--scroll (fact-manager t) null)
(defun fact-manager--scroll (manager event)
  "Apply line or page movement to the detail pane."
  (let ((page (fact-manager-detail-height manager)))
    (case event
      ((:up :scroll-up)
       (decf (fact-manager-scroll manager)))
      ((:down :scroll-down)
       (incf (fact-manager-scroll manager)))
      (:page-up
       (decf (fact-manager-scroll manager) page))
      (:page-down
       (incf (fact-manager-scroll manager) page))
      (:home
       (setf (fact-manager-scroll manager) 0))
      (:end
       (setf (fact-manager-scroll manager) most-positive-fixnum))))
  nil)

(-> fact-manager--edit-event (fact-manager t) list)
(defun fact-manager--edit-event (manager event)
  "Apply a form event without using the conversation composer."
  (cond
    ((eq event ':escape)
     (if (equal (fact-manager-initial-form manager) (fact-manager--form-values manager))
         (fact-manager--answer manager ':back)
         (progn (setf (fact-manager-mode manager) ':confirm-discard) nil)))
    ((member event '(:complete :complete-previous))
     (setf (fact-manager-field manager) (mod (+ (fact-manager-field manager) (if (eq event ':complete) 1 -1)) 4))
     nil)
    ((eq event ':submit)
     (destructuring-bind (title tags content scope) (fact-manager--form-values manager)
       (fact-manager--answer manager ':save
                             (json-object "title" title "tags" tags "scope" (string-downcase (symbol-name scope)) "content" content))))
    ((= (fact-manager-field manager) 2)
     (when (and (not (eq (fact-manager-edit-scope manager) ':personal))
                (or (member event '(:left :right)) (equal event '(:insert " "))))
       (setf (fact-manager-edit-scope manager) (fact-manager--cycle (fact-manager-edit-scope manager) '(:workspace :global))))
     nil)
    (t
     (when (or (not (eq event ':insert-newline)) (= (fact-manager-field manager) 3))
       (line-editor-handle-event (nth (if (= (fact-manager-field manager) 3) 2 (fact-manager-field manager))
                                     (fact-manager-editors manager)) event))
     nil)))

(-> fact-manager--search-event (fact-manager t) list)
(defun fact-manager--search-event (manager event)
  "Request server filtering without displaying new text beside old matches."
  (let* ((query (fact-manager-query manager))
         (next  (cond
                  ((eq event ':kill-line)
                   "")
                  ((eq event ':backspace)
                   (subseq query 0 (clinedi:grapheme-previous-boundary query (length query))))
                  ((and (consp event) (member (first event) '(:insert :paste)))
                   (concatenate 'string query (sanitize-text (second event) :single-line-p t)))
                  (t
                   query))))
    (unless (equal query next)
      (fact-manager--answer manager ':search next))))

(-> fact-manager--browse-event (fact-manager t) list)
(defun fact-manager--browse-event (manager event)
  "Handle browser navigation and return any revision request."
  (let ((focus (fact-manager-focus manager)))
    (cond
      ((and (eq focus ':search) (member event '(:escape :submit)))
       (setf (fact-manager-focus manager) ':list)
       nil)
      ((and (eq focus ':search)
            (or (member event '(:kill-line :backspace))
                (and (consp event) (member (first event) '(:insert :paste)))))
       (fact-manager--search-event manager event))
      ((eq event ':escape)
       (if (eq focus ':detail)
           (progn (setf (fact-manager-focus manager) ':list) nil)
           (fact-manager--answer manager ':cancel)))
      ((and (eq focus ':search) (member event '(:complete :complete-previous)))
       (fact-manager--move manager (if (eq event ':complete) 1 -1)))
      ((member event '(:complete :complete-previous))
       (let* ((scopes  (getf (getf (fact-manager-descriptor manager) :content) :scopes))
              (choices (if (eq event ':complete) scopes (reverse scopes))))
         (fact-manager--answer manager (fact-manager--cycle (fact-manager-scope manager) choices))))
      ((eq event ':submit)
       (when (fact-manager--selected manager) (setf (fact-manager-focus manager) ':detail))
       nil)
      ((and (consp event) (eq (first event) ':insert))
       (cond
         ((string= (second event) "/")
          (setf (fact-manager-focus manager) ':search)
          nil)
         ((string-equal (second event) "n")
          (fact-manager--answer manager ':new))
         ((string-equal (second event) "e")
          (when (fact-manager--selected manager)
            (or (fact-manager--answer manager ':edit)
                (progn (fact-manager--notice manager ':notice "This fact is derived. Inspect its premises or rule.") nil))))
         ((string-equal (second event) "d")
          (when (fact-manager--selected manager)
            (or (fact-manager--answer manager ':forget)
                (progn (fact-manager--notice manager ':notice "This fact is derived. Inspect its premises or retire its rule.") nil))))
         ((string-equal (second event) "r")
          (fact-manager--answer manager ':refresh))))
      ((and (eq focus ':detail) (member event '(:left :right)))
       (fact-manager--move manager (if (eq event ':left) -1 1)))
      ((or (eq focus ':detail) (member event '(:scroll-up :scroll-down)))
       (fact-manager--scroll manager event))
      ((member event '(:up :down :history-previous :history-next))
       (fact-manager--move manager (if (member event '(:up :history-previous)) -1 1))))))

(-> fact-manager--window-request (fact-manager) list)
(defun fact-manager--window-request (manager)
  "Return a capacity request if the visible global range is incomplete."
  (let ((terminal (terminal-ui-terminal (fact-manager-ui manager))))
    (when (and (>= (terminal-columns terminal) 24) (>= (terminal-rows terminal) 12)
               (eq (fact-manager-mode manager) ':browse)
               (not (equal (fact-manager-window-rejected-size manager)
                           (list (terminal-columns terminal) (terminal-rows terminal)))))
      (fact-manager--move manager 0))))

(-> fact-manager--event (fact-manager t) list)
(defun fact-manager--event (manager event)
  "Handle one event and return an identified semantic answer, if needed."
  (when (member event '(:interrupt :end-of-input))
    (if (member (fact-manager-mode manager) '(:edit :confirm-discard))
        (setf event ':escape)
        (return-from fact-manager--event (fact-manager--answer manager ':cancel))))
  (when (eq event ':poll)
    (return-from fact-manager--event (fact-manager--window-request manager)))
  (case (fact-manager-mode manager)
    (:edit
     (fact-manager--edit-event manager event))
    ((:confirm-delete :confirm-discard)
     (cond
       ((equalp event '(:insert "y"))
        (fact-manager--answer manager (if (eq (fact-manager-mode manager) ':confirm-delete) ':confirm ':back)))
       ((or (eq event ':escape) (equalp event '(:insert "n")))
        (if (eq (fact-manager-mode manager) ':confirm-discard)
            (progn (setf (fact-manager-mode manager) ':edit) nil)
            (fact-manager--answer manager ':back)))))
    (otherwise
     (if (and (consp event) (eq (first event) ':scroll) (member (second event) '(-1 1)))
         (if (eq (fact-manager-focus manager) ':detail)
             (progn (incf (fact-manager-scroll manager) (* 3 (second event))) nil)
             (fact-manager--move manager (* 3 (second event))))
         (fact-manager--browse-event manager event)))))
