(in-package #:autolith)

;;;; -- Emacs Resources --

(defparameter *emacs-buffer-maximum-characters* (* 1024 1024)
  "The largest buffer, in characters, that emacs: reads or writes.")

(defparameter *emacs-current-region-characters* 8000
  "The most characters of the active region that emacs:current shows.")

(defparameter *emacs-current-maximum-buffers* 200
  "The most file buffers that emacs:current lists.")

(defvar *emacs-resource-digest-key* (random-data 16)
  "The process-local key identifying exact Emacs buffer snapshots.")

(defclass emacs-resolver (resource-resolver)
  ()
  (:documentation "Resolve emacs: URIs against the configured Emacs server."))

(defclass emacs-current-resource (read-only-resource)
  ()
  (:documentation "What the person currently sees in Emacs."))

(defclass emacs-buffer-resource (text-resource)
  ((name
    :initarg       :name
    :reader        emacs-buffer-resource-name
    :type          non-empty-string
    :documentation "The exact Emacs buffer name."))
  (:documentation "One live Emacs buffer, unsaved edits included."))

(defclass emacs-buffer-observation (text-resource-observation)
  ((file
    :initarg       :file
    :reader        emacs-buffer-observation-file
    :type          (option pathname)
    :documentation "The file the buffer visits, or NIL.")
   (mode
    :initarg       :mode
    :reader        emacs-buffer-observation-mode
    :type          string
    :documentation "The buffer's major mode.")
   (modified-p
    :initarg       :modified-p
    :reader        emacs-buffer-observation-modified-p
    :type          boolean
    :documentation "Whether the buffer has unsaved changes.")
   (read-only-p
    :initarg       :read-only-p
    :reader        emacs-buffer-observation-read-only-p
    :type          boolean
    :documentation "Whether the buffer refuses edits."))
  (:documentation "An exact live buffer snapshot independent of filesystem observations."))


;;;; -- Elisp --

(defparameter *emacs-current-elisp*
  "(let ((selected (selected-window)) (windows nil) (buffers nil) (count 0))
  (dolist (frame (frame-list))
    (when (frame-visible-p frame)
      (dolist (window (window-list frame 'no-minibuf))
        (with-current-buffer (window-buffer window)
          (push (list :buffer (buffer-name)
                      :file (or buffer-file-name :null)
                      :mode (symbol-name major-mode)
                      :line (line-number-at-pos (window-point window) t)
                      :column (save-excursion (goto-char (window-point window)) (current-column))
                      :modified (if (and buffer-file-name (buffer-modified-p)) t :false)
                      :selected (if (eq window selected) t :false))
                windows)))))
  (dolist (buffer (buffer-list))
    (when (buffer-file-name buffer)
      (setq count (1+ count))
      (when (<= count (string-to-number a1))
        (push (list :buffer (buffer-name buffer)
                    :file (buffer-file-name buffer)
                    :modified (if (buffer-modified-p buffer) t :false))
              buffers))))
  (list :windows (vconcat (nreverse windows))
        :buffers (vconcat (nreverse buffers))
        :buffer-count count
        :region :null))"
  "Elisp describing visible windows and at most A1 file buffers, without buffer text.")

(defparameter *emacs-current-region-elisp*
  "(with-current-buffer (window-buffer (selected-window))
  (if (and (string= (buffer-name) a0)
           (string= (or buffer-file-name \"\") a1)
           (use-region-p))
      (let* ((start (region-beginning))
             (end (region-end))
             (limit (string-to-number a2)))
        (list :buffer (buffer-name)
              :start-line (line-number-at-pos start t)
              :end-line (line-number-at-pos end t)
              :truncated (if (> (- end start) limit) t :false)
              :text (buffer-substring-no-properties start (min end (+ start limit)))))
    :null))"
  "Elisp reading a region only while the selected buffer still has authorized identity A0/A1.")

(defparameter *emacs-buffer-snapshot-elisp*
  "(if (> (buffer-size) ~D)
     (list :status \"too-large\" :size (buffer-size))
   (list :status \"ok\"
         :file (or buffer-file-name :null)
         :mode (symbol-name major-mode)
         :modified (if (buffer-modified-p) t :false)
         :read-only (if buffer-read-only t :false)
         :text (buffer-substring-no-properties (point-min) (point-max))))"
  "A FORMAT control producing elisp that snapshots the current, widened buffer.")

(defparameter *emacs-buffer-metadata-elisp*
  "(let ((buffer (get-buffer a0)))
  (if buffer
      (list :status \"ok\"
            :file (or (buffer-local-value 'buffer-file-name buffer) :null))
    (list :status \"missing\")))"
  "Elisp retrieving buffer A0's file identity without its text.")

(defparameter *emacs-buffer-read-elisp*
  "(let ((buffer (get-buffer a0)))
  (if (null buffer)
      (list :status \"missing\")
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (if (not (string= (or buffer-file-name \"\") a1))
            (list :status \"stale\")
          ~A)))))"
  "A FORMAT control snapshotting buffer A0 only while its visited file equals authorized A1.")

(defparameter *emacs-buffer-replace-elisp*
  "(let ((buffer (get-buffer a0)))
  (cond
   ((null buffer) (list :status \"missing\"))
   ((buffer-local-value 'buffer-read-only buffer) (list :status \"read-only\"))
   (t
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (if (or (not (string= (or buffer-file-name \"\") a3))
                (not (string= (buffer-substring-no-properties (point-min) (point-max)) a1)))
            (list :status \"stale\")
          (let ((target (current-buffer)))
            (with-temp-buffer
              (insert a2)
              (let ((source (current-buffer)))
                (with-current-buffer target
                  (replace-buffer-contents source 1.0 100)))))
          ~A))))))"
  "A FORMAT control replacing buffer A0's text A1 with A2 while its visited file equals A3.

The comparison and the replacement run in one server request, which Emacs
evaluates without interleaving the person's commands.")


;;;; -- Resolution --

(defmethod resource-resolver-read-documentation ((resolver emacs-resolver))
  "Document emacs: reads."
  (declare (ignore resolver))
  "emacs:current shows authorized visible windows with point, the active region, and open file buffers, each with its emacs:buffer/ URI; read it before advising about \"this code\". Files outside readable roots and non-file buffers require full-access approval. emacs:buffer/<percent-encoded-buffer-name> returns a live buffer's line-windowed text, unsaved edits included, so prefer it over workspace: for files with unsaved changes.")

(defmethod resource-resolver-edit-documentation ((resolver emacs-resolver))
  "Document emacs: edits."
  (declare (ignore resolver))
  "Edit live emacs:buffer/ buffers with the same original-line operations as workspace: files. Changes are unsaved and undoable in Emacs. An edit fails as stale if the buffer has changed since your read.")

(defmethod resource-resolver-edit-schema ((resolver emacs-resolver))
  "Return the operations and properties for Emacs buffer edits."
  (declare (ignore resolver))
  (text-resource-edit-schema))

(defmethod resource-resolver-resolve
    ((resolver emacs-resolver) identifier (context tool-context))
  "Resolve emacs:current or emacs:buffer/<percent-encoded-buffer-name>."
  (declare (ignore context))
  (let ((prefix "buffer/"))
    (cond
      ((string= identifier "current")
       (make-instance 'emacs-current-resource :uri "emacs:current"))
      ((and (> (length identifier) (length prefix))
            (uiop:string-prefix-p prefix identifier))
       (let ((name (resource-uri-decode (format nil "emacs:~A" identifier)
                                        (subseq identifier (length prefix)))))
         (make-instance 'emacs-buffer-resource
                        :uri  (emacs-buffer-uri name)
                        :name name)))
      (t
       (error 'resource-operation-unsupported
              :uri       (format nil "~A:~A" (resource-resolver-scheme resolver) identifier)
              :operation ':resolve)))))

(defmethod resource-capabilities ((resource emacs-buffer-resource) (context tool-context))
  "Expose buffers for reading and revision-gated editing."
  (declare (ignore resource context))
  '(:read :edit))


;;;; -- Observation --

(defmethod resource-observe ((resource emacs-current-resource) (context tool-context))
  "Observe the person's visible windows, region and file buffers as text."
  (let* ((snapshot (emacs-resource--call context *emacs-current-elisp*
                                         (princ-to-string *emacs-current-region-characters*)
                                         (princ-to-string *emacs-current-maximum-buffers*)))
         (allowed  (make-hash-table :test #'equal)))
    (dolist (key '("windows" "buffers"))
      (setf (gethash key snapshot)
            (map 'vector #'identity
                 (remove-if-not
                  (lambda (entry)
                    (let* ((name     (json-get entry "buffer"))
                           (file     (emacs-current--file entry))
                           (identity (list name file)))
                      (multiple-value-bind (value present-p) (gethash identity allowed)
                        (if present-p
                            value
                            (setf (gethash identity allowed)
                                  (emacs-buffer--authorized-p context name
                                                              :file file :tool-name "resource.read"))))))
                  (coerce (json-get snapshot key) 'list)))))
    (setf (gethash "buffer-count" snapshot) (length (json-get snapshot "buffers")))
    (when-let ((selected (find-if (lambda (entry) (eq (json-get entry "selected") t))
                                  (coerce (json-get snapshot "windows") 'list))))
      (setf (gethash "region" snapshot)
            (emacs-resource--call context *emacs-current-region-elisp*
                                  (json-get selected "buffer")
                                  (or (emacs-current--file selected) "")
                                  (princ-to-string *emacs-current-region-characters*))))
    (let ((content (emacs-current--render snapshot)))
      (make-instance 'resource-observation
                     :uri      (resource-uri resource)
                     :revision (resource-snapshot-digest *emacs-resource-digest-key* content)
                     :content  content))))

(defmethod resource-observe ((resource emacs-buffer-resource) (context tool-context))
  "Authorize the buffer's current identity before retrieving its text."
  (let ((file (emacs-buffer--file resource context)))
    (unless (emacs-buffer--authorized-p context (emacs-buffer-resource-name resource)
                                        :file file :tool-name "resource.read")
      (error 'tool-error :message "Reading this Emacs buffer requires full-access approval."
                        :code     ':permission-denied))
    (emacs-buffer--read resource context file)))

(defmethod text-resource-current-observation ((resource emacs-buffer-resource) (context tool-context))
  "Read the current text of the buffer."
  (emacs-buffer--read resource context (emacs-buffer--file resource context)))

(defmethod text-resource-check-edit-base
    ((resource emacs-buffer-resource) (context tool-context) (state text-resource-observation-state))
  "Authorize the identity of the buffer if the text has the observed revision."
  (let ((current (text-resource--check-revision
                  resource state (text-resource-current-observation resource context))))
    (emacs-buffer--authorize context current "resource.edit")
    current))

(defmethod text-resource-commit
    ((resource emacs-buffer-resource) (context tool-context) &key base content)
  "Use Emacs's widened identity-and-content CAS without saving the buffer."
  (emacs-buffer--replace resource context :base base :content content))

(defmethod text-resource-observation-annotations ((observation emacs-buffer-observation))
  "Describe the buffer's file, major mode, modified state and write protection."
  (let ((file (emacs-buffer-observation-file observation)))
    (format nil "File: ~A~%Mode: ~A~%Unsaved changes: ~:[no~;yes~]~:[~;~%Read-only: yes~]~%"
            (if file (uiop:native-namestring file) "none")
            (emacs-buffer-observation-mode observation)
            (emacs-buffer-observation-modified-p observation)
            (emacs-buffer-observation-read-only-p observation))))

(defmethod text-resource-source-pathname ((observation emacs-buffer-observation))
  "Annotate Lisp source edits using the buffer's visited file when present."
  (emacs-buffer-observation-file observation))

(defmethod text-resource-edit-notice ((resource emacs-buffer-resource))
  "State that a successful buffer edit has not saved its file."
  (declare (ignore resource))
  " The buffer is unsaved; the person saves it.")


;;;; -- Resource Tool Methods --

(defmethod resource-tool-read
    ((resource emacs-current-resource) (tool resource-read-tool)
     (context tool-context) (arguments hash-table))
  "Read emacs:current in full."
  (declare (ignore tool))
  (when (or (nth-value 1 (gethash "start-line" arguments))
            (nth-value 1 (gethash "line-count" arguments)))
    (error 'tool-error
           :message "emacs:current is always read in full and does not accept line windows."))
  (let ((observation (resource-observe resource context)))
    (tool-success (format nil "URI: ~A~%Content:~%~A"
                          (resource-uri resource)
                          (resource-observation-content observation)))))


;;;; -- Public Functions --

(-> emacs-buffer-uri (non-empty-string) non-empty-string)
(defun emacs-buffer-uri (name)
  "Return the canonical emacs:buffer/ URI of the buffer named NAME."
  (format nil "emacs:buffer/~A"
          (resource-uri-encode name #'emacs-buffer--uri-safe-octet-p)))


;;;; -- Private Functions --

(-> emacs-resource--call (tool-context string &rest string) json-object)
(defun emacs-resource--call (context body &rest arguments)
  "Evaluate elisp BODY with ARGUMENTS in the Emacs of CONTEXT. Signal a TOOL-ERROR if Emacs reports an error."
  (handler-case
      (apply #'emacs-server-call (tool-context-configuration context) body arguments)
    (emacs-server-error (condition)
      (error 'tool-error :message (autolith-error-message condition)))))

(-> emacs-buffer--uri-safe-octet-p ((unsigned-byte 8)) boolean)
(defun emacs-buffer--uri-safe-octet-p (octet)
  "Return true when OCTET may appear literally in an emacs:buffer/ identifier."
  (or (resource-uri-unreserved-octet-p octet) (= octet #x2A)))

(-> emacs-buffer--snapshot-elisp () string)
(defun emacs-buffer--snapshot-elisp ()
  "Return elisp snapshotting the current widened buffer within the size limit."
  (format nil *emacs-buffer-snapshot-elisp* *emacs-buffer-maximum-characters*))

(-> emacs-buffer--file (emacs-buffer-resource tool-context) (option string))
(defun emacs-buffer--file (resource context)
  "Return the name of the file that the buffer of RESOURCE visits, or NIL.
Signal an error if the buffer does not exist."
  (let ((metadata (emacs-resource--call context *emacs-buffer-metadata-elisp*
                                        (emacs-buffer-resource-name resource))))
    (when (equal (json-get metadata "status") "missing")
      (error 'tool-error :message "The requested Emacs buffer does not exist."))
    (emacs-current--file metadata)))

(-> emacs-buffer--read
    (emacs-buffer-resource tool-context (option string))
    (values emacs-buffer-observation &optional))
(defun emacs-buffer--read (resource context file)
  "Return the current observation of the buffer of RESOURCE, which visits FILE."
  (emacs-buffer--observation
   resource
   (emacs-resource--call context
                         (format nil *emacs-buffer-read-elisp* (emacs-buffer--snapshot-elisp))
                         (emacs-buffer-resource-name resource) (or file ""))))

(-> emacs-buffer--observation
    (emacs-buffer-resource json-object)
    (values emacs-buffer-observation &optional))
(defun emacs-buffer--observation (resource snapshot)
  "Return the observation of RESOURCE from the Emacs reply SNAPSHOT. Signal an error for an unusable reply."
  (let ((status (json-get snapshot "status"))
        (name   (emacs-buffer-resource-name resource)))
    (cond
      ((equal status "stale")
       (error 'resource-revision-stale :uri (resource-uri resource)
                                      :expected-revision nil :actual-revision nil))
      ((equal status "missing")
       (error 'tool-error
              :message (format nil "Emacs has no buffer named ~S; read emacs:current for the open buffers."
                               name)))
      ((equal status "too-large")
       (error 'tool-error
              :message (format nil "Buffer ~S holds ~:D characters; emacs: reads at most ~:D."
                               name (json-get snapshot "size") *emacs-buffer-maximum-characters*))))
    (let ((text (json-get snapshot "text"))
          (file (json-get snapshot "file")))
      (make-instance 'emacs-buffer-observation
                     :uri             (resource-uri resource)
                     :revision        (resource-snapshot-digest
                                       *emacs-resource-digest-key*
                                       (format nil "~S" (list name file text)))
                     :content         text
                     :metadata        (list ':buffer name)
                     :line-ending     (string #\Newline)
                     :final-newline-p (cl-hashline:final-newline-p text)
                     :file            (and (stringp file) (uiop:parse-native-namestring file))
                     :mode            (json-get snapshot "mode")
                     :modified-p      (eq (json-get snapshot "modified") t)
                     :read-only-p     (eq (json-get snapshot "read-only") t)))))

(-> emacs-buffer--authorized-p
    (tool-context string &key (:file (option string)) (:tool-name non-empty-string))
    boolean)
(defun emacs-buffer--authorized-p (context name &key file tool-name)
  "Return whether CONTEXT may access NAME visiting FILE, canonicalizing file paths."
  (if file
      (let ((path (workspace-tool-resolve-path context file)))
        (or (workspace-tool--read-path-allowed-p path (workspace-tool-readable-roots context))
            (workspace-tool-authorize-outside-path context path tool-name)))
      (handler-case
          (eq (tool-context-authorize-command
               context
               (format nil "~A -- ~A" tool-name (uiop:escape-shell-token (emacs-buffer-uri name)))
               (config :working-directory (tool-context-configuration context)))
              ':full-access)
        (command-authorization-unavailable ()
          nil))))

(-> emacs-buffer--authorize (tool-context emacs-buffer-observation non-empty-string) null)
(defun emacs-buffer--authorize (context observation tool-name)
  "Require full access for non-file buffers and files outside the readable roots."
  (unless (emacs-buffer--authorized-p
           context (getf (resource-observation-metadata observation) :buffer)
           :file      (let ((file (emacs-buffer-observation-file observation)))
                        (and file (uiop:native-namestring file)))
           :tool-name tool-name)
    (error 'tool-authority-denied :message "Access to this Emacs buffer requires full-access approval."))
  nil)

(-> emacs-buffer--replace
    (emacs-buffer-resource tool-context
     &key (:base emacs-buffer-observation) (:content string))
    (values emacs-buffer-observation &optional))
(defun emacs-buffer--replace (resource context &key base content)
  "Replace RESOURCE's text with CONTENT in Emacs while it still equals BASE's text."
  (when (> (length content) *emacs-buffer-maximum-characters*)
    (error 'tool-error
           :message (format nil "The edited buffer would hold ~:D characters; emacs: writes at most ~:D."
                            (length content) *emacs-buffer-maximum-characters*)))
  (let* ((reply  (emacs-resource--call context
                                       (format nil *emacs-buffer-replace-elisp*
                                               (emacs-buffer--snapshot-elisp))
                                       (emacs-buffer-resource-name resource)
                                       (resource-observation-content base)
                                      content
                                      (if-let ((file (emacs-buffer-observation-file base))) (uiop:native-namestring file) "")))
         (status (json-get reply "status")))
    (cond
      ((equal status "stale")
       (error 'resource-revision-stale
              :uri               (resource-uri resource)
              :expected-revision (resource-observation-revision base)
              :actual-revision   nil))
      ((equal status "read-only")
       (error 'tool-error
              :message (format nil "Buffer ~S is read-only in Emacs."
                               (emacs-buffer-resource-name resource))))
      (t
       (emacs-buffer--observation resource reply)))))

(-> emacs-current--render (json-object) string)
(defun emacs-current--render (snapshot)
  "Render the emacs:current SNAPSHOT as text naming each buffer by its URI."
  (with-output-to-string (stream)
    (format stream "Visible windows:~%")
    (loop for window across (json-get snapshot "windows")
          do (format stream "- ~A~@[, visiting ~A~] (~A), point at line ~D column ~D~:[~;, unsaved~]~:[~;, selected~]~%"
                     (emacs-buffer-uri (json-get window "buffer"))
                     (emacs-current--file window)
                     (json-get window "mode")
                     (json-get window "line")
                     (json-get window "column")
                     (eq (json-get window "modified") t)
                     (eq (json-get window "selected") t)))
    (let ((region (json-get snapshot "region")))
      (if (json-object-p region)
          (format stream "Region in ~A, lines ~D-~D~:[~;, truncated~]:~%~A~%"
                  (emacs-buffer-uri (json-get region "buffer"))
                  (json-get region "start-line")
                  (json-get region "end-line")
                  (eq (json-get region "truncated") t)
                  (json-get region "text"))
          (format stream "Region: none~%")))
    (format stream "File buffers:~%")
    (loop for buffer across (json-get snapshot "buffers")
          do (format stream "- ~A, visiting ~A~:[~;, unsaved~]~%"
                     (emacs-buffer-uri (json-get buffer "buffer"))
                     (emacs-current--file buffer)
                     (eq (json-get buffer "modified") t)))
    (let ((omitted (- (json-get snapshot "buffer-count")
                      (length (json-get snapshot "buffers")))))
      (when (plusp omitted)
        (format stream "- and ~D more~%" omitted)))))

(-> emacs-current--file (json-object) (option string))
(defun emacs-current--file (entry)
  "Return the file name in ENTRY, or NIL for a non-file buffer."
  (let ((file (json-get entry "file")))
    (and (stringp file) file)))
