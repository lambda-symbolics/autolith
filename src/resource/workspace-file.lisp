(in-package #:autolith)

;;;; -- Workspace File Resources --

(defparameter *workspace-file-resource-maximum-bytes* (* 4 1024 1024)
  "The maximum workspace-file snapshot size in UTF-8 bytes for revision-gated editing.")

(defparameter *workspace-file-resource-maximum-directory-entries* 1000
  "The most directory entries inspected for one workspace resource snapshot.")

(defvar *workspace-file-resource-digest-key* (random-data 16)
  "The process-local key used to identify exact workspace-file snapshots.")

(defclass workspace-file-resource (text-resource)
  ((pathname
    :initarg       :pathname
    :reader        workspace-file-resource-pathname
    :type          pathname
    :documentation "The canonical pathname represented by this resource.")
   (requested-pathname
    :initarg       :requested-pathname
    :initform      nil
    :reader        workspace-file-resource-requested-pathname
    :type          (option pathname)
    :documentation "The original pathname whose final entry must be absent for creation."))
  (:documentation "An existing or potential file addressed by a workspace URI."))

(defclass workspace-file-resolver (resource-resolver)
  ()
  (:documentation "Resolve workspace: URIs against the configured working directory."))

(defgeneric workspace-file-resource-access-roots (resource context)
  (:documentation
   "Return roots RESOURCE may access without command authorization under CONTEXT."))

(defmethod workspace-file-resource-access-roots
    ((resource workspace-file-resource) (context tool-context))
  "Return CONTEXT's active workspace roots for RESOURCE."
  (declare (ignore resource))
  (workspace-tool-readable-roots context))

(defclass workspace-file-observation (text-resource-observation)
  ((kind
    :initarg :kind :reader workspace-file-observation-kind
    :type          (member :file :directory :missing)
    :documentation "Whether this snapshot is a file, directory, or missing path."))
  (:documentation "An exact filesystem snapshot with backend-independent text lines."))


;;;; -- URI Resolution --

(-> workspace-file/uri-safe-octet-p ((unsigned-byte 8)) boolean)
(defun workspace-file/uri-safe-octet-p (octet)
  "Return true when OCTET may appear literally in a workspace URI identifier."
  (or (resource-uri-unreserved-octet-p octet) (= octet #x2F)))

(-> workspace-file/encode-identifier (string) string)
(defun workspace-file/encode-identifier (identifier)
  "Percent-encode IDENTIFIER while retaining readable path separators."
  (resource-uri-encode identifier #'workspace-file/uri-safe-octet-p))

(-> workspace-file/decode-identifier (string string) string)
(defun workspace-file/decode-identifier (scheme identifier)
  "Decode percent escapes in a workspace-like URI IDENTIFIER."
  (resource-uri-decode (format nil "~A:~A" scheme identifier) identifier))

(-> workspace-file/canonical-uri (tool-context pathname) string)
(defun workspace-file/canonical-uri (context path)
  "Return PATH's stable canonical workspace URI under CONTEXT."
  (let* ((working-directory
           (workspace-tool/canonical-path
            (config :working-directory
             (tool-context-configuration context))))
         (canonical-path (workspace-tool/canonical-path path))
         (identifier
           (if (uiop:subpathp canonical-path working-directory)
               (workspace-tool/relative-identifier canonical-path working-directory)
               (uiop:native-namestring canonical-path))))
    (format nil "workspace:~A"
            (workspace-file/encode-identifier identifier))))

(defmethod resource-resolver-read-documentation ((resolver workspace-file-resolver))
  "Document workspace: reads."
  (declare (ignore resolver))
  "Use workspace:PATH to read files and list directories. Use workspace:. for the current directory. Relative or absolute paths are accepted. Paths outside the workspace and source roots require full access.")

(defmethod resource-resolver-edit-documentation ((resolver workspace-file-resolver))
  "Document workspace: edits."
  (declare (ignore resolver))
  "For workspace: files, use original lines: replace-lines(start-line, end-line, content), delete-lines(start-line, end-line), insert-before/after(line, content), replace-empty(content).")

(defmethod resource-resolver-edit-schema ((resolver workspace-file-resolver))
  "Return the operations and properties for workspace text edits."
  (declare (ignore resolver))
  (text-resource-edit-schema))

(defmethod resource-resolver-resolve
    ((resolver workspace-file-resolver) identifier context)
  "Resolve IDENTIFIER without granting authority to the resulting workspace path."
  (declare (ignore resolver))
  (let* ((requested (merge-pathnames
                     (uiop:parse-native-namestring (workspace-file/decode-identifier "workspace" identifier))
                     (config :working-directory (tool-context-configuration context))))
         (path      (workspace-tool-resolve-path context (uiop:native-namestring requested))))
    (make-instance 'workspace-file-resource
                   :uri                (workspace-file/canonical-uri context path)
                   :pathname           path
                   :requested-pathname requested)))

(-> workspace-file/check-paths (workspace-file-resource) null)
(defun workspace-file/check-paths (resource)
  "Check both names of a retained RESOURCE before access or approval."
  (let ((requested (workspace-file-resource-requested-pathname resource))
        (path      (workspace-file-resource-pathname resource)))
    (when (and *tool-path-blacklist* requested (not (equal requested path)))
      (tool-path-blacklist-check requested))
    (tool-path-blacklist-check path))
  nil)

(defmethod resource-capabilities
    ((resource workspace-file-resource) (context tool-context))
  "Return workspace path operations allowed by CONTEXT for RESOURCE."
  (declare (ignore context))
  (let ((path (workspace-file-resource-pathname resource)))
    (when *tool-path-blacklist*
      (workspace-file/check-paths resource))
    (if (member (workspace-file/path-kind path) '(:directory :other))
        '(:read)
        '(:read :edit :create-new :stage :transaction))))


;;;; -- Snapshot Observation --

(-> workspace-file/path-kind
    (pathname)
    (member :file :directory :missing :other))
(defun workspace-file/path-kind (path)
  "Return the exact filesystem kind currently present at PATH."
  (handler-case
      (let ((status (platform-path-status *platform* path :follow-links-p t)))
        (cond
          ((null status)
           (if (platform-path-status *platform* path)
               ':other
               ':missing))
          ((eq (platform-file-status-kind status) ':file)
           ':file)
          ((eq (platform-file-status-kind status) ':directory)
           ':directory)
          (t
           ':other)))
    (platform-error (condition)
      (error 'tool-error
             :message (format nil "Could not inspect workspace resource ~A: ~A"
                              path condition)
             :code    (tool-failure-code condition)))))

(-> workspace-file/read-content
    (pathname
     &key (:context (option tool-context))
          (:maximum-bytes (integer 0))
          (:tool-name non-empty-string)
          (:description non-empty-string))
    string)
(defun workspace-file/read-content
    (path &key context
            (maximum-bytes *workspace-file-resource-maximum-bytes*)
            (tool-name     "resource.read")
            (description   "Workspace resource snapshot"))
  "Read PATH as a bounded, stable UTF-8 workspace resource."
  (file/read-bounded-utf-8
   path
   :maximum-bytes maximum-bytes
   :tool-name     tool-name
   :description   description
   :validation-function
   (and context
        (lambda ()
          (workspace-tool-confined-path context (uiop:native-namestring path))))))

(-> workspace-file/directory-entry-row (pathname string) (option string))
(defun workspace-file/directory-entry-row (directory name)
  "Return one non-opening directory row for NAME beneath DIRECTORY.

Return NIL when NAME disappears during enumeration."
  (handler-case
      (let ((metadata (platform-path-status *platform* (tool-directory-entry-path directory name))))
        (and metadata
             (ecase (platform-file-status-kind metadata)
               (:directory
                (format nil "d           ~A/" name))
               (:file
                (format nil "f ~9D  ~A" (platform-file-status-size metadata) name))
               (:symbolic-link
                (format nil "l ~9D  ~A" (platform-file-status-size metadata) name))
               ((:socket :other)
                (format nil "o           ~A" name)))))
    (platform-error (condition)
      (error 'tool-error
             :message (format nil "Could not inspect directory entry ~A beneath ~A: ~A"
                              name directory condition)
             :code    (tool-failure-code condition)))))

(-> workspace-file/directory-content (pathname) string)
(defun workspace-file/directory-content (path)
  "Return a bounded sorted directory listing without opening its entries."
  (let ((entries     nil)
        (truncated-p nil))
    (multiple-value-bind (names more-p)
        (handler-case
            (tool-visible-directory-names path :limit *workspace-file-resource-maximum-directory-entries*)
          (platform-error (condition)
            (error 'tool-error
                   :message (format nil "Could not list workspace directory ~A: ~A"
                                    path condition)
                   :code    (tool-failure-code condition))))
      (setf truncated-p more-p)
      (dolist (name names)
        (when-let ((row (workspace-file/directory-entry-row path name)))
          (push (list name row) entries))))
    (setf entries
          (sort entries
                (lambda (left right)
                  (let ((left-directory-p
                          (char= (char (second left) 0) #\d))
                        (right-directory-p
                          (char= (char (second right) 0) #\d)))
                    (if (eq left-directory-p right-directory-p)
                        (string< (first left) (first right))
                        left-directory-p)))))
    (let* ((marker     (format nil "[directory listing truncated]~%"))
           (limit      *workspace-file-resource-maximum-result-characters*)
           (row-budget (max 0 (- limit (length marker))))
           (used       0))
      (with-output-to-string (stream)
        (dolist (entry entries)
          (let ((row (format nil "~A~%" (second entry))))
            (if (> (+ used (length row)) row-budget)
                (progn
                  (setf truncated-p t)
                  (return))
                (progn
                  (write-string row stream)
                  (incf used (length row))))))
        (when truncated-p
          (write-string
           (subseq marker 0 (min limit (length marker)))
           stream))))))

(-> workspace-file/snapshot-revision
    ((member :file :directory :missing) string)
    string)
(defun workspace-file/snapshot-revision (kind content)
  "Return a revision distinguishing snapshot KIND and exact CONTENT."
  (resource-snapshot-digest
   *workspace-file-resource-digest-key*
   (format nil "~(~A~)~C~A" kind #\Null content)))

(defgeneric workspace-file-check-path (resource context)
  (:documentation "Check resource-specific path constraints before observing or staging a file."))

(defmethod workspace-file-check-path :before
    ((resource workspace-file-resource) (context tool-context))
  "Recheck the mandatory folder policy at observation and publication boundaries."
  (declare (ignore context))
  (workspace-file/check-paths resource))

(defmethod workspace-file-check-path ((resource workspace-file-resource) (context tool-context))
  "Ordinary workspace paths have no additional resource-specific constraints."
  (declare (ignore resource context))
  nil)

(-> workspace-file/make-observation (workspace-file-resource keyword string) workspace-file-observation)
(defun workspace-file/make-observation (resource kind content)
  "Return an exact filesystem observation with KIND and CONTENT for RESOURCE."
  (make-instance 'workspace-file-observation
                 :uri             (resource-uri resource)
                 :revision        (workspace-file/snapshot-revision kind content)
                 :content         content
                 :metadata        (list ':pathname (workspace-file-resource-pathname resource) ':kind kind)
                 :kind            kind
                 :line-ending     (cl-hashline:line-ending content)
                 :final-newline-p (cl-hashline:final-newline-p content)))

(-> workspace-file/observe-path
    (workspace-file-resource tool-context)
    workspace-file-observation)
(defun workspace-file/observe-path (resource context)
  "Return a complete observation of RESOURCE's current filesystem state."
  (workspace-file-check-path resource context)
  (let* ((path (workspace-file-resource-pathname resource))
         (kind (workspace-file/path-kind path)))
    (when (eq kind ':other)
      (error 'tool-error
             :message (format nil "Resource ~A is not a regular file or directory."
                              (resource-uri resource))))
    (let ((content
            (case kind
              (:file
               (workspace-file/read-content path :context context))
              (:directory
               (workspace-file/directory-content path))
              (:missing
               ""))))
      (workspace-file/make-observation resource kind content))))

(defmethod resource-observe
    ((resource workspace-file-resource) (context tool-context))
  "Observe RESOURCE as a complete exact filesystem snapshot under CONTEXT."
  (workspace-file/observe-path resource context))

(defmethod resource-whole-text
    ((resource workspace-file-resource) (context tool-context)
     &key maximum-bytes tool-name)
  "Read a workspace file whole up to MAXIMUM-BYTES, past the editing snapshot limit.

Directories and missing files keep their ordinary observation."
  (workspace-file-check-path resource context)
  (let ((path (workspace-file-resource-pathname resource)))
    (if (eq (workspace-file/path-kind path) ':file)
        (workspace-file/read-content path :context        context
                                           :maximum-bytes maximum-bytes
                                           :tool-name     tool-name
                                           :description   "Workspace resource")
        (call-next-method))))


;;;; -- Conversation Observation State --


(defparameter *workspace-file-proposal-observations* nil
  "Conversation, URI and alias keyed baselines owned by one guarded proposal operation.")

(-> workspace-file/find-observation-state
    (conversation non-empty-string non-empty-string)
    text-resource-observation-state)
(defun workspace-file/find-observation-state (conversation uri alias)
  "Return CONVERSATION's exact URI observation ALIAS or signal stale revision."
  (text-resource/find-state conversation uri alias :overrides *workspace-file-proposal-observations*))


;;;; -- Bounded Observation Rendering --


;;;; -- Atomic Publication --

(-> workspace-file/temporary-path (pathname) pathname)
(defun workspace-file/temporary-path (path)
  "Return a fresh temporary pathname in the directory of PATH."
  (merge-pathnames
   (uiop:parse-native-namestring
    (format nil ".~A.autolith-resource-~A.tmp"
            (uiop:native-namestring (make-pathname :directory nil :defaults path))
            (subseq (daemon-random-token) 0 16)))
   (uiop:pathname-directory-pathname path)))

(-> workspace-file/replacement-octets (string) (simple-array (unsigned-byte 8) (*)))
(defun workspace-file/replacement-octets (content)
  "Return CONTENT as UTF-8 octets after enforcing the exact replacement limit."
  (let ((octets (utf8-string-to-octets content)))
    (when (> (length octets) *workspace-file-resource-maximum-bytes*)
      (error 'tool-error
             :message
             (format nil "Prospective workspace resource replacement is ~:D UTF-8 bytes; resource.edit permits at most ~:D bytes."
                     (length octets)
                     *workspace-file-resource-maximum-bytes*)))
    octets))

(-> workspace-file/rename-overwriting-target (pathname pathname) null)
(defun workspace-file/rename-overwriting-target (source target)
  "Atomically replace exact TARGET with SOURCE without pathname defaulting."
  (platform-replace-file *platform* source target)
  nil)

(-> workspace-file/link-new-target (pathname pathname) null)
(defun workspace-file/link-new-target (source target)
  "Atomically publish SOURCE at the absent TARGET without overwriting a concurrently created file."
  (platform-publish-new-file *platform* source target)
  (delete-file source)
  nil)

(defparameter *workspace-file-resource-publish-function*
  #'workspace-file/rename-overwriting-target
  "The function atomically replacing an observed workspace file.")

(defparameter *workspace-file-resource-create-function*
  #'workspace-file/link-new-target
  "The function atomically publishing an observed missing workspace file.")

(-> workspace-file/write-temporary
    (pathname pathname (simple-array (unsigned-byte 8) (*)))
    null)
(defun workspace-file/write-temporary (temporary target octets)
  "Write OCTETS, preserving TARGET permissions and cleaning up a failed new file."
  (let ((created-p  nil)
        (complete-p nil))
    (unwind-protect
         (progn
           (with-open-stream (stream (platform-open-new-file *platform* temporary))
             (setf created-p t)
             (write-sequence octets stream)
             (finish-output stream))
           (handler-case
               (platform-copy-file-permissions *platform* target temporary)
             (platform-error ()
               nil))
           (setf complete-p t))
      (when (and created-p (not complete-p) (probe-file temporary))
        (delete-file temporary))))
  nil)

(-> workspace-file/same-observation-p
    (workspace-file-observation workspace-file-observation)
    boolean)
(defun workspace-file/same-observation-p (left right)
  "Return true when LEFT and RIGHT represent the same exact filesystem state."
  (and (eq (workspace-file-observation-kind left)
           (workspace-file-observation-kind right))
       (string= (resource-observation-revision left)
                (resource-observation-revision right))
       (string= (resource-observation-content left)
                (resource-observation-content right))))

(-> workspace-file/signal-stale
    (workspace-file-resource workspace-file-observation
     &optional (option workspace-file-observation))
    nil)
(defun workspace-file/signal-stale (resource expected &optional actual)
  "Signal that RESOURCE no longer matches EXPECTED, optionally reporting ACTUAL."
  (error 'resource-revision-stale
         :uri               (resource-uri resource)
         :expected-revision (resource-observation-revision expected)
         :actual-revision   (and actual
                                 (resource-observation-revision actual))))

(-> workspace-file/publish
    (workspace-file-resource tool-context
     &key (:base-observation workspace-file-observation) (:content string))
    workspace-file-observation)
(defun workspace-file/publish (resource context &key base-observation content)
  "Stage and publish CONTENT after an immediate exact BASE-OBSERVATION check."
  (workspace-file-check-path resource context)
  (let ((path   (workspace-file-resource-pathname resource))
        (octets (workspace-file/replacement-octets content)))
    (platform-ensure-directories-exist *platform* path)
    (handler-case
        (cl-hashline:publish-edit
         :base    base-observation
         :content content
         :stage   (lambda (replacement)
                    (declare (ignore replacement))
                    (let ((temporary (workspace-file/temporary-path path)))
                      (workspace-file/write-temporary temporary path octets)
                      temporary))
         :observe (lambda () (workspace-file/observe-path resource context))
         :same-p  #'workspace-file/same-observation-p
         :publish (lambda (temporary)
                      (workspace-file-check-path resource context)
                    (handler-case
                        (funcall
                         (if (eq (workspace-file-observation-kind base-observation)
                                 ':missing)
                             *workspace-file-resource-create-function*
                             *workspace-file-resource-publish-function*)
                         temporary path)
                      (platform-error (condition)
                        (if (and (eq (workspace-file-observation-kind base-observation)
                                     ':missing)
                                 (eq (platform-error-reason condition) ':exists))
                            (workspace-file/signal-stale resource base-observation)
                            (error condition))))
                    (workspace-file/observe-path resource context))
         :cleanup (lambda (temporary)
                    (when (probe-file temporary)
                      (delete-file temporary)))
         :verify  (lambda (published replacement)
                    (and (eq (workspace-file-observation-kind published) ':file)
                         (string= replacement
                                  (resource-observation-content published)))))
      (cl-hashline:stale-revision (condition)
        (workspace-file/signal-stale
         resource base-observation (cl-hashline:stale-revision-actual condition)))
      (cl-hashline:hashline-error (condition)
        (error 'tool-error :message (princ-to-string condition))))))

(defmethod resource-apply-operations
    ((resource workspace-file-resource) (context tool-context) &key base-revision operations)
  "Serialize filesystem edits around the shared text edit pipeline."
  (declare (ignore base-revision operations))
  (with-recursive-lock-held (*workspace-file-mutation-lock*)
    (call-next-method)))

(defmethod resource-edited-lines
    ((resource workspace-file-resource) (context tool-context) (arguments hash-table))
  "Preview a new file against empty text without reading the destination."
  (if (json-true-p (gethash "create-new" arguments))
      (let ((tool       (config :edit-diff-tool (tool-context-configuration context)))
            (operations (gethash "operations" arguments)))
        (when (and (not (eq tool ':builtin)) (not (gethash "base-revision" arguments))
                   (= (length operations) 1) (equal (gethash "op" (aref operations 0)) "replace-empty"))
          (let ((after (text-resource/edit-text "" (map 'list #'text-resource/json-operation operations)
                                                (structlisp:make-integer-interval-set))))
            (values nil (edit-diff-render tool :path (workspace-file-resource-pathname resource)
                                               :before "" :after after)))))
      (call-next-method)))

(defmethod text-resource-create ((resource workspace-file-resource) (context tool-context) operations)
  "Create RESOURCE through its validated edit pipeline and atomic no-overwrite publication."
  (with-recursive-lock-held (*workspace-file-mutation-lock*)
    (workspace-file-check-path resource context)
    (let* ((path      (workspace-file-resource-pathname resource))
           (requested (or (workspace-file-resource-requested-pathname resource) path)))
      (when (uiop:directory-pathname-p requested)
        (error 'tool-error :message "Create-new requires a file pathname, not a directory pathname."))
      (when (platform-path-status *platform* requested :follow-links-p nil)
        (error 'tool-error :message (format nil "Cannot create ~A because the path already exists." (resource-uri resource))
                          :code     ':already-exists))
      (let* ((parent (tool-path-blacklist-check (uiop:pathname-directory-pathname requested)))
             (entry  (make-pathname :name (pathname-name requested) :type (pathname-type requested)
                                   :version (pathname-version requested) :defaults parent)))
        (unless (uiop:pathname-equal path entry)
          (error 'tool-error :message "The creation pathname changed during resolution. Retry creation."
                            :code     ':already-exists))))
    (let* ((conversation                           (tool-context-conversation context))
           (base                                   (workspace-file/make-observation resource ':missing ""))
           (state                                  (make-instance 'text-resource-observation-state
                                                                  :alias (format nil "C~A" (daemon-random-token))
                                                                  :observation base :visible-ranges nil))
           (*workspace-file-proposal-observations* (make-hash-table :test #'equal)))
      (setf (gethash (list conversation (resource-uri resource) (resource-observation-state-alias state))
                     *workspace-file-proposal-observations*)
            state)
      (resource-apply-operations resource context
                                 :base-revision (resource-observation-state-alias state)
                                 :operations    operations))))

(defmethod text-resource-edit-state ((resource workspace-file-resource) conversation revision)
  "Include guarded workspace proposal baselines when locating a file revision."
  (workspace-file/find-observation-state conversation (resource-uri resource) revision))

(defmethod text-resource-check-edit-base
    ((resource workspace-file-resource) (context tool-context) (state text-resource-observation-state))
  "Check the exact filesystem state and refuse directory mutation."
  (let ((current (text-resource/check-revision
                  resource state (workspace-file/observe-path resource context))))
    (when (eq (workspace-file-observation-kind current) ':directory)
      (error 'tool-error :message "Workspace directories are read-only resources."))
    current))

(defmethod text-resource-current-observation ((resource workspace-file-resource) (context tool-context))
  "Observe the file of RESOURCE, including a file outside the readable roots."
  (let ((*workspace-tool-readable-roots*
          (cons (workspace-file-resource-pathname resource)
                (workspace-file-resource-access-roots resource context))))
    (workspace-file/observe-path resource context)))

(defmethod text-resource-commit
    ((resource workspace-file-resource) (context tool-context) &key base content)
  "Publish through the existing filesystem staging and revision checks."
  (workspace-file/publish resource context :base-observation base :content content))

(defmethod text-resource-read-start ((resource workspace-file-resource) &key start-line line-count total-lines)
  "Show the last file window, with a note, when the requested start is past EOF."
  (declare (ignore resource))
  (if (and (plusp total-lines) (> start-line total-lines))
      (let ((last-start (max 1 (1+ (- total-lines line-count)))))
        (resource-tool-note "Start line ~D is past the end of the ~D-line resource; showing lines ~D-~D."
                            start-line total-lines last-start total-lines)
        last-start)
      start-line))

(defmethod text-resource-observation-annotations ((observation workspace-file-observation))
  "Describe the filesystem snapshot kind."
  (format nil "Kind: ~(~A~)~%" (workspace-file-observation-kind observation)))

(defmethod text-resource-source-pathname ((observation workspace-file-observation))
  "Use the observed file pathname for source delimiter annotations."
  (getf (resource-observation-metadata observation) :pathname))

(defmethod text-resource-read-tool-result ((observation workspace-file-observation) content &key details)
  "Present file windows and retain a missing path's observation for later edits."
  (case (workspace-file-observation-kind observation)
    (:missing
     (let* ((uri   (resource-observation-uri observation))
            (cause (format nil "No file exists at ~A" uri)))
       (tool-failure (format nil "~A; resource.edit can create it at the revision below.~%~A" cause content)
                     :code    ':not-found
                     :details (list :resource-read (list :cause (resource-tool/detail-text cause))))))
    (:file
     (tool-success content :limit (length content) :details details))
    (otherwise
     (tool-success content :limit (length content)))))


;;;; -- Resource Tool Methods --

(-> workspace-file/call-with-authorized-access
    (workspace-file-resource tool-context (member :read :edit)
     &key (:function function) (:serialize-probes-p boolean))
    t)
(defun workspace-file/call-with-authorized-access
    (resource context operation &key function serialize-probes-p)
  "Call FUNCTION after authorizing OPERATION with the roots of RESOURCE.

When SERIALIZE-PROBES-P is true, serialize path probes with publication.
Release the lock before asking for approval."
  (let* ((path      (workspace-file-resource-pathname resource))
         (roots     (workspace-file-resource-access-roots resource context))
         (tool-name (ecase operation
                      (:read
                       "resource.read")
                      (:edit
                       "resource.edit"))))
    (flet ((allowed-p ()
             (workspace-file/check-paths resource)
             (workspace-tool/read-path-allowed-p path roots)))
      (if (if serialize-probes-p
              (with-recursive-lock-held (*workspace-file-mutation-lock*)
                (allowed-p))
              (allowed-p))
          (let ((*workspace-tool-readable-roots* roots))
            (funcall function))
          (progn
            (unless (workspace-tool-authorize-outside-path context path tool-name)
              (error 'tool-error
                     :message (format nil "~A requires full-access approval for path ~A outside the workspace and source roots."
                                      tool-name path)
                     :code    ':permission-denied))
            (let ((*workspace-tool-readable-roots* (cons path roots)))
              (funcall function)))))))

(defmethod resource-observe :around
    ((resource workspace-file-resource) (context tool-context))
  "Authorize an out-of-root workspace RESOURCE for every observer, not only resource.read.

Tools such as rlm.map observe resources directly. An enclosing authorization
already admits the path to the readable roots, so it is not asked again."
  (workspace-file/call-with-authorized-access
   resource context ':read :function (lambda () (call-next-method))))

(defmethod resource-whole-text :around
    ((resource workspace-file-resource) (context tool-context) &key maximum-bytes tool-name)
  "Authorize an out-of-root workspace RESOURCE before reading it whole."
  (declare (ignore maximum-bytes tool-name))
  (workspace-file/call-with-authorized-access
   resource context ':read :function (lambda () (call-next-method))))

(defmethod tool-execute :around ((tool resource-read-tool) (context tool-context) (arguments hash-table))
  "Render an unavailable workspace path as missing without probing it or requesting authority."
  (handler-case (call-next-method)
    (tool-path-blacklisted (condition)
      (let ((uri (resource-tool-identity (tool-argument arguments "uri" :required t))))
        (unless (string= (resource-uri-parse uri) "workspace")
          (error condition))
        ;; Use the requested URI. Canonicalizing it would disclose the target of an alias.
        (let* ((resource    (make-instance 'workspace-file-resource
                                           :uri uri :pathname (tool-path-blacklisted-pathname condition)))
               (observation (workspace-file/make-observation resource ':missing "")))
          (text-resource-read-tool-result
           observation
           (text-resource/window-result context observation (text-resource-observation-lines observation)
                                         :start-line 1 :line-count 1 :reading-p t)))))))

(defmethod resource-tool-read :around
    ((resource workspace-file-resource) (tool resource-read-tool)
     (context tool-context) (arguments hash-table))
  "Authorize RESOURCE reads, then serialize capability inspection and observation."
  (declare (ignore tool arguments))
  (workspace-file/call-with-authorized-access
   resource context ':read
   :serialize-probes-p t
   :function           (lambda ()
                         (with-recursive-lock-held (*workspace-file-mutation-lock*)
                           (call-next-method)))))

(defmethod resource-tool-edit :around
    ((resource workspace-file-resource) (tool resource-edit-tool)
     (context tool-context) (arguments hash-table))
  "Authorize RESOURCE writes, then serialize capability inspection and mutation."
  (declare (ignore tool arguments))
  (workspace-file/call-with-authorized-access
   resource context ':edit
   :serialize-probes-p t
   :function           (lambda ()
                         (with-recursive-lock-held (*workspace-file-mutation-lock*)
                           (call-next-method)))))
