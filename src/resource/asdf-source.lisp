(in-package #:autolith)

;;;; -- Loaded Dependency Sources --

(defclass asdf-source-resolver (resource-resolver)
  ()
  (:documentation "Resolve declared Lisp files of loaded Autolith dependencies."))

(defclass asdf-source-resource (read-only-resource text-resource)
  ((pathname
    :initarg       :pathname
    :reader        asdf-source-pathname
    :type          pathname
    :documentation "The path declared by the loaded component.")
   (root
    :initarg       :root
    :reader        asdf-source-root
    :type          pathname
    :documentation "The source directory of the system family."))
  (:documentation "A read-only view of one enabled ASDF source component."))

(defmethod resource-resolver-read-documentation ((resolver asdf-source-resolver))
  "Describe the read-only dependency URI."
  (declare (ignore resolver))
  "Read loaded dependency sources at asdf:SYSTEM/PATH, for example asdf:cl-llm-provider-api/src/request.lisp.")

(defmethod resource-resolver-resolve ((resolver asdf-source-resolver) identifier context)
  "Match the decoded identifier against declared paths without parsing it as a native path."
  (declare (ignore resolver context))
  (let* ((name  (workspace-file--decode-identifier "asdf" identifier))
         (slash (position #\/ name))
         (uri   (format nil "asdf:~A" (workspace-file--encode-identifier name))))
    (or (and slash (find uri (asdf-source-files (subseq name 0 slash)) :key #'resource-uri :test #'string=))
        (error 'tool-error :message (format nil "No loaded dependency declares ~A." uri) :code ':not-found))))

(defmethod resource-observe ((resource asdf-source-resource) (context tool-context))
  "Read a regular source file under the same authorization as a workspace file."
  (let* ((declared (asdf-source-pathname resource))
         (root     (asdf-source-root resource))
         (path     (tool-path-blacklist-check declared)))
    (unless (equal (uiop:subpathp declared root) (uiop:subpathp path (tool-path-blacklist-check root)))
      (error 'resource-access-denied :uri (resource-uri resource)))
    (let* ((authorized                      (workspace-tool-path context (uiop:native-namestring path) :tool-name "resource.read"))
           (*workspace-tool-readable-roots* (list path)))
      (unless (and (equal path authorized) (eq (workspace-file--path-kind path) ':file))
        (error 'tool-error :message (format nil "Source file unavailable: ~A." (resource-uri resource))
                           :code    ':not-found))
      (workspace-file--make-observation
       (make-instance 'workspace-file-resource :uri (resource-uri resource) :pathname path)
       ':file (workspace-file--read-content path :context context)))))

(-> asdf-source-files (string) list)
(defun asdf-source-files (primary)
  "Return the Lisp resources of a direct dependency in URI order.
Include loaded secondary systems without discovering or loading system definitions."
  (let* ((dependencies (surgeon:asdf-direct-dependency-names (asdf:registered-system "autolith")))
         (systems      (when (find primary dependencies :key #'asdf:primary-system-name :test #'string=)
                         (loop for name in (asdf:already-loaded-systems)
                               when (string= primary (asdf:primary-system-name name))
                                 collect (asdf:registered-system name))))
         (root         (and systems (asdf:system-source-directory (first systems))))
         (files        nil))
    (when root
      (dolist (system systems)
        (dolist (path (asdf-source-declared-pathnames system))
          (let ((relative (uiop:subpathp path root)))
            (when (and relative (not (intersection (pathname-directory relative) '(:up :back))))
              (let ((name (format nil "~A/~A" primary (uiop:unix-namestring relative))))
                (push (make-instance 'asdf-source-resource
                                     :uri      (format nil "asdf:~A" (workspace-file--encode-identifier name))
                                     :pathname path
                                     :root     root)
                      files)))))))
    (unless files
      (error 'tool-error :message (format nil "No loaded dependency sources for asdf:~A." primary)
                         :code    ':not-found))
    (sort (remove-duplicates files :key #'resource-uri :test #'string=) #'string< :key #'resource-uri)))

(-> asdf-source-declared-pathnames (asdf:component) list)
(defun asdf-source-declared-pathnames (component)
  "Return the paths of enabled Lisp components, including missing files."
  (let ((feature (asdf/component:component-if-feature component)))
    (cond
      ((and feature (not (uiop:featurep feature)))
       nil)
      ((typep component 'asdf:cl-source-file)
       (list (asdf:component-pathname component)))
      ((typep component 'asdf:module)
       (mapcan #'asdf-source-declared-pathnames (asdf:component-children component))))))
