(in-package #:autolith)

;;;; -- Optional Structural Workspace Adapter --

(defparameter *structural-program* nil
  "Explicit ast-grep executable pathname, or NIL to leave the optional backend disabled.")

(defparameter *structural-maximum-bytes* (* 1024 1024)
  "Maximum size, in UTF-8 bytes, of source text or a preview for one structural operation.")

(define-condition structural-workspace-error (tool-error)
  ((code :initarg :code :reader structural-workspace-error-code
         :documentation "Machine-readable adapter failure category."))
  (:documentation "An optional structural operation violates workspace adapter policy."))

(-> structural--fail (keyword string) null)
(defun structural--fail (code message)
  "Signal a typed adapter failure without source text or process output."
  (error 'structural-workspace-error :code code :message message))

(-> structural--check-revision (tool-context workspace-file-resource string) workspace-file-observation)
(defun structural--check-revision (context resource revision)
  "Return the current observation of RESOURCE. Signal an error if it differs from REVISION."
  (workspace-file--call-with-authorized-access
   resource context ':read
   :function (lambda () (cl-resources:resource-check-revision resource context revision))))

(-> structural--snapshot (tool-context string string)
    (values workspace-file-resource clasted:snapshot))
(defun structural--snapshot (context uri revision)
  "Return the workspace resource URI and the library snapshot of the file at REVISION."
  (unless (uiop:string-prefix-p "workspace:" uri)
    (structural--fail ':unsupported-resource "Structural queries require a workspace: file resource."))
  (let* ((resource    (resource-registry-resolve
                       (tool-registry-resource-registry (tool-context-registry context)) uri context))
         (observation (structural--check-revision context resource revision)))
    (unless (eq (workspace-file-observation-kind observation) ':file)
      (structural--fail ':unsupported-resource "Structural queries require an existing regular text file."))
    (values resource
            (clasted:make-snapshot :file (resource-uri resource) :revision revision
                                   :text          (resource-observation-content observation)
                                   :maximum-bytes *structural-maximum-bytes*))))

(-> structural--backend
    (tool-context string &key (:cancelled-p (option function))) clasted:ast-grep-backend)
(defun structural--backend (context program &key cancelled-p)
  "Resolve PROGRAM with path authorization and authorize every immutable-stdin invocation."
  (let ((path (workspace-tool-path context program :tool-name "structural")))
    (unless (uiop:file-exists-p path)
      (structural--fail ':unavailable "Configured ast-grep executable is unavailable."))
    (clasted:make-ast-grep-backend
     :program (uiop:native-namestring path)
     :maximum-matches 1000 :maximum-output-bytes (* 2 *structural-maximum-bytes*)
     :maximum-preview-bytes *structural-maximum-bytes* :timeout 30 :cancelled-p cancelled-p
     :pre-run
     (lambda (argv)
       (unless (eq (tool-context-authorize-command
                    context (format nil "~{~A~^ ~}" (mapcar #'uiop:escape-shell-token argv))
                    (config :working-directory (tool-context-configuration context)))
                   ':full-access)
         (structural--fail ':authorization "Structural backend execution requires full-access command approval."))))))

(-> structural--edit-rows (clasted:edit-plan) vector)
(defun structural--edit-rows (plan)
  "Return the edits of PLAN with character offsets in the original text."
  (map 'vector (lambda (edit)
                 (json-object "start" (clasted:edit-start edit) "end" (clasted:edit-end edit)
                              "replacement" (clasted:edit-replacement edit)))
       (clasted:plan-edits plan)))

(-> structural--present (clasted:edit-plan) json-object)
(defun structural--present (plan)
  "Return the complete text after the edits of PLAN and the list of the edits."
  (let ((snapshot (clasted:plan-snapshot plan)))
    (json-object
     "uri" (clasted:snapshot-file snapshot) "revision" (clasted:snapshot-revision snapshot)
     "snapshot" (clasted:snapshot-id snapshot) "preview" (clasted:plan-preview plan)
     "edits" (structural--edit-rows plan))))

(-> structural--publish
    (tool-context workspace-file-resource clasted:edit-plan &key (:cancelled-p (option function))) (integer 0))
(defun structural--publish (context resource plan &key cancelled-p)
  "Write the edits of PLAN to RESOURCE and return the number of written files.

Signal an error if CANCELLED-P returns true or if the file differs from the
revision of PLAN. A plan without edits writes nothing."
  (when (and cancelled-p (funcall cancelled-p))
    (structural--fail ':cancelled "The rewrite was cancelled."))
  (let ((revision (clasted:snapshot-revision (clasted:plan-snapshot plan))))
    (cond
      ((clasted:plan-empty-p plan)
       (structural--check-revision context resource revision)
       0)
      (t
       (length (workspace-change-set-apply
                context
                (list (cl-resources:make-resource-change
                       resource
                       :base-revision revision
                       :operations    (list (make-instance 'workspace-content-operation
                                                           :content (clasted:plan-preview plan)))))))))))
