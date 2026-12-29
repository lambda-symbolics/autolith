(in-package #:autolith)

;;;; -- Skill Instructions --

(defclass skill-load-tool (tool)
  ()
  (:documentation "Read the current instructions of a discovered skill."))

(-> skill-load-tool--name (json-object) string)
(defun skill-load-tool--name (arguments)
  "Return the exact skill name supplied in ARGUMENTS."
  (let ((name (tool-argument arguments "name" :required t)))
    (unless (and (stringp name) (plusp (length name)))
      (error 'tool-error
             :message "skill.load name must be a non-empty string."))
    name))

(defmethod tool-execute
    ((tool skill-load-tool) (context tool-context) (arguments hash-table))
  "Return the instructions as a normal tool result in the conversation."
  (declare (ignore tool))
  (let* ((name     (skill-load-tool--name arguments))
         (catalog  (skill-catalog-for-configuration (tool-context-configuration context)))
         (metadata (skill-catalog-find catalog name)))
    (if metadata
        (handler-case
            (let ((body (skill--metadata-instructions metadata)))
              (tool-success body :limit (max 1 (length body))))
          (skill-read-error (condition)
            (tool-failure (princ-to-string condition) :code ':skill-read-error)))
        (tool-failure (format nil "No discovered skill has the exact case-sensitive name ~S." name)
                      :code ':unknown-skill))))

(-> skill-augment-tool-registry (tool-registry) tool-registry)
(defun skill-augment-tool-registry (registry)
  "Register skill.load and the skill resource schemes in REGISTRY."
  (unless (tool-registry-find registry "skill" "load")
    (tool-registry-describe-namespace
     registry "skill"
     "Read discovered Autolith skills.")
    (resource-registry-register (tool-registry-resource-registry registry)
                                (make-instance 'skill-resolver :scheme "skill"))
    (resource-registry-register (tool-registry-resource-registry registry)
                                (make-instance 'skill-source-resolver :scheme "skill-source"))
    (tool-registry-register
     registry
     (make-instance
      'skill-load-tool
      :namespace "skill"
      :name      "load"
      :description
      "Read a skill by exact catalog name. The result contains its complete current instructions."
      :parameters
      (tool-object-schema
       (json-object
        "name"
        (tool-string-property
         "The exact case-sensitive name from the request's Skills catalog."))
       '("name")))))
  registry)
