(in-package #:autolith)

;;;; -- Lode Tool Classes --

(defclass lode-list-tool (tool)
  ()
  (:documentation "A read-only tool for listing lode declarations and their load state."))

(defclass lode-status-tool (tool)
  ()
  (:documentation "A read-only tool for inspecting one declared lode system."))

(defmethod tool-storm-guard-exempt-p ((tool lode-list-tool))
  "Exempt lode declaration listing from the mutating-call storm guard."
  (declare (ignore tool))
  t)

(defmethod tool-storm-guard-exempt-p ((tool lode-status-tool))
  "Exempt lode status inspection from the mutating-call storm guard."
  (declare (ignore tool))
  t)


;;;; -- Tool Executions --

(defmethod tool-execute ((tool lode-list-tool)
                         (context tool-context)
                         (arguments hash-table))
  "List every lode declaration with its registered ASDF load state."
  (declare (ignore tool context arguments))
  (tool-success (lode-status-text (lode-status-entries))))

(defmethod tool-execute ((tool lode-status-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Report one declared lode system without discovering an ASDF system."
  (declare (ignore tool context))
  (let ((system (tool-argument arguments "system" :required t)))
    (unless (non-empty-string-p system)
      (error 'tool-error
             :message   "lode.status requires a nonempty system name."
             :tool-name "lode.status"))
    (let ((entries (lode-status-entries :system system)))
      (unless entries
        (error 'tool-error
               :message   (format nil "No lode declaration names the system ~S." system)
               :tool-name "lode.status"
               :code      ':unknown-lode))
      (tool-success (lode-status-text entries)))))


;;;; -- Tool Registration --

(-> lode-register-tools (tool-registry) tool-registry)
(defun lode-register-tools (registry)
  "Register the read-only lode tools in REGISTRY."
  (tool-registry-register
   registry
   (make-instance
    'lode-list-tool
    :namespace  "lode"
    :name       "list"
    :description
    "List every lode declaration with its source, declaration file, configuration hook, and registered ASDF load state."
    :parameters (tool-object-schema (json-object) nil)))
  (tool-registry-register
   registry
   (make-instance
    'lode-status-tool
    :namespace "lode"
    :name      "status"
    :description
    "Report one declared lode system with its source and registered ASDF load state. An undeclared system is rejected."
    :parameters
    (tool-object-schema
     (json-object "system"
                  (tool-string-property
                   "The ASDF system name declared by a lode declaration."))
     '("system"))))
  registry)
