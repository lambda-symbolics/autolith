(in-package #:autolith)

;;;; -- Lode Operations --

(define-condition lode-operation-error (autolith-error)
  ((code
    :initarg       :code
    :initform      nil
    :reader        lode-operation-error-code
    :type          (option keyword)
    :documentation "The machine-readable failure discriminator, when one exists."))
  (:documentation "A lode operation failed with a message and an optional code."))

(defclass lode-operation-parameter ()
  ((name
    :initarg       :name
    :reader        lode-operation-parameter-name
    :type          non-empty-string
    :documentation "The JSON property name of the parameter.")
   (description
    :initarg       :description
    :reader        lode-operation-parameter-description
    :type          string
    :documentation "The model-visible description of the parameter.")
   (required-p
    :initarg       :required-p
    :initform      nil
    :reader        lode-operation-parameter-required-p
    :type          boolean
    :documentation "Whether a tool call must supply the parameter."))
  (:documentation "One named argument of a lode operation."))

(defclass lode-operation ()
  ((name
    :initarg       :name
    :reader        lode-operation-name
    :type          non-empty-string
    :documentation "The tool name inside the lode namespace.")
   (group
    :initarg       :group
    :reader        lode-operation-group
    :type          (member :base :change)
    :documentation "The registration group that owns the operation.")
   (read-only-p
    :initarg       :read-only-p
    :initform      nil
    :reader        lode-operation-read-only-p
    :type          boolean
    :documentation "Whether the operation only inspects lode state.")
   (tool-description
    :initarg       :tool-description
    :reader        lode-operation-tool-description
    :type          non-empty-string
    :documentation "The model-visible description of the tool.")
   (parameters
    :initarg       :parameters
    :initform      nil
    :reader        lode-operation-parameters
    :type          list
    :documentation "The declared parameters, in schema order.")
   (handler
    :initarg       :handler
    :reader        lode-operation-handler
    :type          function
    :documentation "The function that runs the operation with a context and a plist of arguments."))
  (:documentation "One declared lode operation served by a tool and optionally a command."))

(defclass lode-operation-context ()
  ((configuration
    :initarg       :configuration
    :initform      nil
    :reader        lode-operation-context-configuration
    :type          (option configuration)
    :documentation "The configuration the operation may read or change.")
   (application
    :initarg       :application
    :initform      nil
    :reader        lode-operation-context-application
    :documentation "The channel application that owns the guest, if available.")
   (registry
    :initarg       :registry
    :initform      nil
    :reader        lode-operation-context-registry
    :type          (option tool-registry)
    :documentation "The tool registry the operation may change."))
  (:documentation "The application state that one lode operation may use."))

(defparameter *lode-operations* '()
  "The declared lode operations in declaration order.")

(-> lode-operation-register (lode-operation) lode-operation)
(defun lode-operation-register (operation)
  "Replace any earlier declaration of OPERATION's name and return OPERATION."
  (let ((position (position (lode-operation-name operation)
                            *lode-operations*
                            :key  #'lode-operation-name
                            :test #'string=)))
    (if position
        (setf (nth position *lode-operations*) operation)
        (setf *lode-operations* (append *lode-operations* (list operation)))))
  operation)

(-> lode-operation-find (string) (option lode-operation))
(defun lode-operation-find (name)
  "Return the declared operation named NAME, or NIL."
  (find (string-downcase name)
        *lode-operations*
        :key  #'lode-operation-name
        :test #'string=))

(-> lode-operation--parameters (list) list)
(defun lode-operation--parameters (specifications)
  "Return parameter objects for SPECIFICATIONS of (NAME DESCRIPTION REQUIRED-P)."
  (loop for (name description required-p) in specifications
        collect (make-instance 'lode-operation-parameter
                               :name        name
                               :description description
                               :required-p  (and required-p t))))

(-> lode-operation-tool-name (lode-operation) string)
(defun lode-operation-tool-name (operation)
  "Return the canonical dotted tool name of OPERATION."
  (format nil "lode.~A" (lode-operation-name operation)))

(-> lode-operation-tool-parameters (lode-operation) json-object)
(defun lode-operation-tool-parameters (operation)
  "Return the JSON Schema of OPERATION's declared parameters."
  (let ((properties (json-object))
        (required   nil))
    (dolist (parameter (lode-operation-parameters operation))
      (setf (gethash (lode-operation-parameter-name parameter) properties)
            (tool-string-property
             (lode-operation-parameter-description parameter)))
      (when (lode-operation-parameter-required-p parameter)
        (push (lode-operation-parameter-name parameter) required)))
    (tool-object-schema properties (nreverse required))))

(-> lode-operation-fail (string &key (:code (option keyword))) nil)
(defun lode-operation-fail (message &key code)
  "Signal LODE-OPERATION-ERROR with MESSAGE and CODE."
  (error 'lode-operation-error :message message :code code))

(defmacro define-lode-operation
    (name (&key group read-only-p tool-description parameters) &body body)
  "Declare one lode operation named NAME.

GROUP is :BASE or :CHANGE and selects the registration function that owns the
tool. READ-ONLY-P keeps a read-only operation out of the mutating-call storm
guard. TOOL-DESCRIPTION describes the model tool. PARAMETERS is a list of
(NAME DESCRIPTION REQUIRED-P).

The BODY is the operation handler. It runs with CONTEXT bound to a
LODE-OPERATION-CONTEXT and ARGUMENTS bound to a plist of keyword arguments. It
returns the result text and signals LODE-OPERATION-ERROR on failure."
  (let ((operation-name (string-downcase (symbol-name name))))
    `(eval-when (:load-toplevel :execute)
       (lode-operation-register
        (make-instance 'lode-operation
                       :name             ,operation-name
                       :group            ',group
                       :read-only-p      ,(and read-only-p t)
                       :tool-description ,tool-description
                       :parameters       (lode-operation--parameters ',parameters)
                       :handler          (lambda (context arguments)
                                           ,@body))))))
