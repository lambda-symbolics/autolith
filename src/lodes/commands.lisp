(in-package #:autolith)

;;;; -- Lode Command Declarations --

(defclass lode-command-declaration ()
  ((operation-name
    :initarg       :operation-name
    :reader        lode-command-declaration-operation-name
    :type          non-empty-string
    :documentation "The lode operation whose tool the command serves.")
   (name
    :initarg       :name
    :reader        lode-command-declaration-name
    :type          non-empty-string
    :documentation "The prompt command name.")
   (definition-name
    :initarg       :definition-name
    :reader        lode-command-declaration-definition-name
    :type          symbol
    :documentation "The symbol that names the command registration.")
   (argument
    :initarg       :argument
    :initform      nil
    :reader        lode-command-declaration-argument
    :type          (option string)
    :documentation "The displayed argument hint, or NIL when the command takes none.")
   (description
    :initarg       :description
    :reader        lode-command-declaration-description
    :type          non-empty-string
    :documentation "The concise command description.")
   (tip
    :initarg       :tip
    :reader        lode-command-declaration-tip
    :type          non-empty-string
    :documentation "The detailed command guidance.")
   (help-topic
    :initarg       :help-topic
    :initform      ':runtime
    :reader        lode-command-declaration-help-topic
    :type          keyword
    :documentation "The help section of the command.")
   (help-order
    :initarg       :help-order
    :initform      nil
    :reader        lode-command-declaration-help-order
    :type          (option integer)
    :documentation "The command's rank within its help section.")
   (busy-behavior
    :initarg       :busy-behavior
    :reader        lode-command-declaration-busy-behavior
    :type          keyword
    :documentation "The command's policy while application work is active.")
   (terminal-behavior
    :initarg       :terminal-behavior
    :reader        lode-command-declaration-terminal-behavior
    :type          keyword
    :documentation "The command's policy for terminal reader ownership.")
   (presentation
    :initarg       :presentation
    :initform      ':markdown
    :reader        lode-command-declaration-presentation
    :type          (member :markdown :text)
    :documentation "How the command presents the operation result."))
  (:documentation "The prompt command that one lode operation provides."))

(defparameter *lode-command-declarations* '()
  "The prompt command declarations of the lode operations, in declaration order.")

(-> lode-command-declaration-register
    (lode-command-declaration)
    lode-command-declaration)
(defun lode-command-declaration-register (declaration)
  "Replace any earlier declaration of DECLARATION's operation and return it."
  (let ((position (position (lode-command-declaration-operation-name declaration)
                            *lode-command-declarations*
                            :key  #'lode-command-declaration-operation-name
                            :test #'string=)))
    (if position
        (setf (nth position *lode-command-declarations*) declaration)
        (setf *lode-command-declarations*
              (append *lode-command-declarations* (list declaration)))))
  declaration)

(-> lode-command-declare
    (&key (:operation string) (:name string) (:definition-name symbol)
          (:argument (option string)) (:description string) (:tip string)
          (:help-topic keyword) (:help-order (option integer))
          (:busy-behavior keyword) (:terminal-behavior keyword)
          (:presentation (member :markdown :text)))
    lode-command-declaration)
(defun lode-command-declare
    (&key operation name definition-name argument description tip
          (help-topic ':runtime) help-order busy-behavior terminal-behavior
          (presentation ':markdown))
  "Declare the prompt command of OPERATION and return its declaration.

OPERATION is stored downcased, so declarations and lookups agree on one name."
  (lode-command-declaration-register
   (make-instance 'lode-command-declaration
                  :operation-name    (string-downcase operation)
                  :name              name
                  :definition-name   definition-name
                  :argument          argument
                  :description       description
                  :tip               tip
                  :help-topic        help-topic
                  :help-order        help-order
                  :busy-behavior     busy-behavior
                  :terminal-behavior terminal-behavior
                  :presentation      presentation)))

(-> lode-command-for-operation (string) (option lode-command-declaration))
(defun lode-command-for-operation (operation-name)
  "Return the command declaration of OPERATION-NAME, or NIL."
  (find (string-downcase operation-name)
        *lode-command-declarations*
        :key  #'lode-command-declaration-operation-name
        :test #'string=))


;;;; -- Lode Command Entries --

(lode-command-declare
 :operation         "list"
 :name              "lodes"
 :definition-name   'application--builtin-lodes-command
 :argument          nil
 :description       "show declared lodes and their activation and local ASDF load states"
 :tip               "Use `(lodes)` to inspect the trust tier, declared permissions, activation and local ASDF load state of each lode."
 :help-order        5
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':text)

(lode-command-declare
 :operation         "info"
 :name              "lode.info"
 :definition-name   'application--builtin-lode-info-command
 :argument          "[:SYSTEM NAME]"
 :description       "show the commands and skills of one active lode"
 :tip               "Use `(lode.info :system \"name\")` to inspect the trust tier, permissions, commands and skills of one active lode."
 :help-order        6
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':markdown)

(lode-command-declare
 :operation         "reload"
 :name              "lode.reload"
 :definition-name   'application--builtin-lode-reload-command
 :argument          "[:SYSTEM NAME]"
 :description       "reload one active lode and apply its change set"
 :tip               "Use `(lode.reload :system \"name\")` to reload one active lode."
 :help-order        7
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':markdown)

(lode-command-declare
 :operation         "define"
 :name              "lode.define"
 :definition-name   'application--builtin-lode-define-command
 :argument          "[:SYSTEM NAME] [:PACKAGE NAME] [:FORM FORM]"
 :description       "apply one change to an active lode"
 :tip               "Use `(lode.define :system \"name\" :package \"package\" :form \"(defun ...)\")`."
 :help-order        8
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':markdown)

(lode-command-declare
 :operation         "diff"
 :name              "lode.diff"
 :definition-name   'application--builtin-lode-diff-command
 :argument          "[:SYSTEM NAME]"
 :description       "show the selected change set and the pending changes of one lode"
 :tip               "Use `(lode.diff :system \"name\")` to list the changes of one lode."
 :help-order        9
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':markdown)

(lode-command-declare
 :operation         "discard"
 :name              "lode.discard"
 :definition-name   'application--builtin-lode-discard-command
 :argument          "[:SYSTEM NAME]"
 :description       "discard the newest pending change of one lode"
 :tip               "Use `(lode.discard :system \"name\")` to discard the newest pending change."
 :help-order        10
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':markdown)

(lode-command-declare
 :operation         "commit"
 :name              "lode.commit"
 :definition-name   'application--builtin-lode-commit-command
 :argument          "[:SYSTEM NAME] [:TITLE TITLE]"
 :description       "commit the pending changes of one lode"
 :tip               "Use `(lode.commit :system \"name\" :title \"change\")` to commit the pending changes."
 :help-order        11
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':markdown)

(lode-command-declare
 :operation         "rollback"
 :name              "lode.rollback"
 :definition-name   'application--builtin-lode-rollback-command
 :argument          "[:SYSTEM NAME]"
 :description       "select the parent change set of one lode"
 :tip               "Use `(lode.rollback :system \"name\")` to select the parent change set."
 :help-order        12
 :busy-behavior     ':inspect
 :terminal-behavior ':shared
 :presentation      ':markdown)


;;;; -- Lode Command Registration --

(defmethod tool-user-callable-p ((tool lode-operation-tool))
  "Hide a tool whose operation also has a prompt command."
  (null (lode-command-for-operation
         (lode-operation-name (lode-operation-tool-operation tool)))))

(-> lode-command--context (t) lode-operation-context)
(defun lode-command--context (application)
  "Return the operation context of APPLICATION, or an empty one for NIL."
  (make-instance
   'lode-operation-context
   :application application
   :configuration
   (and application
        (slot-boundp application 'configuration)
        (application-configuration application))
   :registry
   (and application
        (slot-boundp application 'tool-registry)
        (application-tool-registry application))))

(-> lode-command--present (t lode-command-declaration string) keyword)
(defun lode-command--present (application declaration content)
  "Present CONTENT for DECLARATION and return the command's continuation value."
  (application-present-document
   application
   (if (eq (lode-command-declaration-presentation declaration) ':markdown)
       (document (list (document-markdown content)))
       (document-line content)))
  ':continue)

(-> lode-command--handler (lode-operation lode-command-declaration) function)
(defun lode-command--handler (operation declaration)
  "Return the application command handler that runs OPERATION for DECLARATION."
  (lambda (application &rest arguments)
    (handler-case
        (lode-command--present
         application
         declaration
         (funcall (lode-operation-handler operation)
                  (lode-command--context application)
                  arguments))
      (lode-operation-error (condition)
        (application-present-document
         application
         (document-line (autolith-error-message condition) :level ':error))
        ':continue))))

(-> lode-register-commands () list)
(defun lode-register-commands ()
  "Register the prompt command of every declared lode operation."
  (loop for declaration in *lode-command-declarations*
        for operation-name = (lode-command-declaration-operation-name declaration)
        for operation = (lode-operation-find operation-name)
        do (unless operation
             (error 'configuration-error
                    :message
                    (format nil "No lode operation is named ~S." operation-name)))
        collect
        (register-application-command
         (application-command-create
          :definition-name   (lode-command-declaration-definition-name declaration)
          :name              (lode-command-declaration-name declaration)
          :argument          (lode-command-declaration-argument declaration)
          :description       (lode-command-declaration-description declaration)
          :tip               (lode-command-declaration-tip declaration)
          :busy-behavior     (lode-command-declaration-busy-behavior declaration)
          :terminal-behavior (lode-command-declaration-terminal-behavior declaration)
          :help-topic        (lode-command-declaration-help-topic declaration)
          :help-order        (lode-command-declaration-help-order declaration)
          :lambda-list       '(&rest arguments)
          :handler           (lode-command--handler operation declaration)))))

(eval-when (:load-toplevel :execute)
  (lode-register-commands))
