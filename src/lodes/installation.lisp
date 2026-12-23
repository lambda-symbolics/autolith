(in-package #:autolith)

;;;; -- Lode Definition Installation --

(defclass lode-installation ()
  ((source
    :initarg       :source
    :reader        lode-installation-source
    :type          registration-source
    :documentation "The registration source that owns the installed definitions.")
   (system
    :initarg       :system
    :reader        lode-installation-system
    :type          non-empty-string
    :documentation "The lode system name that activated this installation.")
   (tools
    :initarg       :tools
    :initform      nil
    :reader        lode-installation-tools
    :type          list
    :documentation "The installed tool definitions, in record order.")
   (skills
    :initarg       :skills
    :initform      nil
    :reader        lode-installation-skills
    :type          list
    :documentation "The installed skill definitions, in record order."))
  (:documentation "The definitions that one active lode installed."))

(defclass lode-tool (tool)
  ((handler
    :initarg       :handler
    :reader        lode-tool-handler
    :type          function
    :documentation "The function the lode's defcommand defined.")
   (usage
    :initarg       :usage
    :reader        lode-tool-usage
    :type          string
    :documentation "The usage text the lode declared."))
  (:documentation "A model-visible tool that one lode contributed."))

(defclass lode-installed-skill ()
  ((name
    :initarg       :name
    :reader        lode-installed-skill-name
    :type          non-empty-string
    :documentation "The exact skill name the lode declared.")
   (description
    :initarg       :description
    :reader        lode-installed-skill-description
    :type          string
    :documentation "The model-visible description of the skill.")
   (instructions
    :initarg       :instructions
    :reader        lode-installed-skill-instructions
    :type          string
    :documentation "The instruction text of the skill.")
   (form
    :initarg       :form
    :reader        lode-installed-skill-form
    :type          list
    :documentation "The native :autolith-skill form the lode declared.")
   (pathname
    :initarg       :pathname
    :reader        lode-installed-skill-pathname
    :type          pathname
    :documentation "The lode source file that declares the skill.")
   (source
    :initarg       :source
    :reader        lode-installed-skill-source
    :type          registration-source
    :documentation "The registration source that owns the skill.")
   (system
    :initarg       :system
    :reader        lode-installed-skill-system
    :type          non-empty-string
    :documentation "The lode system name that installed the skill."))
  (:documentation "One skill that an active lode installed."))

(defvar *lode-installations* (make-hash-table :test #'eq)
  "The installed lode definitions, keyed by registration source.")

(defvar *lode-skill-registry* (make-hash-table :test #'equal)
  "The installed lode skills, keyed by exact skill name.")


;;;; -- Tool Bridging --

(-> lode--tool-parameter-property (keyword string) json-object)
(defun lode--tool-parameter-property (type description)
  "Return the JSON schema of one declared tool parameter."
  (ecase type
    (:string
     (tool-string-property description))
    (:integer
     (tool-integer-property description))
    (:boolean
     (tool-boolean-property description))))

(-> lode--tool-parameters (autolith-asdf:tool-definition) json-object)
(defun lode--tool-parameters (definition)
  "Return the JSON schema of DEFINITION's declared parameters."
  (let ((properties (json-object))
        (required   nil))
    (dolist (parameter (autolith-asdf:tool-definition-parameters definition))
      (destructuring-bind (name type description required-p) parameter
        (setf (gethash name properties)
              (lode--tool-parameter-property type description))
        (when required-p
          (push name required))))
    (tool-object-schema properties (nreverse required))))

(-> lode--tool-from-definition (autolith-asdf:tool-definition string) lode-tool)
(defun lode--tool-from-definition (definition system)
  "Return the model-visible tool that DEFINITION describes."
  (make-instance 'lode-tool
                 :namespace   system
                 :name        (autolith-asdf:definition-name definition)
                 :description (autolith-asdf:definition-description definition)
                 :parameters  (lode--tool-parameters definition)
                 :handler     (autolith-asdf:tool-handler definition)
                 :usage       (autolith-asdf:tool-usage definition)))

(defmethod tool-execute ((tool lode-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Run the handler that the lode's defcommand defined."
  (declare (ignore context))
  (tool-success (funcall (lode-tool-handler tool) arguments)))


;;;; -- Installation --

(-> lode-registration-source (string) registration-source)
(defun lode-registration-source (system)
  "Return the interned registration source that owns SYSTEM's contributions."
  (plugin-registration-source (format nil "lode:~A" (string-downcase system))))

(-> lode--remove-installed-skills (lode-installation) null)
(defun lode--remove-installed-skills (installation)
  "Remove the skill rows INSTALLATION contributed."
  (dolist (definition (lode-installation-skills installation))
    (remhash (autolith-asdf:definition-name definition) *lode-skill-registry*))
  nil)

(-> lode-install-definitions
    (registration-source list &key (:registry (option tool-registry)) (:system non-empty-string))
    lode-installation)
(defun lode-install-definitions (source definitions &key registry system)
  "Install DEFINITIONS under SOURCE in live tool registries and the skill registry.

Use LODE-APPLY-INSTALLATIONS to install the recorded tools in a future registry."
  (let ((tools      (remove-if-not
                     (lambda (definition)
                       (typep definition 'autolith-asdf:tool-definition))
                     definitions))
        (skills     (remove-if-not
                     (lambda (definition)
                       (typep definition 'autolith-asdf:skill-definition))
                     definitions))
        (previous   (gethash source *lode-installations*))
        (registries (adjoin registry (tool-registry--live-list) :test #'eq)))
    (when previous
      (lode--remove-installed-skills previous))
    (dolist (target registries)
      (when target
        (when previous
          (tool-registry-delete-if
           target
           (lambda (tool)
             (and (typep tool 'lode-tool) (eq source (tool-registry-source target tool))))))
        (let ((*tool-registry-installing-source* source))
          (dolist (definition tools)
            (tool-registry-register target
                                    (lode--tool-from-definition definition system)
                                    :source source)))))
    (dolist (definition skills)
      (setf (gethash (autolith-asdf:definition-name definition) *lode-skill-registry*)
            (make-instance 'lode-installed-skill
                           :name         (autolith-asdf:definition-name definition)
                           :description  (autolith-asdf:definition-description definition)
                           :instructions (autolith-asdf:skill-instructions definition)
                           :form         (autolith-asdf:skill-definition-form definition)
                           :pathname     (autolith-asdf:skill-definition-source-pathname definition)
                           :source       source
                           :system       system)))
    (let ((installation (make-instance 'lode-installation
                                       :source source
                                       :system system
                                       :tools  tools
                                       :skills skills)))
      (setf (gethash source *lode-installations*) installation)
      installation)))

(-> lode-apply-installations (tool-registry &optional (option configuration)) tool-registry)
(defun lode-apply-installations (registry &optional configuration)
  "Install the active lode definitions in a newly created REGISTRY."
  (tool-registry--track
   registry configuration
   (lambda ()
     (maphash (lambda (source installation)
                (dolist (definition (lode-installation-tools installation))
                  (tool-registry-register
                   registry
                   (lode--tool-from-definition definition (lode-installation-system installation))
                   :source source)))
              *lode-installations*))))

(-> lode-uninstall-definitions
    (registration-source &key (:registry (option tool-registry)))
    list)
(defun lode-uninstall-definitions (source &key registry)
  "Unpublish SOURCE and return the actions that drain its detached registrations."
  (with-extension-registry-transaction
    (let ((installation (gethash source *lode-installations*)))
      (when installation
        (lode--remove-installed-skills installation)
        (remhash source *lode-installations*)))
    (dolist (lifecycle *extension-registry-lifecycles*)
      (registry-remove-source lifecycle source))
    (nconc (tool-registry--detach-source source registry)
           (world-ready--detach-source source))))

(-> lode-installation-for (registration-source) (option lode-installation))
(defun lode-installation-for (source)
  "Return the installation that SOURCE owns, or NIL."
  (values (gethash (registration-source-coerce source) *lode-installations*)))


;;;; -- Queries --

(-> lode-find-installed-skill (string) (option lode-installed-skill))
(defun lode-find-installed-skill (name)
  "Return the skill named NAME that an active lode installed, or NIL."
  (values (gethash name *lode-skill-registry*)))

(-> lode-installed-skills () list)
(defun lode-installed-skills ()
  "Return the installed lode skills in lexical name order."
  (sort (loop for skill being the hash-values of *lode-skill-registry*
              collect skill)
        #'string<
        :key #'lode-installed-skill-name))


;;;; -- Skill Publication --

(defclass lode-skill-metadata (skill-metadata)
  ((skill
    :initarg       :skill
    :reader        lode-skill-metadata-skill
    :type          lode-installed-skill
    :documentation "The installed lode skill this metadata describes."))
  (:documentation "Catalog metadata for one skill that an active lode installed."))

(-> lode-skill--description (string) string)
(defun lode-skill--description (description)
  "Return DESCRIPTION with whitespace runs collapsed for catalog display."
  (let ((collapsed
          (string-trim
           '(#\Space #\Tab #\Newline #\Return #\Page)
           (with-output-to-string (stream)
             (let ((pending-p nil))
               (loop for character across description
                     do (if (find character '(#\Space #\Tab #\Newline #\Return #\Page))
                            (setf pending-p t)
                            (progn
                              (when pending-p
                                (write-char #\Space stream))
                              (write-char character stream)
                              (setf pending-p nil)))))))))
    (if (<= (length collapsed) cl-skills:*skill-description-character-limit*)
        collapsed
        (subseq collapsed 0 cl-skills:*skill-description-character-limit*))))

(-> lode-skill--metadata (lode-installed-skill) lode-skill-metadata)
(defun lode-skill--metadata (skill)
  "Return the catalog metadata of one installed lode SKILL."
  (let* ((pathname (lode-installed-skill-pathname skill))
         (root     (uiop:pathname-directory-pathname pathname)))
    (make-instance 'lode-skill-metadata
                   :name               (lode-installed-skill-name skill)
                   :description        (lode-skill--description
                                        (lode-installed-skill-description skill))
                   :pathname           pathname
                   :canonical-pathname (platform-truename *platform* pathname)
                   :root               root
                   :confinement-roots  (list root)
                   :root-index         0
                   :source-format      ':native
                   :cache-root         nil
                   :skill              skill)))

(defmethod skill--lode-catalog ((catalog skill-catalog))
  "Return CATALOG extended with the skills that active lodes installed."
  (let* ((discovered (skill-catalog-skills catalog))
         (names      (mapcar #'skill-metadata-name discovered))
         (installed  (remove-if
                      (lambda (skill)
                        (member (lode-installed-skill-name skill)
                                names
                                :test #'string=))
                      (lode-installed-skills))))
    (if (null installed)
        catalog
        (make-instance 'cl-skills:skill-catalog
                       :skills      (append discovered
                                            (mapcar #'lode-skill--metadata installed))
                       :diagnostics (cl-skills:skill-catalog-diagnostics catalog)))))

(defmethod skill--metadata-instructions ((metadata lode-skill-metadata))
  "Return the instruction body that the lode installed."
  (lode-installed-skill-instructions (lode-skill-metadata-skill metadata)))


;;;; -- Help --

(-> lode-help--summary (string) string)
(defun lode-help--summary (description)
  "Return the first line of DESCRIPTION, cut to 120 characters."
  (let* ((end  (or (position #\Newline description) (length description)))
         (line (string-trim '(#\Space #\Tab #\Return) (subseq description 0 end))))
    (if (<= (length line) 120)
        line
        (concatenate 'string (subseq line 0 117) "..."))))

(-> lode-info-document (lode-installation) string)
(defun lode-info-document (installation)
  "Return the commands and skills that INSTALLATION provides."
  (let ((system (lode-installation-system installation))
        (tools  (lode-installation-tools installation))
        (skills (lode-installation-skills installation)))
    (with-output-to-string (stream)
      (format stream "# ~A~%~%" system)
      (format stream "Commands:~%")
      (if tools
          (dolist (definition tools)
            (format stream "- `~A.~A` · ~A~%"
                    system
                    (autolith-asdf:definition-name definition)
                    (lode-help--summary
                     (autolith-asdf:definition-description definition))))
          (format stream "- None.~%"))
      (format stream "~%Skills:~%")
      (if skills
          (dolist (definition skills)
            (format stream "- `~A` · ~A~%"
                    (autolith-asdf:definition-name definition)
                    (lode-help--summary
                     (autolith-asdf:definition-description definition))))
          (format stream "- None.~%")))))

(-> application-help-lodes-document () string)
(defun application-help-lodes-document ()
  "Return the help page that explains the lode feature and its commands."
  (let ((systems (sort (loop for installation being the hash-values of *lode-installations*
                             collect (lode-installation-system installation))
                       #'string<)))
    (format nil "# Lodes

A lode is a package of commands and skills that loads into the running image.

- `(lodes)` lists the declared lodes and their load state.
- `(lode.status :system \"name\")` shows one lode's declaration and load state.
- `(lode.info :system \"name\")` lists the commands and skills of one active lode.
- `(help \"name\")` shows the commands of the `name` tool namespace.
- `(skills)` lists the installed skills.

Active lodes: ~A."
            (if systems
                (format nil "~{~A~^, ~}" systems)
                "none"))))
