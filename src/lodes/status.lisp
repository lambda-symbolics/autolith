(in-package #:autolith)

;;;; -- Lode Status --

(defparameter *lode-status-character-limit* 16000
  "The maximum number of characters in the shared lode status rendering.")

(defclass lode-status-entry ()
  ((system
    :initarg       :system
    :reader        lode-status-entry-system
    :type          non-empty-string
    :documentation "The declared ASDF system name.")
   (source
    :initarg       :source
    :reader        lode-status-entry-source
    :type          list
    :documentation "The detached generic source specification.")
   (trust
    :initarg       :trust
    :reader        lode-status-entry-trust
    :type          (member :guest :host)
    :documentation "The declared trust tier.")
   (permissions
    :initarg       :permissions
    :reader        lode-status-entry-permissions
    :type          list
    :documentation "The declared sandbox capabilities.")
   (declaration-pathname
    :initarg       :declaration-pathname
    :reader        lode-status-entry-declaration-pathname
    :type          (option pathname)
    :documentation "The executable initialization file that declared this lode.")
   (configuration-p
    :initarg       :configuration-p
    :reader        lode-status-entry-configuration-p
    :type          boolean
    :documentation "Whether the declaration carries a configuration hook.")
   (active-p
    :initarg       :active-p
    :reader        lode-status-entry-active-p
    :type          boolean
    :documentation "Whether this system has an installation visible in the calling registry.")
   (load-state
    :initarg       :load-state
    :reader        lode-status-entry-load-state
    :type          (member :unregistered :registered :loaded)
    :documentation "The registered ASDF load state of the declared system.")
   (version
    :initarg       :version
    :initform      nil
    :reader        lode-status-entry-version
    :type          (option string)
    :documentation "The version of an already registered system, when it supplies one."))
  (:documentation "One declaration with its activation state and local ASDF load state."))

(-> lode--registered-load-state (string) (member :unregistered :registered :loaded))
(defun lode--registered-load-state (system-name)
  "Return the registered ASDF load state of SYSTEM-NAME.

Only systems already registered in the current ASDF session are inspected.
The search does not discover or read an ASD file."
  (let ((system (asdf:registered-system system-name)))
    (cond
      ((null system)
       ':unregistered)
      ((asdf:component-loaded-p system)
       ':loaded)
      (t
       ':registered))))

(-> lode-status-entries (&key (:system (option string)) (:registry (option tool-registry))) list)
(defun lode-status-entries (&key system registry)
  "Report activation in REGISTRY and local ASDF status for declarations that match SYSTEM.

Duplicate declarations remain separate entries in declaration order."
  (loop with installations = (lode-installations registry)
        for declaration in (lode-declaration-list)
        for name = (lode-declaration-system declaration)
        when (or (null system) (string= system name))
          collect
          (let ((registered (asdf:registered-system name)))
            (make-instance 'lode-status-entry
                           :system     name
                           :source     (copy-tree (lode-declaration-source declaration))
                           :trust      (lode-declaration-trust declaration)
                           :permissions
                           (lode-declaration-permissions declaration)
                           :declaration-pathname
                           (lode-declaration-pathname declaration)
                           :configuration-p
                           (not (null (lode-declaration-config declaration)))
                           :active-p
                           (not (null (find name installations
                                            :test #'string= :key #'lode-installation-system)))
                           :load-state (lode--registered-load-state name)
                           :version    (and registered
                                            (asdf:component-version registered))))))

(-> lode--policy-text ((member :guest :host) list) string)
(defun lode--policy-text (trust permissions)
  "Render the declared TRUST tier and PERMISSIONS on one line."
  (let ((*print-case*   ':downcase)
        (*print-pretty* nil))
    (format nil "Trust: ~A  Permissions: ~S" trust permissions)))

(-> lode-status-text (list) string)
(defun lode-status-text (entries)
  "Return a bounded rendering of status ENTRIES."
  (if (null entries)
      "No lode declarations."
      (bounded-string
       (with-output-to-string (stream)
         (dolist (entry entries)
           (format stream "~A  ~A  ~:[inactive~;active~]  Local ASDF: ~A  ~A  ~A  ~A~:[~;  config~]~%"
                   (lode-status-entry-system entry)
                   (or (lode-status-entry-version entry) "-")
                   (lode-status-entry-active-p entry)
                   (string-downcase
                    (symbol-name (lode-status-entry-load-state entry)))
                   (lode--policy-text (lode-status-entry-trust entry)
                                      (lode-status-entry-permissions entry))
                   (let ((*print-case*   ':downcase)
                         (*print-pretty* nil))
                     (write-to-string (lode-status-entry-source entry)
                                      :escape t))
                   (let ((pathname (lode-status-entry-declaration-pathname entry)))
                     (if pathname
                         (namestring pathname)
                         "unknown"))
                   (lode-status-entry-configuration-p entry))))
       :limit *lode-status-character-limit*)))
