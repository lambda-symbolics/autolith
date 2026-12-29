(in-package #:autolith)

;;;; -- Skill Test Support --

(-> skill-tests--write (pathname string string) pathname)
(defun skill-tests--write (root relative content)
  "Write CONTENT beneath ROOT at RELATIVE and return the resulting pathname."
  (test-write-text (merge-pathnames relative root) content))

(-> skill-tests--definition
    (string string string &key (:version t))
    string)
(defun skill-tests--definition
    (name description instructions &key (version 1))
  "Return one native skill definition string."
  (let ((*print-pretty*   nil)
        (*print-circle*   nil)
        (*print-readably* nil))
    (format nil
            "(:autolith-skill~% :version ~S~% :name ~S~% :description ~S~% :instructions ~S)~%"
            version
            name
            description
            instructions)))

(-> skill-tests--agent-definition (string string string) string)
(defun skill-tests--agent-definition (name description instructions)
  "Return one standard Agent Skill definition string."
  (format nil
          "---~%name: ~S~%description: ~S~%---~%~A"
          name
          description
          instructions))

(-> skill-tests--delete-root (pathname) null)
(defun skill-tests--delete-root (root)
  "Delete temporary test ROOT when it exists."
  (when (probe-file root)
    (platform-delete-directory-tree *platform* root
                                    :validate          t
                                    :if-does-not-exist ':ignore))
  nil)


;;;; -- Root and Catalog Tests --

(-> skill-tests--roots-and-rendering () null)
(defun skill-tests--roots-and-rendering ()
  "Test effective roots, root precedence, and bounded catalog rendering."
  (let* ((site-root
           (uiop:ensure-directory-pathname
            (merge-pathnames
             (format nil "autolith-skill-site-tests-~A/" (make-identifier))
             (uiop:temporary-directory))))
         (base-configuration
           (progn
             (ensure-directories-exist site-root)
             (setf site-root
                   (uiop:ensure-directory-pathname
                    (truename site-root)))
             (test-configuration :site-config-root site-root)))
         (root              (test-configuration-root base-configuration))
         (project           (merge-pathnames "project/" root))
         (working-directory (merge-pathnames "src/module/" project))
         (configuration
           (progn
             (ensure-directories-exist
              (merge-pathnames ".git/marker" project))
             (ensure-directories-exist
              (merge-pathnames "directory-marker" working-directory))
             (configuration-copy
              base-configuration :working-directory
              working-directory)))
         (project-skills    (merge-pathnames ".autolith/skills/" project))
         (user-skills
           (merge-pathnames
            "skills/"
            (config :config-root configuration)))
         (site-skills       (merge-pathnames "skills/" site-root)))
    (unwind-protect
         (progn
           (let ((roots (skill-roots configuration)))
             (test-assert
              (= (length roots) 5)
              "skill discovery has project, user, shared, site, and bundled roots")
             (test-assert
              (equal (first roots) project-skills)
              "only the effective Git root supplies project-local skills")
             (test-assert
              (equal (second roots) user-skills)
              "the XDG Autolith skill root follows the project root")
             (test-assert
              (equal (third roots)
                     (merge-pathnames ".agents/skills/" (user-homedir-pathname)))
              "the shared ~/.agents/skills root follows the Autolith user root")
             (test-assert
              (equal
               (fourth roots)
               site-skills)
              "the site skill root follows the shared user root")
             (test-assert
              (equal
               (fifth roots)
               (merge-pathnames
                "skills/"
                (config :source-root configuration)))
              "the optional bundled root has lowest precedence"))
           (skill-tests--write
            project-skills
            "winner/SKILL.sexp"
            (skill-tests--definition
             "winner"
             "Project definition."
             "Project instructions."))
           (skill-tests--write
            user-skills
            "winner/SKILL.sexp"
            (skill-tests--definition
             "winner"
             "User definition."
             "User instructions."))
           (skill-tests--write
            user-skills
            "standard/SKILL.md"
            (skill-tests--agent-definition
             "standard"
             "Standard Skill integration."
             "Standard instructions."))
           (let* ((catalog
                    (skill-catalog-for-configuration configuration))
                  (winner   (skill-catalog-find catalog "winner"))
                  (standard (skill-catalog-find catalog "standard")))
             (test-assert
              (equal
               (skill-metadata-pathname winner)
               (truename
                (merge-pathnames "winner/SKILL.sexp" project-skills)))
              "project-local skills take precedence over user skills")
             (test-assert
              (and (eq (skill-metadata-source-format standard) ':agent-skill)
                   (equal (skill-metadata-cache-root standard)
                          (config :cache-root configuration))
                   (string= (skill-metadata-read standard)
                            "Standard instructions."))
              "Autolith discovers and reads standard Skills through cl-skills")
             (test-assert
              (search "call `skill.load`" (skill-catalog-render catalog))
              "Autolith adapts the provider-neutral catalog to skill.load")))
      (skill-tests--delete-root root)
      (skill-tests--delete-root site-root)))
  nil)

(-> skill-tests--extra-root-setting () null)
(defun skill-tests--extra-root-setting ()
  "Test the public extra-root setting, persistence, validation and user init."
  (with-test-configuration (configuration root)
    (let* ((roots       (list (namestring (merge-pathnames "extra/" root))
                              #P"relative-skills/"))
           (application (make-instance 'application
                                       :configuration configuration
                                       :world-server  (test-world-server configuration)
                                       :conversation  (conversation-create configuration))))
      (test-assert (null (config :extra-skill-roots configuration))
                   "additional skill roots default to an empty list")
      (test-assert
       (eq (application-lisp-evaluation-status
            (application-lisp-evaluate
             (format nil "(settings :extra-skill-roots '~S)" roots)
             :application application))
           ':ok)
       "the public settings operation accepts native root lists")
      (test-assert
       (and (equal (config :extra-skill-roots configuration) roots)
            (equal (config :extra-skill-roots (preferences-tests--create configuration)) roots))
       "string and pathname roots survive preference persistence")
      (let ((saved (uiop:read-file-string (configuration-preferences-path configuration))))
        (dolist (invalid (list 42 "not-a-list" '(nil) '("") '("valid/" 42)
                               (cons "valid/" "not-a-list")))
          (test-assert
           (handler-case
               (progn
                 (application-operation-call application 'settings ':extra-skill-roots invalid)
                 nil)
             (setting-invalid () t))
           "extra skill roots require a proper list of directory designators"))
        (test-assert
         (and (equal (config :extra-skill-roots configuration) roots)
              (string= saved
                       (uiop:read-file-string (configuration-preferences-path configuration))))
         "invalid root lists do not change configuration or preferences"))
      (skill-tests--write
       (config :config-root configuration) "init.lisp"
       "(setf (config :extra-skill-roots) '(\"~/init-skills/\"))")
      (user-init-load configuration)
      (test-assert (equal (config :extra-skill-roots configuration) '("~/init-skills/"))
                   "init.lisp configures the same extra-root setting")
      (application-operation-call application 'settings ':extra-skill-roots nil)
      (test-assert
       (and (null (config :extra-skill-roots configuration))
            (null (config :extra-skill-roots (preferences-tests--create configuration))))
       "NIL clears the additional roots durably")))
  nil)

(-> skill-tests--extra-root-discovery () null)
(defun skill-tests--extra-root-discovery ()
  "Test extra-root order, duplicate directories and string home expansion."
  (with-test-configuration (base root)
    (let* ((home          (merge-pathnames "home/" root))
           (extra-a       (merge-pathnames "extra-a/" home))
           (extra-b       (merge-pathnames "extra-b/" root))
           (source-root   (merge-pathnames "source/" root))
           (bundled       (merge-pathnames "skills/" source-root))
           (configuration (configuration-copy base :source-root source-root)))
      (ensure-directories-exist home)
      (dolist (fixture (list (list bundled "bundled-over-extra" "Bundled instructions.")
                             (list extra-a "bundled-over-extra" "Extra instructions.")
                             (list extra-a "extra-only" "External instructions.")))
        (destructuring-bind (directory name instructions) fixture
          (skill-tests--write directory (format nil "~A/SKILL.sexp" name)
                              (skill-tests--definition name "Extra-root fixture." instructions))))
      (with-test-environment (("HOME" (namestring home)))
        (let ((standard-roots (skill-roots configuration)))
          (setf (config :extra-skill-roots configuration)
                (list "~/extra-a/" extra-a extra-a (namestring extra-a) bundled extra-b))
          (let ((roots (skill-roots configuration)))
            (test-assert (equal (subseq roots 0 (length standard-roots)) standard-roots)
                         "additional roots follow every standard and bundled root")
            (test-assert (and (= 1 (count extra-a roots :test #'equal))
                              (= 1 (count bundled roots :test #'equal)))
                         "repeated root designators retain their first position"))
          (let* ((catalog  (skill-catalog-for-configuration configuration))
                 (metadata (skill-catalog-find catalog "bundled-over-extra")))
            (test-assert (and metadata (string= (skill-metadata-read metadata) "Bundled instructions."))
                         "a configured extra root does not override bundled skills"))
          (setf (config :extra-skill-roots configuration) '("~/extra-a/"))
          (test-assert (skill-catalog-find (skill-catalog-for-configuration configuration) "extra-only")
                       "a string root expands the isolated user home")
          (setf (config :extra-skill-roots configuration)
                (list (make-pathname :directory '(:relative "~" "extra-a"))))
          (test-assert (null (skill-catalog-find (skill-catalog-for-configuration configuration) "extra-only"))
                       "a pathname root does not expand a literal tilde")))))
  nil)


;;;; -- Ephemeral Selection Tests --

(-> skill-tests--lode-skill-catalog () null)
(defun skill-tests--lode-skill-catalog ()
  "Test that the catalog serves the skills that active lodes installed."
  (with-test-configuration (configuration root)
    (let* ((source                (skill-tests--write root "lode/source.lisp" ";;; A lode source.\n"))
           (registry              (make-hash-table :test #'equal))
           (*lode-skill-registry* registry))
      (flet ((install (name description instructions)
               (setf (gethash name registry)
                     (make-instance 'lode-installed-skill
                                    :name         name
                                    :description  description
                                    :instructions instructions
                                    :form         (list :autolith-skill
                                                        :version 1
                                                        :name         name
                                                        :description  description
                                                        :instructions instructions)
                                    :pathname     source
                                    :source       (lode-registration-source "lode-skill-fixture")
                                    :system       "lode-skill-fixture"))))
        (install "lode-skill" "Lode skill." "Lode instructions.")
        (install "lode-extra" "Lode extra." "Extra instructions.")
        (let* ((catalog (skill-catalog-for-configuration configuration))
               (found   (skill-catalog-find catalog "lode-skill")))
          (test-assert found "an installed lode skill joins the catalog")
          (test-assert (string= (skill-metadata-description found) "Lode skill.")
                       "the catalog uses the lode description")
          (test-assert (string= (skill--metadata-instructions found) "Lode instructions.")
                       "selection reads the installed lode instructions")
          (test-assert (eq (skill-metadata-source-format found) ':native)
                       "lode metadata is a native skill")
          (test-assert (search "lode-skill" (skill-catalog-render catalog))
                       "the rendered catalog lists the lode skill"))
        (let* ((root       (uiop:pathname-directory-pathname source))
               (file-skill (make-instance 'skill-metadata
                                          :name               "lode-skill"
                                          :description        "File skill."
                                          :pathname           source
                                          :canonical-pathname source
                                          :root               root
                                          :confinement-roots  (list root)
                                          :root-index         0
                                          :source-format      ':native))
               (merged     (skill--lode-catalog
                            (make-instance 'cl-skills:skill-catalog
                                           :skills      (list file-skill)
                                           :diagnostics nil))))
          (test-assert (eq (skill-catalog-find merged "lode-skill") file-skill)
                       "a discovered skill shadows a lode skill of the same name"))
        (remhash "lode-extra" registry)
        (test-assert
         (null (skill-catalog-find (skill-catalog-for-configuration configuration)
                                   "lode-extra"))
         "removing a lode skill removes it from the catalog")
        nil))))
