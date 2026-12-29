(in-package #:autolith)

;;;; -- Model-Visible Catalog Adapter --

(-> skill--catalog-prefix () string)
(defun skill--catalog-prefix ()
  "Return the introduction to the skill catalog."
  (format nil "## Skills~%Read `skill:NAME` for the full description.~2%"))

(-> skill--catalog-guidance () string)
(defun skill--catalog-guidance ()
  "Return guidance for using the skills in the catalog."
  (format nil
          "~%If the user names a skill or the task clearly matches one, use its instructions from the conversation. If you need the instructions, call `skill.load` with the exact catalog name. Resolve relative links from the source directory. Prefer provided scripts and assets."))

(-> skill-catalog-render
    (skill-catalog &key (:character-budget (integer 1)))
    (values string (integer 0) (integer 0)))
(defun skill-catalog-render
    (catalog &key (character-budget *skill-catalog-character-budget*))
  "Return the rendered CATALOG, the number of entries shown, and the number omitted."
  (cl-skills:skill-catalog-render
   catalog
   :character-budget            character-budget
   :description-character-limit 100
   :prefix                      (skill--catalog-prefix)
   :guidance                    (skill--catalog-guidance)))


;;;; -- Autolith Skill Roots --

(-> skill-shared-user-root () pathname)
(defun skill-shared-user-root ()
  "Return the cross-agent user skill root ~/.agents/skills/."
  (merge-pathnames ".agents/skills/" (user-homedir-pathname)))

(-> skill-roots (configuration) list)
(defun skill-roots (configuration)
  "Return roots by precedence: project, Autolith user, shared user, optional site,
bundled, then the configured extra skill roots in their given order."
  (remove-duplicates
   (remove
    nil
    (append
     (list
      (merge-pathnames
       ".autolith/skills/"
       (workspace-project-root
        (config :working-directory configuration)))
      (merge-pathnames "skills/"
                       (config :config-root configuration))
      (skill-shared-user-root)
      (when-let ((site-root (config :site-config-root configuration)))
        (merge-pathnames "skills/" site-root))
      (merge-pathnames "skills/"
                       (config :source-root configuration)))
     (config :extra-skill-roots configuration)))
   :test     #'equal
   :from-end t))

(defgeneric skill--lode-catalog (catalog)
  (:documentation "Return CATALOG extended with the skills that active lodes installed."))

(defmethod skill--lode-catalog ((catalog t))
  "Return CATALOG unchanged when no lode contributes skills."
  catalog)

(defgeneric skill--metadata-instructions (metadata)
  (:documentation "Return the complete instruction body of METADATA."))

(defmethod skill--metadata-instructions ((metadata skill-metadata))
  "Read the instruction body of a discovered skill."
  (cl-skills:skill-metadata-read metadata))

(-> skill-catalog-for-configuration (configuration) skill-catalog)
(defun skill-catalog-for-configuration (configuration)
  "Discover the current request's skill catalog for CONFIGURATION."
  (skill--lode-catalog
   (skill-catalog-discover
    (skill-roots configuration)
    :cache-root (config :cache-root configuration))))

(-> skill-global-root (configuration) pathname)
(defun skill-global-root (configuration)
  "Return the only skill root accepted by native skill authoring tools."
  (merge-pathnames "skills/" (config :config-root configuration)))


;;;; -- Skill Catalog Context --

(-> skill--diagnostic-summary (skill-catalog) (option string))
(defun skill--diagnostic-summary (catalog)
  "Return a bounded summary of non-routine CATALOG diagnostics."
  (let* ((diagnostics (cl-skills:skill-catalog-select-diagnostics catalog :exclude-kinds '(:missing-root)))
         (counts      (cl-skills:skill-diagnostic-counts diagnostics)))
    (when counts
      (format nil
              "~D skill entr~:@P had diagnostics and were not silently applied (~{~(~A~): ~D~^, ~}). Run (skills) for bounded details."
              (length diagnostics)
              (loop for (kind . count) in counts
                    append (list kind count))))))

(-> skill--catalog-instruction (skill-catalog) string)
(defun skill--catalog-instruction (catalog)
  "Render CATALOG with a bounded summary of discovery diagnostics."
  (multiple-value-bind (rendered included omitted)
      (skill-catalog-render catalog)
    (declare (ignore included omitted))
    (let ((summary (skill--diagnostic-summary catalog)))
      (if (and summary
               (<= (+ (length rendered) 2 (length summary))
                   *skill-catalog-character-budget*))
          (format nil "~A~2%~A" rendered summary)
          rendered))))

(-> skill--load-tool-visible-p (request-context) boolean)
(defun skill--load-tool-visible-p (request)
  "Return true if REQUEST offers skill.load directly or through use."
  (loop for schema across (request-context-tool-namespaces request)
        for name = (and (json-object-p schema) (json-get schema "name"))
        thereis (or (and (equal name "use")
                         (equal (json-get schema "type") "function")
                         *request-context-tool-registry*
                         (not (null (tool-registry-find *request-context-tool-registry* "skill" "load"))))
                    (and (equal name "skill")
                         (vectorp (json-get schema "tools"))
                         (loop for tool across (json-get schema "tools")
                               thereis (and (json-object-p tool)
                                            (equal (json-get tool "name") "load")))))))

(-> skill-context-contributor (request-context) list)
(defun skill-context-contributor (request)
  "Return the catalog for ordinary requests that offer skill.load."
  (when (and (not (request-context-compaction-p request))
             (skill--load-tool-visible-p request))
    (let ((catalog (skill-catalog-for-configuration (request-context-configuration request))))
      (when (skill-catalog-skills catalog)
        (list (make-context-contribution
               :identifier        "skill-catalog"
               :instruction       (skill--catalog-instruction catalog)
               :priority          900
               :class             ':mandatory
               :deduplication-key "skill-catalog"))))))

(register-context-contributor
 "skills" 'skill-context-contributor :source ':built-in)


;;;; -- Skill Status --

(-> skill-status-document (configuration) list)
(defun skill-status-document (configuration)
  "Return a notice document with the discovered skills and diagnostics for CONFIGURATION."
  (let* ((catalog     (skill-catalog-for-configuration configuration))
         (skills      (skill-catalog-skills catalog))
         (diagnostics (cl-skills:skill-catalog-select-diagnostics catalog :exclude-kinds '(:missing-root))))
    (document
     (append
      (list (document-heading "skills"))
      (if skills
          (list (document-list
                 (loop for metadata in skills
                       collect (document-item
                                (list (document-span ':code (skill-metadata-name metadata))
                                      " "
                                      (document-span ':path (namestring (skill-metadata-pathname metadata))))
                                :detail (skill-metadata-description metadata)))))
          (list (document-paragraph
                 (document-span ':hint "none discovered; create a directory named for the skill with SKILL.md or SKILL.sexp beneath one of:"))
                (document-list
                 (loop for root in (skill-roots configuration)
                       collect (document-item (document-span ':path (namestring root)))))))
      (when diagnostics
        (list (document-heading (document-span ':warning "diagnostics"))
              (document-table
               (list "kind" "path" "message")
               (loop for diagnostic in diagnostics
                     collect (list (string-downcase (skill-diagnostic-kind diagnostic))
                                   (document-span ':path (namestring (skill-diagnostic-pathname diagnostic)))
                                   (skill-diagnostic-message diagnostic))))))))))
