(in-package #:autolith)

;;;; -- Onboarding Lessons --

(defparameter *onboarding-source-snapshot* nil
  "The authored source snapshot dynamically bound for one tour, or NIL between tours.")

(-> onboarding-source--read () string)
(defun onboarding-source--read ()
  "Return the current tour snapshot or read the shipped ASDF-relative Org asset."
  (or *onboarding-source-snapshot*
      (uiop:read-file-string
       (asdf:system-relative-pathname :autolith #p"docs/onboarding-sources.org"))))

(-> onboarding-source-text (string &optional hash-table) string)
(defun onboarding-source-text (name &optional (variables (make-hash-table :test #'eq)))
  "Return the text of the onboarding_text block NAME, filled in from VARIABLES."
  (org-templater:render-named-block :template   (onboarding-source--read)
                                    :name       name
                                    :block-type "onboarding_text"
                                    :config     variables))

(-> onboarding-source--span (list) list)
(defun onboarding-source--span (fragment)
  "Return the span for an Org FRAGMENT. The plain text of links is strong."
  (destructuring-bind (&key style text url) fragment
    (if url
        (list :style  (if (eq style ':plain) ':strong style)
              :text   text
              :action (list ':open-url url))
        (list :style style :text text))))

(-> onboarding-source--page (list) list)
(defun onboarding-source--page (section)
  "Return the lesson page in the Org SECTION."
  (destructuring-bind (&key id version exercise &allow-other-keys) (getf section :properties)
    (list :id       id
          :version  (parse-integer version)
          :title    (getf section :title)
          :exercise (when exercise
                      (make-keyword (string-upcase exercise)))
          :body     (mapcar #'onboarding-source--span (getf section :body)))))

(-> onboarding-pages (configuration) list)
(defun onboarding-pages (configuration)
  "Return the lesson pages in order, with the paths of CONFIGURATION filled in."
  (let ((variables (make-hash-table :test #'eq)))
    (setf (gethash ':config-root variables) (namestring (config :config-root configuration))
          (gethash ':state-root variables) (namestring (config :state-root configuration)))
    (mapcar #'onboarding-source--page
            (org-templater:render-sections :template (onboarding-source--read) :config variables))))
