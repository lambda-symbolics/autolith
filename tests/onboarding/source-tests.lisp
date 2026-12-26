(in-package #:autolith)

;;;; -- Org Onboarding Sources --

(-> onboarding-source-test--body-text (list) string)
(defun onboarding-source-test--body-text (body)
  "Return the plain text of the semantic spans in BODY."
  (application-spans-text body))

(-> test-onboarding-source-pages () null)
(defun test-onboarding-source-pages ()
  "Test that a lesson is read from Org text and that links can be opened."
  (with-test-configuration (configuration)
    (let ((*onboarding-source-snapshot*
            (format nil "* Fixture~%:PROPERTIES:~%:ID: fixture~%:VERSION: 2~%:EXERCISE: help~%:NOTE: ignored~%:END:~%Read [[https://example.org][docs]] or [[https://example.org][@@brand:site@@]].~%")))
      (test-assert
       (equal (onboarding-pages configuration)
              '((:id "fixture" :version 2 :title "Fixture" :exercise :help
                 :body ((:style :plain :text "Read ")
                        (:style :strong :text "docs" :action (:open-url "https://example.org"))
                        (:style :plain :text " or ")
                        (:style :brand :text "site" :action (:open-url "https://example.org"))
                        (:style :plain :text ".")))))
       "the metadata, the styles and the link targets are in the page")))
  nil)

(-> test-onboarding-source-catalog () null)
(defun test-onboarding-source-catalog ()
  "Read and validate the shipped lessons through the saved-image asset path."
  (with-test-configuration (configuration root)
    (declare (ignore root))
    (let ((pages (onboarding-pages configuration)))
      (let* ((settings (find "settings" pages :test #'string= :key (lambda (page) (getf page :id))))
             (text     (onboarding-source-test--body-text (getf settings :body))))
        (test-assert (and (search (namestring (config :config-root configuration)) text)
                          (search (namestring (config :state-root configuration)) text))
                     "actual configured roots are visible in the settings lesson"))
      (let* ((mcp  (find "mcp" pages :test #'string= :key (lambda (page) (getf page :id))))
             (text (onboarding-source-test--body-text (getf mcp :body))))
        (test-assert (search (namestring (config :config-root configuration)) text)
                     "the MCP lesson identifies the actual configuration root"))))
  nil)

(-> test-onboarding-source-text () null)
(defun test-onboarding-source-text ()
  "Test that one source snapshot is used during a tour."
  (let* ((source    (format nil "#+name: fixture~%#+begin_onboarding_text~%{{{:action}}}~%#+end_onboarding_text~%"))
         (original  source)
         (variables (make-hash-table :test #'eq))
         (reads     0))
    (setf (gethash ':action variables) "Practice")
    (test-call-with-function-replacements
     (list (list 'uiop:read-file-string
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (incf reads)
                   source)))
     (lambda ()
       (let ((*onboarding-source-snapshot* (onboarding-source--read)))
         (setf source (format nil "#+name: fixture~%#+begin_onboarding_text~%Updated~%#+end_onboarding_text~%"))
         (test-assert (string= original (onboarding-source--read))
                      "lesson reads use the open tour snapshot")
         (test-assert (string= "Practice" (onboarding-source-text "fixture" variables))
                      "UI copy uses that same snapshot with per-call interpolation"))
       (test-assert (string= "Updated" (onboarding-source-text "fixture"))
                    "the next tour observes edited UI copy")
       (test-assert (= 2 reads) "rendering a snapshot does not reread the asset"))))
  nil)
