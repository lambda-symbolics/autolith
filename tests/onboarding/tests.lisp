(in-package #:autolith)

;;;; -- Onboarding Interactions --

(-> onboarding-tests--call (function) t)
(defun onboarding-tests--call (function)
  "Call FUNCTION with an application and an isolated configuration."
  (with-test-configuration (configuration root)
    (let* ((configuration (configuration-copy configuration :working-directory root :onboarding-p t))
           (application   (make-instance 'application
                                         :configuration configuration
                                         :conversation  (conversation-create configuration :identifier "onboarding-test")
                                         :tool-registry (make-default-tool-registry)
                                         :provider      nil :worker nil :agent nil)))
      (funcall function application configuration))))

(-> onboarding-tests--page (string &key (:version (integer 1)) (:exercise (option keyword))) list)
(defun onboarding-tests--page (name &key (version 1) exercise)
  "Return a test page with the given NAME, VERSION and EXERCISE."
  (list :id name :version version :title name :exercise exercise
        :body (list (list :style ':plain :text name))))

(-> onboarding-tests--drive (application list function) keyword)
(defun onboarding-tests--drive (application pages answer)
  "Present PAGES on an admitted route and return the tour outcome.

Call ANSWER with the current descriptor. ANSWER returns an action and an
optional value, or :DETACH to disconnect the route."
  (let* ((hub        (application-client-hub application))
         (principal  "owner")
         (connection (make-world-mux-connection :capabilities '(:interactions)))
         (route      (make-world-mux-route :connection connection :principal principal
                                           :topics *application-interaction-topics*))
         (await      (symbol-function 'application-interaction-await)))
    (test-call-with-function-replacements
     (list (list 'onboarding-pages (lambda (configuration) (declare (ignore configuration)) pages))
           (list 'world-mux-route-publish
                 (lambda (route topic &key cursor data operation-id)
                   (declare (ignore route topic cursor data operation-id))
                   t))
           (list 'application-interaction-await
                 (lambda (interaction)
                   (let ((descriptor (application-interaction-descriptor interaction)))
                     (multiple-value-bind (action value) (funcall answer descriptor)
                       (if (eq action ':detach)
                           (with-lock-held ((client-hub-lock hub))
                             (setf (client-hub-routes hub) (remove route (client-hub-routes hub)))
                             (application-interactions-admission-changed-locked application))
                           (application-interaction-answer application principal
                                                           :interaction-id (getf descriptor :id)
                                                           :revision       (getf descriptor :revision)
                                                           :action         action
                                                           :value          (or value ':null)))))
                   (funcall await interaction))))
     (lambda ()
       (let ((*application-client-route* route))
         (with-lock-held ((client-hub-lock hub))
           (push route (client-hub-routes hub)))
         (unwind-protect (application-onboarding-startup application :owner principal)
           (with-lock-held ((client-hub-lock hub))
             (setf (client-hub-routes hub) (remove route (client-hub-routes hub))))))))))

(-> test-onboarding-first-startup () null)
(defun test-onboarding-first-startup ()
  "Test that onboarding requires an admitted client and omits acknowledged pages."
  (onboarding-tests--call
   (lambda (application configuration)
     (let ((pages (list (onboarding-tests--page "first") (onboarding-tests--page "second")))
           (seen  nil))
       (test-assert (eq (application-onboarding-startup application :owner "owner") ':unavailable)
                    "startup without an admitted client does not open a tour")
       (test-assert
        (eq ':completed
            (onboarding-tests--drive
             application pages
             (lambda (descriptor)
               (let ((content (getf descriptor :content)))
                 (push (list (getf content :page-id) (getf content :index) (getf content :count)) seen)
                 (test-assert (eq (getf descriptor :kind) ':onboarding) "the client receives an onboarding page")
                 (test-assert (eq (application-onboarding-startup application :owner "owner") ':busy)
                              "a second tour cannot take an occupied application"))
               ':next)))
        "the admitted owner finishes both pages")
       (test-assert (equal (reverse seen) '(("first" 1 2) ("second" 2 2)))
                    "pages arrive in catalog order")
       (test-assert (null (onboarding-state-pending configuration pages)) "both pages are acknowledged")
       (test-assert (eq ':completed
                        (onboarding-tests--drive application pages
                                                 (lambda (descriptor)
                                                   (error "Unexpected acknowledged page: ~S" descriptor))))
                    "startup does not reopen acknowledged pages"))))
  nil)

(-> test-onboarding-version-selection () null)
(defun test-onboarding-version-selection ()
  "Test that onboarding offers a new version of a page with an acknowledged version."
  (onboarding-tests--call
   (lambda (application configuration)
     (let* ((first (onboarding-tests--page "first"))
            (old   (onboarding-tests--page "second"))
            (new   (onboarding-tests--page "second" :version 2))
            (pages (list first new)))
       (onboarding-state-record configuration (list first) ':completed)
       (onboarding-state-record configuration (list old) ':refused)
       (test-assert
        (eq ':completed
            (onboarding-tests--drive
             application pages
             (lambda (descriptor)
               (let ((content (getf descriptor :content)))
                 (test-assert (equal (list (getf content :page-id) (getf content :page-version)
                                           (getf content :index) (getf content :count))
                                     '("second" 2 1 1))
                              "only the new revision is offered"))
               ':next)))
        "the new revision can be completed")
       (test-assert (null (onboarding-state-pending configuration pages)) "the new revision is acknowledged"))))
  nil)

(-> test-onboarding-incremental-interruption () null)
(defun test-onboarding-incremental-interruption ()
  "Test that cancellation and disconnect preserve completed pages.

Test that explicit refusal acknowledges the remaining pages."
  (dolist (scenario '((:cancel :interrupted) (:detach :disconnected) (:refuse :refused)))
    (destructuring-bind (action outcome) scenario
      (onboarding-tests--call
       (lambda (application configuration)
         (let* ((first (onboarding-tests--page "first" :exercise ':help))
                (later (list (onboarding-tests--page "second") (onboarding-tests--page "third")))
                (pages (cons first later))
                (steps (list (cons "first" ':skip-page) (cons "second" ':back)
                             (cons "first" ':skip-page) (cons "second" action))))
           (test-assert
            (eq outcome
                (onboarding-tests--drive
                 application pages
                 (lambda (descriptor)
                   (let ((step (pop steps)))
                     (test-assert (string= (getf (getf descriptor :content) :page-id) (first step))
                                  "going back revisits the completed page")
                     (rest step)))))
            "the final action determines the outcome")
           (test-assert (equal (onboarding-state-pending configuration pages)
                               (unless (eq action ':refuse) later))
                        "only an explicit refusal acknowledges the remaining pages"))))))
  nil)

(-> test-onboarding-exercises () null)
(defun test-onboarding-exercises ()
  "Test that the exercises show help, report the Lisp result and open the settings picker."
  (onboarding-tests--call
   (lambda (application configuration)
     (declare (ignore configuration))
     (let ((pages (list (onboarding-tests--page "help" :exercise ':help)
                        (onboarding-tests--page "async" :exercise ':async)
                        (onboarding-tests--page "settings" :exercise ':settings)))
           (step  0))
       (test-assert
        (eq ':completed
            (onboarding-tests--drive
             application pages
             (lambda (descriptor)
               (let* ((content (getf descriptor :content))
                      (result  (getf content :result)))
                 (ecase (incf step)
                   (1
                    (values ':help ""))
                   (2
                    (test-assert (string= result (application-operation-help application))
                                 "help returns the overview")
                    (values ':help ":workspace"))
                   (3
                    (test-assert (string= result (application-operation-help application ':workspace))
                                 "another topic replaces the previous help result")
                    ':next)
                   (4
                    ':demo)
                   (5
                    (test-assert (and (eq (getf content :stage) ':result) (search "3" result))
                                 "the background exercise returns the fixed result")
                    ':next)
                   (6
                    ':settings)
                   (7
                    (test-assert (and (eq (getf descriptor :kind) ':picker) (getf content :choices))
                                 "the settings exercise opens a picker with available settings")
                    ':cancel)
                   (8
                    (test-assert (and (eq (getf descriptor :kind) ':onboarding) (eq (getf content :stage) ':result))
                                 "closing the picker returns to the tour")
                    ':next))))))
        "all three exercises can be acknowledged"))))
  nil)

(-> test-onboarding-authentication () null)
(defun test-onboarding-authentication ()
  "Test that model selection follows successful or skipped sign-in.

Test that a failed or cancelled sign-in leaves the page pending until acknowledged."
  (dolist (scenario '((:authenticated "provider" :result :next :completed 1)
                      (:skipped nil :result :next :completed 1)
                      (:failed nil :failed :skip-authentication :completed 0)
                      (:cancelled nil :cancelled :cancel :interrupted 0)
                      (:disconnected nil nil nil :disconnected 0)))
    (destructuring-bind (status provider stage action outcome picks) scenario
      (onboarding-tests--call
       (lambda (application configuration)
         (let ((pages        (list (onboarding-tests--page "auth" :exercise ':authentication)))
               (picker-calls 0)
               (set-calls    0))
           (test-call-with-function-replacements
            (list (list 'application-authenticate
                        (lambda (target name method)
                          (test-assert (and (eq target application) (null name) (eq method ':onboarding))
                                       "onboarding uses the provider authentication flow")
                          (values status provider)))
                  (list 'application--pick-model
                        (lambda (target &key ((:provider filter)))
                          (test-assert (and (eq target application) (equal filter provider))
                                       "successful sign-in filters models by the selected provider")
                          (incf picker-calls)
                          (values "model" "provider")))
                  (list 'application-set-model
                        (lambda (target model &key provider)
                          (test-assert (and (eq target application) (equal model "model") (equal provider "provider"))
                                       "the selected model and provider are applied together")
                          (incf set-calls))))
            (lambda ()
              (test-assert
               (eq outcome
                   (onboarding-tests--drive
                    application pages
                    (lambda (descriptor)
                      (if (= (getf descriptor :revision) 1)
                          ':authenticate
                          (progn
                            (test-assert (eq stage (getf (getf descriptor :content) :stage))
                                         "the descriptor reports the auth outcome")
                            (when (member stage '(:failed :cancelled))
                              (test-assert (find ':authenticate (getf descriptor :actions)
                                                 :key (lambda (entry) (getf entry :id)))
                                           "the user can retry authentication"))
                            action)))))
               "authentication controls whether the tour can be finished")))
           (test-assert (and (= picks picker-calls) (= picks set-calls))
                        "only authenticated or skipped outcomes offer a model change")
           (test-assert (equal (onboarding-state-pending configuration pages)
                               (unless (eq outcome ':completed) pages))
                        "only the follow-up acknowledgement completes the lesson"))))))
  nil)
