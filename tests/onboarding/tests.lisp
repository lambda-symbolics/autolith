(in-package #:autolith)

;;;; -- Local Onboarding --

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

(-> onboarding-tests--drive (application list function) null)
(defun onboarding-tests--drive (application pages drive)
  "Start a local tour of PAGES. Call DRIVE with the view and route requests to APPLICATION."
  (let* ((*configuration* (application-configuration application))
         (terminal        (make-instance 'recording-terminal :columns 80 :rows 24))
         (ui              (terminal-ui-create :terminal terminal :editor (line-editor-create)))
         (view            (make-instance 'channel-view :connection (make-world-mux-connection)
                                            :identifier "tour" :topics nil :read-only-p nil)))
    (setf (channel-view-ui view) ui
          (channel-view-interactions view) (channel-view-interactions-create ui #'error))
    (test-call-with-function-replacements
     (list (list 'onboarding-pages (lambda (configuration) (declare (ignore configuration)) pages))
           (list 'channel-subscription-call
                 (lambda (target method &rest fields)
                   (test-assert (eq target view) "The tour uses the attached view.")
                   (if (member method '(:operations :settings :set-setting))
                       (application-client-dispatch application method fields)
                       (application-client-onboarding *configuration* method fields)))))
     (lambda ()
       (channel-view-onboard view :new-only-p t)
       (funcall drive view))))
  nil)

(-> onboarding-tests--content (channel-view) list)
(defun onboarding-tests--content (view)
  "Return the active card on VIEW, or NIL after the tour closes."
  (when-let ((entry (channel-view-interactions-tour (channel-view-interactions view))))
    (getf (onboarding-client-descriptor (channel-view-interaction-onboarding entry)) :content)))

(-> test-onboarding-first-startup () null)
(defun test-onboarding-first-startup ()
  "Test that startup omits acknowledged lessons and manual replay includes them."
  (onboarding-tests--call
   (lambda (application configuration)
     (let ((pages (list (onboarding-tests--page "first") (onboarding-tests--page "second"))))
       (onboarding-tests--drive
        application pages
        (lambda (view)
          (dolist (index '(1 2))
            (test-assert (= index (getf (onboarding-tests--content view) :index)) "Lessons appear in order.")
            (channel-view--tour-event view ':submit))
          (test-assert (null (onboarding-state-pending configuration pages)) "Both pages are acknowledged.")
          (channel-view-onboard view :new-only-p t)
          (test-assert (null (onboarding-tests--content view)) "Startup omits acknowledged lessons.")
          (input-port-apply view ':command "(onboard)")
          (test-assert (= 2 (getf (onboarding-tests--content view) :count)) "Replay includes both lessons."))))))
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
       (onboarding-tests--drive
        application pages
        (lambda (view)
          (let ((content (onboarding-tests--content view)))
            (test-assert (and (= 1 (getf content :count)) (equal (getf content :spans) (getf new :body)))
                         "Only the new revision is offered."))
          (channel-view--tour-event view ':submit)))
       (test-assert (null (onboarding-state-pending configuration pages)) "the new revision is acknowledged"))))
  nil)

(-> test-onboarding-incremental-interruption () null)
(defun test-onboarding-incremental-interruption ()
  "Test that cancellation and disconnect preserve completed pages.

Test that explicit refusal acknowledges the remaining pages."
  (dolist (event '(:interrupt :detach :escape))
    (onboarding-tests--call
     (lambda (application configuration)
       (let* ((later (list (onboarding-tests--page "second") (onboarding-tests--page "third")))
              (pages (cons (onboarding-tests--page "first" :exercise ':help) later)))
         (onboarding-tests--drive
          application pages
          (lambda (view)
            (channel-view--tour-event view ':complete)
            (channel-view--tour-event view ':back)
            (test-assert (= 1 (getf (onboarding-tests--content view) :index)) "Back revisits the first page.")
            (channel-view--tour-event view ':complete)
            (if (eq event ':detach)
                (channel-view-interactions-close (channel-view-interactions view))
                (channel-view--tour-event view event))
            (test-assert (null (onboarding-tests--content view)) "The tour closes.")))
         (test-assert (equal (onboarding-state-pending configuration pages) (unless (eq event ':escape) later))
                      "Only explicit refusal acknowledges the remaining pages.")))))
  nil)

(-> test-onboarding-exercises () null)
(defun test-onboarding-exercises ()
  "Test that the exercises show help, report the Lisp result and open the settings picker."
  (onboarding-tests--call
   (lambda (application configuration)
     (let ((pages (list (onboarding-tests--page "help" :exercise ':help)
                        (onboarding-tests--page "async" :exercise ':async)
                        (onboarding-tests--page "settings" :exercise ':settings))))
       (onboarding-tests--drive
        application pages
        (lambda (view)
          (flet ((submit (text)
                   (channel-view--tour-event view (list ':paste text))
                   (channel-view--tour-event view ':submit)
                   (getf (onboarding-tests--content view) :result)))
            (test-assert (equal (submit "(help)") (application-operation-help application)) "Help opens the overview.")
            (test-assert (equal (submit "(help :workspace)") (application-operation-help application "workspace"))
                         "Another topic replaces the previous help result.")
            (submit "continue")
            (test-assert (search "3" (submit "? (+ 1 2)")) "The background exercise returns the fixed result.")
            (channel-view--tour-event view ':submit)
            (let ((*terminal-theme*       *terminal-theme*)
                  (*terminal-style-table* *terminal-style-table*)
                  (events                 '((:insert "theme") :submit (:insert "almighty") :submit
                                            (:insert "onboarding") :submit :down :submit :escape)))
              (test-call-with-function-replacements
               (list (list 'channel-view--step
                           (lambda (target)
                             (assert events)
                             (channel-view--pick-event target (pop events))
                             nil)))
               (lambda () (submit "(settings)")))
              (test-assert (eq (config :terminal-theme) ':almighty) "The local theme changes.")
              (test-assert (not (config :onboarding-p)) "The channel setting changes through the picker."))
            (test-assert (eq (getf (onboarding-tests--content view) :stage) ':result) "The tour resumes after settings.")
            (channel-view--tour-event view ':submit))))
       (test-assert (null (onboarding-state-pending configuration pages)) "All three lessons can be completed."))))
  nil)

(-> test-onboarding-authentication () null)
(defun test-onboarding-authentication ()
  "Test that users can retry or skip sign-in and that only acknowledgement completes the lesson."
  (dolist (status '(:result :failed :cancelled :disconnected))
    (onboarding-tests--call
     (lambda (application configuration)
       (let ((pages (list (onboarding-tests--page "auth" :exercise ':authentication))))
         (onboarding-tests--drive
          application pages
          (lambda (view)
            (test-call-with-function-replacements
             (list (list 'channel-view-sign-in
                         (lambda (target &key onboarding-p)
                           (test-assert (and (eq target view) onboarding-p) "The exercise requests interactive sign-in.")
                           status)))
             (lambda ()
               (channel-view--tour-event view '(:paste "(auth)"))
               (channel-view--tour-event view ':submit)))
            (let ((content (onboarding-tests--content view)))
              (test-assert (eq (getf content :stage) (unless (eq status ':disconnected) status))
                           "The card reflects the sign-in outcome.")
              (when (member status '(:failed :cancelled))
                (test-assert (eq (getf (getf content :exercise) :action) ':authenticate) "Users can retry sign-in."))
              (when (eq status ':failed)
                (channel-view--tour-event view '(:paste "continue")))
              (when (member status '(:result :failed))
                (channel-view--tour-event view ':submit)))))
         (test-assert (equal (onboarding-state-pending configuration pages)
                             (when (member status '(:cancelled :disconnected)) pages))
                      "Only acknowledgement completes the lesson.")))))
  nil)
