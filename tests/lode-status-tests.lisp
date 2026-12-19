(in-package #:autolith)

;;;; -- Lode Status Tests --

(-> lode-status-tests--call-with-empty-registry (function) t)
(defun lode-status-tests--call-with-empty-registry (function)
  "Call FUNCTION with an empty declaration registry, restoring it on exit."
  (let ((snapshot (lode--registry-snapshot)))
    (unwind-protect
         (progn
           (lode--registry-restore nil)
           (funcall function))
      (lode--registry-restore snapshot))))

(-> lode-status-tests--call-with-context (function) t)
(defun lode-status-tests--call-with-context (function)
  "Call FUNCTION as one user initialization load."
  (let ((*user-init-loading-p*           t)
        (*user-init-pathname*            #P"/tmp/opencode/init.lisp")
        (*extension-registration-source* ':user))
    (funcall function)))

(-> lode-status-tests--entry (list string) (option lode-status-entry))
(defun lode-status-tests--entry (entries system)
  "Return the first status entry in ENTRIES named SYSTEM."
  (find system entries
        :key  #'lode-status-entry-system
        :test #'string=))

(-> lode-status-tests--context (configuration tool-registry) tool-context)
(defun lode-status-tests--context (configuration registry)
  "Return a tool context for the read-only lode tools."
  (make-instance 'tool-context
                 :configuration configuration
                 :worker        nil
                 :conversation  (conversation-create configuration
                                                     :identifier "lode-status-tests")
                 :registry      registry))

(-> test-lode-status-empty () null)
(defun test-lode-status-empty ()
  "Test the empty read model and its rendering."
  (lode-status-tests--call-with-empty-registry
   (lambda ()
     (test-assert (null (lode-status-entries))
                  "an empty registry has no status entries")
     (test-assert (string= (lode-status-text nil) "No lode declarations.")
                  "an empty registry has a clear bounded rendering")))
  nil)

(-> test-lode-status-load-states () null)
(defun test-lode-status-load-states ()
  "Test unregistered, registered, and loaded declarations with versions."
  (lode-status-tests--call-with-empty-registry
   (lambda ()
     (lode-status-tests--call-with-context
      (lambda ()
        (let ((registered-name   "lode-status-tests-registered-unloaded")
              (unregistered-name "lode-status-tests-unregistered")
              (version           (asdf:component-version
                                  (asdf:registered-system "autolith"))))
          (eval '(asdf:defsystem #:lode-status-tests-registered-unloaded))
          (unwind-protect
               (progn
                 (declare-lode :system unregistered-name
                               :source '(:file "/absolute/unregistered"))
                 (declare-lode :system registered-name
                               :trust  ':host
                               :source '(:git "github.com/example/registered"))
                 (declare-lode :system "autolith"
                               :trust  ':host
                               :source '(:git "github.com/example/autolith")
                               :config (lambda (lode) (declare (ignore lode))))
                 (let* ((entries          (lode-status-entries))
                        (unregistered     (lode-status-tests--entry entries unregistered-name))
                        (registered-entry (lode-status-tests--entry entries registered-name))
                        (loaded           (lode-status-tests--entry entries "autolith")))
                   (test-assert (and unregistered
                                     (eq (lode-status-entry-load-state unregistered)
                                         ':unregistered)
                                     (null (lode-status-entry-version unregistered)))
                                "an unregistered ASDF system has no version")
                   (test-assert (and registered-entry
                                     (eq (lode-status-entry-load-state registered-entry)
                                         ':registered))
                                "a registered but unloaded system is registered")
                   (test-assert (and loaded
                                     (eq (lode-status-entry-load-state loaded) ':loaded)
                                     (equal (lode-status-entry-version loaded) version)
                                     (lode-status-entry-configuration-p loaded))
                                "a loaded system reports loaded with its version and hook")
                   (test-assert (and (equal (lode-status-entry-source unregistered)
                                            '(:file "/absolute/unregistered"))
                                     (equal (lode-status-entry-declaration-pathname
                                             unregistered)
                                            #P"/tmp/opencode/init.lisp")
                                     (not (lode-status-entry-configuration-p
                                           unregistered)))
                                "an entry carries the source, declaration file, and hook state")
                   (test-assert
                    (not (eq (lode-status-entry-source unregistered)
                             (lode-declaration-source
                              (first (lode-declaration-list)))))
                    "a status entry detaches its source from the declaration")))
            (asdf:clear-system registered-name)))))))
  nil)

(-> test-lode-status-duplicates () null)
(defun test-lode-status-duplicates ()
  "Test that duplicate declarations remain separately visible."
  (lode-status-tests--call-with-empty-registry
   (lambda ()
     (lode-status-tests--call-with-context
      (lambda ()
        (declare-lode :system "duplicate"
                      :source '(:git "github.com/example/first"))
        (declare-lode :system "duplicate"
                      :source '(:git "github.com/example/second"))
        (let ((entries (lode-status-entries :system "duplicate")))
          (test-assert (= (length entries) 2)
                       "duplicate declarations produce two status entries")
          (test-assert (equal (mapcar (lambda (entry)
                                        (lode-source-location
                                         (lode-status-entry-source entry)))
                                      entries)
                              '("github.com/example/first"
                                "github.com/example/second"))
                       "duplicate entries keep declaration order without a winner"))))))
  nil)

(-> test-lode-status-without-discovery () null)
(defun test-lode-status-without-discovery ()
  "Test that status never searches for or reads an ASDF system definition."
  (lode-status-tests--call-with-empty-registry
   (lambda ()
     (lode-status-tests--call-with-context
      (lambda ()
        (declare-lode :system "lode-status-tests-absent"
                      :source '(:file "/absolute/absent"))
        (declare-lode :system "autolith"
                      :trust  ':host
                      :source '(:git "github.com/example/autolith"))
        (test-call-with-function-replacements
         (list (list 'asdf:find-system
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (error "status must not search for an ASDF system")))
               (list 'asdf:locate-system
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (error "status must not locate an ASDF system"))))
         (lambda ()
           (let ((entries (lode-status-entries)))
             (test-assert (and (= (length entries) 2)
                               (eq (lode-status-entry-load-state (first entries))
                                   ':unregistered)
                               (eq (lode-status-entry-load-state (second entries))
                                   ':loaded)
                               (stringp (lode-status-text entries)))
                          "status reports registered and unregistered declarations without discovery"))))))))
  nil)

(-> lode-status-tests--list-result
    (configuration tool-registry)
    tool-result)
(defun lode-status-tests--list-result (configuration registry)
  "Execute lode.list through REGISTRY and return its result."
  (tool-registry-execute-native-call
   registry
   (json-object "namespace" "lode" "name" "list")
   (lode-status-tests--context configuration registry)))

(-> lode-status-tests--status-result
    (configuration tool-registry string)
    tool-result)
(defun lode-status-tests--status-result (configuration registry system)
  "Execute lode.status for SYSTEM through REGISTRY and return its result."
  (tool-registry-execute-native-call
   registry
   (json-object "namespace" "lode" "name" "status"
                "arguments" (json-object "system" system))
   (lode-status-tests--context configuration registry)))

(-> test-lode-status-shared-projection () null)
(defun test-lode-status-shared-projection ()
  "Test that the command and tools use the shared status projection."
  (lode-status-tests--call-with-empty-registry
   (lambda ()
     (with-test-configuration (configuration)
       (lode-status-tests--call-with-context
        (lambda ()
          (declare-lode :system "autolith"
                        :trust  ':host
                        :source '(:git "github.com/example/autolith"))
          (let* ((registry  (make-instance 'tool-registry))
                 (command   (application-command-find "lodes"))
                 (presented nil)
                 (expected  (lode-status-text (lode-status-entries)))
                 (filtered  (lode-status-text
                             (lode-status-entries :system "autolith"))))
            (lode-register-tools registry)
            (test-assert
             (string= (tool-result-content
                       (lode-status-tests--list-result configuration registry))
                      expected)
             "lode.list renders the shared status projection")
            (test-assert
             (string= (tool-result-content
                       (lode-status-tests--status-result
                        configuration registry "autolith"))
                      filtered)
             "lode.status renders the shared filtered projection")
            (test-call-with-function-replacements
             (list (list 'application-present-document
                         (lambda (application document &rest arguments)
                           (declare (ignore application arguments))
                           (setf presented document))))
             (lambda ()
               (test-assert
                (eq (funcall (application-command-handler command) nil)
                    ':continue)
                "the lodes command returns :continue")
               (test-assert (string= (document-text presented) expected)
                            "(lodes) presents the shared status projection")))))))))
  nil)

(-> test-lode-read-surfaces () null)
(defun test-lode-read-surfaces ()
  "Test command and tool registration, lookup, and invocation."
  (lode-status-tests--call-with-empty-registry
   (lambda ()
     (with-test-configuration (configuration)
       (lode-status-tests--call-with-context
        (lambda ()
          (declare-lode :system "autolith"
                        :trust  ':host
                        :source '(:git "github.com/example/autolith"))
          (let* ((registry (make-instance 'tool-registry))
                 (command  (application-command-find "lodes")))
            (lode-register-tools registry)
            (test-assert (and command
                              (string= (application-command-name command) "lodes"))
                         "the lodes command is registered and found by name")
            (test-assert (tool-registry-find registry "lode" "list")
                         "lode.list is registered and found")
            (test-assert (tool-registry-find registry "lode" "status")
                         "lode.status is registered and found")
            (test-assert
             (tool-result-success-p
              (lode-status-tests--status-result
               configuration registry "autolith"))
             "lode.status reports a declared system")
            (let ((result
                    (lode-status-tests--status-result
                     configuration registry "unknown-lode")))
              (test-assert (not (tool-result-success-p result))
                           "an unknown lode.status system fails")
              (test-assert (eq (tool-result-error-code result) ':unknown-lode)
                           "an unknown lode.status system reports its code"))))))))
  nil)
