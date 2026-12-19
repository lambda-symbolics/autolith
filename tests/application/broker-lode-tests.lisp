(in-package #:autolith)

(-> test-broker-lode--write-fixture (pathname string) pathname)
(defun test-broker-lode--write-fixture (directory system)
  "Write an isolated guest lode fixture named SYSTEM into DIRECTORY."
  (let ((directory (uiop:ensure-directory-pathname directory)))
    (ensure-directories-exist directory)
    (test-write-text
     (merge-pathnames (format nil "~A.asd" system) directory)
     (format nil "(asdf:defsystem ~S~%  :version \"0.1.0\"~%  :defsystem-depends-on (\"autolith-asdf\")~%  :class \"autolith-asdf:system\"~%  :activate \"~A:activate\"~%  :capabilities (\"skill\" \"tool\")~%  :components ((:file \"source\")))~%"
             system system))
    (test-write-text
     (merge-pathnames "source.lisp" directory)
     (format nil "(defpackage #:~A (:use #:cl) (:export #:activate))~%(in-package #:~A)~%(autolith-asdf:defskill :name \"~A.greeting\" :description \"Greet.\" :instructions \"Start with hello.\")~%(autolith-asdf:defcommand echo \"Echo.\" \"(~A.echo TEXT)\" :parameters ((text :string \"Text.\" :required t)) (arguments) (gethash \"text\" arguments))~%(defun activate (context) (declare (ignore context)) (lambda () nil))~%"
             system system system system))
    directory))

(-> test-lode-guest-disabled () null)
(defun test-lode-guest-disabled ()
  "Test that a disabled guest prevents both startup and explicit host discovery."
  (with-test-configuration (configuration root)
    (let* ((*lode-declarations*   nil)
           (*user-init-loading-p* t)
           (system                (string-downcase (symbol-name (gensym "lode-guest-disabled-"))))
           (package-name          (string-upcase system))
           (fixture               (test-broker-lode--write-fixture (merge-pathnames "guest-lode/" root) system)))
      (setf (config :sandbox-guest-mode configuration) ':off)
      (declare-lode :system system :source (list ':file (namestring fixture)))
      (multiple-value-bind (runs failures) (lode-startup configuration)
        (test-assert (and (null runs) (typep (second (assoc system failures :test #'equal)) 'lode-declaration-error))
                     "Startup reports the unavailable guest."))
      (test-assert (handler-case (progn (lode-activate system :configuration configuration) nil)
                     (lode-declaration-error (condition)
                       (eq (lode-declaration-error-field condition) ':trust)))
                   "The host rejects the guest before ASDF discovery.")
      (test-assert (and (null (asdf:registered-system system)) (null (find-package package-name)))
                   "The host has no guest system or package.")))
  nil)

(-> test-broker-guest-lode () null)
(defun test-broker-guest-lode ()
  "Test that only the sandboxed guest loads and executes a lode on startup and activation."
  (test-broker--call
   (lambda (broker channel private)
     (declare (ignore channel private))
     (let* ((*lode-declarations*   nil)
            (*user-init-loading-p* t)
            (system                (string-downcase (symbol-name (gensym "lode-guest-"))))
            (package-name          (string-upcase system))
            (application           (authority-broker-application broker))
            (configuration         (application-configuration application))
            (fixture               (test-broker-lode--write-fixture
                                    (merge-pathnames "guest-lode/" (config :data-root configuration))
                                    system))
            (registry              (application-tool-registry application))
            (observer              (make-instance 'callback-agent-observer :authority-broker broker))
            (context               (make-instance 'tool-context
                                                  :configuration               configuration
                                                  :conversation                (application-conversation application)
                                                  :agent                       (application-agent application)
                                                  :observer                    observer
                                                  :worker                      nil
                                                  :registry                    registry
                                                  :tool-authorization-function (constantly ':allow))))
       (setf (config :sandbox-guest-mode configuration) ':required
             (application-authority-broker application) broker
             (lode-state configuration system) ':enabled)
       (declare-lode :system system :source (list ':file (namestring fixture)))
       (labels ((call (namespace name arguments)
                  (let ((result (tool-registry-execute-native-call
                                 registry (json-object "namespace" namespace "name" name "arguments" arguments) context)))
                    (test-assert (tool-result-success-p result)
                                 (format nil "~A.~A failed: ~A" namespace name (tool-result-content result)))
                    (tool-result-content result)))

                (check-inventory (active-p)
                  (let* ((entries (lode-status-entries :registry registry :system system))
                         (entry   (first entries))
                         (other   (make-instance 'tool-registry)))
                    (test-assert (and (eq (lode-status-entry-active-p entry) active-p)
                                      (eq (lode-status-entry-load-state entry) ':unregistered)
                                      (not (lode-status-entry-active-p
                                            (first (lode-status-entries :registry other :system system)))))
                                 "Guest activation is local to the registry and independent of Host ASDF.")
                    (test-assert (and (string= (lode-status-text entries)
                                               (call "lode" "status" (json-object "system" system)))
                                      (string= (lode-status-text entries) (call "lode" "list" (json-object))))
                                 "Both tools report activation in the calling registry.")
                    (dolist (topic '("lodes" :lodes))
                      (let ((help (application-operation-help application topic)))
                        (test-assert (eq active-p (not (null (search system help))))
                                     "Help lists the Guest system only while active.")))))

                (check-publication ()
                  (let ((tool (tool-registry-find registry system "echo"))
                        (skill (find (format nil "~A.greeting" system)
                                     (skill-catalog-skills (skill-catalog-for-configuration configuration))
                                     :key #'skill-metadata-name :test #'equal)))
                    (test-assert (and (typep tool 'broker-lode-tool)
                                      (json-get (json-get (tool-parameters tool) "properties") "text")
                                      skill (search "hello" (skill--metadata-instructions skill)))
                                 "The broker publishes the guest schema and skill.")
                    (check-inventory t)
                    (dolist (text '("hello" "another message"))
                      (test-assert (equal text (call system "echo" (json-object "text" text)))
                                   "The Guest handler receives the caller's text."))
                    (test-assert (and (null (asdf:registered-system system)) (null (find-package package-name)))
                                 "The host never loaded the guest manifest or code."))))
         (unwind-protect
              (progn
                (with-test-environment (("OPENAI_API_KEY" "fixture"))
                  (application-guest-call
                   application
                   (lambda (request)
                     (test-assert
                      (equal '(":DENIED")
                             (funcall request
                                      (list :eval
                                            (list (format nil "(when (and (find-package ~S) (null (uiop:getenv \"OPENAI_API_KEY\"))) (handler-case (with-open-file (s \"guest-write\" :direction :output) :wrote) (file-error () :denied)))"
                                                          package-name)))))
                      "The guest loaded the lode without credentials or workspace write access."))))
                (check-publication)
                (call "lode" "deactivate" (json-object "system" system))
                (test-assert (null (tool-registry-find registry system "echo")) "Deactivation removed the proxy.")
                (check-inventory nil)
                (call "lode" "activate" (json-object "system" system))
                (check-publication))
           (application-shutdown application))
         (test-assert (null (tool-registry-find registry system "echo")) "Shutdown removed the guest proxy."))))))
