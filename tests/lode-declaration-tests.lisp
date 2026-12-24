(in-package #:autolith)

;;;; -- Lode Declaration Tests --

(-> lode-declaration-tests--call-with-empty-registry (function) t)
(defun lode-declaration-tests--call-with-empty-registry (function)
  "Call FUNCTION with an empty declaration registry, restoring it on exit."
  (let ((snapshot (lode--registry-snapshot)))
    (unwind-protect
         (progn
           (lode--registry-restore nil)
           (funcall function))
      (lode--registry-restore snapshot))))

(-> lode-declaration-tests--call-with-context (pathname function) t)
(defun lode-declaration-tests--call-with-context (pathname function)
  "Call FUNCTION as one user initialization load from PATHNAME."
  (let ((*user-init-loading-p*           t)
        (*user-init-pathname*            pathname)
        (*extension-registration-source* ':user))
    (funcall function)))

(-> lode-declaration-tests--signals-p
    (function keyword (option string))
    boolean)
(defun lode-declaration-tests--signals-p (thunk field system)
  "Return true when THUNK signals a declaration error at FIELD for SYSTEM."
  (handler-case
      (progn (funcall thunk) nil)
    (lode-declaration-error (condition)
      (and (eq (lode-declaration-error-field condition) field)
           (equal (lode-declaration-error-system condition) system)
           t))))

(-> test-lode-source-specifications () null)
(defun test-lode-source-specifications ()
  "Test generic source specification validation and access."
  (let ((git  '(:git "github.com/example/autolith-planning"
                :ref (:tag "v1.0.0")
                :hash "efffff"))
        (http '(:http "https://example.com/lode.tar.gz"
                :digest "sha256:abc"))
        (file '(:file "/absolute/path")))
    (dolist (specification (list git http file))
      (test-assert (lode-source-spec-p specification)
                   "a tagged source specification with a location is valid")
      (test-assert (equal specification (lode-source-spec-check specification))
                   "checking a valid specification returns it unchanged"))
    (test-assert (and (eq (lode-source-kind git) ':git)
                      (string= (lode-source-location git)
                               "github.com/example/autolith-planning")
                      (equal (lode-source-options git)
                             '(:ref (:tag "v1.0.0") :hash "efffff")))
                 "source accessors expose the kind, location, and options")
    (test-assert (equal (lode-source-options file) nil)
                 "a source specification may omit options"))
  (dolist (case
           (list
            (list "a non-list specification is invalid" nil)
            (list "a bare string is invalid" "(:git \"location\")")
            (list "a kind without a location is invalid" '(:git))
            (list "a non-keyword kind is invalid" '("git" "location"))
            (list "an empty location is invalid" '(:git ""))
            (list "a non-string location is invalid" '(:git 42))
            (list "an odd option plist is invalid" '(:git "location" :ref))
            (list "a non-keyword option key is invalid"
                  '(:git "location" "ref" "v1"))
            (list "a repeated option key is invalid"
                  '(:git "location" :ref nil :ref nil))
            (list "a dotted option list is invalid"
                  '(:git "location" :ref . "tail"))
            (list "a function option value is not portable data"
                  (list :git "location" :config (lambda () nil)))))
    (destructuring-bind (description specification) case
      (test-assert (not (lode-source-spec-p specification)) description)
      (test-assert
       (handler-case
           (progn (lode-source-spec-check specification) nil)
         (lode-declaration-error (condition)
           (eq (lode-declaration-error-field condition) ':source)))
       description)))
  nil)

(-> test-lode-declarations () null)
(defun test-lode-declarations ()
  "Test valid declarations, retained hooks, and detached source specifications."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (lode-declaration-tests--call-with-context
      #P"/tmp/opencode/init.lisp"
      (lambda ()
        (let* ((source (list :git  "github.com/example/autolith-planning"
                             :ref  (list :tag "v1.0.0")
                             :hash "efffff"))
               (hook   (lambda (lode) (declare (ignore lode))))
               (first  (declare-lode :system "autolith-planning"
                                     :source source
                                     :config hook))
               (second (declare-lode :system "autolith-utils"
                                     :source '(:http "https://example.com/lode.tar.gz"
                                               :digest "sha256:abc")
                                     :config 'identity))
               (third  (declare-lode :system "autolith-local"
                                     :source '(:file "/absolute/path"))))
          (test-assert (lode-declaration-p first)
                       "declare-lode returns a lode declaration")
          (test-assert (and (string= (lode-declaration-system first)
                                     "autolith-planning")
                            (equal (lode-declaration-source first) source)
                            (eq (lode-declaration-config first) hook)
                            (equal (lode-declaration-pathname first)
                                   #P"/tmp/opencode/init.lisp")
                            (eq (lode-declaration-registration-source first)
                                ':user))
                       "a declaration records its system, source, hook, file, and source")
          (test-assert (eq (lode-declaration-config second) 'identity)
                       "an fbound symbol is retained as the configuration hook")
          (test-assert (null (lode-declaration-config third))
                       "a declaration without a hook reports none")
          (test-assert (equal (mapcar #'lode-declaration-system
                                      (lode-declaration-list))
                              '("autolith-planning" "autolith-utils" "autolith-local"))
                       "declarations are appended in load order")
          (setf (second source) "github.com/example/changed")
          (setf (second (fourth source)) "v2.0.0")
          (test-assert (equal (lode-declaration-source first)
                              '(:git "github.com/example/autolith-planning"
                                :ref (:tag "v1.0.0")
                                :hash "efffff"))
                       "a declaration retains a detached source specification")
          (test-assert (not (eq source (lode-declaration-source first)))
                       "the stored source is not the caller's list"))))))
  nil)

(-> test-lode-declaration-trust-and-permissions () null)
(defun test-lode-declaration-trust-and-permissions ()
  "Test that lodes default to guest trust and accept only valid sandbox requests."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (lode-declaration-tests--call-with-context
      #P"/tmp/opencode/init.lisp"
      (lambda ()
        (flet ((record (&rest options)
                 (apply #'declare-lode :system "example" :source '(:file "/example") options)))
          (let* ((domain      (copy-seq "*.example.org"))
                 (permissions (list :network-domains (list domain)
                                    :read-roots      '("inputs")
                                    :write-roots     '("outputs")
                                    :allow-metadata-write '(".git")
                                    :reason          "Fetch project data."))
                 (guest       (record :permissions permissions))
                 (host        (record :trust ':host))
                 (status      (first (lode-status-entries))))
            (test-assert (and (eq (lode-declaration-trust guest) ':guest)
                              (eq (lode-status-entry-trust status) ':guest)
                              (equal (lode-status-entry-permissions status) permissions))
                         "The default guest declaration exposes its requested capabilities.")
            (test-assert (and (eq (lode-declaration-trust host) ':host)
                              (null (lode-declaration-permissions host)))
                         "Host execution requires explicit trust.")
            (setf (char domain 0) #\x)
            (test-assert (equal (getf (lode-declaration-permissions guest) ':network-domains)
                                '("*.example.org"))
                         "The retained permissions are detached from the input strings."))
          (test-assert (lode-declaration-tests--signals-p
                        (lambda () (record :trust ':other)) ':trust "example")
                       "An unknown trust tier is invalid.")
          (dolist (permissions '(:invalid (:read-roots) (:write-roots . "dir")
                                 (:read-roots ("")) (:write-roots "dir")
                                 (:unknown t) (:unrestricted-p nil :network :enabled)
                                 (:network :enabled :network :isolated)
                                 (:network :enabled :network-domains ("example.org"))
                                 (:network :enabled :reason "") (:network t)
                                 (:allow-metadata-write (".env"))
                                 (:network-domains ("example.*"))))
            (test-assert (lode-declaration-tests--signals-p
                          (lambda () (record :permissions permissions)) ':permissions "example")
                         (format nil "Invalid permissions were accepted: ~S" permissions))))))))
  nil)

(-> test-lode-declaration-validation () null)
(defun test-lode-declaration-validation ()
  "Test declaration field validation and structured failures."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (lode-declaration-tests--call-with-context
      #P"/tmp/opencode/init.lisp"
      (lambda ()
        (dolist (system (list nil "" 42))
          (test-assert
           (lode-declaration-tests--signals-p
            (lambda ()
              (declare-lode :system system :source '(:file "/absolute/path")))
            ':system
            nil)
           "an invalid system name fails with a structured condition"))
        (test-assert
         (handler-case
             (progn
               (declare-lode :system "invalid-source"
                             :source '(:git "location" :ref))
               nil)
           (lode-declaration-error (condition)
             (and (eq (lode-declaration-error-field condition) ':source)
                  (string= (lode-declaration-error-system condition)
                           "invalid-source")
                  (equal (lode-declaration-error-pathname condition)
                         #P"/tmp/opencode/init.lisp"))))
         "a source failure names the system, field, and declaration file")
        (dolist (config (list 42 "hook" 'lode-declaration-tests--unbound-hook))
          (test-assert
           (lode-declaration-tests--signals-p
            (lambda ()
              (declare-lode :system "invalid-config"
                            :source '(:file "/absolute/path")
                            :config config))
            ':config
            "invalid-config")
           "an invalid configuration hook fails with a structured condition"))
        (test-assert (null (lode-declaration-list))
                     "failed declarations leave the registry unchanged")))))
  nil)

(-> test-lode-declaration-outside-initialization () null)
(defun test-lode-declaration-outside-initialization ()
  "Test that declarations are rejected outside executable initialization."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (let ((*user-init-loading-p* nil)
           (*user-init-pathname*  nil))
       (test-assert
        (handler-case
            (progn
              (declare-lode :system "outside" :source '(:file "/absolute/path"))
              nil)
          (lode-declaration-error (condition)
            (eq (lode-declaration-error-field condition) ':context)))
        "a declaration outside initialization reports the context field"))
     (test-assert (null (lode-declaration-list))
                  "a rejected declaration is not recorded")))
  nil)

(-> test-lode-declaration-duplicates () null)
(defun test-lode-declaration-duplicates ()
  "Test that repeated declarations remain separate records."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (lode-declaration-tests--call-with-context
      #P"/tmp/opencode/init.lisp"
      (lambda ()
        (declare-lode :system "repeated"
                      :source '(:git "github.com/example/first"))
        (declare-lode :system "repeated"
                      :source '(:git "github.com/example/second"))
        (let ((declarations (lode-declaration-list)))
          (test-assert (= (length declarations) 2)
                       "repeated declarations remain separate records")
          (test-assert (equal (mapcar (lambda (declaration)
                                        (lode-source-location
                                         (lode-declaration-source declaration)))
                                      declarations)
                              '("github.com/example/first"
                                "github.com/example/second"))
                       "repeated declarations keep load order without a winner"))))))
  nil)

(-> test-lode-declaration-reload-removal () null)
(defun test-lode-declaration-reload-removal ()
  "Test that a declaration disappears when its initialization file is deleted."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (with-test-configuration (configuration)
       (configuration-ensure-directories configuration)
       (let ((pathname (configuration-user-init-path configuration)))
         (test-write-text
          pathname
          "(declare-lode :system \"reloadable\" :source '(:file \"/absolute/reloadable\"))")
         (user-init-load configuration)
         (test-assert
          (find "reloadable" (lode-declaration-list)
                :key #'lode-declaration-system :test #'string=)
          "loading an initialization file records its declaration")
         (delete-file pathname)
         (user-init-load configuration)
         (test-assert
          (null (find "reloadable" (lode-declaration-list)
                      :key #'lode-declaration-system :test #'string=))
          "reloading without the initialization file removes its declaration")))))
  nil)

(-> test-lode-declaration-reload-rollback () null)
(defun test-lode-declaration-reload-rollback ()
  "Test exact declaration and hook rollback after a failed reload."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (with-test-configuration (configuration)
       (configuration-ensure-directories configuration)
       (let ((pathname (configuration-user-init-path configuration)))
         (test-write-text
          pathname
          "(declare-lode :system \"kept\" :source '(:file \"/absolute/kept\") :config (lambda (lode) (declare (ignore lode))))")
         (user-init-load configuration)
         (let* ((kept (find "kept" (lode-declaration-list)
                            :key #'lode-declaration-system :test #'string=))
                (hook (and kept (lode-declaration-config kept))))
           (test-assert (and kept (functionp hook))
                        "a successful reload records the declaration and its hook")
           (test-write-text
            pathname
            "(progn
               (declare-lode :system \"transient\" :source '(:file \"/absolute/transient\"))
               (error \"broken lode reload\"))")
           (test-assert
            (handler-case
                (progn (user-init-load configuration) nil)
              (user-init-error () t))
            "a failing reload keeps the startup error boundary")
           (let ((declarations (lode-declaration-list)))
             (test-assert (and (= (length declarations) 1)
                               (eq (first declarations) kept))
                          "a failing reload restores the exact declaration object")
             (test-assert (eq (lode-declaration-config kept) hook)
                          "a failing reload preserves the exact configuration hook")
             (test-assert
              (null (find "transient" declarations
                          :key #'lode-declaration-system :test #'string=))
              "a failing reload does not retain its partial declaration")))))))
  nil)

(-> test-lode-declaration-lifecycle-participant () null)
(defun test-lode-declaration-lifecycle-participant ()
  "Test that the declaration participant resolves its current definitions."
  (lode-declaration-tests--call-with-empty-registry
   (lambda ()
     (lode-declaration-tests--call-with-context
      #P"/tmp/opencode/init.lisp"
      (lambda ()
        (let* ((declaration
                 (declare-lode :system "lifecycle"
                               :source '(:file "/absolute/lifecycle")))
               (participant
                 (find-if (lambda (registry)
                            (member declaration (registry-snapshot registry)
                                    :test #'eq))
                          *extension-registry-lifecycles*))
               (names     '(lode--registry-snapshot
                            lode--registry-restore
                            lode--remove-registration-source))
               (originals (mapcar #'symbol-function names))
               (events    nil))
          (test-assert participant
                       "a lifecycle participant snapshots the lode declarations")
          (unwind-protect
               (progn
                 (mapc (lambda (name callback)
                         (setf (symbol-function name) callback))
                       names
                       (list (lambda () (push ':snapshot events) ':current)
                             (lambda (snapshot)
                               (push (list ':restore snapshot) events))
                             (lambda (source)
                               (push (list ':remove source) events))))
                 (test-assert (eq (registry-snapshot participant) ':current)
                              "the participant uses the current snapshot definition")
                 (registry-remove-source participant ':user)
                 (registry-restore participant ':current)
                 (test-assert
                  (equal (reverse events)
                         '(:snapshot (:remove :user) (:restore :current)))
                  "the participant uses current removal and restoration definitions"))
            (mapc (lambda (name original)
                    (setf (symbol-function name) original))
                  names
                  originals)))))))
  nil)
