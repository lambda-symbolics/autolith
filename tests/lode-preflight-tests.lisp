(in-package #:autolith)

;;;; -- Lode Preflight Tests --

(-> lode-preflight-tests--checkout (pathname) lode-checkout)
(defun lode-preflight-tests--checkout (directory)
  "Return one fixture checkout rooted at DIRECTORY."
  (make-instance 'lode-checkout
                 :identity  (make-instance 'lode-identity
                                           :source "/fixture"
                                           :commit "0123456789abcdef0123456789abcdef01234567")
                 :source    '(:git "/fixture" :ref (:tag "v1"))
                 :directory (uiop:ensure-directory-pathname directory)))

(-> lode-preflight-tests--write-manifest
    (pathname string &key (:system-name (option string))
                          (:class (option (or string symbol)))
                          (:defsystem-depends-on list)
                          (:options list)
                          (:extra-forms list))
    pathname)
(defun lode-preflight-tests--write-manifest
    (directory name
     &key system-name class
          (defsystem-depends-on '("autolith-asdf"))
          options extra-forms)
  "Write a fixture ASD manifest named NAME under DIRECTORY and return its pathname.

SYSTEM-NAME overrides the declared system name, CLASS overrides the declared
system class, and OPTIONS are appended to the defsystem form. EXTRA-FORMS are
written as further top-level source lines. A :components option also writes
DEMO.LISP."
  (let ((path (merge-pathnames (format nil "~A.asd" name) directory)))
    (with-open-file (stream path :direction           ':output
                                   :if-exists         ':supersede
                                   :if-does-not-exist ':create)
      (with-standard-io-syntax
        (prin1 (append (list 'asdf:defsystem (or system-name name)
                             :defsystem-depends-on defsystem-depends-on
                             :class                (or class 'autolith-asdf:system))
                       options)
               stream)
        (terpri stream)
        (dolist (form extra-forms)
          (write-line form stream))))
    (when (member :components options)
      (with-open-file (stream (merge-pathnames "demo.lisp" directory)
                              :direction         ':output
                              :if-exists         ':supersede
                              :if-does-not-exist ':create)
        (write-line "(defpackage #:demo (:use #:cl))" stream)))
    path))

(-> test-lode-preflight-valid-manifest () null)
(defun test-lode-preflight-valid-manifest ()
  "Test that one complete manifest yields the documented preflight record."
  (with-test-configuration (configuration root)
    (let* ((directory (ensure-directories-exist (merge-pathnames "checkout/" root)))
           (manifest-directory
             (ensure-directories-exist (merge-pathnames "lodes/demo/" directory))))
      (with-open-file (stream (merge-pathnames "VERSION" directory)
                              :direction ':output :if-exists ':supersede)
        (write-line "1.2.0" stream))
      (lode-preflight-tests--write-manifest
       manifest-directory "demo-lode"
       :class       "autolith-asdf:system"
       :options     '(:version (:read-file-line "../../VERSION")
                      :description "A repository lode with a secondary test system."
                      :serial t
                      :in-order-to ((asdf:test-op (asdf:test-op "demo-lode/tests")))
                      :depends-on ("plain-lib"
                                   (:version "versioned-lib" "2.0")
                                   ("sourced-lib" :git "/local/path" :ref (:tag "v3")
                                    :hash "abcdef1234567890" :version "3.0"))
                      :activate "demo:activate"
                      :capabilities (:tools "skills")
                      :activation-depends-on ("other-lode")
                      :components ((:file "demo")))
       :extra-forms '("(asdf:defsystem \"demo-lode/tests\" :depends-on (\"demo-lode\"))"))
      (let ((record (lode-preflight configuration
                                    (lode-preflight-tests--checkout directory)
                                    "demo-lode")))
        (test-assert (lode-preflight-record-p record)
                     "a valid manifest produces a complete preflight record")
        (test-assert (uiop:directory-exists-p
                      (merge-pathnames "plugins/preflight/"
                                       (config :cache-root configuration)))
                     "preflight creates its disposable worker directory below the cache root")
        (test-assert (equal (getf (rest record) :name) "demo-lode")
                   "the record names the requested system")
        (test-assert (equal (getf (rest record) :system-version) "1.2.0")
                   "the record carries the declared version")
        (test-assert (equal (getf (rest record) :activate) "demo:activate")
                   "the record carries the activation entry point")
        (test-assert (equal (getf (rest record) :capabilities) '(:tools "skills"))
                   "the record carries the declared capabilities")
        (test-assert (equal (getf (rest record) :activation-depends-on) '("other-lode"))
                   "the record carries the activation order")
        (test-assert (equal (getf (rest record) :dependencies)
                          '((:dependency :name "plain-lib" :form :plain)
                            (:dependency :name "versioned-lib" :form :versioned
                             :version "2.0")
                            (:dependency :name "sourced-lib" :form :sourced
                             :source  (:git      "/local/path"
                                           :ref  (:tag "v3")
                                           :hash "abcdef1234567890")
                             :version "3.0")))
                    "each dependency entry is portable data")))))

(-> test-lode-preflight-invalid-manifests () null)
(defun test-lode-preflight-invalid-manifests ()
  "Test that every malformed manifest fails preflight in the manifest stage."
  (with-test-configuration (configuration root)
    (let ((cases
            (list
             (list "a manifest that declares another system"
                   :system-name "other")
             (list "a duplicate primary system"
                   :extra-forms '("(asdf:defsystem \"demo-lode\")"))
             (list "an unrelated additional system"
                   :extra-forms '("(asdf:defsystem \"other\")"))
             (list "an unsupported DEFSYSTEM option"
                   :options '(:bogus t))
             (list "the plain ASDF system class"
                   :class 'asdf:system)
             (list "a different defsystem dependency"
                   :defsystem-depends-on '("something-else"))
             (list "an odd DEFSYSTEM option plist"
                   :options '(:version))
             (list "a capability that is neither a keyword nor a string"
                   :options '(:capabilities (42))))))
      (loop for (description . arguments) in cases
            for index from 1
            do (let ((directory
                       (ensure-directories-exist
                        (merge-pathnames (format nil "case-~D/" index) root))))
                 (apply #'lode-preflight-tests--write-manifest
                        directory "demo-lode" arguments)
                 (let ((condition
                         (handler-case
                             (progn (lode-preflight
                                     configuration
                                     (lode-preflight-tests--checkout directory)
                                     "demo-lode")
                                    nil)
                           (lode-preflight-error (condition) condition))))
                   (test-assert (and condition
                                     (eq (lode-preflight-error-stage condition) ':manifest))
                                description)))))
    (let ((directory (ensure-directories-exist (merge-pathnames "absent/" root))))
      (let ((condition
              (test-call-with-function-replacements
               (list (list 'lode-preflight--run-worker
                           (lambda (&rest arguments)
                             (declare (ignore arguments))
                             (error "The preflight worker must not run without a manifest."))))
               (lambda ()
                 (handler-case
                     (progn (lode-preflight
                             configuration
                             (lode-preflight-tests--checkout directory)
                             "demo-lode")
                            nil)
                   (lode-preflight-error (condition) condition))))))
        (test-assert (and condition
                          (eq (lode-preflight-error-stage condition) ':manifest))
                     "a checkout without an ASD fails before any child process runs")))))

(-> test-lode-preflight-worker-failures () null)
(defun test-lode-preflight-worker-failures ()
  "Test that a worker exit and a missing worker result fail in their own stages."
  (with-test-configuration (configuration root)
    (let ((directory (ensure-directories-exist (merge-pathnames "checkout/" root))))
      (lode-preflight-tests--write-manifest directory "demo-lode"
                                            :options '(:version "1.0.0"))
      (let ((checkout (lode-preflight-tests--checkout directory)))
        (let ((condition
                (test-call-with-function-replacements
                 (list (list 'lode-preflight--run-worker
                             (lambda (&rest arguments)
                               (declare (ignore arguments))
                               (values 2 "" "boom" ':exited))))
                 (lambda ()
                   (handler-case
                       (progn (lode-preflight configuration checkout "demo-lode") nil)
                     (lode-preflight-error (condition) condition))))))
          (test-assert (and condition
                            (eq (lode-preflight-error-stage condition) ':worker))
                       "a nonzero worker exit fails in the worker stage")
          (test-assert (let ((detail (and condition
                                         (lode-preflight-error-detail condition))))
                         (and detail (search "boom" detail)))
                       "the worker failure keeps its error output as detail"))
        (let ((condition
                (test-call-with-function-replacements
                 (list (list 'lode-preflight--run-worker
                             (lambda (&rest arguments)
                               (declare (ignore arguments))
                               (values 0 "" "" ':exited))))
                 (lambda ()
                   (handler-case
                       (progn (lode-preflight configuration checkout "demo-lode") nil)
                     (lode-preflight-error (condition) condition))))))
          (test-assert (and condition
                            (eq (lode-preflight-error-stage condition) ':result))
                       "a worker without a result fails in the result stage"))))))

(-> test-lode-preflight-active-image-isolation () null)
(defun test-lode-preflight-active-image-isolation ()
  "Test that manifest code never runs and never registers in the active image."
  (with-test-configuration (configuration root)
    (let ((directory (ensure-directories-exist (merge-pathnames "checkout/" root))))
      (lode-preflight-tests--write-manifest
       directory "sentinel-lode"
       :options     '(:version "1.0.0")
       :extra-forms '("(defparameter cl-user::*lode-preflight-sentinel* t)"))
      (let ((record (lode-preflight configuration
                                    (lode-preflight-tests--checkout directory)
                                    "sentinel-lode")))
        (test-assert (lode-preflight-record-p record)
                     "the sentinel manifest preflights successfully")
        (test-assert (not (boundp 'cl-user::*lode-preflight-sentinel*))
                     "manifest forms never evaluate in the active image")
        (test-assert (null (asdf:registered-system "sentinel-lode"))
                     "the candidate system never registers in the active image")))))

(-> test-lode-preflight-record-validation () null)
(defun test-lode-preflight-record-validation ()
  "Test the strict portable record predicate against malformed records."
  (let ((valid '(:lode-preflight
                 :version 1
                 :name "demo-lode"
                 :system-version "1.0.0"
                 :dependencies ((:dependency :name "plain-lib" :form :plain))
                 :activate nil
                 :capabilities (:tools "skills")
                 :activation-depends-on ("other-lode"))))
    (labels ((record-without (key)
               "Return VALID without KEY."
               (loop for (name value) on valid by #'(lambda (tail) (rest (rest tail)))
                     unless (eq name key)
                       append (list name value)))

             (record-with (key value)
               "Return VALID with KEY bound to VALUE."
               (loop for (name current) on valid by #'(lambda (tail) (rest (rest tail)))
                     append (if (eq name key)
                                (list name value)
                                (list name current)))))
      (test-assert (lode-preflight-record-p valid)
                   "one complete record satisfies the predicate")
      (dolist (case
                (list
                 (list "no record at all" nil)
                 (list "a record without any key" '(:lode-preflight))
                 (list "a record without a name" (record-without :name))
                 (list "an unsupported record version" (record-with :version 2))
                 (list "an extra record key" (append valid '(:extra t)))
                 (list "a non-string name" (record-with :name 42))
                 (list "a non-string activation" (record-with :activate 42))
                 (list "a non-keyword capability"
                       (record-with :capabilities '(:tools 42)))
                 (list "a dependency entry with a non-string name"
                       (record-with :dependencies '((:dependency :name 42 :form :plain))))
                 (list "a dependency entry with an unknown form"
                       (record-with :dependencies '((:dependency :name "plain-lib"
                                                     :form       :unknown))))
                 (list "an activation dependency that is not a string"
                       (record-with :activation-depends-on '("a" 7)))))
        (destructuring-bind (description value) case
          (test-assert (not (lode-preflight-record-p value)) description))))))

(-> lode-preflight-tests--write-dependency (pathname string) null)
(defun lode-preflight-tests--write-dependency (directory name)
  "Write one dependency system NAME under DIRECTORY with its source file below a module.

Every such dependency names its only source file SHARED.LISP, so two of them hold
same-named source files in different directories."
  (let ((module (ensure-directories-exist
                 (merge-pathnames (format nil "~A/" name) directory))))
    (with-open-file (stream (merge-pathnames (format nil "~A.asd" name) directory)
                            :direction         ':output
                            :if-exists         ':supersede
                            :if-does-not-exist ':create)
      (with-standard-io-syntax
        (prin1 (list 'asdf:defsystem name
                     :components (list (list :module     name
                                             :components '((:file "shared")))))
               stream)
        (terpri stream)))
    (with-open-file (stream (merge-pathnames "shared.lisp" module)
                            :direction         ':output
                            :if-exists         ':supersede
                            :if-does-not-exist ':create)
      (format stream
              "(defpackage #:~A (:use #:cl) (:export #:fasl-path))~%(in-package #:~A)~%(defparameter *fasl-path* (or *load-truename* #P\"\"))~%(defun fasl-path () (namestring *fasl-path*))~%"
              name name))))

(-> lode-preflight-tests--write-twin-lode (pathname) null)
(defun lode-preflight-tests--write-twin-lode (directory)
  "Write a lode under DIRECTORY that depends on two same-named source files."
  (with-open-file (stream (merge-pathnames "twin-lode.asd" directory)
                          :direction         ':output
                          :if-exists         ':supersede
                          :if-does-not-exist ':create)
    (with-standard-io-syntax
      (prin1 '(asdf:defsystem "twin-lode"
                :defsystem-depends-on ("autolith-asdf")
                :class                autolith-asdf:system
                :version              "1.0.0"
                :depends-on           ("dup-a" "dup-b")
                :components           ((:file "source")))
             stream)
      (terpri stream)))
  (with-open-file (stream (merge-pathnames "source.lisp" directory)
                          :direction         ':output
                          :if-exists         ':supersede
                          :if-does-not-exist ':create)
    (format stream
              "(defpackage #:twin-lode (:use #:cl))~%(in-package #:twin-lode)~%(eval-when (:load-toplevel :execute)~%  (let ((first  (dup-a:fasl-path))~%        (second (dup-b:fasl-path)))~%    (unless (string/= first second)~%      (error \"The worker compiled two same-named sources to the FASL ~~A.\" first))))~%")))

(-> test-lode-preflight-distinct-dependency-fasls () null)
(defun test-lode-preflight-distinct-dependency-fasls ()
  "Test that same-named dependency sources keep distinct FASL outputs in the worker."
  (with-test-configuration (configuration root)
    (let* ((directory (ensure-directories-exist (merge-pathnames "twins/" root)))
           (checkout  (lode-preflight-tests--checkout directory)))
      (lode-preflight-tests--write-dependency directory "dup-a")
      (lode-preflight-tests--write-dependency directory "dup-b")
      (lode-preflight-tests--write-twin-lode directory)
      (let* ((report (lode-verify configuration checkout "twin-lode"))
             (step   (lode-verification-step report :load)))
        (test-assert (eq (lode-verification-step-status step) ':ok)
                     (format nil "two same-named dependency sources keep distinct FASLs in the worker~@[: ~A~]"
                             (lode-verification-step-report step)))
        (test-assert (lode-verification-passed-p report)
                     "a lode with same-named dependency sources verifies")))))
