(in-package #:autolith)

;;;; -- Lode Verification Tests --

(-> lode-verification-tests--checkout (pathname) lode-checkout)
(defun lode-verification-tests--checkout (directory)
  "Return one fixture checkout rooted at DIRECTORY."
  (make-instance 'lode-checkout
                 :identity  (make-instance 'lode-identity
                                           :source "/verify"
                                           :commit "0123456789abcdef0123456789abcdef01234567")
                 :source    (list ':file (namestring directory))
                 :directory (uiop:ensure-directory-pathname directory)))

(-> lode-verification-tests--write-lode
    (pathname string &key (:source string) (:activate (option string))
     (:capabilities list) (:depends-on list) (:test-depends-on list))
    pathname)
(defun lode-verification-tests--write-lode
    (directory name &key (source "") activate capabilities depends-on test-depends-on)
  "Write one fixture lode named NAME under DIRECTORY and return its ASD pathname.
DEPENDS-ON names runtime dependencies. TEST-DEPENDS-ON names secondary test dependencies."
  (let ((asd         (merge-pathnames (format nil "~A.asd" name) directory))
        (test-system (concatenate 'string name "/tests")))
    (with-open-file (stream asd :direction        ':output
                               :if-exists         ':supersede
                               :if-does-not-exist ':create)
      (with-standard-io-syntax
        (prin1 (append (list 'asdf:defsystem name
                             :defsystem-depends-on '("autolith-asdf")
                             :class                'autolith-asdf:system
                             :components           '((:file "source")))
                       (when depends-on (list :depends-on depends-on))
                       (when activate (list :activate activate))
                       (when capabilities (list :capabilities capabilities))
                       (when test-depends-on
                         (list :in-order-to
                               (list (list 'asdf:test-op (list 'asdf:test-op test-system))))))
               stream)
        (terpri stream)
        (when test-depends-on
          (prin1 (list 'asdf:defsystem test-system
                       :depends-on (cons name test-depends-on))
                 stream)
          (terpri stream))))
    (with-open-file (stream (merge-pathnames "source.lisp" directory)
                            :direction         ':output
                            :if-exists         ':supersede
                            :if-does-not-exist ':create)
      (format stream "(defpackage #:~A (:use #:cl) (:export #:activate))~%(in-package #:~A)~%~A~%"
              name name source))
    asd))

(-> test-lode-verification-compile-failure () null)
(defun test-lode-verification-compile-failure ()
  "Test that a compile failure fails the load step and blocks enable."
  (with-test-configuration (configuration root)
    (let* ((directory (ensure-directories-exist (merge-pathnames "bad/" root)))
           (checkout  (lode-verification-tests--checkout directory)))
      (lode-verification-tests--write-lode directory "bad-lode"
                                           :source "(defun broken (")
      (let* ((report (lode-verify configuration checkout "bad-lode"))
             (step   (lode-verification-step report :load)))
        (test-assert (eq (lode-verification-step-status step) ':failed)
                     "a compile failure fails the load step")
        (test-assert (lode-verification-blocking-p report)
                     "a failed verification blocks enabling the lode")
        (test-assert (eq (lode-verification-step-status
                          (lode-verification-step report :test))
                         ':skipped)
                     "the test step is skipped after a failed load")))))

(-> test-lode-verification-activation-probe () null)
(defun test-lode-verification-activation-probe ()
  "Test that a loadable lode passes its activation probe."
  (with-test-configuration (configuration root)
    (let* ((directory (ensure-directories-exist (merge-pathnames "good/" root)))
           (checkout  (lode-verification-tests--checkout directory)))
      (lode-verification-tests--write-lode
       directory "good-lode"
       :source       "(defun activate (context) (declare (ignore context)) (lambda () nil))"
       :activate     "good-lode:activate"
       :capabilities '("tool"))
      (let ((report (lode-verify configuration checkout "good-lode")))
        (test-assert (lode-verification-passed-p report)
                     "a loadable lode passes verification")
        (test-assert (uiop:directory-exists-p
                      (merge-pathnames "plugins/verify/"
                                       (config :cache-root configuration)))
                     "verification creates its disposable worker directory below the cache root")
        (test-assert (eq (lode-verification-step-status
                          (lode-verification-step report :load))
                         ':ok)
                     "the load step passes")
        (test-assert (eq (lode-verification-step-status
                          (lode-verification-step report :activation))
                         ':ok)
                     "the activation probe runs the entry point")
        (test-assert (eq (lode-verification-step-status
                          (lode-verification-step report :test))
                         ':skipped)
                     "a system without a test-op skips the test step")))))

(-> test-lode-verification-dependency-names () null)
(defun test-lode-verification-dependency-names ()
  "Test that a dependency entry yields every system name it names."
  (flet ((names (entry) (lode-verification--dependency-names entry)))
    (test-assert (equal (names "alexandria") '("alexandria"))
                 "a string entry names its system")
    (test-assert (equal (names 'alexandria) '("ALEXANDRIA"))
                 "a symbol entry names its system")
    (test-assert (equal (names '(:version "alexandria" "1.0")) '("alexandria"))
                 "a version entry names the versioned system")
    (test-assert (equal (names '(:feature :sbcl "alexandria")) '("alexandria"))
                 "a feature entry names its dependency")
    (test-assert (equal (names '(:feature :sbcl (:version "alexandria" "1.0")))
                        '("alexandria"))
                 "a feature entry names a nested version dependency")
    (test-assert (equal (names '(:feature :sbcl "alexandria" "bordeaux-threads"))
                        '("alexandria" "bordeaux-threads"))
                 "a feature entry names every dependency")
    (test-assert (null (names '(:require :sb-posix)))
                 "a require entry names no system")
    (test-assert (null (names '(:feature :sbcl)))
                 "a feature entry without a dependency names no system and no NIL symbol"))
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((manifest (merge-pathnames "feature-lode.asd" root)))
      (with-open-file (stream manifest
                              :direction         ':output
                              :if-exists         ':supersede
                              :if-does-not-exist ':create)
        (format stream "(asdf:defsystem \"feature-lode\" :defsystem-depends-on (\"autolith-asdf\") :depends-on (\"alexandria\" (:version \"cl-ppcre\" \"2.0\") (:feature :sbcl \"bordeaux-threads\" \"trivia\") (:require :sb-posix)))~%"))
      (test-assert (equal (lode-verification--manifest-dependency-names manifest)
                          '("alexandria" "cl-ppcre" "bordeaux-threads" "trivia"
                            "autolith-asdf"))
                   "a manifest yields every name its entries declare"))))

(-> test-lode-verification-external-dependency () null)
(defun test-lode-verification-external-dependency ()
  "Test that verification resolves runtime and secondary test dependencies."
  (with-test-configuration (configuration root)
    (let* ((directory (ensure-directories-exist (merge-pathnames "external/" root)))
           (checkout  (lode-verification-tests--checkout directory)))
      (lode-verification-tests--write-lode
       directory "external-lode"
       :depends-on      '("alexandria")
       :test-depends-on '("fiveam")
       :source          "(defun biggest (items) (alexandria:extremum items #'>))")
      (let ((report (lode-verify configuration checkout "external-lode")))
        (test-assert (lode-verification-passed-p report)
                     "A lode with external dependencies passes verification.")
        (dolist (name '(:load :test))
          (test-assert (eq (lode-verification-step-status
                            (lode-verification-step report name))
                          ':ok)
                       "The worker resolves the declared runtime and test dependencies."))))))

(-> test-lode-verification-feature-dependency () null)
(defun test-lode-verification-feature-dependency ()
  "Test that a lode manifest rejects a raw :feature dependency entry."
  (with-test-configuration (configuration root)
    (let* ((directory (ensure-directories-exist (merge-pathnames "feature/" root)))
           (checkout  (lode-verification-tests--checkout directory)))
      (lode-verification-tests--write-lode
       directory "feature-lode"
       :depends-on '((:feature :sbcl "alexandria"))
       :source     "(defun biggest (items) (alexandria:extremum items #'>))")
      (let ((report (lode-verify configuration checkout "feature-lode")))
        (test-assert (not (lode-verification-passed-p report))
                     "a raw feature entry blocks verification")
        (test-assert (eq (lode-verification-step-status
                          (lode-verification-step report :load))
                         ':failed)
                     "the load step reports the manifest shape error")))))
