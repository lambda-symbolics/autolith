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
    (pathname string &key (:source string) (:activate (option string)) (:capabilities list))
    pathname)
(defun lode-verification-tests--write-lode
    (directory name &key (source "") activate capabilities)
  "Write one fixture lode named NAME under DIRECTORY and return its ASD pathname."
  (let ((asd (merge-pathnames (format nil "~A.asd" name) directory)))
    (with-open-file (stream asd :direction          ':output
                                 :if-exists         ':supersede
                                 :if-does-not-exist ':create)
      (with-standard-io-syntax
        (prin1 (append (list 'asdf:defsystem name
                             :defsystem-depends-on '("autolith-asdf")
                             :class                'autolith-asdf:system
                             :components           '((:file "source")))
                       (when activate (list :activate activate))
                       (when capabilities (list :capabilities capabilities)))
               stream)
        (terpri stream)))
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
