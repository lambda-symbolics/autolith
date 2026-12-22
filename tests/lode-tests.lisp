(in-package #:autolith)

;;;; -- Lode Tests --

(-> lode-tests--identity (string &key (:source string)) lode-identity)
(defun lode-tests--identity (commit &key source)
  "Return one resolved lode identity for the tests."
  (make-instance 'lode-identity :source source :commit commit))

(-> lode-tests--lock-form () list)
(defun lode-tests--lock-form ()
  "Return one complete lock form with requirers, strengths, and rejected alternatives."
  '(:plugins-lock
    :version 2
    :records
    ((:record
      :name "utils"
      :kind      :git
      :location  "github.com/example/utils"
      :revision  "a91c04f0"
      :version   "1.1.0"
      :checkout  "plugins/checkouts/github-com-example-utils-a91c04f0/"
      :requirers ((:requirer :scope :user :requester nil :min-version "1.0.0")
                  (:requirer :scope :plugin :requester "demo" :min-version "1.1.0"))
      :strengths ("1.0.0" "1.1.0")
      :rejected  ((:rejected
                   :revision "ccc333"
                   :version "1.0.0"
                   :reason  "A higher version than 1.0.0 satisfies the same requirements."))))))

(-> test-lode-identity () null)
(defun test-lode-identity ()
  "Test lode identity accessors and printed form."
  (let ((identity (lode-tests--identity "a91c04f0"
                                        :source "github.com/example/utils")))
    (test-assert (string= (lode-identity-source identity)
                          "github.com/example/utils")
                 "the identity carries its source")
    (test-assert (string= (lode-identity-commit identity) "a91c04f0")
                 "the identity carries its resolved commit")
    (let ((printed (prin1-to-string identity)))
      (test-assert (and (search "github.com/example/utils" printed)
                        (search "a91c04f0" printed))
                   "the printed identity names its source and commit"))))

(-> test-lode-store-paths () null)
(defun test-lode-store-paths ()
  "Test that lode storage uses the configured directory categories."
  (with-test-configuration (configuration)
    (let* ((identity      (lode-tests--identity "a91c04f0"
                                               :source "github.com/example/utils"))
           (root          (lode-store-root configuration))
           (checkout-root (lode-store-checkout-root configuration))
           (checkout      (lode-store-checkout-directory configuration identity)))
      (test-assert (equal root (merge-pathnames "plugins/" (config :data-root configuration)))
                   "the lode source store is below the data root")
      (test-assert (equal checkout-root (merge-pathnames "checkouts/" root))
                   "checkouts have a dedicated subdirectory")
      (test-assert (equal (lode-store-checkout-name identity)
                          "github-com-example-utils-a91c04f0")
                   "the checkout name is a readable source and commit slug")
      (test-assert (equal checkout
                          (merge-pathnames "github-com-example-utils-a91c04f0/" checkout-root))
                   "the checkout path is computed from the identity")
      (dolist (entry (list (list (lode-lock-path configuration)
                                ':config-root "plugins.lock")
                          (list (lode-state-file configuration)
                                ':config-root "plugins.sexp")
                          (list (lode-change-root configuration "example")
                                ':data-root "lodes/example/")))
        (destructuring-bind (actual key relative) entry
          (test-assert (equal actual (merge-pathnames relative (config key configuration)))
                       "lode configuration and source changes use their configured roots")))
      (test-assert (not (uiop:directory-exists-p checkout))
                   "computing a checkout path does not create it"))))

(-> lode-tests--plist-without (list keyword) list)
(defun lode-tests--plist-without (plist key)
  "Return PLIST without KEY and its value."
  (loop for (name value) on plist by #'(lambda (tail) (rest (rest tail)))
        unless (eq name key)
          append (list name value)))

(-> lode-tests--lock-record () list)
(defun lode-tests--lock-record ()
  "Return the single resolved record form of the test lock."
  (first (getf (rest (lode-tests--lock-form)) ':records)))

(-> test-lode-lock-format () null)
(defun test-lode-lock-format ()
  "Test the literal lode lock form and malformed shapes."
  (let ((form (lode-tests--lock-form)))
    (test-assert (lode-lock-form-p form)
                 "the complete lock form is supported")
    (test-assert (equal form (lode-lock->form (form->lode-lock form)))
                 "the lock form round-trips through the data model")
    (let* ((lock   (form->lode-lock form))
           (record (lode-lock-record-find lock "utils")))
      (test-assert (and record
                        (string= (lode-lock-record-name record) "utils")
                        (equal (lode-lock-record-checkout record)
                               "plugins/checkouts/github-com-example-utils-a91c04f0/"))
                   "a record is found by lode name")
      (test-assert (and (string= (lode-lock-record-revision record) "a91c04f0")
                        (string= (lode-lock-record-version record) "1.1.0")
                        (eq (lode-lock-record-kind record) ':git)
                        (string= (lode-lock-record-location record)
                                 "github.com/example/utils"))
                   "the record keeps its source, revision, and version")
      (test-assert (equal (mapcar #'lode-lock-requirer-scope
                                  (lode-lock-record-requirers record))
                          '(:user :plugin))
                   "the record keeps its requirers")
      (test-assert (string= (lode-lock-requirer-requester
                             (second (lode-lock-record-requirers record)))
                            "demo")
                   "a lode-scope requirer keeps its requester")
      (test-assert (equal (lode-lock-record-strengths record)
                          '("1.0.0" "1.1.0"))
                   "the record keeps the satisfied strengths")
      (let ((rejection (first (lode-lock-record-rejected record))))
        (test-assert (and rejection
                          (string= (lode-lock-rejection-revision rejection) "ccc333")
                          (string= (lode-lock-rejection-version rejection) "1.0.0")
                          (search "higher version"
                                  (lode-lock-rejection-reason rejection)))
                     "the record keeps the rejected alternative with its reason")))
    (let* ((record        (lode-tests--lock-record))
           (no-revision   (lode-tests--plist-without record ':revision))
           (bad-requirers (let ((copy (copy-tree record)))
                            (setf (getf (rest copy) ':requirers)
                                  '((:requirer :scope :plugin
                                     :requester nil
                                     :min-version "1.1.0")))
                            copy))
           (bad-rejection (let ((copy (copy-tree record)))
                            (setf (getf (rest copy) ':rejected)
                                  '((:rejected :revision "ccc333" :version "1.0.0")))
                            copy)))
      (dolist (case
               (list
                (list "a wrong top-level tag is rejected"
                      '(:plugin-lock :version 2 :records nil))
                (list "an unsupported lock version is rejected"
                      (list :plugins-lock :version 1 :records nil))
                (list "a missing record list is rejected"
                      (list :plugins-lock :version 2))
                (list "a non-list record list is rejected"
                      (list :plugins-lock :version 2 :records 3))
                (list "a record without a revision is rejected"
                      (list :plugins-lock :version 2 :records (list no-revision)))
                (list "duplicate record names are rejected"
                      (list :plugins-lock :version 2 :records (list record record)))
                (list "a lode-scope requirer without a requester is rejected"
                      (list :plugins-lock :version 2 :records (list bad-requirers)))
                (list "a rejection without a reason is rejected"
                      (list :plugins-lock :version 2 :records (list bad-rejection)))))
        (destructuring-bind (description form) case
          (test-assert (not (lode-lock-form-p form)) description))))))

(-> test-lode-lock-file () null)
(defun test-lode-lock-file ()
  "Test lock reading, missing files, writing, and typed malformed conditions."
  (with-test-configuration (configuration)
    (let ((pathname (lode-lock-path configuration))
          (form     (lode-tests--lock-form)))
      (test-assert (lode-lock-empty-p (lode-lock-read pathname))
                   "a missing lock reads as empty")
      (lode-lock-write (form->lode-lock form) pathname)
      (test-assert (probe-file pathname)
                   "the writer publishes plugins.lock")
      (test-assert (equal (lode-lock->form (lode-lock-read pathname)) form)
                   "the written lock reads back as the same form")
      (lode-lock-save configuration (make-instance 'lode-lock))
      (test-assert (lode-lock-empty-p (lode-lock-load configuration))
                   "an empty lock round-trips")
      (snapshot-write pathname '(:plugins-lock :version 2 :records 3))
      (test-assert
       (handler-case
           (progn (lode-lock-read pathname) nil)
         (lode-lock-format-error (condition)
           (and (eq (lode-lock-error-operation condition) ':read)
                (equal (lode-lock-error-pathname condition) pathname)
                (stringp (lode-lock-format-error-reason condition))
                (not (null (lode-lock-format-error-form condition))))))
       "malformed lock data raises a typed condition with structured data")
      (snapshot-write-text pathname "(:plugins-lock")
      (test-assert
       (handler-case
           (progn (lode-lock-read pathname) nil)
         (lode-lock-error (condition)
           (and (eq (lode-lock-error-operation condition) ':read)
                (equal (lode-lock-error-pathname condition) pathname)
                (not (null (lode-lock-error-cause condition))))))
       "unreadable lock data raises a typed read condition"))))
