(in-package #:autolith)

;;;; -- Lode Tests --

(-> lode-tests--identity (string &key (:source string)) lode-identity)
(defun lode-tests--identity (commit &key source)
  "Return one resolved lode identity for the tests."
  (make-instance 'lode-identity :source source :commit commit))

(-> lode-tests--lock-form () list)
(defun lode-tests--lock-form ()
  "Return one complete lock form with a dependency, a winner, and a conflict."
  '(:plugins-lock
    :version 1
    :plugins
    ((:plugin
      :name "utils"
      :source   "github.com/example/utils"
      :ref      (:tag "v1.1.0")
      :commit   "a91c04f0"
      :checkout "plugins/checkouts/github-com-example-utils-a91c04f0/"
      :dependencies
      ((:dependency
        :name "logging"
        :source "github.com/example/logging"
        :commit "bbb222"))
      :winner
      (:requirement
       :scope :user
       :requester nil
       :source "github.com/example/utils"
       :ref    (:tag "v1.1.0")
       :commit "a91c04f0")
      :conflicts
      ((:conflict
        :loser
        (:requirement
         :scope :plugin
         :requester "demo"
         :source "github.com/example/utils"
         :ref    (:tag "v1.0.0")
         :commit "ccc333")
        :winner
        (:requirement
         :scope :user
         :requester nil
         :source "github.com/example/utils"
         :ref    (:tag "v1.1.0")
         :commit "a91c04f0")))))))

(-> test-lode-identity () null)
(defun test-lode-identity ()
  "Test lode identity equality, portable form, and printed form."
    (let* ((identity     (lode-tests--identity "a91c04f0"
                                                 :source "github.com/example/utils"))
           (same         (lode-tests--identity "a91c04f0"
                                                 :source "github.com/example/utils"))
           (other-commit (lode-tests--identity "0badc0de"
                                                 :source "github.com/example/utils"))
           (other-source (lode-tests--identity "a91c04f0"
                                                 :source "github.com/example/fork")))
     (test-assert (lode-identity-p identity)
                  "a lode identity is a lode identity")
     (test-assert (lode-identity-equal-p identity same)
                  "equal source and commit define identity equality")
     (test-assert (not (lode-identity-equal-p identity other-commit))
                  "a different commit is a different identity")
     (test-assert (not (lode-identity-equal-p identity other-source))
                  "a different source is a different identity")
     (test-assert (not (lode-identity-equal-p identity nil))
                  "a non-identity is never equal")
     (test-assert (equal (lode-identity->form identity)
                         '(:plugin-identity
                           :source "github.com/example/utils"
                           :commit "a91c04f0"))
                  "the identity form is readable sexp data")
     (let ((printed (prin1-to-string identity)))
       (test-assert (and (search "github.com/example/utils" printed)
                         (search "a91c04f0" printed))
                    "the printed identity names its source and commit"))))

(-> test-lode-store-paths () null)
(defun test-lode-store-paths ()
  "Test the lode store layout without creating directories."
  (with-test-configuration (configuration)
      (let* ((identity      (lode-tests--identity "a91c04f0"
                                                    :source "github.com/example/utils"))
             (root          (lode-store-root configuration))
             (checkout-root (lode-store-checkout-root configuration))
             (checkout      (lode-store-checkout-directory configuration identity)))
       (test-assert (equal (namestring root)
                           (namestring (merge-pathnames
                                        "plugins/"
                                        (config :state-root configuration))))
                    "the lode store is below the state root")
       (test-assert (equal (namestring checkout-root)
                           (namestring (merge-pathnames "checkouts/" root)))
                    "checkouts have a dedicated subdirectory")
       (test-assert (equal (lode-store-checkout-name identity)
                           "github-com-example-utils-a91c04f0")
                    "the checkout name is a readable source and commit slug")
       (test-assert (equal (namestring checkout)
                           (namestring (merge-pathnames
                                        "github-com-example-utils-a91c04f0/"
                                        checkout-root)))
                    "the checkout path is computed from the identity")
       (test-assert (not (uiop:directory-exists-p checkout))
                    "computing a checkout path does not create it"))))

(-> test-lode-lock-format () null)
(defun test-lode-lock-format ()
  "Test the literal lode lock form and malformed shapes."
  (let ((form (lode-tests--lock-form)))
    (test-assert (lode-lock-form-p form)
                 "the complete lock form is supported")
    (test-assert (equal form (lode-lock->form (form->lode-lock form)))
                 "the lock form round-trips through the data model")
    (let* ((lock  (form->lode-lock form))
           (entry (lode-lock-entry-find lock "utils")))
      (test-assert (and entry
                        (string= (lode-lock-entry-name entry) "utils")
                        (equal (lode-lock-entry-checkout entry)
                               "plugins/checkouts/github-com-example-utils-a91c04f0/"))
                   "an entry is found by lode name")
      (test-assert (and (= (length (lode-lock-entry-dependencies entry)) 1)
                        (string= (lode-lock-dependency-name
                                  (first (lode-lock-entry-dependencies entry)))
                                 "logging"))
                   "the entry records its transitive dependency edge")
      (test-assert (and (lode-lock-entry-winner entry)
                        (eq (lode-requirement-scope
                             (lode-lock-entry-winner entry))
                            ':user))
                   "the entry records the override winner")
      (let ((conflict (first (lode-lock-entry-conflicts entry))))
        (test-assert (and conflict
                          (string= (lode-requirement-requester
                                    (lode-lock-conflict-loser conflict))
                                   "demo")
                          (string= (lode-requirement-commit
                                    (lode-lock-conflict-winner conflict))
                                   "a91c04f0"))
                     "the conflict keeps the loser beside the winner")))
    (dolist (case
             (list
              (list "a wrong top-level tag is rejected"
                    '(:plugin-lock :version 1 :plugins nil))
              (list "an unsupported version is rejected"
                    '(:plugins-lock :version 2 :plugins nil))
              (list "a missing lode list is rejected"
                    '(:plugins-lock :version 1))
              (list "a non-list lode list is rejected"
                    '(:plugins-lock :version 1 :plugins 3))
              (list "an entry without a commit is rejected"
                    '(:plugins-lock
                      :version 1
                      :plugins
                      ((:plugin               :name "utils"
                                :source       "github.com/example/utils"
                                :ref          nil
                                :checkout     "plugins/checkouts/utils/"
                                :dependencies nil
                                :winner       nil
                                :conflicts    nil))))
              (list "an odd ref is rejected"
                    '(:plugins-lock
                      :version 1
                      :plugins
                      ((:plugin               :name "utils"
                                :source       "github.com/example/utils"
                                :ref          (:tag)
                                :commit       "a91c04f0"
                                :checkout     "plugins/checkouts/utils/"
                                :dependencies nil
                                :winner       nil
                                :conflicts    nil))))
              (list "duplicate lode names are rejected"
                    '(:plugins-lock
                      :version 1
                      :plugins
                      ((:plugin               :name "utils"
                                :source       "github.com/example/utils"
                                :ref          nil
                                :commit       "a91c04f0"
                                :checkout     "plugins/checkouts/utils/"
                                :dependencies nil
                                :winner       nil
                                :conflicts    nil)
                       (:plugin               :name "utils"
                                :source       "github.com/example/other"
                                :ref          nil
                                :commit       "bbb222"
                                :checkout     "plugins/checkouts/other/"
                                :dependencies nil
                                :winner       nil
                                :conflicts    nil))))
              (list "a non-lode requirement with a requester is rejected"
                    '(:plugins-lock
                      :version 1
                      :plugins
                      ((:plugin               :name "utils"
                                :source       "github.com/example/utils"
                                :ref          nil
                                :commit       "a91c04f0"
                                :checkout     "plugins/checkouts/utils/"
                                :dependencies nil
                                :winner       (:requirement
                                               :scope :user
                                               :requester "demo"
                                               :source "github.com/example/utils"
                                               :ref    nil
                                               :commit "a91c04f0")
                                :conflicts    nil))))
              (list "an invalid requirement scope is rejected"
                    '(:plugins-lock
                      :version 1
                      :plugins
                      ((:plugin               :name "utils"
                                :source       "github.com/example/utils"
                                :ref          nil
                                :commit       "a91c04f0"
                                :checkout     "plugins/checkouts/utils/"
                                :dependencies nil
                                :winner       (:requirement
                                               :scope :bogus
                                               :requester nil
                                               :source "github.com/example/utils"
                                               :ref    nil
                                               :commit "a91c04f0")
                                :conflicts    nil))))
              (list "a lode-scope requirement without a requester is rejected"
                    '(:plugins-lock
                      :version 1
                      :plugins
                      ((:plugin               :name "utils"
                                :source       "github.com/example/utils"
                                :ref          nil
                                :commit       "a91c04f0"
                                :checkout     "plugins/checkouts/utils/"
                                :dependencies nil
                                :winner       (:requirement
                                               :scope :plugin
                                               :requester nil
                                               :source "github.com/example/utils"
                                               :ref    nil
                                               :commit "a91c04f0")
                                  :conflicts  nil))))
              (list "a dependency without a commit is rejected"
                    '(:plugins-lock
                      :version 1
                      :plugins
                      ((:plugin               :name "utils"
                                :source       "github.com/example/utils"
                                :ref          nil
                                :commit       "a91c04f0"
                                :checkout     "plugins/checkouts/utils/"
                                :dependencies ((:dependency
                                                :name "logging"
                                                :source "github.com/example/logging"))
                                :winner       nil
                                :conflicts    nil))))))
      (destructuring-bind (description form) case
        (test-assert (not (lode-lock-form-p form)) description)))))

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
                   "the writer publishes lodes.lock")
      (test-assert (equal (lode-lock->form (lode-lock-read pathname)) form)
                   "the written lock reads back as the same form")
      (lode-lock-save configuration (make-instance 'lode-lock))
      (test-assert (lode-lock-empty-p (lode-lock-load configuration))
                   "an empty lock round-trips")
      (snapshot-write pathname '(:plugins-lock :version 1 :plugins 3))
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

(-> test-lode-image-layers () null)
(defun test-lode-image-layers ()
  "Test the three image rungs as data."
  (let* ((global  (lode-tests--identity "111111"
                                         :source "github.com/example/global"))
         (site    (lode-tests--identity "222222"
                                          :source "github.com/example/site"))
         (project (lode-tests--identity "333333"
                                          :source "github.com/example/project"))
         (layer-1 (lode-image-layer-1 "source-commit"
                                         :mutation-commit "mutation-commit"))
         (layer-2 (lode-image-layer-2 "source-commit"
                                         :mutation-commit "mutation-commit"
                                         :global-lodes    (list global)
                                         :site-lodes      (list site)))
         (layer-3 (lode-image-layer-3 "source-commit" "/work/project"
                                         :mutation-commit "mutation-commit"
                                         :global-lodes    (list global)
                                         :site-lodes      (list site)
                                         :project-lodes   (list project))))
    (test-assert (and (= (lode-image-layer-rung layer-1) 1)
                      (null (lode-image-layer-lodes layer-1)))
                 "rung 1 is tracked source plus the mutation commit")
    (test-assert (equal (lode-image-layer-lodes layer-2)
                        (list global site))
                 "rung 2 adds global then site lodes")
    (test-assert (equal (lode-image-layer-lodes layer-3)
                        (list global site project))
                 "rung 3 adds one project's lodes")
    (test-assert (and (= (lode-image-layer-rung layer-3) 3)
                      (string= (lode-image-layer-project layer-3)
                               "/work/project"))
                 "rung 3 names its project")
    (test-assert
     (handler-case
         (progn (lode-image-layer-2 "source-commit"
                                       :global-lodes (list "not-an-identity"))
                nil)
       (lode-image-layer-error () t))
     "a layer rejects a lode list that holds no identities")))
