(in-package #:autolith)

;;;; -- Lode Tests --

(-> lode-tests--identity (string &key (:source string)) lode-identity)
(defun lode-tests--identity (commit &key source)
  "Return one resolved lode identity for the tests."
  (make-instance 'lode-identity :source source :commit commit))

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
      (dolist (entry (list (list (lode-state-file configuration)
                                 ':config-root "plugins.sexp")
                           (list (lode-change-root configuration "example")
                                 ':data-root "lodes/example/")))
        (destructuring-bind (actual key relative) entry
          (test-assert (equal actual (merge-pathnames relative (config key configuration)))
                       "lode configuration and source changes use their configured roots")))
      (test-assert (not (uiop:directory-exists-p checkout))
                   "computing a checkout path does not create it"))))
