(in-package #:autolith)

;;;; -- Lode Store --

;; The lode store is computed from the state root. No function in this file
;; creates a directory. The distribution client creates checkouts when it fetches
;; a lode.

(-> lode-store-root (configuration) pathname)
(defun lode-store-root (configuration)
  "Return CONFIGURATION's per-user lode store root."
  (merge-pathnames "plugins/" (config :state-root configuration)))

(-> lode-store-checkout-root (configuration) pathname)
(defun lode-store-checkout-root (configuration)
  "Return the directory that holds lode checkouts."
  (merge-pathnames "checkouts/" (lode-store-root configuration)))

(-> lode-store--slug (string) string)
(defun lode-store--slug (value)
  "Return a filesystem-safe lowercase slug for VALUE.

Letters and digits are kept. Every run of other characters becomes one
hyphen. Leading and trailing hyphens are removed. An empty result keeps the
legacy word plugin."
  (let ((stream      (make-string-output-stream))
        (started-p   nil)
        (separator-p nil))
    (loop for character across value
          for lower = (char-downcase character)
          do (cond
               ((or (char<= #\a lower #\z)
                    (char<= #\0 lower #\9))
                (when (and separator-p started-p)
                  (write-char #\- stream))
                (setf separator-p nil
                      started-p t)
                (write-char lower stream))
               (t
                (when started-p
                  (setf separator-p t)))))
    (let ((slug (get-output-stream-string stream)))
      (if (plusp (length slug))
          slug
          "plugin"))))

(-> lode-store-checkout-name (lode-identity) string)
(defun lode-store-checkout-name (identity)
  "Return the checkout directory name for IDENTITY."
  (format nil "~A-~A"
          (lode-store--slug (lode-identity-source identity))
          (lode-store--slug (lode-identity-commit identity))))

(-> lode-store-checkout-directory (configuration lode-identity) pathname)
(defun lode-store-checkout-directory (configuration identity)
  "Return the checkout directory for IDENTITY under CONFIGURATION's store.

This only computes the path. It does not create the directory."
  (merge-pathnames
   (format nil "~A/" (lode-store-checkout-name identity))
   (lode-store-checkout-root configuration)))
