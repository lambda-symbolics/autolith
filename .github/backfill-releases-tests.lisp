(in-package #:cl-user)

(require :asdf)

(defvar *backfill-library-mode* t
  "Load the backfill functions without running the command.")

(load (merge-pathnames "backfill-releases.lisp" *load-truename*))

(defun backfill-test--run (arguments &optional failure)
  "Run backfill with synthetic notes and a fake gh command.

FAILURE selects a query failure, an empty response, or a creation failure.
Return the calls, candidate tags, and whether an error was signaled."
  (let ((calls    nil)
        (failed-p nil)
        (notes    (mapcar #'pathname
                          '("/isolated notes/v1.0.md" "/isolated notes/v2.0.md"
                            "/isolated notes/v3.0.md" "/isolated notes/v4.0.md"))))
    (labels ((fake-command (command)
               (push command calls)
               (cond
                 ((equal (first command) "release")
                  (when (eq failure ':create)
                    (backfill--fail "Fake creation failure."))
                  "")
                 ((member "repos/lambda-symbolics/autolith" command :test #'string=)
                  (when (eq failure ':permission)
                    (backfill--fail "Fake permission failure."))
                  (format nil "ok~C~C" #\Return #\Newline))
                 ((member "repos/lambda-symbolics/autolith/releases?per_page=100" command
                          :test #'string=)
                  (assert (member "--paginate" command :test #'string=))
                  (when (eq failure ':releases)
                    (backfill--fail "Fake release query failure."))
                  (if (eq failure ':empty-releases)
                      (format nil "~C~C" #\Return #\Newline)
                      (format nil "v1.00~C~Cv2.0~C~C" #\Return #\Newline #\Return #\Newline)))
                 ((member "repos/lambda-symbolics/autolith/tags?per_page=100" command
                          :test #'string=)
                  (assert (member "--paginate" command :test #'string=))
                  (when (eq failure ':tags)
                    (backfill--fail "Fake tag query failure."))
                  (if (eq failure ':empty-tags)
                      ""
                      (format nil "v1.0~C~Cv2.0~C~Cv3.00~C~Cv4.0~C~C"
                              #\Return #\Newline #\Return #\Newline
                              #\Return #\Newline #\Return #\Newline)))
                 (t
                  (backfill--fail "Unexpected fake gh call: ~S" command)))))
      (let ((result            nil)
            (*standard-output* (make-broadcast-stream)))
        (handler-case
            (setf result (backfill-run arguments :command #'fake-command :notes notes))
          (backfill-error ()
            (setf failed-p t)))
        (values (nreverse calls) result failed-p)))))

(defun backfill-test--creations (calls)
  "Return the fake release creation calls in CALLS."
  (remove-if-not (lambda (call) (equal (first call) "release")) calls))

(defun backfill-test-run ()
  "Test preview, creation arguments, exact matching, and fail-closed queries."
  (multiple-value-bind (calls candidates failed-p) (backfill-test--run nil)
    (assert (not failed-p))
    (assert (null (backfill-test--creations calls)))
    (assert (equal candidates '("v1.0" "v4.0"))))
  (multiple-value-bind (calls candidates failed-p) (backfill-test--run '("--apply"))
    (assert (not failed-p))
    (assert (equal candidates '("v1.0" "v4.0")))
    (assert (equal (backfill-test--creations calls)
                   '(("release" "create" "v1.0" "--repo" "github.com/lambda-symbolics/autolith"
                      "--verify-tag" "--latest=false" "--notes-file" "/isolated notes/v1.0.md"
                      "--title" "Autolith 1.0")
                     ("release" "create" "v4.0" "--repo" "github.com/lambda-symbolics/autolith"
                      "--verify-tag" "--latest=false" "--notes-file" "/isolated notes/v4.0.md"
                      "--title" "Autolith 4.0")))))
  (dolist (failure '(:permission :releases :tags :empty-releases :empty-tags))
    (multiple-value-bind (calls candidates failed-p) (backfill-test--run '("--apply") failure)
      (declare (ignore candidates))
      (assert failed-p)
      (assert (null (backfill-test--creations calls)))))
  (multiple-value-bind (calls candidates failed-p) (backfill-test--run '("--apply") ':create)
    (declare (ignore candidates))
    (assert failed-p)
    (assert (= 1 (length (backfill-test--creations calls)))))
  (multiple-value-bind (calls candidates failed-p) (backfill-test--run '("--apply" "--apply"))
    (declare (ignore candidates))
    (assert failed-p)
    (assert (null calls)))
  (format t "Backfill tests passed.~%"))

(backfill-test-run)
