(in-package #:autolith)

;;;; -- Property Lists --

(-> plist-key-present-p (list keyword) boolean)
(defun plist-key-present-p (plist key)
  "Return true when PLIST contains KEY in a key position, even for a NIL value."
  (loop for tail on plist by (partial #'nthcdr 2)
        thereis (eq (first tail) key)))


;;;; -- Resource Cleanup --

(-> cleanup-each (function list) null)
(defun cleanup-each (function items)
  "Call FUNCTION on every member of ITEMS, then signal the first error or return NIL."
  (let ((failure nil))
    (dolist (item items)
      (handler-case (funcall function item)
        (error (condition)
          (unless failure
            (setf failure condition)))))
    (when failure
      (error failure)))
  nil)
