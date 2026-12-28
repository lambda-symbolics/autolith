(in-package #:autolith)

;;;; -- Saved State of the Fact Log --

;;; The state of the fact log is saved in the cache together with the position in
;;; the log that it represents. A new process reads this file and then only the
;;; records after that position. The complete log is read if the file is missing or
;;; does not match the log or the code.

(defmacro knowledge-state--source-digest ()
  "Expand to a digest of the source files in the directory of the compiled file."
  (let ((directory (uiop:pathname-directory-pathname (or *compile-file-truename* *load-truename*))))
    (fact-source-text-digest
     (format nil "~{~A~}" (mapcar #'uiop:read-file-string
                                  (sort (uiop:directory-files directory "*.lisp")
                                        #'string< :key #'file-namestring))))))

(defparameter *knowledge-state-source-digest* (knowledge-state--source-digest)
  "The digest of the source files that define how the log is folded.")

(-> knowledge-state--log-digest (pathname (integer 0)) string)
(defun knowledge-state--log-digest (pathname position)
  "Return the digest of the last 4096 octets before POSITION in the log at PATHNAME."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let* ((start  (max 0 (- position 4096)))
           (octets (make-array (- position start) :element-type '(unsigned-byte 8))))
      (file-position stream start)
      (unless (= (read-sequence octets stream) (length octets))
        (knowledge--fail ':corrupt (namestring pathname) "The log is shorter than the saved state."))
      (ironclad:byte-array-to-hex-string (ironclad:digest-sequence ':sha256 octets)))))

(-> knowledge-state--forms (pathname knowledge-base (integer 0)) list)
(defun knowledge-state--forms (pathname base position)
  "Return the forms that describe BASE as the state of the log at PATHNAME at POSITION.

The first form contains the properties that identify the log and the code. All
other forms contain the reader of a table, a key and the value of the key."
  (list* (list :knowledge-state
               :source     *knowledge-state-source-digest*
               :position   position
               :log-digest (knowledge-state--log-digest pathname position)
               :revision   (knowledge-base-revision base))
         (loop for reader in *knowledge-base-table-readers*
               append (loop for key being the hash-keys of (funcall reader base) using (hash-value value)
                            collect (list reader key (if (typep value 'experience-trace)
                                                         (experience-trace->record value)
                                                         value))))))

(-> knowledge-state-write (configuration knowledge-base (integer 0)) boolean)
(defun knowledge-state-write (configuration base position)
  "Save BASE as the state of the fact log at the byte POSITION.

Return true if the state was saved. A failure is ignored, because the state can
always be computed from the log."
  (handler-case
      (progn
        (log-write (configuration-fact-state-path configuration)
                   (knowledge-state--forms (configuration-fact-path configuration) base position))
        t)
    (error ()
      nil)))

(-> knowledge-state-read (configuration) (values (option knowledge-base) (integer 0)))
(defun knowledge-state-read (configuration)
  "Return the saved state of the fact log and the byte position that it represents.

Return NIL and zero if no saved state matches the log and the source files."
  (let* ((pathname (configuration-fact-path configuration))
         (base     (make-instance 'knowledge-base :pathname pathname))
         (position nil))
    (flet ((load-header (properties)
             (unless (and (equal (getf properties :source) *knowledge-state-source-digest*)
                          (equal (getf properties :log-digest)
                                 (knowledge-state--log-digest pathname (getf properties :position))))
               (return-from knowledge-state-read (values nil 0)))
             (setf position (getf properties :position)
                   (knowledge-base-revision base) (getf properties :revision)))

           (load-entry (reader key value)
             (setf (gethash key (funcall (find reader *knowledge-base-table-readers*) base))
                   (if (eq reader 'knowledge-base-experience-traces-table)
                       (record->experience-trace value)
                       value))))
      (handler-case
          (progn
            (log-map (lambda (form)
                       (if position
                           (apply #'load-entry form)
                           (load-header (rest form))))
                     (configuration-fact-state-path configuration))
            (if position
                (values base position)
                (values nil 0)))
        (error ()
          (values nil 0))))))
