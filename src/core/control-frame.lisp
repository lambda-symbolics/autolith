(in-package #:autolith)

;;;; -- Control Frames --

(-> platform--frame-error (string) nil)
(defun platform--frame-error (message)
  "Reject a malformed control frame with MESSAGE."
  (error 'platform-error :operation ':frame :message message))

(defparameter *platform-frame-byte-limit* 1048576
  "The maximum UTF-8 size of one control object.")

(defparameter *platform-frame-descriptor-limit* 3
  "The number of pipe descriptors for child standard I/O.")

(-> platform--frame-token (string) (or symbol integer))
(defun platform--frame-token (token)
  "Decode one integer, boolean or existing keyword without interning peer input."
  (cond
    ((string= token "T")
     t)
    ((string= token "NIL")
     nil)
    ((uiop:string-prefix-p ":" token)
     (or (and (<= 2 (length token) 256)
              (every (lambda (ch) (or (alphanumericp ch) (find ch "-_*./?"))) (subseq token 1))
              (find-symbol (subseq token 1) :keyword))
         (platform--frame-error "Unknown control keyword.")))
    ((and (<= 1 (length token) 40)
          (digit-char-p (char token (1- (length token))))
          (every #'digit-char-p (subseq token (if (char= (char token 0) #\-) 1 0))))
     (let ((integer (parse-integer token)))
       (unless (typep integer '(signed-byte 128))
         (platform--frame-error "Control integer exceeds the limit."))
       integer))
    (t
     (platform--frame-error "Invalid control token."))))

(-> platform--frame-decode ((simple-array (unsigned-byte 8) (*))) t)
(defun platform--frame-decode (bytes)
  "Decode one bounded control form. Use the standard reader only for quoted strings."
  (let* ((*read-eval* nil)
         (*readtable* (copy-readtable nil))
         (text        (handler-case (sb-ext:octets-to-string bytes :external-format ':utf-8)
                        (sb-int:character-decoding-error ()
                          (platform--frame-error "Invalid control UTF-8."))))
         (size        (length text))
         (position    0))
    (labels ((peek ()
               (when (= position size)
                 (platform--frame-error "Incomplete control form."))
               (char text position))

             (next (depth)
               (when (> depth 64)
                 (platform--frame-error "The control form is too deeply nested."))
               (case (peek)
                 (#\(
                  (incf position)
                  (loop until (char= (peek) #\))
                        collect (next (1+ depth))
                        do (case (peek)
                             (#\Space
                              (incf position))
                             (#\)
                              nil)
                             (otherwise
                              (platform--frame-error "Missing control list separator.")))
                        finally (incf position)))
                 (#\"
                  (multiple-value-bind (string end)
                      (handler-case (read-from-string text t nil :start position :preserve-whitespace t)
                        (reader-error ()
                          (platform--frame-error "Malformed control string."))
                        (end-of-file ()
                          (platform--frame-error "Incomplete control string.")))
                    (setf position end)
                    string))
                 (otherwise
                  (let ((start position))
                    (setf position (or (position-if (lambda (ch) (find ch " )")) text :start start)
                                       size))
                    (platform--frame-token (subseq text start position)))))))
      (prog1 (next 0)
        (unless (= position size)
          (platform--frame-error "Trailing control data."))))))

(-> platform--frame-encode (t) (simple-array (unsigned-byte 8) (*)))
(defun platform--frame-encode (object)
  "Encode a bounded tree of lists, strings, integers, booleans and keywords."
  (let ((count 0))
    (labels ((check (value depth)
               (when (or (> depth 64) (> (incf count) *platform-frame-byte-limit*))
                 (platform--frame-error "The control object exceeds the size or depth limit."))
               (typecase value
                 (cons
                  (loop for tail = value then (rest tail)
                        while tail
                        do (unless (consp tail)
                             (platform--frame-error "Control lists must be proper."))
                           (check (first tail) (1+ depth))))
                 (string
                  (incf count (length value)))
                 (keyword
                  (incf count (length (symbol-name value))))
                 ((or boolean (signed-byte 128))
                  nil)
                 (otherwise
                  (platform--frame-error "Unsupported control value.")))))
      (check object 0)
      (when (> count *platform-frame-byte-limit*)
        (platform--frame-error "The control object exceeds the size limit.")))
    (let* ((text  (with-standard-io-syntax
                    (write-to-string object :readably nil :escape t :pretty nil)))
           (bytes (sb-ext:string-to-octets text :external-format ':utf-8)))
      (unless (and (<= (length bytes) *platform-frame-byte-limit*)
                   (equal (platform--frame-decode bytes) object))
        (platform--frame-error "Invalid or oversized control object."))
      bytes)))
