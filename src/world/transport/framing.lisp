(in-package #:autolith)

;;;; -- World Socket Frames --

(defparameter *world-frame-octet-limit* (* 8 1024 1024)
  "The maximum number of UTF-8 octets in a world frame payload.")

(-> world-frame--octet-limit () (integer 0))
(defun world-frame--octet-limit ()
  "Return the configured payload limit capped at the largest unsigned 32-bit size."
  (min *world-frame-octet-limit* #xffffffff))

(defparameter *world-frame-depth-limit* 64
  "The maximum nesting depth of a world frame value.")

(defparameter *world-frame-value-limit* 262144
  "The maximum number of values in a world frame.")

(define-condition world-frame-error (world-terminal-error)
  ((reason :initarg       :reason
           :reader        world-frame-error-reason
           :type          keyword
           :documentation "The reason the frame could not be encoded or decoded."))
  (:documentation "A malformed or oversized world socket frame."))

(-> world-frame--fail (keyword) nil)
(defun world-frame--fail (reason)
  "Signal a frame error without including peer data in the diagnostic."
  (error 'world-frame-error :operation ':frame :reason reason
                            :message (format nil "Invalid world frame (~(~A~))." reason)))

(-> world-frame--read-octets (stream (integer 1) &key (:allow-end-p boolean))
    (option (vector (unsigned-byte 8))))
(defun world-frame--read-octets (stream count &key allow-end-p)
  "Read COUNT octets. Return NIL at clean end of input if ALLOW-END-P is true."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (loop with start = 0
          while (< start count)
          do (let ((end (read-sequence octets stream :start start)))
               (when (= start end)
                 (if (and allow-end-p (zerop start))
                     (return-from world-frame--read-octets nil)
                     (world-frame--fail ':truncated)))
               (setf start end)))
    octets))

(-> world-frame--read-source (stream) (option string))
(defun world-frame--read-source (stream)
  "Read one bounded UTF-8 payload. Return NIL at clean end of input."
  (when-let ((header (world-frame--read-octets stream 4 :allow-end-p t)))
    (let ((size (reduce (lambda (accumulator octet) (+ (ash accumulator 8) octet))
                        header :initial-value 0)))
      (unless (<= 1 size (world-frame--octet-limit))
        (world-frame--fail ':size))
      (handler-case
          (utf8-octets-to-string (world-frame--read-octets stream size))
        (utf8-conversion-failed ()
          (world-frame--fail ':encoding))))))

(-> world-frame--keyword-name-p (string) boolean)
(defun world-frame--keyword-name-p (name)
  "Return true if NAME contains only the characters allowed in keyword tokens."
  (and (<= 1 (length name) 128)
       (every (lambda (character)
                (or (char<= #\A character #\Z) (char<= #\a character #\z)
                    (char<= #\0 character #\9) (find character "-+*/<>=!?._%")))
              name)))

(-> world-frame--legacy-keyword (string) (option keyword))
(defun world-frame--legacy-keyword (name)
  "Resolve an existing keyword in a legacy payload without interning NAME."
  (when (world-frame--keyword-name-p name)
    (nth-value 0 (find-symbol (string-upcase name) '#:keyword))))

(-> world-frame--integer (string &key (:start (integer 0)) (:end (option (integer 0))))
    (option integer))
(defun world-frame--integer (source &key (start 0) (end (length source)))
  "Parse a signed decimal integer of at most 256 bits, or return NIL."
  (let* ((sign   (and (< start end) (find (char source start) "+-")))
         (digits (if sign (1+ start) start)))
    (when (and (<= 1 (- end digits) 78)
               (loop for index from digits below end
                     always (char<= #\0 (char source index) #\9)))
      (let ((value (parse-integer source :start start :end end)))
        (when (<= (integer-length (abs value)) 256)
          value)))))

(-> world-frame--finite-float-p (float) boolean)
(defun world-frame--finite-float-p (value)
  "Return true if VALUE is finite."
  (not (or (sb-ext:float-infinity-p value) (sb-ext:float-nan-p value))))

(-> world-frame--float (string) (option float))
(defun world-frame--float (token)
  "Parse a finite decimal float, or return NIL."
  (when (<= 1 (length token) 96)
    (let* ((marker   (position-if (lambda (character) (find character "eEsSfFdDlL")) token))
           (end      (or marker (length token)))
           (point    (position #\. token :end end))
           (exponent (if marker (world-frame--integer token :start (1+ marker)) 0))
           (digits   (if point
                         (concatenate 'string (subseq token 0 point) (subseq token (1+ point) end))
                         (subseq token 0 end)))
           (integer  (world-frame--integer digits)))
      (when (and (or point marker) integer exponent (<= -400 exponent 400)
                 (or (not point) (= (1+ point) end)
                     (not (find (char token (1+ point)) "+-"))))
        (let ((type (case (and marker (char-downcase (char token marker)))
                      (#\s
                       'short-float)
                      (#\f
                       'single-float)
                      (#\l
                       'long-float)
                      (otherwise
                       'double-float))))
          (handler-case
              (let ((value (coerce (* (abs integer)
                                      (expt 10 (- exponent (if point (- end point 1) 0))))
                                   type)))
                (when (world-frame--finite-float-p value)
                  (if (char= (char token 0) #\-) (- value) value)))
            (arithmetic-error ()
              nil)))))))

(-> world-frame--atom (string) t)
(defun world-frame--atom (token)
  "Parse TOKEN as a boolean, a keyword, an integer, a ratio or a float."
  (cond
    ((string-equal token "nil")
     nil)
    ((string-equal token "t")
     t)
    ((and (plusp (length token)) (char= (char token 0) #\:))
     (or (world-frame--legacy-keyword (subseq token 1)) (world-frame--fail ':keyword)))
    (t
     (let ((slash (position #\/ token)))
       (or (if slash
               (let ((numerator   (world-frame--integer token :end slash))
                     (denominator (world-frame--integer token :start (1+ slash))))
                 (and numerator denominator (plusp denominator) (/ numerator denominator)))
               (or (world-frame--integer token) (world-frame--float token)))
           (world-frame--fail ':syntax))))))

(-> world-frame--parse (string) t)
(defun world-frame--parse (source)
  "Parse one bounded data form from SOURCE."
  (let ((index 0)
        (count 0)
        (size  (length source)))
    (labels ((peek ()
               "Return the next character, or NIL at the end of SOURCE."
               (and (< index size) (char source index)))

             (take-character ()
               "Consume the next character."
               (prog1 (or (peek) (world-frame--fail ':syntax)) (incf index)))

             (space-p (character)
               "Return true if CHARACTER is a frame whitespace character."
               (not (null (member character '(#\Space #\Tab #\Return #\Newline)))))

             (skip-space ()
               "Consume frame whitespace."
               (loop while (space-p (peek)) do (incf index)))

             (read-string-value ()
               "Read a string with quote and backslash escapes."
               (with-output-to-string (stream)
                 (loop for character = (take-character)
                       until (char= character #\")
                       do (when (char= character #\\)
                           (setf character (take-character))
                           (unless (find character '(#\" #\\))
                             (world-frame--fail ':syntax)))
                          (write-char character stream))))

             (read-value (depth)
               "Read the next value at DEPTH."
               (skip-space)
               (unless (and (<= depth *world-frame-depth-limit*)
                            (<= (incf count) *world-frame-value-limit*))
                 (world-frame--fail ':structure))
               (case (peek)
                 (#\(
                  (take-character)
                  (loop do (skip-space)
                        until (eql (peek) #\))
                        collect (read-value (1+ depth)) into values
                        finally (take-character) (return values)))
                 (#\"
                  (take-character)
                  (read-string-value))
                 (otherwise
                  (let ((start index))
                    (loop for character = (peek)
                          while (and character (not (space-p character))
                                     (not (find character '(#\( #\) #\"))))
                          do (incf index)
                             (when (> (- index start) 160)
                               (world-frame--fail ':syntax)))
                    (world-frame--atom (subseq source start index)))))))
      (let ((value (read-value 0)))
        (skip-space)
        (unless (= index size)
          (world-frame--fail ':trailing))
        value))))

(-> world-frame-read (stream) list)
(defun world-frame-read (stream)
  "Read one world message from STREAM. Return NIL at clean end of input."
  (when-let ((source (world-frame--read-source stream)))
    (let ((message (world-frame--parse source)))
      (unless (consp message)
        (world-frame--fail ':syntax))
      message)))

(-> world-frame--render (list) string)
(defun world-frame--render (message)
  "Render MESSAGE as one bounded data form."
  (let ((stream (bounded-output-stream-create (world-frame--octet-limit)))
        (count  0))
    (labels ((emit (value depth)
               "Write VALUE at DEPTH."
               (unless (and (<= depth *world-frame-depth-limit*)
                            (<= (incf count) *world-frame-value-limit*))
                 (world-frame--fail ':structure))
               (typecase value
                 (cons
                  (write-char #\( stream)
                  (loop for tail = value then (rest tail)
                        while (consp tail)
                        do (unless (eq tail value) (write-char #\Space stream))
                           (emit (first tail) (1+ depth))
                        finally (unless (null tail) (world-frame--fail ':syntax)))
                  (write-char #\) stream))
                 (string
                  (when (> (length value) (world-frame--octet-limit))
                    (world-frame--fail ':size))
                  (write-char #\" stream)
                  (loop for character across value
                        do (when (find character '(#\" #\\)) (write-char #\\ stream))
                           (write-char character stream))
                  (write-char #\" stream))
                 (keyword
                  (let ((name (symbol-name value)))
                    (unless (eq (world-frame--legacy-keyword name) value)
                      (world-frame--fail ':keyword))
                    (write-char #\: stream)
                    (write-string (string-downcase name) stream)))
                 ((member t nil)
                  (write-string (if value "t" "nil") stream))
                 (rational
                  (unless (and (<= (integer-length (abs (numerator value))) 256)
                               (<= (integer-length (denominator value)) 256))
                    (world-frame--fail ':number))
                  (princ value stream))
                 (float
                  (unless (world-frame--finite-float-p value)
                    (world-frame--fail ':number))
                  (princ value stream))
                 (otherwise
                  (world-frame--fail ':syntax)))
               (when (bounded-output-stream-truncated-p stream)
                 (world-frame--fail ':size))))
      (with-standard-io-syntax
        (let ((*read-default-float-format* 'double-float))
          (emit message 0))))
    (bounded-output-stream-text stream)))

(-> world-frame-encode (list) (vector (unsigned-byte 8)))
(defun world-frame-encode (message)
  "Return the binary header and UTF-8 payload of MESSAGE as one frame."
  (unless (consp message)
    (world-frame--fail ':syntax))
  (let* ((payload (handler-case (utf8-string-to-octets (world-frame--render message))
                    (utf8-conversion-failed () (world-frame--fail ':encoding))))
         (size    (length payload)))
    (unless (<= size (world-frame--octet-limit))
      (world-frame--fail ':size))
    (let ((frame (make-array (+ 4 size) :element-type '(unsigned-byte 8))))
      (dotimes (index 4)
        (setf (aref frame index) (ldb (byte 8 (* 8 (- 3 index))) size)))
      (replace frame payload :start1 4)
      frame)))

(-> world-frame-write (stream list) null)
(defun world-frame-write (stream message)
  "Write and flush one frame for MESSAGE to binary STREAM."
  (write-sequence (world-frame-encode message) stream)
  (finish-output stream)
  nil)


;;;; -- World Socket Streams --

(defclass world-frame-output-stream (trivial-gray-streams:fundamental-character-output-stream)
  ((stream :initarg       :stream
           :reader        world-frame-output-stream--stream
           :documentation "The binary stream used to write the queued frames."))
  (:documentation "An output adapter for the image-daemon attachment queue."))

(defmethod trivial-gray-streams:stream-write-string
    ((stream world-frame-output-stream) string &optional (start 0) end)
  "Write the octets represented by the given range of STRING."
  (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                       (if (and (zerop start) (null end)) string (subseq string start end)))
                  (world-frame-output-stream--stream stream))
  string)

(defmethod trivial-gray-streams:stream-finish-output ((stream world-frame-output-stream))
  "Flush the binary stream."
  (finish-output (world-frame-output-stream--stream stream)))

(-> world-frame-queue-string (list) string)
(defun world-frame-queue-string (message)
  "Return a frame whose octets are represented as characters for the attachment queue."
  (map 'string #'code-char (world-frame-encode message)))

(-> world-terminal--socket-stream (sb-bsd-sockets:socket) stream)
(defun world-terminal--socket-stream (socket)
  "Return a buffered octet stream for SOCKET."
  (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                           :element-type '(unsigned-byte 8)
                                           :buffering    ':full))

(-> world-terminal-connect (t) (values sb-bsd-sockets:socket stream))
(defun world-terminal-connect (port)
  "Connect to the world endpoint on loopback at PORT."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp)))
    (handler-case
        (progn
          (setf (sb-bsd-sockets:sockopt-tcp-nodelay socket) t)
          (sb-bsd-sockets:socket-connect socket (sb-bsd-sockets:make-inet-address "127.0.0.1") port)
          (values socket (world-terminal--socket-stream socket)))
      (error (condition)
        ; mallet:suppress no-ignore-errors -- cleanup must not mask a connection failure
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (error 'world-terminal-error :operation ':connect :cause condition
                                     :message (format nil "Could not connect to world port ~D." port))))))

(-> world-terminal--read-response (stream keyword) list)
(defun world-terminal--read-response (stream operation)
  "Read one required response for OPERATION."
  (or (world-frame-read stream)
      (error 'world-terminal-error :operation operation
                                   :message   "The world endpoint closed without a response.")))

(-> world-terminal--write-request (stream keyword &key (:token t) (:arguments t)) null)
(defun world-terminal--write-request (stream operation &key token arguments)
  "Send an authenticated OPERATION with ARGUMENTS on STREAM."
  (world-frame-write stream (list operation :token token :arguments arguments)))

(-> world-terminal-call (t t keyword &key (:arguments t)) list)
(defun world-terminal-call (port token operation &key arguments)
  "Send an authenticated OPERATION with ARGUMENTS and return the response."
  (multiple-value-bind (socket stream) (world-terminal-connect port)
    (declare (ignore socket))
    (unwind-protect
         (progn
           (world-terminal--write-request stream operation :token token :arguments arguments)
           (world-terminal--read-response stream operation))
      ; mallet:suppress no-ignore-errors -- cleanup must not mask the response or the failure
      (ignore-errors (close stream :abort t)))))

(-> world-terminal-runtime-notify (image-daemon:daemon-runtime) boolean)
(defun world-terminal-runtime-notify (runtime)
  "Wake the loopback listener for RUNTIME after a host deadline changes."
  (and (image-daemon:daemon-runtime-live-p runtime)
       (or (eq (image-daemon:daemon-runtime-server-thread runtime) (current-thread))
           (equal (world-terminal-call
                   (image-daemon:daemon-runtime-port runtime)
                   (image-daemon:daemon-runtime-token runtime) ':runtime-notify)
                  '(:runtime-notified)))))
