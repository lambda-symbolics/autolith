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

(-> world-frame--payload-octets (stream) (option (vector (unsigned-byte 8))))
(defun world-frame--payload-octets (stream)
  "Read one bounded payload. Return NIL at clean end of input."
  (when-let ((header (world-frame--read-octets stream 4 :allow-end-p t)))
    (let ((size (reduce (lambda (accumulator octet) (+ (ash accumulator 8) octet))
                        header :initial-value 0)))
      (unless (<= 1 size (world-frame--octet-limit))
        (world-frame--fail ':size))
      (world-frame--read-octets stream size))))

(-> world-frame--keyword-name-p (string) boolean)
(defun world-frame--keyword-name-p (name)
  "Return true if NAME is nonempty and consists of ASCII letters, digits or hyphens."
  (and (plusp (length name))
       (every (lambda (character)
                (or (char<= #\A character #\Z) (char<= #\a character #\z)
                    (char<= #\0 character #\9) (char= character #\-)))
              name)))

(-> world-frame--keyword (string) (option keyword))
(defun world-frame--keyword (name)
  "Find an existing keyword by safe, case-insensitive wire spelling."
  (when (world-frame--keyword-name-p name)
    (values (find-symbol (if (some #'lower-case-p name) (string-upcase name) name) '#:keyword))))

(-> world-frame-name-p (t) boolean)
(defun world-frame-name-p (value)
  "Return true for keywords and canonical uninterned wire names."
  (and (symbolp value)
       (or (keywordp value)
           (and (null (symbol-package value))
                (world-frame--keyword-name-p (symbol-name value))
                (notany #'lower-case-p (symbol-name value))))))

(-> world-frame-rational-p (t) boolean)
(defun world-frame-rational-p (value)
  "Return true if VALUE is a rational with frame-sized components."
  (and (rationalp value)
       (<= (integer-length (abs (numerator value))) 256)
       (<= (integer-length (denominator value)) 256)))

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
        (when (world-frame-rational-p value)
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

(-> world-frame--atom (string hash-table) t)
(defun world-frame--atom (token names)
  "Parse TOKEN as a scalar. Reuse unfamiliar names from the frame-local NAMES table."
  (cond
    ((string-equal token "nil")
     nil)
    ((string-equal token "t")
     t)
    ((and (plusp (length token)) (char= (char token 0) #\:))
     (let ((name (subseq token 1)))
       (unless (world-frame--keyword-name-p name) (world-frame--fail ':keyword))
       (let ((canonical (nstring-upcase name)))
         (or (gethash canonical names)
             (find-symbol canonical '#:keyword)
             (setf (gethash canonical names) (make-symbol canonical))))))
    (t
     (when (> (length token) 160) (world-frame--fail ':syntax))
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
        (size  (length source))
        (names (make-hash-table :test #'equal)))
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
               (let ((start   index)
                     (escapes 0))
                 (loop for character = (take-character)
                       until (char= character #\")
                       do (when (char= character #\\)
                            (unless (find (take-character) '(#\" #\\))
                              (world-frame--fail ':syntax))
                            (incf escapes)))
                 (let ((end (1- index)))
                   (if (zerop escapes)
                       (subseq source start end)
                       (let ((value (make-string (- end start escapes))))
                         (loop for input from start below end
                               for output from 0
                               do (when (char= (char source input) #\\) (incf input))
                                  (setf (char value output) (char source input)))
                         value)))))

             (charge (depth)
               "Charge one wire list or atom at DEPTH."
               (unless (and (<= depth *world-frame-depth-limit*)
                            (<= (incf count) *world-frame-value-limit*))
                 (world-frame--fail ':structure)))

             (expect (character)
               "Consume CHARACTER after any whitespace."
               (skip-space)
               (unless (eql (take-character) character) (world-frame--fail ':syntax)))

             (read-object (depth)
               "Read string-keyed members directly into an object at DEPTH."
               (let ((object (make-hash-table :test #'equal)))
                 (loop do (skip-space)
                       until (eql (peek) #\))
                       do (charge (1+ depth))
                          (expect #\()
                          (let* ((key   (read-value (+ depth 2)))
                                 (value (read-value (+ depth 2) t)))
                            (unless (and (stringp key) (not (nth-value 1 (gethash key object))))
                              (world-frame--fail ':syntax))
                            (setf (gethash key object) value))
                          (expect #\)))
                 (take-character)
                 object))

             (read-array (depth)
               "Read array members directly into a vector at DEPTH."
               (let ((array (make-array 0 :adjustable t :fill-pointer 0)))
                 (loop do (skip-space)
                       until (eql (peek) #\))
                       do (vector-push-extend (read-value (1+ depth) t) array))
                 (take-character)
                 array))

             (read-list (depth)
               "Read a list or a structured collection at DEPTH."
               (skip-space)
               (if (eql (peek) #\))
                   (progn (take-character) nil)
                   (let ((first (read-value (1+ depth))))
                     (case first
                       (:object
                        (read-object depth))
                       (:array
                        (read-array depth))
                       (otherwise
                        (cons first
                              (loop do (skip-space)
                                    until (eql (peek) #\))
                                    collect (read-value (1+ depth))
                                    finally (take-character))))))))

             (read-value (depth &optional structured-p)
               "Read the next value at DEPTH with distinct structured false and null values."
               (skip-space)
               (charge depth)
               (let ((value
                       (case (peek)
                         (#\(
                          (take-character)
                          (read-list depth))
                         (#\"
                          (take-character)
                          (read-string-value))
                         (otherwise
                          (let ((start index))
                            (loop for character = (peek)
                                  while (and character (not (space-p character))
                                             (not (find character '(#\( #\) #\"))))
                                  do (incf index))
                            (world-frame--atom (subseq source start index) names))))))
                 (if structured-p
                     (cond
                       ((null value)
                        (json-false))
                       ((eq value ':null)
                        nil)
                       ((or (eq value t) (stringp value) (numberp value)
                            (hash-table-p value) (vectorp value))
                        value)
                       (t
                        (world-frame--fail ':syntax)))
                     value))))
      (let ((value (read-value 0)))
        (skip-space)
        (unless (= index size)
          (world-frame--fail ':trailing))
        value))))

(-> world-frame--decode-payload ((vector (unsigned-byte 8)) &key (:start (integer 0))) list)
(defun world-frame--decode-payload (octets &key (start 0))
  "Decode the bounded payload portion of OCTETS."
  (let* ((source  (handler-case (utf8-octets-to-string octets :start start)
                    (utf8-conversion-failed () (world-frame--fail ':encoding))))
         (message (world-frame--parse source)))
    (unless (consp message)
      (world-frame--fail ':syntax))
    message))

(-> world-frame-read (stream) (values list (integer 0)))
(defun world-frame-read (stream)
  "Read one frame. Return the decoded message and frame size in octets, or NIL and zero at clean EOF."
  (if-let ((octets (world-frame--payload-octets stream)))
    (values (world-frame--decode-payload octets) (+ 4 (length octets)))
    (values nil 0)))

(-> world-frame-decode ((vector (unsigned-byte 8))) list)
(defun world-frame-decode (octets)
  "Decode OCTETS as exactly one complete frame."
  (unless (>= (length octets) 4)
    (world-frame--fail ':truncated))
  (let ((length (reduce (lambda (accumulator octet) (+ (ash accumulator 8) octet))
                        octets :end 4 :initial-value 0)))
    (unless (and (<= 1 length (world-frame--octet-limit)) (= (+ 4 length) (length octets)))
      (world-frame--fail ':size))
    (world-frame--decode-payload octets :start 4)))

(-> world-frame--emit (list &optional (option stream)) (values (integer 0) (integer 0)))
(defun world-frame--emit (message &optional stream)
  "Return the validated UTF-8 payload size and value count. Write to STREAM if supplied."
  (unless (consp message)
    (world-frame--fail ':syntax))
  (let ((limit  (world-frame--octet-limit))
        (count  0)
        (octets 0))
    (labels ((emit-character (character)
               "Count the UTF-8 bytes of CHARACTER. Write CHARACTER to STREAM if supplied."
               (let ((code (char-code character)))
                 (incf octets (cond
                                ((< code #x80)
                                 1)
                                ((< code #x800)
                                 2)
                                ((or (<= #xd800 code #xdfff) (> code #x10ffff))
                                 (world-frame--fail ':encoding))
                                ((< code #x10000)
                                 3)
                                (t
                                 4))))
               (when (> octets limit)
                 (world-frame--fail ':size))
               (when stream
                 (write-char character stream)))

             (emit-text (text)
               "Count TEXT and write to STREAM if supplied."
               (loop for character across text do (emit-character character)))

             (charge (depth)
               "Charge one emitted list or atom at DEPTH."
               (unless (and (<= depth *world-frame-depth-limit*)
                            (<= (incf count) *world-frame-value-limit*))
                 (world-frame--fail ':structure)))

             (emit (value depth &optional structured-p)
               "Emit VALUE at DEPTH with structured scalar spelling if STRUCTURED-P is true."
               (charge depth)
               (when structured-p
                 (cond
                   ((null value)
                    (setf value ':null))
                   ((json-false-p value)
                    (setf value nil))
                   ((or (eq value t) (eq value ':null) (stringp value) (numberp value)
                        (hash-table-p value) (vectorp value))
                    nil)
                   (t
                    (world-frame--fail ':syntax))))
               (typecase value
                 (cons
                  (emit-character #\()
                  (loop for tail = value then (rest tail)
                        while (consp tail)
                        do (unless (eq tail value) (emit-character #\Space))
                           (emit (first tail) (1+ depth))
                        finally (unless (null tail) (world-frame--fail ':syntax)))
                  (emit-character #\)))
                 (string
                  (when (> (length value) limit)
                    (world-frame--fail ':size))
                  (emit-character #\")
                  (loop for character across value
                        do (when (find character '(#\" #\\)) (emit-character #\\))
                           (emit-character character))
                  (emit-character #\"))
                 (hash-table
                  (when (> (+ count 1 (* 3 (hash-table-count value))) *world-frame-value-limit*)
                    (world-frame--fail ':structure))
                  (let ((keys (sort (loop for key being the hash-keys of value
                                         collect (if (stringp key) key (world-frame--fail ':syntax)))
                                    #'string<)))
                    (emit-character #\()
                    (emit ':object (1+ depth))
                    (loop for tail on keys
                          for key = (first tail)
                          do (when (and (rest tail) (string= key (second tail)))
                               (world-frame--fail ':syntax))
                             (emit-text " (")
                             (charge (1+ depth))
                             (emit key (+ depth 2))
                             (emit-character #\Space)
                             (emit (gethash key value) (+ depth 2) t)
                             (emit-character #\)))
                    (emit-character #\))))
                 (vector
                  (emit-character #\()
                  (emit ':array (1+ depth))
                  (loop for member across value
                        do (emit-character #\Space)
                           (emit member (1+ depth) t))
                  (emit-character #\)))
                 (keyword
                  (let ((name (symbol-name value)))
                    (unless (eq (world-frame--keyword name) value)
                      (world-frame--fail ':keyword))
                    (emit-character #\:)
                    (loop for character across name do (emit-character (char-downcase character)))))
                 ((member t nil)
                  (emit-text (if value "t" "nil")))
                 (symbol
                  (unless (world-frame-name-p value) (world-frame--fail ':keyword))
                  (emit-character #\:)
                  (loop for character across (symbol-name value)
                        do (emit-character (char-downcase character))))
                 (rational
                  (unless (world-frame-rational-p value)
                    (world-frame--fail ':number))
                  (emit-text (princ-to-string value)))
                 (float
                  (unless (world-frame--finite-float-p value)
                    (world-frame--fail ':number))
                  (emit-text (princ-to-string value)))
                 (otherwise
                  (world-frame--fail ':syntax)))))
      (with-standard-io-syntax
        (let ((*read-default-float-format* 'double-float))
          (emit message 0))))
    (values octets count)))

(-> world-frame-size (list &key (:header-p boolean)) (values (integer 0) (integer 0)))
(defun world-frame-size (message &key (header-p t))
  "Return the validated UTF-8 size and value count. Include the header if HEADER-P is true."
  (multiple-value-bind (octets count) (world-frame--emit message)
    (values (+ (if header-p 4 0) octets) count)))

(-> world-frame--render (list) string)
(defun world-frame--render (message)
  "Render MESSAGE as one bounded data form."
  (with-output-to-string (stream)
    (world-frame--emit message stream)))

(-> world-frame-encode (list) (vector (unsigned-byte 8)))
(defun world-frame-encode (message)
  "Return the binary header and UTF-8 payload of MESSAGE as one frame."
  (let* ((payload (handler-case (utf8-string-to-octets (world-frame--render message))
                    (utf8-conversion-failed () (world-frame--fail ':encoding))))
         (size    (length payload)))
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

(-> world-mux--socket-stream (sb-bsd-sockets:socket) stream)
(defun world-mux--socket-stream (socket)
  "Return the buffered octet stream for SOCKET."
  (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                           :element-type '(unsigned-byte 8)
                                           :buffering    ':full))

(-> world-mux--connect-socket (string (integer 1 65535)) sb-bsd-sockets:socket)
(defun world-mux--connect-socket (host port)
  "Connect to the numeric IPv4 endpoint at HOST and PORT."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp)))
    (handler-case
        (progn
          (setf (sb-bsd-sockets:sockopt-tcp-nodelay socket) t)
          (sb-bsd-sockets:socket-connect socket (sb-bsd-sockets:make-inet-address host) port)
          socket)
      (error (condition)
        ; mallet:suppress no-ignore-errors -- cleanup must not mask a connection failure
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (error 'world-terminal-error :operation ':connect :cause condition
                                     :message "Could not connect to the world endpoint.")))))
