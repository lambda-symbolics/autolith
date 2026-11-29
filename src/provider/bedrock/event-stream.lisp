(in-package #:autolith)

;;;; -- AWS Event Stream Decoding --

(defparameter *event-stream-maximum-headers-length* (* 128 1024)
  "The longest header block, in octets, that one event stream message may carry.")

(defparameter *event-stream-maximum-payload-length* (* 24 1024 1024)
  "The longest payload, in octets, that one event stream message may carry.")

(defclass event-stream-message ()
  ((headers
    :initarg       :headers
    :reader        event-stream-message-headers
    :type          list
    :documentation "An alist of the header names and their decoded values.")
   (payload
    :initarg       :payload
    :reader        event-stream-message-payload
    :type          (simple-array (unsigned-byte 8) (*))
    :documentation "The octets of the payload."))
  (:documentation "One decoded message of an AWS event stream."))

(defclass event-stream-text-stream (trivial-gray-streams:fundamental-character-input-stream)
  ((source
    :initarg       :source
    :reader        event-stream-text-stream-source
    :type          stream
    :documentation "The binary stream of encoded messages.")
   (translator
    :initarg       :translator
    :reader        event-stream-text-stream-translator
    :type          function
    :documentation "A function from one message to the text it contributes, or to NIL.")
   (text
    :initform      ""
    :accessor      event-stream-text-stream-text
    :type          string
    :documentation "The text of the message that is being read.")
   (position
    :initform      0
    :accessor      event-stream-text-stream-position
    :type          (integer 0)
    :documentation "The index of the next unread character of the text."))
  (:documentation
   "A character stream of the text that a translator gives for each message of a binary event stream."))

(defmethod trivial-gray-streams:stream-read-char ((stream event-stream-text-stream))
  "Return the next character, decoding the next message when the current text is exhausted."
  (loop
    (let ((text     (event-stream-text-stream-text stream))
          (position (event-stream-text-stream-position stream)))
      (when (< position (length text))
        (setf (event-stream-text-stream-position stream) (1+ position))
        (return (char text position)))
      (let ((message (event-stream-read-message (event-stream-text-stream-source stream))))
        (unless message
          (return ':eof))
        (setf (event-stream-text-stream-text stream)
              (or (funcall (event-stream-text-stream-translator stream) message) "")
              (event-stream-text-stream-position stream)
              0)))))

(defmethod trivial-gray-streams:stream-unread-char ((stream event-stream-text-stream) character)
  "Make the character that was read last the next character again."
  (declare (ignore character))
  (decf (event-stream-text-stream-position stream))
  nil)

(defmethod close ((stream event-stream-text-stream) &key abort)
  "Close the binary source with STREAM."
  (close (event-stream-text-stream-source stream) :abort abort)
  (call-next-method))

(-> event-stream-read-message (stream) (option event-stream-message))
(defun event-stream-read-message (stream)
  "Read one message from the binary STREAM, or return NIL at the end of STREAM.
Signal EVENT-STREAM-ERROR for a message that breaks the encoding or that
STREAM ends inside."
  (when-let ((prelude (event-stream--read-octets stream 12 :start-p t)))
    (let* ((total-length   (event-stream--integer prelude 0 4))
           (headers-length (event-stream--integer prelude 4 4))
           (payload-length (- total-length headers-length 16)))
      (unless (= (event-stream--checksum (subseq prelude 0 8))
                 (event-stream--integer prelude 8 4))
        (event-stream--fail ':checksum "The checksum of the prelude does not match."))
      (when (> headers-length *event-stream-maximum-headers-length*)
        (event-stream--fail ':headers-length
                            (format nil "The header block of ~D octets is too long." headers-length)))
      (unless (<= 0 payload-length *event-stream-maximum-payload-length*)
        (event-stream--fail ':payload-length
                            (format nil "The payload of ~D octets is out of range." payload-length)))
      (let ((headers (event-stream--read-octets stream headers-length))
            (payload (event-stream--read-octets stream payload-length))
            (trailer (event-stream--read-octets stream 4)))
        (unless (= (event-stream--checksum prelude headers payload)
                   (event-stream--integer trailer 0 4))
          (event-stream--fail ':checksum "The checksum of the message does not match."))
        (make-instance 'event-stream-message
                       :headers (event-stream--parse-headers headers)
                       :payload payload)))))

(-> event-stream-message-header (event-stream-message string) t)
(defun event-stream-message-header (message name)
  "Return the value of the header NAME of MESSAGE, or NIL when MESSAGE has no such header."
  (rest (assoc name (event-stream-message-headers message) :test #'string=)))

(-> event-stream--fail (keyword string) nil)
(defun event-stream--fail (kind message)
  "Signal an EVENT-STREAM-ERROR of KIND that is described by MESSAGE."
  (error 'event-stream-error :kind kind :message message))

(-> event-stream--read-octets
    (stream integer &key (:start-p boolean))
    (option (simple-array (unsigned-byte 8) (*))))
(defun event-stream--read-octets (stream count &key start-p)
  "Read COUNT octets from STREAM.
Return NIL when START-P is true and STREAM is at its end. Signal
EVENT-STREAM-ERROR when STREAM ends after some of the octets."
  (let* ((octets (make-array count :element-type '(unsigned-byte 8)))
         (end    (read-sequence octets stream)))
    (cond
      ((= end count)
       octets)
      ((and start-p (zerop end))
       nil)
      (t
       (event-stream--fail ':truncated "The stream ends inside a message.")))))

(-> event-stream--integer (vector integer integer &key (:signed-p boolean)) integer)
(defun event-stream--integer (octets start count &key signed-p)
  "Return the big-endian integer in COUNT octets of OCTETS from START, in two's complement when SIGNED-P."
  (let ((value (loop with value = 0
                     for index from start below (+ start count)
                     do (setf value (logior (ash value 8) (aref octets index)))
                     finally (return value))))
    (if (and signed-p (logbitp (1- (* 8 count)) value))
        (- value (ash 1 (* 8 count)))
        value)))

(-> event-stream--checksum (&rest vector) integer)
(defun event-stream--checksum (&rest parts)
  "Return the CRC-32 of the octet vectors PARTS in sequence."
  (let ((digest (ironclad:make-digest ':crc32)))
    (dolist (part parts)
      (ironclad:update-digest digest part))
    (event-stream--integer (ironclad:produce-digest digest) 0 4)))

(-> event-stream--parse-headers ((simple-array (unsigned-byte 8) (*))) list)
(defun event-stream--parse-headers (octets)
  "Return the alist of the header names and values that the header block OCTETS encodes."
  (let ((position 0)
        (headers  nil))
    (labels ((header-start (count)
               "Return the start of the next COUNT octets and move past them."
               (when (> (+ position count) (length octets))
                 (event-stream--fail ':header "A header runs past the end of the header block."))
               (prog1 position (incf position count)))

             (header-integer (count &key signed-p)
               "Read a big-endian integer of COUNT octets."
               (event-stream--integer octets (header-start count) count :signed-p signed-p))

             (header-octets (count)
               "Read COUNT octets as a new vector."
               (let ((start (header-start count)))
                 (subseq octets start (+ start count))))

             (header-value ()
               "Read one typed header value."
               (case (header-integer 1)
                 (0
                  t)
                 (1
                  nil)
                 (2
                  (header-integer 1 :signed-p t))
                 (3
                  (header-integer 2 :signed-p t))
                 (4
                  (header-integer 4 :signed-p t))
                 ((5 8)
                  (header-integer 8 :signed-p t))
                 (6
                  (header-octets (header-integer 2)))
                 (7
                  (utf8-octets-to-string (header-octets (header-integer 2))))
                 (9
                  (header-octets 16))
                 (t
                  (event-stream--fail ':header "A header value has an unknown type.")))))
      (loop while (< position (length octets))
            do (let ((name (utf8-octets-to-string (header-octets (header-integer 1)))))
                 (when (assoc name headers :test #'string=)
                   (event-stream--fail ':duplicate-header
                                       (format nil "The header ~A occurs twice." name)))
                 (push (cons name (header-value)) headers))))
    (nreverse headers)))

(define-condition event-stream-error (autolith-error)
  ((kind
    :initarg       :kind
    :reader        event-stream-error-kind
    :type          (member :checksum :headers-length :payload-length :header :duplicate-header :truncated)
    :documentation "The rule of the encoding that the message breaks."))
  (:documentation "A message that breaks the AWS event stream encoding."))
