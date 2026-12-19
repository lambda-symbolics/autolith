(in-package #:autolith)

;;;; -- Channel HTTP Proxy --

(defstruct (broker-proxy (:constructor broker-proxy--create))
  "A channel owns one loopback listener and its active connections."
  listener port domains-function thread stopping-p
  (lock (make-lock "Broker proxy connections"))
  (connections (make-hash-table)))

(define-condition broker-proxy-rejection (error)
  ((status :initarg :status :reader broker-proxy-rejection-status
           :documentation "The HTTP status to send before closing the connection."))
  (:documentation "The proxy rejected a request before contacting the origin.")
  (:report (lambda (condition stream)
             (format stream "The proxy rejected the request with HTTP ~D."
                     (broker-proxy-rejection-status condition)))))

(-> broker-proxy--require (t &optional integer) null)
(defun broker-proxy--require (valid-p &optional (status 400))
  "Reject the request with STATUS unless VALID-P is true."
  (unless valid-p
    (error 'broker-proxy-rejection :status status)))

(-> broker-proxy--allowed-p (string list) boolean)
(defun broker-proxy--allowed-p (host patterns)
  "Match HOST against exact domain names or subdomains below a wildcard suffix."
  (and (sandbox-domain-pattern-p host)
       (not (find #\* host))
       (not (string-equal host "localhost"))
       (not (uiop:string-suffix-p host ".localhost"))
       (some #'alpha-char-p host)
       (some (lambda (pattern)
               (if (uiop:string-prefix-p "*." pattern)
                   (uiop:string-suffix-p host (string-downcase (subseq pattern 1)))
                   (string-equal pattern host)))
             patterns)))

(-> broker-proxy--public-p (vector) boolean)
(defun broker-proxy--public-p (address)
  "Accept only public unicast IPv4 destinations. Exclude special-use and metadata ranges."
  (and (= 4 (length address))
       (destructuring-bind (a b c d) (coerce address 'list)
         (not (or (member a '(0 10 127)) (>= a 224)
                  (and (= a 100) (<= 64 b 127))
                  (and (= a 169) (= b 254))
                  (and (= a 172) (<= 16 b 31))
                  (and (= a 192) (or (= b 168) (and (= b 0) (member c '(0 2)))
                                     (and (= b 88) (= c 99))))
                  (and (= a 198) (or (member b '(18 19)) (and (= b 51) (= c 100))))
                  (and (= a 203) (= b 0) (= c 113))
                  (and (= a 168) (= b 63) (= c 129) (= d 16)))))))

(-> broker-proxy--resolve (string) list)
(defun broker-proxy--resolve (host)
  "Resolve the absolute DNS name of HOST once. Only IPv4 sockets are used."
  (let ((entry (sb-bsd-sockets:get-host-by-name (concatenate 'string host "."))))
    (when entry
      (sb-bsd-sockets:host-ent-addresses entry))))

(-> broker-proxy--target (broker-proxy string boolean) (values vector integer))
(defun broker-proxy--target (proxy authority tunnel-p)
  "Authorize AUTHORITY against the live policy and pin its address for this connection."
  (let* ((colon (position #\: authority))
         (host  (string-downcase (subseq authority 0 colon)))
         (port  (when colon (subseq authority (1+ colon)))))
    (broker-proxy--require (and (not (find #\[ authority))
                                (broker-proxy--allowed-p host (funcall (broker-proxy-domains-function proxy))))
                           403)
    (broker-proxy--require (if port
                               (and (<= 1 (length port) 5) (every #'digit-char-p port)
                                    (<= 1 (parse-integer port) 65535))
                               (not tunnel-p)))
    (let ((addresses (broker-proxy--resolve host)))
      (broker-proxy--require addresses 502)
      (broker-proxy--require (every #'broker-proxy--public-p addresses) 403)
      (values (first addresses) (if port (parse-integer port) 80)))))


;;;; -- Request Framing --

(-> broker-proxy--send (sb-bsd-sockets:socket vector &optional integer) null)
(defun broker-proxy--send (socket bytes &optional (count (length bytes)))
  "Send COUNT octets from BYTES even when the kernel accepts a partial write."
  (loop while (plusp count)
        for sent = (sb-bsd-sockets:socket-send socket bytes count)
        do (unless (and sent (plusp sent))
             (error 'end-of-file :stream nil))
           (decf count sent)
           (when (plusp count)
             (setf bytes (subseq bytes sent (+ sent count)))))
  nil)

(-> broker-proxy--headers (sb-bsd-sockets:socket) list)
(defun broker-proxy--headers (client)
  "Read at most 32 KiB of ASCII headers without consuming body or tunnel bytes."
  (let ((byte  (make-array 1 :element-type '(unsigned-byte 8)))
        (lines nil)
        (left  32768))
    (labels ((next ()
               (broker-proxy--require (plusp left) 431)
               (decf left)
               (broker-proxy--require (sb-sys:wait-until-fd-usable
                                       (sb-bsd-sockets:socket-file-descriptor client) ':input 15 nil) 408)
               (broker-proxy--require (eql 1 (nth-value 1 (sb-bsd-sockets:socket-receive client byte 1))))
               (aref byte 0)))
      (loop for line = (with-output-to-string (stream)
                         (loop for code = (next) until (= code 13)
                               do (broker-proxy--require (or (= code 9) (<= 32 code 126)))
                                  (write-char (code-char code) stream)))
            do (broker-proxy--require (= (next) 10))
               (when (zerop (length line))
                 (return (nreverse lines)))
               (push line lines)))))

(-> broker-proxy--decimal (string) integer)
(defun broker-proxy--decimal (text)
  "Parse one bounded decimal Content-Length field."
  (broker-proxy--require (and (<= 1 (length text) 19) (every #'digit-char-p text)))
  (parse-integer text))

(-> broker-proxy--fields (list string boolean) (values list integer))
(defun broker-proxy--fields (lines authority tunnel-p)
  "Validate the host and body length and remove proxy and connection fields."
  (let ((host nil) (size nil) (fields nil))
    (dolist (line lines)
      (let* ((colon (position #\: line))
             (key   (string-downcase (subseq line 0 colon)))
             (value (and colon (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))
        (broker-proxy--require (and colon (plusp colon)
                                    (every (lambda (c) (or (alphanumericp c) (char= c #\-))) key)))
        (cond
          ((equal key "host")
           (broker-proxy--require (and (not host) (string-equal authority value)))
           (setf host value))
          ((equal key "content-length")
           (broker-proxy--require (not size))
           (setf size (broker-proxy--decimal value)))
          ((member key '("transfer-encoding" "upgrade" "trailer" "expect") :test #'equal)
           (error 'broker-proxy-rejection :status 400))
          ((not (member key '("proxy-authorization" "proxy-connection" "connection" "keep-alive" "te")
                        :test #'equal))
           (push line fields)))))
    (broker-proxy--require (or (not tunnel-p) (zerop (or size 0))))
    (when size
      (push (format nil "Content-Length: ~D" size) fields))
    (values (nreverse fields) (or size 0))))

(-> broker-proxy--request (broker-proxy list) (values vector integer (option vector) integer))
(defun broker-proxy--request (proxy lines)
  "Parse one absolute HTTP request or CONNECT. Return address, port, origin headers and body size."
  (let ((parts (uiop:split-string (or (first lines) "") :separator " ")))
    (broker-proxy--require (= (length parts) 3))
    (destructuring-bind (method target version) parts
      (let* ((tunnel-p  (equal method "CONNECT"))
             (absolute  (and (not tunnel-p) (uiop:string-prefix-p "http://" target)))
             (end       (when absolute (position-if (lambda (ch) (find ch "/?")) target :start 7)))
             (authority (if absolute (subseq target 7 end) target))
             (path      (if end (subseq target end) "/")))
        (broker-proxy--require (and (member version '("HTTP/1.0" "HTTP/1.1") :test #'equal)
                                    (plusp (length method)) (every #'upper-case-p method)
                                    (or tunnel-p absolute) (not (find #\Tab target))
                                    (not (find #\# target)) (not (find #\\ target))))
        (multiple-value-bind (fields size) (broker-proxy--fields (rest lines) authority tunnel-p)
          (multiple-value-bind (address port) (broker-proxy--target proxy authority tunnel-p)
            (values address port
                    (unless tunnel-p
                      (utf8-string-to-octets
                       (with-output-to-string (output)
                         (flet ((line (text)
                                  (write-string text output)
                                  (write-char #\Return output)
                                  (write-char #\Linefeed output)))
                           (line (format nil "~A ~A~A HTTP/1.1" method (if (char= (char path 0) #\?) "/" "") path))
                           (line (concatenate 'string "Host: " authority))
                           (mapc #'line fields)
                           (line "Connection: close")
                           (line "")))))
                    size)))))))


;;;; -- Forwarding --

(-> broker-proxy--connect (sb-bsd-sockets:socket vector integer) null)
(defun broker-proxy--connect (socket address port)
  "Connect SOCKET to the pinned ADDRESS and PORT with a bounded wait."
  (setf (sb-bsd-sockets:non-blocking-mode socket) t)
  (handler-case (sb-bsd-sockets:socket-connect socket address port)
    (sb-bsd-sockets:operation-in-progress ()
      (broker-proxy--require (sb-sys:wait-until-fd-usable
                              (sb-bsd-sockets:socket-file-descriptor socket) ':output 10 nil) 502)))
  (broker-proxy--require (equalp address (sb-bsd-sockets:socket-peername socket)) 502)
  (setf (sb-bsd-sockets:non-blocking-mode socket) nil)
  nil)

(-> broker-proxy--copy (sb-bsd-sockets:socket sb-bsd-sockets:socket &optional (option integer)) null)
(defun broker-proxy--copy (source destination &optional count)
  "Copy COUNT bytes or relay until EOF. Reject a truncated fixed-length body."
  (let ((buffer (make-array 16384 :element-type '(unsigned-byte 8))))
    (loop while (or (null count) (plusp count))
          for limit = (min (or count (length buffer)) (length buffer))
          do (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor source) ':input nil nil)
             (let ((bytes (nth-value 1 (sb-bsd-sockets:socket-receive source buffer limit))))
               (when (eql bytes 0)
                 (broker-proxy--require (null count))
                 (return))
               (when bytes
                 (broker-proxy--send destination buffer bytes)
                 (when count
                   (decf count bytes))))))
  nil)

(-> broker-proxy--shutdown (sb-bsd-sockets:socket) null)
(defun broker-proxy--shutdown (socket)
  "Wake blocked readers and writers before the owner closes SOCKET."
  (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction ':io))
  nil)

(-> broker-proxy--tunnel (sb-bsd-sockets:socket sb-bsd-sockets:socket) null)
(defun broker-proxy--tunnel (client origin)
  "Relay both directions of a CONNECT tunnel until the origin closes."
  (let ((upload (make-thread (lambda ()
                               (handler-case
                                   (progn
                                     (broker-proxy--copy client origin)
                                     (sb-bsd-sockets:socket-shutdown origin :direction ':output))
                                 (error ()
                                   (broker-proxy--shutdown origin))))
                             :name "Proxy tunnel upload")))
    (unwind-protect (broker-proxy--copy origin client)
      (broker-proxy--shutdown client)
      (broker-proxy--shutdown origin)
      (join-thread upload))))

(-> broker-proxy--reply (sb-bsd-sockets:socket integer) null)
(defun broker-proxy--reply (client status)
  "Send a local HTTP status without disclosing any broker diagnostics."
  (let ((newline (coerce '(#\Return #\Linefeed) 'string)))
    (broker-proxy--send client
                        (utf8-string-to-octets
                         (format nil "HTTP/1.1 ~D ~A~A~A~A" status
                                 (if (= status 200) "Connection Established" "Rejected") newline
                                 (if (= status 200) "" (concatenate 'string "Content-Length: 0" newline))
                                 newline)))))

(-> broker-proxy--serve (broker-proxy sb-bsd-sockets:socket sb-bsd-sockets:socket) null)
(defun broker-proxy--serve (proxy client origin)
  "Serve exactly one authorized request. Never tunnel a second plaintext request."
  (let ((started-p nil))
    (handler-case
        (multiple-value-bind (address port headers size)
            (broker-proxy--request proxy (broker-proxy--headers client))
          (broker-proxy--connect origin address port)
          ;; Shutdown may have raced DNS or connect while ORIGIN was still unconnected.
          (with-lock-held ((broker-proxy-lock proxy))
            (broker-proxy--require (not (broker-proxy-stopping-p proxy)) 503))
          (cond
            (headers
             (broker-proxy--send origin headers)
             (broker-proxy--copy client origin size)
             (setf started-p t)
             (broker-proxy--copy origin client))
            (t
             (setf started-p t)
             (broker-proxy--reply client 200)
             (broker-proxy--tunnel client origin))))
      (error (condition)
        (unless started-p
          (ignore-errors
            (broker-proxy--reply client (if (typep condition 'broker-proxy-rejection)
                                            (broker-proxy-rejection-status condition)
                                            502)))))))
  nil)


;;;; -- Listener and Connection Ownership --

(-> broker-proxy--socket () sb-bsd-sockets:socket)
(defun broker-proxy--socket ()
  "Allocate one TCP socket for the proxy."
  (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp))

(-> broker-proxy--accept (broker-proxy sb-bsd-sockets:socket) null)
(defun broker-proxy--accept (proxy client)
  "Publish a bounded connection worker or close CLIENT before returning."
  (let ((origin nil) (worker nil) (connections (broker-proxy-connections proxy)))
    (unwind-protect
         (with-lock-held ((broker-proxy-lock proxy))
           (unless (or (broker-proxy-stopping-p proxy) (>= (hash-table-count connections) 32))
             (setf origin (broker-proxy--socket)
                   worker (make-thread (lambda ()
                                         (unwind-protect (broker-proxy--serve proxy client origin)
                                           (with-lock-held ((broker-proxy-lock proxy))
                                             (remhash worker connections)
                                             (sb-bsd-sockets:socket-close client)
                                             (sb-bsd-sockets:socket-close origin))))
                                       :name "Broker proxy request")
                   (gethash worker connections) (list client origin))))
      (unless worker
        (sb-bsd-sockets:socket-close client)
        (when origin
          (sb-bsd-sockets:socket-close origin)))))
  nil)

(-> broker-proxy--listen (broker-proxy) null)
(defun broker-proxy--listen (proxy)
  "Accept connections until the owner stops PROXY."
  (let ((listener (broker-proxy-listener proxy)))
    (unwind-protect
         (loop until (with-lock-held ((broker-proxy-lock proxy)) (broker-proxy-stopping-p proxy))
               when (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor listener) ':input 0.1 nil)
                 do (broker-proxy--accept proxy (sb-bsd-sockets:socket-accept listener)))
      (sb-bsd-sockets:socket-close listener)))
  nil)

(-> broker-proxy-start (function) broker-proxy)
(defun broker-proxy-start (domains-function)
  "Bind a private ephemeral loopback port. Call DOMAINS-FUNCTION for every request."
  (let* ((listener (broker-proxy--socket))
         (proxy    (broker-proxy--create :listener listener :domains-function domains-function)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind listener #(127 0 0 1) 0)
           (sb-bsd-sockets:socket-listen listener 32)
           (setf (broker-proxy-port proxy) (nth-value 1 (sb-bsd-sockets:socket-name listener))
                 (broker-proxy-thread proxy) (make-thread (lambda () (broker-proxy--listen proxy))
                                                          :name "Broker proxy listener"))
           proxy)
      (unless (broker-proxy-thread proxy)
        (sb-bsd-sockets:socket-close listener)))))

(-> broker-proxy-stop (broker-proxy) null)
(defun broker-proxy-stop (proxy)
  "Stop accepting connections and join the workers after shutting down both peers."
  (let ((workers nil))
    (with-lock-held ((broker-proxy-lock proxy))
      (setf (broker-proxy-stopping-p proxy) t)
      (maphash (lambda (thread sockets)
                 (push thread workers)
                 (mapc #'broker-proxy--shutdown sockets))
               (broker-proxy-connections proxy)))
    (join-thread (broker-proxy-thread proxy))
    (mapc #'join-thread workers))
  nil)
