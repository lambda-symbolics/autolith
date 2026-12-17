;;;; -- SB-BSD-SOCKETS Compatibility Layer on MISER-SOCKET --

(defpackage #:sb-bsd-sockets-internal
  (:use #:cl)
  (:export #:eintr))

(in-package #:sb-bsd-sockets-internal)

(defparameter eintr 4)

(defpackage #:sb-bsd-sockets
  (:use #:cl)
  (:export
   #:socket
   #:inet-socket
   #:local-socket
   #:make-inet-address
   #:socket-bind
   #:socket-listen
   #:socket-accept
   #:socket-connect
   #:socket-close
   #:socket-shutdown
   #:socket-name
   #:socket-make-stream
   #:socket-send
   #:socket-file-descriptor
   #:sockopt-reuse-address
   #:sockopt-tcp-nodelay
   #:non-blocking-mode
   #:socket-error
   #:socket-error-errno
   #:connection-refused-error
   #:name-service-error))

(in-package #:sb-bsd-sockets)

(define-condition socket-error (error)
  ((errno
    :initarg       :errno
    :initform      0
    :reader        socket-error-errno
    :documentation "The underlying OS error code, when known.")
   (cause
    :initarg       :cause
    :initform      nil
    :reader        socket-error-cause
    :documentation "The underlying MISER-SOCKET condition."))
  (:report (lambda (condition stream)
             (if (socket-error-cause condition)
                 (princ (socket-error-cause condition) stream)
                 (format stream "Socket error (errno ~D)."
                         (socket-error-errno condition)))))
  (:documentation "A BSD socket operation failed."))

(define-condition connection-refused-error (socket-error)
  ()
  (:documentation "A TCP connection attempt was refused by the peer."))

(define-condition name-service-error (socket-error)
  ()
  (:documentation "Host name resolution failed."))

(defun %translate-socket-error (condition)
  "Signal the corresponding SB-BSD-SOCKETS condition for CONDITION."
  (let ((code (or (miser-socket:socket-error-code condition) 0)))
    (cond
      ((typep condition 'miser-socket:connection-refused-error)
       (error 'connection-refused-error :errno code :cause condition))
      ((typep condition 'miser-socket:name-resolution-error)
       (error 'name-service-error :errno code :cause condition))
      (t
       (error 'socket-error :errno code :cause condition)))))

(defmacro %with-translated-errors (&body body)
  `(handler-case (progn ,@body)
     (miser-socket:socket-error (condition)
       (%translate-socket-error condition))))

(defclass socket ()
  ((type
    :initarg       :type
    :initform      ':stream
    :reader        socket-type)
   (protocol
    :initarg       :protocol
    :initform      ':tcp
    :reader        socket-protocol)
   (raw
    :initarg       :raw
    :initform      nil
    :accessor      socket--raw)
   (stream
    :initform      nil
    :accessor      socket--stream)
   (reuse-address-p
    :initform      nil
    :accessor      socket--reuse-address-p)
   (nodelay-p
    :initform      nil
    :accessor      socket--nodelay-p)
   (non-blocking-p
    :initform      nil
    :accessor      socket--non-blocking-p)
   (bind-address
    :initform      nil
    :accessor      socket--bind-address)
   (bind-port
    :initform      nil
    :accessor      socket--bind-port))
  (:documentation "A MISER-SOCKET-backed compatibility wrapper."))

(defclass inet-socket (socket)
  ()
  (:documentation "An IPv4/IPv6 stream or datagram socket."))

(defclass local-socket (socket)
  ()
  (:documentation "Placeholder for Unix domain sockets."))

(defun make-inet-address (dotted-quads)
  "Parse DOTTED-QUADS (a string or 4-element sequence) into an IPv4 octet vector."
  (%with-translated-errors
    (cond
      ((stringp dotted-quads)
       (miser-socket:parse-address dotted-quads))
      ((and (typep dotted-quads 'sequence) (= (length dotted-quads) 4))
       (make-array 4 :element-type '(unsigned-byte 8) :initial-contents dotted-quads))
      (t
       (error 'socket-error :errno 22)))))

(defun sockopt-reuse-address (socket)
  (if (socket--raw socket)
      (%with-translated-errors
        (miser-socket:socket-option (socket--raw socket) ':reuse-address))
      (socket--reuse-address-p socket)))

(defun (setf sockopt-reuse-address) (value socket)
  (setf (socket--reuse-address-p socket) (not (null value)))
  (when (socket--raw socket)
    (%with-translated-errors
      (setf (miser-socket:socket-option (socket--raw socket) ':reuse-address)
            (not (null value)))))
  value)

(defun sockopt-tcp-nodelay (socket)
  (if (socket--raw socket)
      (%with-translated-errors
        (miser-socket:socket-option (socket--raw socket) ':nodelay))
      (socket--nodelay-p socket)))

(defun (setf sockopt-tcp-nodelay) (value socket)
  (setf (socket--nodelay-p socket) (not (null value)))
  (when (socket--raw socket)
    (%with-translated-errors
      (setf (miser-socket:socket-option (socket--raw socket) ':nodelay)
            (not (null value)))))
  value)

(defun non-blocking-mode (socket)
  (socket--non-blocking-p socket))

(defun (setf non-blocking-mode) (value socket)
  (setf (socket--non-blocking-p socket) (not (null value)))
  value)

(defun socket-bind (socket &rest address)
  "Record the bind ADDRESS for SOCKET."
  (etypecase socket
    (inet-socket
     (setf (socket--bind-address socket) (first address)
           (socket--bind-port socket) (or (second address) 0))
     socket)
    (local-socket
     (error 'socket-error :errno 95))))

(defun socket-listen (socket backlog)
  "Open a TCP listener for SOCKET using its bound address and BACKLOG."
  (etypecase socket
    (inet-socket
     (%with-translated-errors
       (let ((host (or (socket--bind-address socket) "127.0.0.1"))
             (port (or (socket--bind-port socket) 0)))
         (setf (socket--raw socket)
               (miser-socket:tcp-listen host port
                                        :backlog       backlog
                                        :reuse-address (socket--reuse-address-p socket)))))
     socket)
    (local-socket
     (error 'socket-error :errno 95))))

(defun socket-accept (socket)
  "Accept one TCP client connection on listening SOCKET."
  (%with-translated-errors
    (let ((client (miser-socket:tcp-accept (socket--raw socket) :element-type nil)))
      (make-instance 'inet-socket :type ':stream :protocol ':tcp :raw client))))

(defun socket-connect (socket &rest address)
  "Connect SOCKET to ADDRESS (HOST PORT for IP sockets)."
  (etypecase socket
    (inet-socket
     (%with-translated-errors
       (let ((host (first address))
             (port (second address)))
         (setf (socket--raw socket)
               (miser-socket:tcp-connect host port
                                         :element-type nil
                                         :nodelay      (socket--nodelay-p socket)))))
     socket)
    (local-socket
     (error 'socket-error :errno 95))))

(defun socket-name (socket)
  "Return the local address and port bound to SOCKET."
  (%with-translated-errors
    (when (and (null (socket--raw socket)) (typep socket 'inet-socket) (socket--bind-address socket))
      (socket-listen socket 16))
    (miser-socket:socket-local-address (socket--raw socket))))

(defun socket-make-stream (socket &key input output (element-type 'character)
                                    (external-format ':utf-8) (buffering ':full)
                                    timeout auto-close serve-events)
  "Return a duplex stream attached to SOCKET."
  (declare (ignore input output auto-close serve-events))
  (%with-translated-errors
    (let ((raw (socket--raw socket)))
      (when timeout
        (setf (miser-socket:socket-option raw ':receive-timeout) timeout)
        (setf (miser-socket:socket-option raw ':send-timeout) timeout))
      (or (socket--stream socket)
          (miser-socket:socket-stream raw)
          (setf (socket--stream socket)
                (miser-socket:make-socket-stream raw
                                                 :element-type    element-type
                                                 :external-format external-format
                                                 :buffering       buffering))))))

(defun socket-send (socket buffer length &key address oob eor dontroute dontwait nosignal confirm more)
  "Send octets from BUFFER on SOCKET."
  (declare (ignore oob eor dontroute dontwait nosignal confirm more))
  (%with-translated-errors
    (let* ((raw    (socket--raw socket))
           (end    (or length (length buffer)))
           (stream (or (socket--stream socket) (and raw (miser-socket:socket-stream raw)))))
      (cond
        (stream
         (write-sequence buffer stream :start 0 :end end)
         (finish-output stream)
         end)
        (address
         (miser-socket:socket-send raw buffer :start 0 :end end
                                   :host (first address) :port (second address)))
        (t
         (miser-socket:socket-send raw buffer :start 0 :end end))))))

(defun socket-shutdown (socket &key (direction ':io))
  "Shut down one or both directions of SOCKET."
  (%with-translated-errors
    (when (socket--raw socket)
      (miser-socket:socket-shutdown (socket--raw socket)
                                    (ecase direction
                                      (:io     ':both)
                                      (:input  ':read)
                                      (:output ':write)))))
  nil)

(defun socket-close (socket &key abort)
  "Close SOCKET and any attached stream."
  (when (and socket (socket--raw socket))
    (%with-translated-errors
      (miser-socket:socket-close (socket--raw socket) :abort abort))
    (setf (socket--raw socket) nil
          (socket--stream socket) nil))
  nil)

(defun socket-file-descriptor (socket)
  "Return the underlying OS descriptor of SOCKET, or -1 if closed."
  (let* ((raw    (and socket (socket--raw socket)))
         (handle (and raw (miser-internal/sockets/sockets::%socket-handle raw))))
    (or (and handle (miser-internal/sockets/sockets::%handle-fd handle)) -1)))

(defun socket-errno ()
  "Return the last socket error code."
  0)
