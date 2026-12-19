(in-package #:autolith)

;;;; -- Loopback Origin and Proxy Clients --

(-> test-broker-proxy--origin (sb-bsd-sockets:socket integer) null)
(defun test-broker-proxy--origin (socket port)
  "Answer an origin-form request or exchange bytes inside a CONNECT tunnel."
  (unwind-protect
       (case port
         (80
          (let ((headers (broker-proxy--headers socket)))
            (when (and (equal (first headers) "GET /hello?q HTTP/1.1")
                       (member "Connection: close" headers :test #'equal)
                       (not (find-if (lambda (line) (uiop:string-prefix-p "Proxy-Authorization:" line)) headers)))
              (broker-proxy--reply socket 204))))
         (443
          (when (eql 42 (aref (sb-bsd-sockets:socket-receive socket nil 1 :element-type '(unsigned-byte 8)) 0))
            (broker-proxy--send socket (utf8-string-to-octets "pong")))))
    (sb-bsd-sockets:socket-close socket))
  nil)

(-> test-broker-proxy--with-origin (function) t)
(defun test-broker-proxy--with-origin (function)
  "Run FUNCTION with synthetic DNS answers and redirect pinned connections to a loopback origin."
  (let ((listener (broker-proxy--socket))
        (connect  (symbol-function 'broker-proxy--connect))
        (workers  nil))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind listener #(127 0 0 1) 0)
           (sb-bsd-sockets:socket-listen listener 4)
           (flet ((resolve (host)
                    (if (equal host "private.example.org")
                        '(#(8 8 8 8) #(10 1 2 3))
                        '(#(8 8 8 8))))

                  (redirect (socket address port)
                    (unless (equalp address #(8 8 8 8))
                      (error 'broker-proxy-rejection :status 502))
                    (funcall connect socket #(127 0 0 1) (nth-value 1 (sb-bsd-sockets:socket-name listener)))
                    (let ((peer (sb-bsd-sockets:socket-accept listener)))
                      (push (make-thread (lambda () (test-broker-proxy--origin peer port))
                                         :name "Test proxy origin")
                            workers))
                    nil))
             (test-call-with-function-replacements
              (list (list 'broker-proxy--resolve #'resolve) (list 'broker-proxy--connect #'redirect))
              function)))
      (sb-bsd-sockets:socket-close listener)
      (mapc #'join-thread workers))))

(-> test-broker-proxy--status (integer string &key (:tunnel-p boolean) (:fields list)) integer)
(defun test-broker-proxy--status (port host &key tunnel-p fields)
  "Request HOST through the proxy at PORT. Return the HTTP status and check any tunnel."
  (let ((client (broker-proxy--socket)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect client #(127 0 0 1) port)
           (dolist (line (append (if tunnel-p
                                     (list (format nil "CONNECT ~A:443 HTTP/1.1" host)
                                           (format nil "Host: ~A:443" host))
                                     (list (format nil "GET http://~A/hello?q HTTP/1.1" host)
                                           (format nil "Host: ~A" host)))
                                 fields '("Proxy-Authorization: test" "")))
             (broker-proxy--send client (utf8-string-to-octets (format nil "~A~C~C" line #\Return #\Linefeed))))
           (let ((status (parse-integer (first (broker-proxy--headers client)) :start 9 :end 12)))
             (when (and tunnel-p (= status 200))
               (broker-proxy--send client (utf8-string-to-octets "*"))
               (test-assert (equalp (utf8-string-to-octets "pong")
                                    (sb-bsd-sockets:socket-receive client nil 4 :waitall t
                                                                               :element-type '(unsigned-byte 8)))
                            "CONNECT relays bytes in both directions."))
             status))
      (sb-bsd-sockets:socket-close client))))

(-> test-broker-proxy () t)
(defun test-broker-proxy ()
  "Test that HTTP and CONNECT enforce live grants, address checks and unambiguous framing."
  (test-broker-proxy--with-origin
   (lambda ()
     (let* ((domains '("*.example.org" "localhost" "127.0.0.1" "169.254.169.254"))
            (proxy   (broker-proxy-start (lambda () domains)))
            (port    (broker-proxy-port proxy)))
       (unwind-protect
            (progn
              (dolist (host '("example.org" "notexample.org" "localhost" "127.0.0.1" "[::1]"
                              "169.254.169.254" "private.example.org"))
                (dolist (tunnel-p '(nil t))
                  (test-assert (= 403 (test-broker-proxy--status port host :tunnel-p tunnel-p))
                             (format nil "The proxy denies ~A before opening a connection." host))))
              (test-assert (= 204 (test-broker-proxy--status port "api.example.org"))
                           "A wildcard grants access to a subdomain.")
              (push "example.org" domains)
              (test-assert (= 204 (test-broker-proxy--status port "example.org"))
                           "The same listener accepts a newly granted HTTP destination.")
              (test-assert (= 200 (test-broker-proxy--status port "EXAMPLE.ORG" :tunnel-p t))
                           "CONNECT checks the same updated policy without case sensitivity.")
              (dolist (fields '(("Host: another.org") ("Transfer-Encoding: chunked")
                                ("Content-Length: 1" "Content-Length: 2")))
                (test-assert (= 400 (test-broker-proxy--status port "example.org" :fields fields))
                             "The proxy rejects conflicting authorities and ambiguous request bodies.")))
         (broker-proxy-stop proxy))))))
