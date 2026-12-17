(in-package #:autolith)

;;;; -- Structured Client Protocol Tests --

(-> client-protocol-tests--raw-frame (string) (vector (unsigned-byte 8)))
(defun client-protocol-tests--raw-frame (source)
  "Frame literal SOURCE without passing it through the message encoder."
  (let* ((body   (utf8-string-to-octets source))
         (length (length body))
         (frame  (make-array (+ 4 length) :element-type '(unsigned-byte 8))))
    (dotimes (index 4)
      (setf (aref frame index) (ldb (byte 8 (* 8 (- 3 index))) length)))
    (replace frame body :start1 4)))

(-> test-client-protocol-frames () null)
(defun test-client-protocol-frames ()
  "Test that the decoder accepts independent frames and rejects values outside the wire grammar."
  (let* ((message '(:reply :id 42 :result ("É水𐐷\"\\" -18 3/7 0.125d0 1.25s0 t nil
                                           (:wire-frame-probe-5 (:state :ok)))))
         (first   (world-frame-encode message))
         (second  (client-protocol-tests--raw-frame "(:reply :id 7 :result nil)"))
         (input   (flexi-streams:make-in-memory-input-stream
                   (concatenate '(vector (unsigned-byte 8)) first second))))
    (dolist (case '((t 12 2) (nil 8 2)))
      (destructuring-bind (header-p octets values) case
        (test-assert (equal (list octets values)
                            (multiple-value-list (world-frame-size '(:state) :header-p header-p)))
                     "Measurement returns exactly the byte size and value count.")))
    (test-assert (and (= (world-frame-size message) (length first))
                      (= (world-frame-size message :header-p nil) (- (length first) 4)))
                 "Measurement counts escaped UTF-8 bytes with the requested header.")
    (multiple-value-bind (packet octets) (world-frame-read input)
      (test-assert (equal packet message) "Native values round-trip over UTF-8.")
      (test-assert (= octets (length first)) "The bytes charged include the frame header."))
    (test-assert (equal '(:reply :id 7 :result nil) (world-frame-read input))
                 "The independent frame starts exactly after the first frame.")
    (test-assert (null (world-frame-read input)) "EOF between frames is clean.")
    (test-assert (equal '(:reply :result (:wire-frame-probe-5 (:state)))
                        (world-frame-decode
                         (client-protocol-tests--raw-frame
                          "(:RePlY :ReSuLt (:WiRe-FrAmE-pRoBe-5 (:StAtE)))")))
                 "Existing keywords are decoded by case-insensitive spelling in nested payloads.")
    (let* ((keyword (intern (make-string 200 :initial-element #\A) '#:keyword))
           (packet  (list :state keyword)))
      (test-assert (equal packet (world-frame-decode (world-frame-encode packet)))
                   "Keyword names longer than numeric tokens round-trip within the frame bound."))
    (dolist (pattern '("x" "É水𐐷" "\"\\"))
      (dolist (repetitions '(0 1 257 4096))
        (let* ((storage (with-output-to-string (stream)
                          (write-string "ab" stream)
                          (dotimes (index repetitions) (write-string pattern stream))
                          (write-string "cd" stream)))
               (value   (make-array (* repetitions (length pattern))
                                    :element-type           'character
                                    :displaced-to           storage
                                    :displaced-index-offset 2))
               (message (list :reply :result value))
               (literal (client-protocol-tests--raw-frame
                         (with-standard-io-syntax (format nil "(:reply :result ~S)" value)))))
          (test-assert (equalp literal (world-frame-encode message))
                       "Displaced strings have the exact bytes of independently escaped literals.")
          (test-assert (equal message (world-frame-decode literal))
                       "Empty, Unicode and escaped strings decode at different lengths."))))
    (dolist (bytes '(#(128) #(192 128) #(224 128 128) #(237 160 128)
                     #(244 144 128 128) #(245 128 128 128) #(226 130) #(226 40 161)))
      (let ((frame (client-protocol-tests--raw-frame
                    (format nil "(:reply :result ~S)" (make-string (length bytes) :initial-element #\x)))))
        (replace frame bytes :start1 (- (length frame) 2 (length bytes)))
        (test-assert (eq ':encoding
                         (handler-case (world-frame-decode frame)
                           (world-frame-error (condition) (world-frame-error-reason condition))))
                     "Invalid UTF-8 in quoted strings fails with an encoding condition.")))
    (dolist (bytes (append '(#(0 0) #(0 0 0 0) #(255 255 255 255) #(0 0 0 2 40) #(0 0 0 1 255))
                          (mapcar #'client-protocol-tests--raw-frame
                                  '("(\"unclosed)" "(:state . nil)" "(:state) (:state)" "(:state 1/0)"
                                    "(:reply :result \"\\q\")" "(:reply :result \"\\\")"
                                    "(:state #\\x)" "(:state 'x)" "(:state common-lisp:t)"
                                    "(:state :)" "(::state)"
                                    "(:state :|state|)" "(:state :state.foo)" "(:state :ſtate)"))))
      (test-assert (test-caught-error 'world-frame-error
                                     (lambda ()
                                       (world-frame-decode (coerce bytes '(vector (unsigned-byte 8))))))
                   "An invalid frame is rejected."))
    (let* ((source  "(:state :wire-vocabulary-probe :WIRE-VOCABULARY-PROBE)")
           (packet  (world-frame-decode (client-protocol-tests--raw-frame source)))
           (name    (second packet))
           (another (world-frame-decode (world-frame-encode packet))))
      (test-assert (and (symbolp name) (null (symbol-package name))
                        (eq name (third packet))
                        (not (eq name (second another)))
                        (string= (symbol-name name) (symbol-name (second another))))
                   "Unfamiliar names have one opaque identity per frame and can be re-encoded."))
    (test-assert (null (find-symbol "WIRE-VOCABULARY-PROBE" '#:keyword))
                 "Unfamiliar keyword spellings are not interned.")
    (dolist (keyword '(:|| :|reply| :|REPLY.STATE| :|REPLY:STATE| :|REPLY :STATE| :|REPLY)(:STATE| :|ſTATE|))
      (dolist (encode '(world-frame-encode world-frame-size))
        (test-assert (test-caught-error 'world-frame-error
                                       (lambda () (funcall encode (list :state keyword))))
                     "Names that could inject tokens or change symbol identity are rejected.")))
    (sb-int:with-float-traps-masked (:overflow)
      (test-assert (test-caught-error 'world-frame-error
                                     (lambda ()
                                       (world-frame-decode (client-protocol-tests--raw-frame "(:state 1e400)"))))
                   "Overflow does not yield a wire value even if the trap is masked.")))
  (let* ((key     "uninterned-structured-key-7854")
         (object  (json-object key (vector t nil (json-false) (json-object) #())))
         (message (list :reply :result object))
         (literal (client-protocol-tests--raw-frame
                   "(:reply :result (:object (\"uninterned-structured-key-7854\" (:array t :null nil (:object) (:array)))))")))
    (test-assert (= (world-frame-size message) (length literal))
                 "Structured collections use the encoded byte charge.")
    (test-assert (null (find-symbol (string-upcase key) '#:keyword)) "The arbitrary key is not a keyword.")
    (dolist (frame (list literal (world-frame-encode message)))
      (let* ((decoded (getf (rest (world-frame-decode frame)) :result))
             (items   (gethash key decoded)))
        (test-assert (and (equalp object decoded) (null (aref items 1)) (json-false-p (aref items 2))
                          (hash-table-p (aref items 3)) (zerop (hash-table-count (aref items 3)))
                          (vectorp (aref items 4)) (zerop (length (aref items 4))))
                     "Both directions preserve null, false, empty objects and empty arrays.")))
    (test-assert (null (find-symbol (string-upcase key) '#:keyword)) "Decoding string keys does not intern them.")
    (let ((scalars '(:reply :result (:status nil :value :null :items (:tool :command)))))
      (test-assert (equal scalars (world-frame-decode (world-frame-encode scalars)))
                   "Scalar false and null and ordinary keyword lists retain their native values."))
    (dolist (source '("(:reply :result (:object (\"x\" 1) (\"x\" 2)))"
                      "(:reply :result (:object (1 2)))"
                      "(:reply :result (:object (\"x\" 1 2)))"
                      "(:reply :result (:array (:status :ok)))"))
      (test-assert (test-caught-error 'world-frame-error
                                     (lambda () (world-frame-decode (client-protocol-tests--raw-frame source))))
                   "Malformed collection members are rejected."))
    (let ((duplicate (make-hash-table :test #'eq)))
      (setf (gethash (copy-seq "key") duplicate) 1 (gethash (copy-seq "key") duplicate) 2)
      (dolist (encode '(world-frame-encode world-frame-size))
        (test-assert (test-caught-error 'world-frame-error
                                       (lambda () (funcall encode (list :reply :result duplicate))))
                     "Distinct EQ keys with equal string contents cannot be emitted.")))
    (dolist (case (list (list (json-object "x" nil) 8 3) (list (vector nil) 6 2)
                       (list (json-object) 5 2) (list #() 5 2) (list "É水𐐷\"\\" 4 1)))
      (destructuring-bind (value nodes depth) case
        (let* ((packet (list :reply :result value))
               (frame  (world-frame-encode packet)))
          (let ((*world-frame-value-limit* nodes) (*world-frame-depth-limit* depth)
                (*world-frame-octet-limit* (- (length frame) 4)))
            (test-assert (equalp packet (world-frame-decode frame)) "The exact depth and value budgets admit decoding.")
            (test-assert (= (world-frame-size packet) (length frame)) "The exact budgets admit measurement.")
            (test-assert (equalp frame (world-frame-encode packet)) "The exact budgets admit encoding."))
          (dolist (limit '(:nodes :depth :bytes))
            (let ((*world-frame-value-limit* (if (eq limit ':nodes) (1- nodes) 262144))
                  (*world-frame-depth-limit* (if (eq limit ':depth) (1- depth) 64))
                  (*world-frame-octet-limit* (if (eq limit ':bytes) (- (length frame) 5) (* 8 1024 1024))))
              (test-assert (test-caught-error 'world-frame-error (lambda () (world-frame-decode frame)))
                           "Decoding rejects the first value, depth or byte beyond the budget.")
              (dolist (encode '(world-frame-encode world-frame-size))
                (test-assert (test-caught-error 'world-frame-error (lambda () (funcall encode packet)))
                             "Emission charges the same collection tags, pairs, keys and members."))))))))
  (client-protocol-tests--json-arguments)
  nil)

(-> client-protocol-tests--json-arguments () null)
(defun client-protocol-tests--json-arguments ()
  "Test that complete JSON arguments round-trip or fail with explicit conditions."
  (flet ((round-trip (arguments)
           (let* ((value  (application-transcript--arguments arguments))
                  (packet (list :reply :result value)))
             (getf (rest (world-frame-decode (world-frame-encode packet))) :result))))
    (let* ((nested (loop with value = 0
                         repeat 40 do (setf value (vector value))
                         finally (return value)))
           (source (json-object "command" (make-string 600000 :initial-element #\λ)
                                (make-string 262145 :initial-element #\k) t
                                "members" (make-array 20000 :initial-element 0)
                                "nested" nested)))
      (dolist (arguments (list source (json-encode source)))
        (test-assert (equalp source (round-trip arguments))
                     "Fitting strings, keys, arrays and nesting survive conversion and physical framing.")))
    (dolist (case (list (list ':bytes (json-object "x" (make-string 80 :initial-element #\x)))
                       (list ':bytes (json-object "x" (make-string 40 :initial-element #\λ)))
                       (list ':depth (vector (vector (vector (vector (vector 0))))))
                       (list ':nodes (make-array 80 :initial-element 0))))
      (destructuring-bind (budget source) case
        (let ((*world-frame-octet-limit* (if (eq budget ':bytes) 64 *world-frame-octet-limit*))
              (*world-frame-depth-limit* (if (eq budget ':depth) 4 *world-frame-depth-limit*))
              (*world-frame-value-limit* (if (eq budget ':nodes) 64 *world-frame-value-limit*)))
          (dolist (arguments (list source (json-encode source)))
            (test-assert (test-caught-error 'world-frame-error (lambda () (round-trip arguments)))
                         "Arguments beyond physical bounds fail instead of becoming null.")))))
    (let ((cycle (make-array 1)))
      (setf (aref cycle 0) cycle)
      (test-assert (test-caught-error 'world-frame-error (lambda () (round-trip cycle)))
                   "Cyclic arguments fail without unbounded traversal."))
    (test-assert
     (test-caught-error 'application-client-invalid-argument
                        (lambda () (round-trip (json-object "x" (ash 1 256)))))
     "Unrepresentable argument values fail explicitly.")
    (let* ((page    (application-client-history--collect
                     (lambda (emit)
                       (loop for arguments in '("{" "{\"command\":\"ok\"}")
                             for sequence from 1
                             do (funcall emit
                                         (application-transcript--durable
                                          "scope"
                                          (list :provider-item :seq sequence
                                                :wire-json     (json-encode
                                                                (json-object "type" "function_call"
                                                                             "call_id" (format nil "call-~D" sequence)
                                                                             "name" "shell.run" "arguments" arguments)))))))
                     :limit 2 :forward-p t :channel "room"))
           (records (getf page :records)))
      (test-assert (and (= 2 (length records))
                        (eq ':null (getf (getf (first records) :data) :arguments))
                        (equal "ok" (json-get (getf (getf (second records) :data) :arguments) "command")))
                   "Malformed provider syntax does not prevent reading the adjacent valid tool call."))
    (test-assert (eq ':null (round-trip "null")) "Valid JSON null retains the native scalar marker."))
  nil)

(-> client-protocol-tests--write (stream string) null)
(defun client-protocol-tests--write (stream source)
  "Send a literal wire frame independently of the protocol encoder."
  (write-sequence (client-protocol-tests--raw-frame source) stream)
  (finish-output stream)
  nil)

(-> client-protocol-tests--event (stream string &key (:channel string) (:cursor integer) (:topic keyword) (:data t)) null)
(defun client-protocol-tests--event (stream route &key (channel "channel") cursor (topic ':history) data)
  "Send a literal event for ROUTE."
  (client-protocol-tests--write
   stream (format nil "(:event :channel-id ~S :subscription-id ~S :epoch \"epoch\" :cursor ~D :topic ~S :data ~S :wire-skew-field-71 t)"
                  channel route cursor topic data)))

(-> client-protocol-tests--peer (stream) null)
(defun client-protocol-tests--peer (stream)
  "Serve reversed replies, ordered replay, and concurrent routes during blocked delivery."
  (let ((hello (world-frame-read stream)))
    (client-protocol-tests--write
     stream (format nil "(:reply :id ~D :wire-skew-field-71 t :result (:version 2 :server-id \"world\" :connection-id \"peer\" :operation-scope \"scope\" :operation-counter 0 :wire-skew-field-71 (:wire-kind-probe)))"
                    (third hello))))
  (client-protocol-tests--write stream "(:wire-packet-probe :wire-skew-field-71 (:wire-kind-probe))")
  (let* ((earlier (world-frame-read stream))
         (later   (world-frame-read stream)))
    (client-protocol-tests--write stream (format nil "(:reply :wire-skew-field-71 t :id ~D :result 2)" (third later)))
    (client-protocol-tests--write stream (format nil "(:reply :id ~D :result 1 :wire-skew-field-71 t)" (third earlier))))
  (let ((request (world-frame-read stream)))
    (client-protocol-tests--write
     stream (format nil "(:reply :id ~D :wire-skew-field-71 t :error (:code :wire-error-probe :message \"Unsupported.\" :wire-skew-field-71 t))"
                    (third request))))
  (let* ((subscribe (world-frame-read stream))
         (route     (getf (nthcdr 3 subscribe) :subscription-id)))
    (client-protocol-tests--write
     stream (format nil "(:reply :id ~D :result (:status :resumed :epoch \"epoch\" :cursor 3 :record-sequence 5 ~
                            :snapshot nil :judgments nil :interactions nil :state (:turn-state :idle :wire-skew-field-71 t) :wire-skew-field-71 t))"
                    (third subscribe)))
    (client-protocol-tests--write
     stream (format nil "(:event :channel-id \"channel\" :subscription-id ~S :epoch \"epoch\" :cursor 4 :topic :wire-topic-probe :data (:wire-kind-probe))"
                    route))
    (client-protocol-tests--event stream route :cursor 5 :data "replayed")
    (client-protocol-tests--event stream route :cursor 6 :topic ':subscription-ready)
    (let ((history (world-frame-read stream)))
      (unless (and (eq (first history) ':history) (equal (getf (nthcdr 3 history) :channel-id) "channel"))
        (error "Expected a nested history read."))
      (client-protocol-tests--write stream (format nil "(:reply :id ~D :result 5)" (third history))))
    (client-protocol-tests--event stream route :cursor 7 :data "blocked")
    (let* ((subscribe (world-frame-read stream))
           (other     (getf (nthcdr 3 subscribe) :subscription-id)))
      (client-protocol-tests--write
       stream (format nil "(:reply :id ~D :result (:status :fresh :epoch \"epoch\" :cursor 0 :record-sequence 0 ~
                              :judgments nil :snapshot (:state (:turn-state :idle))))"
                      (third subscribe)))
      (client-protocol-tests--event stream other :channel "other" :cursor 0 :topic ':subscription-ready)
      (flet ((retire (identifier)
               "Acknowledge an unsubscribe for the expected route."
               (let ((request (world-frame-read stream)))
                 (unless (and (eq (first request) ':unsubscribe)
                              (equal (getf (nthcdr 3 request) :subscription-id) identifier))
                   (error "Expected retirement of subscription ~A." identifier))
                 (client-protocol-tests--write stream (format nil "(:reply :id ~D :result (:status :unsubscribed))"
                                                             (third request))))))
        (let ((status (world-frame-read stream)))
          (unless (eq (first status) ':status) (error "Expected a status request."))
          ;; Both routes are ready, and the first callback is still blocked.
          (loop for cursor from 8 to 11 do
            (client-protocol-tests--event stream route :cursor cursor :data cursor))
          (client-protocol-tests--event stream other :channel "other" :cursor 1 :data "other live")
          (client-protocol-tests--write stream (format nil "(:reply :id ~D :result 3)" (third status))))
        (retire route)
        (retire other))))
  (let ((subscribe (world-frame-read stream)))
    (client-protocol-tests--write
     stream (format nil "(:reply :id ~D :result (:status :resumed :epoch \"epoch\" :cursor 9 :record-sequence 5 ~
                            :snapshot nil :judgments nil :interactions nil :state (:turn-state :idle)))"
                    (third subscribe))))
  nil)

(-> client-protocol-tests--diagnostics (boolean) null)
(defun client-protocol-tests--diagnostics (broken-output-p)
  "Check that diagnostics preserve conditions without blocking settlement or route cleanup."
  (with-test-configuration (configuration)
    (let* ((server         (make-instance 'world-server :configuration configuration))
           (ledger         (world-server-operation-ledger server))
           (scope          (world-operation-ledger-scope ledger))
           (identity       (format nil "~A:1" scope))
           (connection     (make-world-mux-connection :server           (world-mux-server-create server :identity nil)
                                                      :physical-ready-p t))
           (closed         nil)
           (*error-output* (make-string-output-stream))
           (route          (make-world-mux-route
                            :identifier "diagnostic-route" :connection connection :topics '(:history)
                            :event-function (lambda (packet) (declare (ignore packet)) (error "callback-probe~C" #\Return))
                            :close-function (lambda (reason) (setf closed reason)))))
      (when broken-output-p (close *error-output*))
      (test-call-with-function-replacements
       (list (list 'autolith-protocol::world-mux--dispatch-server
                   (lambda (&rest arguments) (declare (ignore arguments)) (error "request-probe~C" #\Escape))))
       (lambda ()
         (autolith-protocol::world-mux--run-server-request
          connection (list 1 ':invoke nil
                           (nth-value 1 (world-operation-ledger-admit ledger identity :scope scope :method ':invoke))))))
      (multiple-value-bind (status outcome) (world-operation-ledger-status ledger identity :scope scope)
        (let ((failure (getf outcome :error)))
          (test-assert (and (eq status ':settled) (eq (getf failure :code) ':internal-error)
                            (null (getf failure :details)) (not (search "request-probe" (getf failure :message)))
                            (= 1 (world-mux-queue-frames (world-mux-connection-output connection))))
                       "Settle and queue a generic reply even if diagnostics fail.")))
      (with-lock-held ((world-mux-connection-lock connection))
        (setf (gethash (world-mux-route-identifier route) (world-mux-connection-routes connection)) route)
        (autolith-protocol::world-mux--queue-delivery route '(:event :cursor 1 :topic :history :data "event") 0))
      (autolith-protocol::world-mux--deliver
       route (world-mux-item-payload (world-mux--queue-pop (autolith-protocol::world-mux-route-queue route))))
      (test-assert (and (null closed)
                        (eq route (gethash (world-mux-route-identifier route) (world-mux-connection-routes connection)))
                        (= 1 (world-mux-route-cursor route)))
                   "Advance the cursor after a failed callback even if diagnostics fail.")
      (world-mux-close connection)
      (unless broken-output-p
        (let ((output (get-output-stream-string *error-output*)))
          (test-assert (and (search "request-probe" output) (search "callback-probe" output)
                            (not (find #\Escape output)) (not (find #\Return output)))
                       "Write both actual condition reports without raw terminal controls.")))))
  nil)

(-> test-client-protocol-mux () null)
(defun test-client-protocol-mux ()
  "Test that replies match their requests and that replay is delivered in order.
Test that one blocked subscription does not delay delivery to another."
  (let* ((listener   (world-server--open-listener 0))
         (port       (nth-value 1 (sb-bsd-sockets:socket-name listener)))
         (connection nil)
         (peer       (make-thread
                      (lambda ()
                        (let ((socket (sb-bsd-sockets:socket-accept listener)))
                          (with-open-stream (stream (autolith-protocol::world-mux--socket-stream socket))
                            (client-protocol-tests--peer stream))))
                      :name "Protocol test peer")))
    (unwind-protect
         (progn
           (setf connection (world-mux-connect (list :port port :server-id "world")))
           (test-assert (equal (getf (world-mux-connection-hello connection) :operation-scope) "scope")
                        "The client exposes the negotiated operation scope.")
           (let* ((earlier (world-mux-begin-call connection ':status))
                  (later   (world-mux-begin-call connection ':status)))
             (test-assert (= 1 (world-mux-await-call connection earlier)) "Use the earlier request identity.")
             (test-assert (= 2 (world-mux-await-call connection later)) "Use the later request identity."))
           (test-assert
            (handler-case (progn (world-mux-call connection ':status) nil)
              (world-mux-request-error (condition)
                (let ((code (world-mux-request-error-code condition)))
                  (and (null (symbol-package code)) (string= (symbol-name code) "WIRE-ERROR-PROBE")))))
            "An unfamiliar error code settles its request without interrupting later calls.")
           (let ((delivered nil)
                 (buffered  nil)
                 (blocked   (sb-thread:make-semaphore))
                 (release   (sb-thread:make-semaphore))
                 (drained   (sb-thread:make-semaphore)))
             (unwind-protect
                  (let ((route (world-mux-subscribe
                                connection :channel-id "channel" :topics '(:history) :epoch "epoch" :cursor 3
                                :prepare-function (lambda (cut)
                                                    (push (list :prepared (getf cut :cursor)
                                                                (world-mux-call connection ':history :channel-id "channel"))
                                                          delivered))
                                :event-function   (lambda (event)
                                                    (let ((cursor (getf (rest event) :cursor)))
                                                      (when (= cursor 7)
                                                        (sb-thread:signal-semaphore blocked)
                                                        (sb-thread:wait-on-semaphore release))
                                                      (if (< cursor 7)
                                                          (push (getf (rest event) :data) delivered)
                                                          (push cursor buffered))
                                                      (when (= cursor 11)
                                                        (sb-thread:signal-semaphore drained))))
                                :ready-function   (lambda (route cut connection-id)
                                                    (test-assert (eq cut (world-mux-route-cut route))
                                                                 "The callback receives the route for this cut.")
                                                    (push (list :ready (getf cut :cursor) connection-id) delivered)))))
                    (sb-thread:wait-on-semaphore blocked)
                    (test-assert (equal delivered '((:ready 3 "peer") "replayed" (:prepared 3 5)))
                                 "Read history during prepare, then apply replay before the physical ready callback.")
                    (test-assert (= (world-mux-route-cursor route) 6) "Apply the ready watermark after the ignored topic.")
                    (let* ((other-event nil)
                           (other-ready (sb-thread:make-semaphore))
                           (other       (world-mux-subscribe
                                         connection :channel-id "other" :topics '(:history)
                                         :event-function (lambda (event)
                                                           (setf other-event (getf (rest event) :data))
                                                           (sb-thread:signal-semaphore other-ready)))))
                      (test-assert (= (world-mux-call connection ':status) 3) "Answer requests during blocked delivery.")
                      (sb-thread:wait-on-semaphore other-ready)
                      (test-assert (equal other-event "other live") "Deliver to another route while the first callback is blocked.")
                      (sb-thread:signal-semaphore release)
                      (sb-thread:wait-on-semaphore drained)
                      (test-assert (equal (reverse buffered) '(7 8 9 10 11)) "Deliver the buffered events in order after release.")
                      (world-mux-unsubscribe route)
                      (world-mux-unsubscribe other)))
               (sb-thread:signal-semaphore release)))
           (test-assert (test-caught-error 'world-mux-interrupted
                                          (lambda ()
                                            (world-mux-subscribe connection :channel-id "channel" :topics '(:history)
                                                                            :epoch "epoch" :cursor 3)))
                        "A resumed cut at an unrequested cursor interrupts subscription.")
           (test-assert (eq (world-mux-connection-reason connection) ':protocol-error)
                        "The client rejects the invalid cut as a protocol error."))
      (when connection (world-mux-close connection))
      (sb-bsd-sockets:socket-close listener)
      (join-thread peer)))
  (client-protocol-tests--diagnostics nil)
  (client-protocol-tests--diagnostics t)
  nil)

(-> test-client-protocol-lanes () null)
(defun test-client-protocol-lanes ()
  "Test that server lanes preserve request order and client replies retain their ownership."
  (let ((connection (make-world-mux-connection)))
    (loop for packet in '((:operation-status :id 1 :operation-id "pending")
                          (:status :id 2)
                          (:onboarding-state :id 3 :channel-id "channel")
                          (:unsubscribe :id 4 :subscription-id "route")
                          (:status :id 5))
          for identifier from 1
          do (autolith-protocol::world-mux--queue-server-request
              connection packet :identifier identifier :size 128))
    (dolist (entry (list (list (world-mux-connection-control connection) '(1 4))
                        (list (world-mux-connection-queries connection) '(2 5))
                        (list (world-mux-connection-work connection) '(3))))
      (destructuring-bind (queue identifiers) entry
        (test-assert (equal identifiers
                            (loop for item = (world-mux--queue-pop queue)
                                  while item collect (first (world-mux-item-payload item))))
                     "Each server lane preserves the identities and order of its requests."))))
  (let* ((connection (make-world-mux-connection :physical-ready-p t))
         (query      (world-mux-begin-call connection ':status))
         (control    (world-mux-begin-call connection ':unsubscribe :fields '(:subscription-id "route"))))
    (with-lock-held ((world-mux-connection-lock connection))
      (autolith-protocol::world-mux--client-reply
       connection (list :reply :id (autolith-protocol::world-mux-ticket-identifier control) :result ':unsubscribed) 0)
      (autolith-protocol::world-mux--client-reply
       connection (list :reply :id (autolith-protocol::world-mux-ticket-identifier query) :result ':running) 0))
    (test-assert (and (eq (world-mux-await-call connection query) ':running)
                      (eq (world-mux-await-call connection control) ':unsubscribed)
                      (zerop (hash-table-count (world-mux-connection-pending connection))))
                 "Reversed query and control replies settle their own tickets.")
    (world-mux-close connection))
  nil)

(-> test-client-protocol-skew () null)
(defun test-client-protocol-skew ()
  "Test that malformed packets fail and unsupported methods receive correlated replies."
  (dolist (source '("(:reply :id 1 :result nil :error (:code :unsupported :message \"No.\"))"
                    "(:reply :id 1 :wire-skew-field-71 t)"
                    "(:reply :id 1 :result nil :result t)"
                    "(:reply :id 1 :result nil :wire-skew-field-71 t :WIRE-SKEW-FIELD-71 nil)"
                    "(:event :subscription-id \"route\" :epoch \"epoch\" :cursor 1 :topic \"state\" :data nil)"
                    "(:wire-packet-probe :wire-skew-field-71 t :WIRE-SKEW-FIELD-71 nil)"))
    (let ((connection (make-world-mux-connection
                       :physical-ready-p t
                       :stream           (flexi-streams:make-in-memory-input-stream
                                          (client-protocol-tests--raw-frame source)))))
      (setf (gethash 1 (world-mux-connection-pending connection))
            (make-world-mux-ticket :identifier 1 :method ':status))
      (autolith-protocol::world-mux--client-reader connection)
      (test-assert (eq (world-mux-connection-reason connection) ':protocol-error)
                   "Malformed packets are not treated as unsupported extensions.")))
  (let* ((input      (concatenate '(vector (unsigned-byte 8))
                                  (client-protocol-tests--raw-frame "(:hello :id 1 :versions (2) :capabilities nil)")
                                  (client-protocol-tests--raw-frame "(:wire-method-probe :id 2 :wire-skew-field-71 t)")
                                  (client-protocol-tests--raw-frame "(:close :id 3 :operation-id \"scope:1\" :channel-id \"channel\" :wire-skew-field-71 t)")
                                  (client-protocol-tests--raw-frame "(:status :id 4)")))
         (connection (make-world-mux-connection :stream (flexi-streams:make-in-memory-input-stream input))))
    (test-call-with-function-replacements
     (list (list 'autolith-protocol::world-mux--server-hello
                 (lambda (connection fields)
                   (declare (ignore connection fields))
                   '(:version 2)))
           (list 'autolith-protocol::world-mux--dispatch-server
                 (lambda (connection method &key identifier fields handle)
                   (declare (ignore connection identifier fields handle))
                   (test-assert (eq method ':status) "Only the valid query reaches dispatch.")
                   (values 4 nil nil nil))))
     (lambda ()
       (autolith-protocol::world-mux--server-read connection)
       (let ((item (world-mux--queue-pop (world-mux-connection-queries connection))))
         (test-assert (not (null item)) "The next valid request is admitted on the same connection.")
         (when item (autolith-protocol::world-mux--run-server-request connection (world-mux-item-payload item))))))
    (let ((replies (mapcar (lambda (item) (world-frame-decode (world-mux-item-payload item)))
                           (world-mux-queue-head (world-mux-connection-output connection)))))
      (test-assert (equal (mapcar #'third replies) '(1 2 3 4)) "Every request receives one correlated reply.")
      (test-assert (and (eq (getf (getf (rest (second replies)) :error) :code) ':unsupported)
                        (eq (getf (getf (rest (third replies)) :error) :code) ':invalid-arguments)
                        (eql (getf (rest (fourth replies)) :result) 4)
                        (null (world-mux-connection-reason connection)))
                   "Unsupported methods and unknown mutation fields do not interrupt unrelated requests.")))
  nil)
