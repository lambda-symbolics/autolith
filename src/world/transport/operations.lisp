(in-package #:autolith)

;;;; -- World Operation Ledger --

(defparameter *world-operation-active-limit* 256
  "The pending operation count at which the ledger stops admitting ordinary work.")

(defparameter *world-operation-control-reserve* 16
  "The number of pending operations above the ordinary limit that the ledger reserves for controls.")

(defparameter *world-operation-scope-limit* 128
  "The maximum number of scopes in a ledger.")

(defparameter *world-operation-receipt-limit* 1024
  "The maximum number of settled receipts in a ledger.")

(defparameter *world-operation-receipt-byte-limit* (* 8 1024 1024)
  "The maximum combined size of settled outcome frames and digests in a ledger.")

(defstruct (world-operation-ledger (:constructor world-operation-ledger--make))
  "A bounded ledger of operation scopes, pending operations and settled receipts."
  (lock (make-lock "world operation ledger") :read-only t)
  (nonce (make-identifier) :type string :read-only t)
  (issued 0 :type (unsigned-byte 64))
  (active-count 0 :type (integer 0 *))
  (active-limit *world-operation-active-limit* :type (integer 0 *) :read-only t)
  (control-reserve *world-operation-control-reserve* :type (integer 0 *) :read-only t)
  (scope-limit *world-operation-scope-limit* :type (integer 0 *) :read-only t)
  (scopes (make-fifo-cache :test #'equal) :type fifo-cache :read-only t)
  (receipts (make-fifo-cache :test            #'equal
                             :maximum-count   *world-operation-receipt-limit*
                             :maximum-weight  *world-operation-receipt-byte-limit*
                             :weight-function #'world-operation-ledger--receipt-weight)
   :type fifo-cache :read-only t))

(defstruct (world-operation-lease (:constructor world-operation-lease--make (name)))
  "An opaque lease for one connected scope."
  (name "" :type string :read-only t))

(defstruct (world-operation-scope (:constructor world-operation-scope--make (resume-digest)))
  "A scope with a resume token verifier, the highest admitted operation counter, and pending operations."
  (resume-digest nil :read-only t)
  (high-water 0 :type (unsigned-byte 64))
  (lease nil :type (option world-operation-lease))
  (pending (make-hash-table) :type hash-table :read-only t))

(defstruct (world-operation-handle
              (:constructor world-operation-handle--make (key digest &key open-receipt-p submit-channel submit-origin)))
  "An opaque handle that can settle one pending operation."
  (key nil :read-only t)
  (digest nil :read-only t)
  (open-receipt-p nil :type boolean :read-only t)
  (submit-channel nil :type (option string) :read-only t)
  (submit-origin nil :read-only t)
  (submit-cancellation ':open :type (member :open :requested :transferred)))

(-> world-operation-ledger-create () world-operation-ledger)
(defun world-operation-ledger-create ()
  "Create an empty ledger with the configured limits."
  (world-operation-ledger--make))

(-> world-operation-ledger-scope
    (world-operation-ledger &key (:resume-scope t) (:resume-token t) (:pin-p boolean))
    (values (option string) (or (unsigned-byte 64) keyword) &optional (option world-operation-lease) string))
(defun world-operation-ledger-scope (ledger &key resume-scope resume-token pin-p)
  "Allocate a scope, or resume RESUME-SCOPE with a valid RESUME-TOKEN.
Return the scope name, the highest admitted operation counter, a lease if PIN-P
is true (otherwise NIL), and the resume token.
Return NIL and :BUSY if PIN-P is true and the scope is already leased, or if
allocation requires retiring a scope and none can be retired.
Return NIL and :UNAVAILABLE if resumption cannot be authorized or no more scope
names can be issued."
  (let* ((resume-p (or resume-scope resume-token))
         (token    (if resume-p
                       (when (and (stringp resume-token) (= (length resume-token) 64)
                                  (every (lambda (character) (find character "0123456789ABCDEF")) resume-token))
                         (copy-seq resume-token))
                       (daemon-random-token)))
         (digest   (when token (world-operation-ledger--resume-digest token))))
    (with-lock-held ((world-operation-ledger-lock ledger))
      (let ((scopes (world-operation-ledger-scopes ledger)))
        (cond
          (resume-p
           (let ((scope (and digest (stringp resume-scope) (fifo-cache-get scopes resume-scope))))
             (cond
               ((not (and scope (world-operation-ledger--resume-digest-matches-p scope digest)))
                (values nil ':unavailable))
               ((and pin-p (world-operation-scope-lease scope))
                (values nil ':busy))
               (t
                (fifo-cache-move-to-back scopes resume-scope)
                (world-operation-ledger--scope-values resume-scope scope :pin-p pin-p :token token)))))
          ((= (world-operation-ledger-issued ledger) #xffffffffffffffff)
           (values nil ':unavailable))
          ((and (>= (fifo-cache-count scopes) (world-operation-ledger-scope-limit ledger))
                (not (world-operation-ledger--retire-scope ledger)))
           (values nil ':busy))
          (t
           (let ((name  (format nil "~A.~D" (world-operation-ledger-nonce ledger)
                                (incf (world-operation-ledger-issued ledger))))
                 (scope (world-operation-scope--make digest)))
             (fifo-cache-put scopes name scope)
             (world-operation-ledger--scope-values name scope :pin-p pin-p :token token))))))))

(-> world-operation-ledger-release-scope (world-operation-ledger t) boolean)
(defun world-operation-ledger-release-scope (ledger lease)
  "Release LEASE and return true if it pinned a scope in LEDGER."
  (and (world-operation-lease-p lease)
       (with-lock-held ((world-operation-ledger-lock ledger))
         (let* ((name   (world-operation-lease-name lease))
                (scopes (world-operation-ledger-scopes ledger))
                (scope  (fifo-cache-get scopes name)))
           (if (and scope (eq lease (world-operation-scope-lease scope)))
               (progn
                 (setf (world-operation-scope-lease scope) nil)
                 (fifo-cache-move-to-back scopes name)
                 t)
               nil)))))

(-> world-operation-ledger-admit
    (world-operation-ledger t &key (:scope t) (:method keyword) (:channel-id (option string))
                                    (:fields list) (:sensitive-p boolean) (:control-p boolean) (:submit-origin t))
    (values keyword t))
(defun world-operation-ledger-admit (ledger identity &key scope method channel-id fields sensitive-p control-p submit-origin)
  "Admit IDENTITY in SCOPE for METHOD, CHANNEL-ID and normalized FIELDS.
SUBMIT-ORIGIN is the selected physical route for a submit that opts into loss cancellation.
If CONTROL-P is true, use the combined limit for ordinary work and controls.
If SENSITIVE-P is true, omit the request digest. For a pending operation or a
retained receipt, return :CONFLICT if either digest is absent or the digests differ.
Return :NEW and a settlement handle, :SETTLED and an outcome, or a disposition
of :PENDING, :CONFLICT, :UNAVAILABLE or :BUSY with NIL as the second value."
  (let ((digest (unless sensitive-p (world-operation-ledger--digest method channel-id fields))))
    (multiple-value-bind (disposition value)
        (with-lock-held ((world-operation-ledger-lock ledger))
          (multiple-value-bind (state counter)
              (world-operation-ledger--lookup ledger identity scope)
            (if state
                (let* ((key     (cons scope counter))
                       (pending (world-operation-scope-pending state))
                       (handle  (gethash counter pending))
                       (receipt (fifo-cache-get (world-operation-ledger-receipts ledger) key)))
                  (cond
                    ((or handle receipt)
                     (let ((stored-digest (if handle (world-operation-handle-digest handle) (first receipt))))
                       (cond
                         ((or (null digest) (not (equalp digest stored-digest)))
                          (values ':conflict nil))
                         (handle
                          (values ':pending nil))
                         (t
                          (values ':settled (rest receipt))))))
                    ((<= counter (world-operation-scope-high-water state))
                     (values ':unavailable nil))
                    ((>= (world-operation-ledger-active-count ledger)
                         (+ (world-operation-ledger-active-limit ledger)
                            (if control-p
                                (world-operation-ledger-control-reserve ledger)
                                0)))
                     (values ':busy nil))
                    ((or sensitive-p digest)
                     (setf handle (world-operation-handle--make
                                   (cons (copy-seq scope) counter) digest
                                     :open-receipt-p (and sensitive-p (eq method ':open))
                                     :submit-channel (when (and (eq method ':submit) channel-id)
                                                       (copy-seq channel-id))
                                     :submit-origin  submit-origin)
                          (gethash counter pending) handle
                          (world-operation-scope-high-water state) counter)
                     (incf (world-operation-ledger-active-count ledger))
                     (values ':new handle))
                    (t
                     (values ':unavailable nil))))
                (values ':unavailable nil))))
      (world-operation-ledger--outcome disposition value))))

(-> world-operation-ledger-request-submit-cancellation
    (world-operation-ledger string &key (:scope string) (:channel-id string)) boolean)
(defun world-operation-ledger-request-submit-cancellation (ledger identity &key scope channel-id)
  "Latch cancellation for a reader-admitted submit before application handoff."
  (with-lock-held ((world-operation-ledger-lock ledger))
    (multiple-value-bind (state counter) (world-operation-ledger--lookup ledger identity scope)
      (let ((handle (when state (gethash counter (world-operation-scope-pending state)))))
        (when (and handle (equal channel-id (world-operation-handle-submit-channel handle))
                   (not (eq (world-operation-handle-submit-cancellation handle) ':transferred)))
          (setf (world-operation-handle-submit-cancellation handle) ':requested)
          t)))))

(-> world-operation-ledger-transfer-submit-cancellation (world-operation-ledger world-operation-handle) boolean)
(defun world-operation-ledger-transfer-submit-cancellation (ledger handle)
  "Close the early cancellation gate for HANDLE and return whether cancellation was requested.
Hold the destination hub lock until the submission is installed."
  (with-lock-held ((world-operation-ledger-lock ledger))
    (prog1 (eq (world-operation-handle-submit-cancellation handle) ':requested)
      (setf (world-operation-handle-submit-cancellation handle) ':transferred))))

(-> world-operation-ledger-settle (world-operation-ledger t &key (:result t) (:error list)) boolean)
(defun world-operation-ledger-settle (ledger handle &key (result nil result-p) (error nil error-p))
  "Settle HANDLE with exactly one supplied RESULT or ERROR. Return true for a new settlement.
If HANDLE has no request digest, retain only the public identity from a successful
open, NIL for other results, or a generic :INTERNAL-ERROR. Release the handle
without a receipt if the outcome cannot be retained."
  (when (eq result-p error-p)
    (error 'world-operation-outcome-error))
  (block nil
    (unless (world-operation-handle-p handle)
      (return nil))
    (let* ((key      (world-operation-handle-key handle))
           (digest   (world-operation-handle-digest handle))
           (outcome  (cond
                       ((and digest error-p)
                        (unless (and (world-mux--record-p error '(:code :message) '(:details))
                                     (keywordp (getf error :code))
                                     (stringp (getf error :message)))
                          (error 'world-operation-outcome-error))
                        (list ':error error))
                       (digest
                        (list ':result result))
                       (error-p
                        '(:error (:code :internal-error :message "The operation failed.")))
                       ((world-operation-handle-open-receipt-p handle)
                        (list ':result (world-operation-ledger--open-result result)))
                       (t
                        '(:result nil))))
           (frame    (world-operation-ledger--encode outcome))
           (receipts (world-operation-ledger-receipts ledger)))
      (with-lock-held ((world-operation-ledger-lock ledger))
        (let* ((scope   (fifo-cache-get (world-operation-ledger-scopes ledger) (first key)))
               (pending (and scope (world-operation-scope-pending scope))))
          (unless (and pending (eq handle (gethash (rest key) pending)))
            (return nil))
          (when frame
            (let ((receipt (cons digest frame)))
              (when (<= (world-operation-ledger--receipt-weight key receipt)
                        (structlisp:fifo-cache-maximum-weight receipts))
                (fifo-cache-put receipts key receipt))))
          (remhash (rest key) pending)
          (decf (world-operation-ledger-active-count ledger))
          t)))))

(-> world-operation-ledger-status (world-operation-ledger t &key (:scope t)) (values keyword t))
(defun world-operation-ledger-status (ledger identity &key scope)
  "Return :SETTLED and the retained outcome for IDENTITY in SCOPE.
If no request digest was stored, that outcome contains only the public identity
from a successful open, a NIL result, or a generic :INTERNAL-ERROR. If there is
no receipt, return :PENDING or :UNAVAILABLE with NIL as the second value."
  (multiple-value-bind (disposition value)
      (with-lock-held ((world-operation-ledger-lock ledger))
        (multiple-value-bind (state counter)
            (world-operation-ledger--lookup ledger identity scope)
          (if state
              (let ((receipt (fifo-cache-get (world-operation-ledger-receipts ledger) (cons scope counter))))
                (cond
                  (receipt
                   (values ':settled (rest receipt)))
                  ((gethash counter (world-operation-scope-pending state))
                   (values ':pending nil))
                  (t
                   (values ':unavailable nil))))
              (values ':unavailable nil))))
    (world-operation-ledger--outcome disposition value)))

(-> world-operation-ledger--counter (t t) (option (unsigned-byte 64)))
(defun world-operation-ledger--counter (identity scope)
  "Parse the canonical positive counter of IDENTITY in SCOPE, or return NIL."
  (when (and (stringp identity) (stringp scope) (plusp (length scope)))
    (let* ((separator (length scope))
           (start     (1+ separator))
           (end       (length identity)))
      (when (and (<= 1 (- end start) 20)
                 (char= (char identity separator) #\:)
                 (string= scope identity :end2 separator)
                 (char<= #\1 (char identity start) #\9)
                 (loop for index from (1+ start) below end
                       always (char<= #\0 (char identity index) #\9)))
        (let ((counter (parse-integer identity :start start)))
          (when (typep counter '(unsigned-byte 64))
            counter))))))

(-> world-operation-ledger--lookup (world-operation-ledger t t)
    (values (option world-operation-scope) (option (unsigned-byte 64))))
(defun world-operation-ledger--lookup (ledger identity scope)
  "Return the retained scope and counter for IDENTITY, or two NIL values."
  (let ((counter (world-operation-ledger--counter identity scope)))
    (if counter
        (let ((state (fifo-cache-move-to-back (world-operation-ledger-scopes ledger) scope)))
          (if state
              (values state counter)
              (values nil nil)))
        (values nil nil))))

(-> world-operation-ledger--resume-digest (string) (vector (unsigned-byte 8)))
(defun world-operation-ledger--resume-digest (token)
  "Return the SHA-256 verifier for TOKEN."
  (ironclad:digest-sequence ':sha256 (utf8-string-to-octets token)))

(-> world-operation-ledger--resume-digest-matches-p (world-operation-scope (vector (unsigned-byte 8))) boolean)
(defun world-operation-ledger--resume-digest-matches-p (scope digest)
  "Compare the fixed-size verifiers without an early exit on differing bytes."
  (let ((expected   (world-operation-scope-resume-digest scope))
        (difference 0))
    (dotimes (index (length digest) (zerop difference))
      (setf difference (logior difference (logxor (aref expected index) (aref digest index)))))))

(-> world-operation-ledger--scope-values
    (string world-operation-scope &key (:pin-p boolean) (:token string))
    (values string (unsigned-byte 64) (option world-operation-lease) string))
(defun world-operation-ledger--scope-values (name scope &key pin-p token)
  "Return a copy of NAME, the high water for SCOPE, an optional lease, and TOKEN."
  (let ((lease (when pin-p (world-operation-lease--make (copy-seq name)))))
    (when lease
      (setf (world-operation-scope-lease scope) lease))
    (values (copy-seq name) (world-operation-scope-high-water scope) lease token)))

(-> world-operation-ledger--retire-scope (world-operation-ledger) boolean)
(defun world-operation-ledger--retire-scope (ledger)
  "Remove the least recently used unpinned scope without pending work. Return true if removed."
  (multiple-value-bind (name state found-p)
      (fifo-cache-delete-first-if
       (lambda (name state)
         (declare (ignore name))
         (and (null (world-operation-scope-lease state))
              (zerop (hash-table-count (world-operation-scope-pending state)))))
       (world-operation-ledger-scopes ledger))
    (declare (ignore state))
    (when found-p
      (let ((receipts (world-operation-ledger-receipts ledger)))
        (structlisp:fifo-cache-map
         (lambda (key receipt)
           (declare (ignore receipt))
           (when (string= (first key) name)
             (structlisp:fifo-cache-delete receipts key)))
         receipts))
      t)))

(-> world-operation-ledger--open-result (t) list)
(defun world-operation-ledger--open-result (result)
  "Return the public identity of a successful open, or NIL if RESULT has no valid identity."
  (when (plist-schema-p result :keyword-keys-p t)
    (let ((channel-id  (getf result ':channel-id))
          (incarnation (getf result ':incarnation)))
      (multiple-value-bind (key started-p) (get-properties result '(:started-p))
        (when (and key (typep started-p 'boolean)
                   (non-empty-string-p channel-id) (non-empty-string-p incarnation))
          (list :channel-id channel-id :incarnation incarnation :started-p started-p))))))

(-> world-operation-ledger--receipt-weight (cons cons) (integer 0))
(defun world-operation-ledger--receipt-weight (key receipt)
  "Return the byte size of the digest and outcome frame of RECEIPT."
  (declare (ignore key))
  (+ (length (first receipt)) (length (rest receipt))))

(-> world-operation-ledger--encode (list) (option (vector (unsigned-byte 8))))
(defun world-operation-ledger--encode (value)
  "Encode VALUE as a bounded detached frame, or return NIL if it cannot be encoded."
  (handler-case (world-frame-encode value)
    (world-frame-error () nil)))

(-> world-operation-ledger--digest (keyword (option string) list) (option (vector (unsigned-byte 8))))
(defun world-operation-ledger--digest (method channel-id fields)
  "Return a digest of METHOD, CHANNEL-ID and normalized FIELDS, or NIL if they cannot be encoded."
  (when-let ((frame (world-operation-ledger--encode (list method channel-id fields))))
    (ironclad:digest-sequence ':sha256 frame)))

(-> world-operation-ledger--outcome (keyword t) (values keyword t))
(defun world-operation-ledger--outcome (disposition value)
  "Return DISPOSITION and VALUE, decoding a settled outcome into fresh data."
  (if (eq disposition ':settled)
      (handler-case (values disposition (world-frame-decode value))
        (world-frame-error () (values ':unavailable nil)))
      (values disposition value)))

(define-condition world-operation-outcome-error (error) ()
  (:documentation "A settlement did not supply exactly one valid outcome.")
  (:report "Supply either a result or a public error with a code and message."))
