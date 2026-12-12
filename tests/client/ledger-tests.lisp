(in-package #:autolith)

;;;; -- World Operation Ledger Tests --

(-> test-client-ledger-settlement () null)
(defun test-client-ledger-settlement ()
  "Test that a normalized operation can be admitted and settled once within its scope."
  (let ((ledger (world-operation-ledger-create)))
    (multiple-value-bind (scope high-water lease token) (world-operation-ledger-scope ledger)
      (declare (ignore lease))
      (let ((identity (format nil "~A:2" scope))
            (other    (world-operation-ledger-scope ledger))
            (fields   (list :text (copy-seq "hello"))))
        (test-assert (zerop high-water) "A fresh scope did not start at zero.")
        (multiple-value-bind (disposition handle)
            (world-operation-ledger-admit ledger identity :scope scope :method ':submit
                                                          :channel-id "channel" :fields fields)
          (test-assert (eq disposition ':new) "The first operation was not admitted.")
          (setf (char (getf fields :text) 0) #\j)
          (test-assert
           (eq ':pending (world-operation-ledger-admit ledger identity :scope scope :method ':submit
                                                        :channel-id "channel" :fields '(:text "hello")))
           "The digest did not identify an identical pending operation.")
          (dolist (arguments '((:submit "channel" (:text "jello"))
                               (:submit "other" (:text "hello"))
                               (:open "channel" (:text "hello"))))
            (destructuring-bind (method channel fields) arguments
              (test-assert
               (eq ':conflict (world-operation-ledger-admit ledger identity :scope scope :method method
                                                             :channel-id channel :fields fields))
               "Expected :CONFLICT after changing the arguments, channel or method.")))
          (test-assert
           (and (eq ':pending (world-operation-ledger-status ledger identity :scope scope))
                (eq ':unavailable (world-operation-ledger-status ledger identity :scope other))
                (not (world-operation-ledger-settle (world-operation-ledger-create) handle :result nil)))
           "A pending operation or settlement handle was not isolated to its ledger and scope.")
          (dolist (outcome '(() (:result nil :error (:code :internal-error :message "Failed."))
                             (:error (:code :internal-error))))
            (test-assert
             (handler-case
                 (progn (apply #'world-operation-ledger-settle ledger handle outcome) nil)
               (world-operation-outcome-error () t))
             "An invalid outcome settled the operation."))
          (let ((result (list (copy-seq "answer"))))
            (test-assert (world-operation-ledger-settle ledger handle :result result)
                         "The pending operation was not settled.")
            (setf (char (first result) 0) #\A))
          (test-assert (not (world-operation-ledger-settle ledger handle :result nil))
                       "The same handle settled twice.")
          (multiple-value-bind (disposition outcome)
              (world-operation-ledger-admit ledger identity :scope scope :method ':submit
                                                            :channel-id "channel" :fields '(:text "hello"))
            (test-assert (and (eq disposition ':settled) (equal outcome '(:result ("answer"))))
                         "An identical retry did not return the original detached outcome.")
            (setf (char (first (getf outcome :result)) 0) #\A))
          (test-assert
           (equal '(:settled (:result ("answer")))
                  (multiple-value-list (world-operation-ledger-status ledger identity :scope scope)))
           "Changing a returned outcome changed the receipt.")
          (multiple-value-bind (resumed water)
              (world-operation-ledger-scope ledger :resume-scope scope :resume-token token)
            (test-assert (and (equal scope resumed) (eql water 2))
                         "Resuming a retained scope did not return the scope and the high-water mark."))))))
  nil)

(-> test-client-ledger-identity () null)
(defun test-client-ledger-identity ()
  "Test that only canonical positive unsigned 64-bit counters advance a retained scope."
  (let* ((ledger (world-operation-ledger-create))
         (scope  (world-operation-ledger-scope ledger)))
    (dolist (suffix '("" "0" "01" "+1" "-1" " 1" "1 " "1:2" "1a" "18446744073709551616"))
      (let ((identity (format nil "~A:~A" scope suffix)))
        (test-assert (eq ':unavailable
                         (world-operation-ledger-admit ledger identity :scope scope :method ':submit))
                     "A noncanonical or overflowing counter was admitted.")))
    (let ((identity (format nil "~A:18446744073709551615" scope)))
      (multiple-value-bind (disposition handle)
          (world-operation-ledger-admit ledger identity :scope scope :method ':submit)
        (test-assert (eq disposition ':new) "The maximum counter was not admitted.")
        (test-assert (world-operation-ledger-settle ledger handle :result nil)
                     "An explicit NIL result did not settle the operation.")
        (test-assert
         (equal '(:settled (:result nil))
                (multiple-value-list (world-operation-ledger-status ledger identity :scope scope)))
         "A NIL result was not retained.")))
    (test-assert
     (eq ':unavailable
         (world-operation-ledger-admit ledger (format nil "~A:1" scope) :scope scope :method ':submit))
     "An unused counter below the high-water mark was admitted."))
  nil)

(-> test-client-ledger-sensitive () null)
(defun test-client-ledger-sensitive ()
  "Test that sensitive inputs are not encoded for retries and that status omits response data."
  (let* ((ledger (world-operation-ledger-create))
         (scope  (world-operation-ledger-scope ledger)))
    (loop for index from 1 to 2
          for identity = (format nil "~A:~D" scope index)
          for error-p = (= index 2)
          do (multiple-value-bind (disposition handle)
                 (world-operation-ledger-admit ledger identity :scope scope :method ':answer-interaction
                                                               :fields      (list :value (make-hash-table))
                                                               :sensitive-p t)
               (test-assert (eq disposition ':new) "The operation with sensitive arguments was not admitted.")
               (test-assert
                (and (eq ':pending (world-operation-ledger-status ledger identity :scope scope))
                     (eq ':conflict (world-operation-ledger-admit ledger identity :scope scope :method ':answer-interaction
                                                                   :sensitive-p t)))
                "A pending sensitive operation did not block a retry.")
               (test-assert
                (if error-p
                    (world-operation-ledger-settle ledger handle
                                                   :error '(:code :invalid-arguments :message "private echo"))
                    (world-operation-ledger-settle ledger handle :result '(:value "private echo")))
                "The sensitive operation did not settle.")
               (multiple-value-bind (status outcome)
                   (world-operation-ledger-status ledger identity :scope scope)
                 (test-assert
                  (and (eq ':conflict (world-operation-ledger-admit ledger identity :scope scope :method ':answer-interaction))
                       (eq status ':settled)
                       (if error-p
                           (let ((failure (getf outcome :error)))
                             (and (eq (getf failure :code) ':internal-error)
                                  (null (getf failure :details))
                                  (not (search "private echo" (getf failure :message)))))
                           (equal outcome '(:result nil))))
                  "A sensitive retry was accepted or status exposed the original outcome.")))))
  nil)

(-> test-client-ledger-pressure () null)
(defun test-client-ledger-pressure ()
  "Test that scopes are retained and admissions respect the ordinary and control limits."
  (let* ((*world-operation-scope-limit*  1)
         (*world-operation-active-limit* 1)
         (ledger                         (world-operation-ledger-create)))
    (multiple-value-bind (scope high-water lease token) (world-operation-ledger-scope ledger :pin-p t)
      (let ((first       (format nil "~A:1" scope))
            (second      (format nil "~A:2" scope))
            (wrong-token (copy-seq token)))
        (setf (char wrong-token 0) (if (char= (char token 0) #\A) #\B #\A))
        (test-assert (and (stringp scope) (eql high-water 0) lease)
                     "A fresh connected scope did not return its lease and zero high water.")
        (dolist (proof (list nil wrong-token))
          (test-assert
           (equal '(nil :unavailable)
                  (multiple-value-list
                   (world-operation-ledger-scope ledger :resume-scope scope :resume-token proof :pin-p t)))
           "An invalid proof did not give the same result as a missing scope."))
        (test-assert
         (equal '(nil :busy)
                (multiple-value-list
                 (world-operation-ledger-scope ledger :resume-scope scope :resume-token token :pin-p t)))
         "Two connections could acquire the same scope.")
        (multiple-value-bind (disposition handle)
            (world-operation-ledger-admit ledger first :scope scope :method ':submit)
          (test-assert (eq disposition ':new) "The first operation was not admitted.")
          (test-assert
           (and (eq ':busy (world-operation-ledger-admit ledger second :scope scope :method ':submit))
                (eq ':pending (world-operation-ledger-admit ledger first :scope scope :method ':submit))
                (eq ':conflict (world-operation-ledger-admit ledger first :scope scope :method ':open)))
           "The active limit did not distinguish new admissions, pending retries, and conflicts.")
          (test-assert
           (world-operation-ledger-settle ledger handle :error '(:code :invalid-arguments :message "Invalid."))
           "The pending operation did not settle."))
        (test-assert
         (equal '(nil :busy) (multiple-value-list (world-operation-ledger-scope ledger :pin-p t)))
         "Scope pressure retired an idle connected scope.")
        (multiple-value-bind (disposition handle)
            (world-operation-ledger-admit ledger second :scope scope :method ':submit)
          (test-assert (eq disposition ':new) "Busy admission consumed the counter.")
          (test-assert
           (and (equal '(:settled (:error (:code :invalid-arguments :message "Invalid.")))
                       (multiple-value-list
                        (world-operation-ledger-admit ledger first :scope scope :method ':submit)))
                (eq ':conflict (world-operation-ledger-admit ledger first :scope scope :method ':open)))
           "The active limit did not distinguish settled retries and conflicts.")
          (test-assert (world-operation-ledger-release-scope ledger lease)
                       "The connected scope could not be released.")
          (test-assert
           (equal '(nil :busy) (multiple-value-list (world-operation-ledger-scope ledger :pin-p t)))
           "Scope pressure retired a disconnected scope with pending work.")
          (test-assert
           (equal '(nil :unavailable)
                  (multiple-value-list
                   (world-operation-ledger-scope ledger :resume-scope scope :resume-token wrong-token :pin-p t)))
           "An invalid proof acquired a disconnected scope.")
          (multiple-value-bind (resumed water resumed-lease resumed-token)
              (world-operation-ledger-scope ledger :resume-scope scope :resume-token token :pin-p t)
            (test-assert (and (equal scope resumed) (eql water 2) resumed-lease
                              (equal token resumed-token)
                              (not (world-operation-ledger-release-scope ledger lease)))
                         "Resuming should preserve the scope, high-water mark and token. It should issue a new lease and reject the previous one.")
            (test-assert (world-operation-ledger-settle ledger handle :result nil)
                         "The pending operation could not settle after reconnect.")
            (test-assert (world-operation-ledger-release-scope ledger resumed-lease)
                         "The resumed lease could not be released.")))
        (let ((replacement (world-operation-ledger-scope ledger :pin-p t)))
          (test-assert
           (and (stringp replacement) (not (string= replacement scope))
                (equal '(nil :unavailable)
                       (multiple-value-list
                        (world-operation-ledger-scope ledger :resume-scope scope :resume-token token :pin-p t)))
                (eq ':unavailable (world-operation-ledger-admit ledger first :scope scope :method ':submit))
                (eq ':unavailable (world-operation-ledger-status ledger first :scope scope)))
           "A retired scope could be resumed or an old identity could execute again.")))))
  (let* ((*world-operation-active-limit*    1)
         (*world-operation-control-reserve* 1)
         (ledger                            (world-operation-ledger-create))
         (scope                             (world-operation-ledger-scope ledger))
         (submit                            (format nil "~A:1" scope))
         (cancel                            (format nil "~A:2" scope))
         (retry                             (format nil "~A:3" scope)))
    (flet ((admit (identity method &key control-p)
             (world-operation-ledger-admit ledger identity :scope scope :method method :control-p control-p)))
      (test-assert (eq ':new (admit submit ':submit))
                   "The ordinary operation was not admitted.")
      (test-assert (equal '(:busy nil) (multiple-value-list (admit cancel ':cancel)))
                   "Ordinary work could use the control reserve.")
      (multiple-value-bind (disposition handle) (admit cancel ':cancel :control-p t)
        (test-assert (eq disposition ':new) "The control could not use the reserve.")
        (test-assert (equal '(:busy nil) (multiple-value-list (admit retry ':cancel :control-p t)))
                     "A new control was admitted at the combined limit.")
        (test-assert (and (eq ':pending (admit cancel ':cancel :control-p t))
                          (eq ':conflict (admit cancel ':job-cancel :control-p t)))
                     "At the combined limit, a pending control could not be retried or a conflict was missed.")
        (test-assert (world-operation-ledger-settle ledger handle :result nil)
                     "The control could not settle."))
      (test-assert (eq ':busy (admit retry ':submit))
                   "An ordinary operation was admitted even though the ordinary limit was reached.")
      (test-assert (eq ':new (admit retry ':cancel :control-p t))
                   "The busy response consumed the counter or settlement did not release a slot.")
      (test-assert (equal '(:settled (:result nil))
                          (multiple-value-list (admit cancel ':cancel :control-p t)))
                   "A settled control could not be retried at the combined limit.")))
  nil)

(-> test-client-ledger-receipt-limits () null)
(defun test-client-ledger-receipt-limits ()
  "Test that count and byte eviction remove receipts without reopening their operation identities."
  (dolist (limits '((1 4096) (8 100)))
    (destructuring-bind (*world-operation-receipt-limit* *world-operation-receipt-byte-limit*) limits
      (let* ((ledger (world-operation-ledger-create))
             (scope  (world-operation-ledger-scope ledger))
             (first  (format nil "~A:1" scope))
             (second (format nil "~A:2" scope))
             (third  (format nil "~A:3" scope)))
        (dolist (identity (list first second))
          (multiple-value-bind (disposition handle)
              (world-operation-ledger-admit ledger identity :scope scope :method ':submit)
            (test-assert (eq disposition ':new) "An operation was not admitted within the receipt limit.")
            (world-operation-ledger-settle ledger handle :result "answer")))
        (test-assert
         (and (eq ':unavailable (world-operation-ledger-status ledger first :scope scope))
              (eq ':unavailable (world-operation-ledger-admit ledger first :scope scope :method ':submit))
              (eq ':settled (world-operation-ledger-status ledger second :scope scope)))
         "Expected eviction to remove the oldest receipt and prevent reuse of its operation ID.")
        (multiple-value-bind (disposition handle)
            (world-operation-ledger-admit ledger third :scope scope :method ':submit)
          (test-assert (eq disposition ':new) "An operation could not be admitted after eviction.")
          (world-operation-ledger-settle ledger handle :result (make-string 5000 :initial-element #\x)))
        (test-assert
         (and (eq ':unavailable (world-operation-ledger-status ledger third :scope scope))
              (eq ':unavailable (world-operation-ledger-admit ledger third :scope scope :method ':submit))
              (eq ':settled (world-operation-ledger-status ledger second :scope scope)))
         "An oversized outcome displaced a receipt or reopened the operation identity."))))
  nil)
