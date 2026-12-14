(in-package #:autolith)

;;;; -- Captured Payload Budgets --

(defparameter *world-mux-payload-octet-limit* (* 32 1024 1024)
  "The maximum UTF-8 size of captured wire values.")

(defparameter *world-mux-payload-value-limit* 1048576
  "The maximum number of values in captured wire data.")

(defparameter *world-mux-payload-native-limit* (* 128 1024 1024)
  "The conservative allocation allowance for retained native components.")

(defstruct world-mux-payload-budget
  "The process-wide admission counter for captures or decodes."
  (lock (make-lock "Autolith payload budget"))
  (used 0)
  (limit 4))

(defparameter *world-mux-payload-capture-budget* (make-world-mux-payload-budget)
  "The admission budget for retained captures and in-flight encoders.")

(defparameter *world-mux-payload-decode-budget* (make-world-mux-payload-budget :limit 2)
  "The admission budget for in-flight client decodes.")

(defstruct world-mux-payload
  "Immutable captured components and their sequential wire transfer."
  identifier
  purpose
  components
  text
  octets
  values
  (offset 0)
  busy-p
  cancelled-p
  released-p)

(-> world-mux-payload--acquire (world-mux-payload-budget) null)
(defun world-mux-payload--acquire (budget)
  "Reserve one permit from BUDGET or report capacity pressure."
  (with-lock-held ((world-mux-payload-budget-lock budget))
    (when (>= (world-mux-payload-budget-used budget) (world-mux-payload-budget-limit budget))
      (world-mux-reject ':busy "The captured payload budget is full."))
    (incf (world-mux-payload-budget-used budget)))
  nil)

(-> world-mux-payload--return (world-mux-payload-budget) null)
(defun world-mux-payload--return (budget)
  "Return one reserved permit to BUDGET."
  (with-lock-held ((world-mux-payload-budget-lock budget))
    (decf (world-mux-payload-budget-used budget)))
  nil)

(-> world-mux-payload--admit (list) null)
(defun world-mux-payload--admit (components)
  "Check the native size and structure of COMPONENTS without copying or encoding them."
  (let ((bytes 0)
        (nodes 0))
    (labels ((charge (amount)
               "Account for conservative native storage."
               (when (> (incf bytes amount) *world-mux-payload-native-limit*)
                 (world-mux-reject ':frame-limit "The captured components exceed the native size allowance.")))

             (walk (value depth)
               "Visit VALUE within the depth, node and native storage allowances."
               (unless (and (<= depth *world-frame-depth-limit*)
                            (<= (incf nodes) *world-mux-payload-value-limit*))
                 (world-mux-reject ':frame-limit "The captured components exceed the structural allowance."))
               (charge 128)
               (typecase value
                 (cons
                  (loop for tail = value then (rest tail)
                        while (consp tail)
                        do (charge 64)
                           (walk (first tail) (1+ depth))
                        finally (unless (null tail) (world-frame--fail ':syntax))))
                 (string
                  (charge (* 4 (length value))))
                 (hash-table
                  (charge (* 64 (hash-table-count value)))
                  (maphash (lambda (key member)
                             (walk key (1+ depth))
                             (walk member (1+ depth)))
                           value))
                 (vector
                  (charge (* 8 (length value)))
                  (loop for member across value do (walk member (1+ depth))))
                 (otherwise
                  (unless (or (member value '(t nil)) (json-false-p value) (world-frame-name-p value)
                              (world-frame-rational-p value)
                              (and (floatp value) (world-frame--finite-float-p value)))
                    (world-frame--fail ':syntax))))))
      (walk components 0)))
  nil)

(-> world-mux-payload--copy (list) list)
(defun world-mux-payload--copy (components)
  "Return a detached copy of admitted native COMPONENTS."
  (portable-value-map
   components
   (lambda (value child)
     (typecase value
       (string
        (copy-seq value))
       (hash-table
        (let ((copy (make-hash-table :test #'equal)))
          (maphash (lambda (key member) (setf (gethash (funcall child key) copy) (funcall child member))) value)
          copy))
       (vector
        (map 'vector child value))
       (otherwise
        value)))
   :containers-p t :proper-lists-p t :list-node-policy ':container
   :maximum-depth *world-frame-depth-limit* :maximum-nodes *world-mux-payload-value-limit*))

(-> world-mux-payload--release-locked (world-mux-payload) null)
(defun world-mux-payload--release-locked (payload)
  "Release PAYLOAD storage and the capture permit once."
  (unless (world-mux-payload-released-p payload)
    (setf (world-mux-payload-released-p payload) t
          (world-mux-payload-components payload) nil
          (world-mux-payload-text payload) nil)
    (world-mux-payload--return *world-mux-payload-capture-budget*))
  nil)

(-> world-mux-payload--find-locked (world-mux-route string) (option world-mux-payload))
(defun world-mux-payload--find-locked (route identifier)
  "Find the capture with exact IDENTIFIER on ROUTE under the connection mutex."
  (find identifier (world-mux-route-payloads route) :key #'world-mux-payload-identifier :test #'equal))

(-> world-mux-payload--discard-locked (world-mux-route &optional (option world-mux-payload)) null)
(defun world-mux-payload--discard-locked (route &optional payload)
  "Cancel PAYLOAD or every capture on ROUTE and defer release until encoding finishes."
  (dolist (candidate (if payload (list payload) (world-mux-route-payloads route)))
    (setf (world-mux-route-payloads route) (remove candidate (world-mux-route-payloads route))
          (world-mux-payload-cancelled-p candidate) t)
    (unless (world-mux-payload-busy-p candidate)
      (world-mux-payload--release-locked candidate)))
  nil)

(-> world-mux-payload-discard (world-mux-route &key (:identifier (option string))) null)
(defun world-mux-payload-discard (route &key identifier)
  "Cancel the named capture or all retained captures of ROUTE."
  (with-lock-held ((world-mux-connection-lock (world-mux-route-connection route)))
    (if identifier
        (when-let ((payload (world-mux-payload--find-locked route identifier)))
          (world-mux-payload--discard-locked route payload))
        (world-mux-payload--discard-locked route)))
  nil)

(-> world-mux-payload--check-route-locked (world-mux-route keyword) null)
(defun world-mux-payload--check-route-locked (route purpose)
  "Check exact route admission and the capacity for PURPOSE under the connection mutex."
  (let ((connection (world-mux-route-connection route)))
    (unless (and (eq route (gethash (world-mux-route-identifier route) (world-mux-connection-routes connection)))
                 (not (or (world-mux-route-close-reason route)
                          (world-mux-connection-reason connection)
                          (world-mux-connection-draining-p connection))))
      (world-mux-reject ':conflict "The payload route is no longer admitted."))
    (unless (member (if (eq purpose ':event) ':payload-events ':payload-hydration)
                    (world-mux-connection-capabilities connection))
      (world-mux-reject ':permission-denied "Negotiate the payload capability first."))
    (when (and (eq purpose ':snapshot)
               (find purpose (world-mux-route-payloads route) :key #'world-mux-payload-purpose))
      (world-mux-reject ':busy "Finish or release the previous captured snapshot.")))
  nil)

(-> world-mux-payload--prepare (list keyword) world-mux-payload)
(defun world-mux-payload--prepare (components purpose)
  "Reserve a permit and return a detached capture of COMPONENTS for PURPOSE."
  (world-mux-payload--acquire *world-mux-payload-capture-budget*)
  (let ((prepared-p nil))
    (unwind-protect
         (progn
           (world-mux-payload--admit components)
           (let ((payload (make-world-mux-payload :identifier (make-identifier) :purpose purpose
                                                 :components (world-mux-payload--copy components))))
             (setf prepared-p t)
             payload))
      (unless prepared-p (world-mux-payload--return *world-mux-payload-capture-budget*)))))

(-> world-mux-payload--reference (world-mux-route world-mux-payload) list)
(defun world-mux-payload--reference (route payload)
  "Return the exact route reference for PAYLOAD."
  (list :payload-id (world-mux-payload-identifier payload) :subscription-id (world-mux-route-identifier route)
        :channel-id (world-mux-route-channel-id route)))

(-> world-mux-payload--install-locked (world-mux-route world-mux-payload) list)
(defun world-mux-payload--install-locked (route payload)
  "Install prepared PAYLOAD after route revalidation under the connection mutex."
  (let ((reference (world-mux-payload--reference route payload)))
    (world-mux-payload--check-route-locked route (world-mux-payload-purpose payload))
    (push payload (world-mux-route-payloads route))
    reference))

(-> world-mux-payload-capture (world-mux-route list) list)
(defun world-mux-payload-capture (route components)
  "Retain a detached snapshot of COMPONENTS for ROUTE and return the route-bound reference."
  (let ((connection (world-mux-route-connection route)))
    (with-lock-held ((world-mux-connection-lock connection))
      (world-mux-payload--check-route-locked route ':snapshot))
    (let ((payload     (world-mux-payload--prepare components ':snapshot))
          (installed-p nil))
      (unwind-protect
           (with-lock-held ((world-mux-connection-lock connection))
             (prog1 (world-mux-payload--install-locked route payload)
               (setf installed-p t)))
        (unless installed-p (world-mux-payload--release-locked payload))))))


;;;; -- Captured Live Events --

(-> world-mux-payload-event-item (world-mux-route list)
    (values (option world-mux-item) (option world-mux-payload)))
(defun world-mux-payload-event-item (route packet)
  "Return the encoded event and an optional detached capture, or two NIL values after admission failure."
  (handler-case (values (world-mux--output-item packet) nil)
    (world-frame-error (condition)
      (unless (and (member ':payload-events (world-mux-connection-capabilities (world-mux-route-connection route)))
                   (member (world-frame-error-reason condition) '(:size :structure)))
        (return-from world-mux-payload-event-item (values nil nil)))
      (let ((payload    nil)
            (prepared-p nil))
        (unwind-protect
             (handler-case
                 (let ((small (copy-list packet)))
                   (setf payload (world-mux-payload--prepare (list :event packet) ':event)
                         (getf (rest small) :data) (list :payload-reference (world-mux-payload--reference route payload)))
                   (let ((item (world-mux--output-item small)))
                     (setf prepared-p t)
                     (values item payload)))
               (world-frame-error () (values nil nil))
               (world-mux-request-error () (values nil nil)))
          (when (and payload (not prepared-p))
            (world-mux-payload--release-locked payload)))))))


;;;; -- Sequential Captured Reads --

(-> world-mux-payload--render (world-mux-payload) null)
(defun world-mux-payload--render (payload)
  "Encode the captured components of PAYLOAD once with the existing wire codec."
  (unless (world-mux-payload-text payload)
    (let ((*world-frame-octet-limit* *world-mux-payload-octet-limit*)
          (*world-frame-value-limit* *world-mux-payload-value-limit*))
      (multiple-value-bind (octets values) (world-frame-size (world-mux-payload-components payload) :header-p nil)
        (setf (world-mux-payload-text payload) (world-frame--render (world-mux-payload-components payload))
              (world-mux-payload-octets payload) octets
              (world-mux-payload-values payload) values
              (world-mux-payload-components payload) nil))))
  nil)

(-> world-mux-payload--page-limit () (integer 1))
(defun world-mux-payload--page-limit ()
  "Return a character count within the physical frame capacity after metadata and UTF-8 escaping."
  (let ((limit (floor (- (world-frame--octet-limit) 1024) 4)))
    (unless (plusp limit) (world-frame--fail ':size))
    limit))

(-> world-mux-payload-read (world-mux-route list) list)
(defun world-mux-payload-read (route fields)
  "Read the next bounded codec-text page or release the capture of ROUTE."
  (let* ((connection  (world-mux-route-connection route))
         (identifier  (getf fields :payload-id))
         (offset      (getf fields :offset))
         (release-p   (getf fields :release-p))
         (completed-p nil)
         (payload     nil))
    (unless (and (non-empty-string-p identifier) (<= (length identifier) 128)
                 (typep offset '(integer 0)) (typep release-p 'boolean)
                 (intersection '(:payload-hydration :payload-events) (world-mux-connection-capabilities connection)))
      (world-mux-reject ':invalid-arguments "Supply a negotiated payload reference and a nonnegative offset."))
    (with-lock-held ((world-mux-connection-lock connection))
      (setf payload (world-mux-payload--find-locked route identifier))
      (unless (and payload
                   (eq route (gethash (world-mux-route-identifier route) (world-mux-connection-routes connection)))
                   (not (world-mux-route-close-reason route)))
        (world-mux-reject ':conflict "The captured payload is no longer available on this route."))
      (when release-p
        (world-mux-payload--discard-locked route payload)
        (return-from world-mux-payload-read (list :released-p t)))
      (when (world-mux-payload-busy-p payload)
        (world-mux-reject ':busy "A captured payload read is already in progress."))
      (unless (= offset (world-mux-payload-offset payload))
        (world-mux-payload--discard-locked route payload)
        (world-mux-reject ':conflict "The captured payload offset is out of order."))
      (setf (world-mux-payload-busy-p payload) t))
    (unwind-protect
         (progn
           ;; Encoding and slicing happen outside the publication and connection locks.
           (world-mux-payload--render payload)
           (let* ((text (world-mux-payload-text payload))
                  (end  (min (length text) (+ offset (world-mux-payload--page-limit))))
                  (page (list :payload-id identifier :offset offset :next-offset end
                              :total (length text) :octets (world-mux-payload-octets payload)
                              :values (world-mux-payload-values payload) :content (subseq text offset end))))
             (world-frame-size (list :reply :id #xffffffffffffffff :result page))
             (with-lock-held ((world-mux-connection-lock connection))
                (unless (and (eq payload (world-mux-payload--find-locked route identifier))
                            (not (world-mux-payload-cancelled-p payload)))
                 (world-mux-reject ':conflict "The payload route closed during the read."))
               (setf (world-mux-payload-offset payload) end
                     completed-p t)
               (when (= end (length text))
                  (world-mux-payload--discard-locked route payload)))
             page))
      (with-lock-held ((world-mux-connection-lock connection))
        (setf (world-mux-payload-busy-p payload) nil)
        (unless completed-p
          (when (eq payload (world-mux-payload--find-locked route identifier))
            (world-mux-payload--discard-locked route payload)))
        (when (world-mux-payload-cancelled-p payload)
          (world-mux-payload--release-locked payload))))))


;;;; -- Shared Client Hydration --

(-> world-mux-payload--fetch (world-mux-route list) list)
(defun world-mux-payload--fetch (route reference)
  "Read and decode the complete bounded native value identified by REFERENCE on ROUTE."
  (unless (and (world-mux--response-record-p reference '(:payload-id :subscription-id :channel-id))
               (equal (getf reference :subscription-id) (world-mux-route-identifier route))
               (equal (getf reference :channel-id) (world-mux-route-channel-id route)))
    (world-frame--fail ':syntax))
  (let ((connection   (world-mux-route-connection route))
        (identifier   (getf reference :payload-id))
        (subscription (getf reference :subscription-id))
        (channel      (getf reference :channel-id))
        (offset       0)
        (text         nil)
        (octets       nil)
        (values       nil)
        (completed-p  nil)
        (acquired-p   nil))
    (unless (and (non-empty-string-p identifier) (<= (length identifier) 128)
                 (non-empty-string-p subscription) (non-empty-string-p channel)
                 (intersection '(:payload-hydration :payload-events)
                               (getf (world-mux-connection-hello connection) :capabilities)))
      (world-frame--fail ':syntax))
    (unwind-protect
         (progn
           (world-mux-payload--acquire *world-mux-payload-decode-budget*)
           (setf acquired-p t)
           (loop
             (let* ((page    (world-mux-call connection ':payload-read :channel-id channel
                                             :fields                               (list :subscription-id subscription :payload-id identifier :offset offset)))
                    (content (getf page :content))
                    (next    (getf page :next-offset))
                    (total   (getf page :total)))
               (unless (and (equal identifier (getf page :payload-id))
                            (eql offset (getf page :offset))
                            (typep total `(integer 1 ,*world-mux-payload-octet-limit*))
                            (typep (getf page :octets) `(integer 1 ,*world-mux-payload-octet-limit*))
                            (<= total (getf page :octets))
                            (typep (getf page :values) `(integer 1 ,*world-mux-payload-value-limit*))
                            (stringp content) (<= 1 (length content) (world-mux-payload--page-limit))
                            (typep next '(integer 1))
                            (= next (+ offset (length content))) (<= next total))
                 (world-frame--fail ':syntax))
               (unless text
                 (setf text (make-string total) octets (getf page :octets) values (getf page :values)))
               (unless (and (= total (length text)) (= octets (getf page :octets)) (= values (getf page :values)))
                 (world-frame--fail ':syntax))
               (replace text content :start1 offset)
               (setf offset next)
               (when (= offset total) (return))))
           (let ((*world-frame-octet-limit* *world-mux-payload-octet-limit*)
                 (*world-frame-value-limit* *world-mux-payload-value-limit*))
             (let ((components (world-frame--parse text)))
               (multiple-value-bind (actual-octets actual-values) (world-frame-size components :header-p nil)
                 (unless (and (= actual-octets octets) (= actual-values values))
                   (world-frame--fail ':syntax)))
              (with-lock-held ((world-mux-connection-lock connection))
                (unless (and (not (world-mux-route-close-reason route))
                             (eq route (gethash (world-mux-route-identifier route) (world-mux-connection-routes connection))))
                  (world-mux-reject ':conflict "The subscription changed during hydration.")))
              (setf completed-p t)
              components)))
      (setf text nil)
      (when acquired-p
        (world-mux-payload--return *world-mux-payload-decode-budget*)
        (setf acquired-p nil))
      (unless completed-p
        ;; Cleanup is best effort after a transport or decoding failure.
        (handler-case
            (world-mux-call connection ':payload-read :channel-id channel
                            :fields                               (list :subscription-id subscription :payload-id identifier :offset offset :release-p t))
          (error () nil))))))

(-> world-mux-payload-hydrate
    (world-mux-connection list &key (:route (option world-mux-route)) (:cut-p boolean)) list)
(defun world-mux-payload-hydrate (connection value &key route cut-p)
  "Restore the captured components of VALUE for the original request ROUTE."
  (if-let ((reference (getf value :payload-reference)))
    (progn
      (unless (and route (eq connection (world-mux-route-connection route)))
        (world-frame--fail ':syntax))
      (let ((components (world-mux-payload--fetch route reference)))
        (unless (and (world-mux--response-record-p components '(:interactions))
                     (listp (getf components :interactions)) (listp (getf components :streams)))
          (world-frame--fail ':syntax))
        (remf value :payload-reference)
        (if (and cut-p (getf value :snapshot))
            (setf (getf (getf value :snapshot) :streams) (getf components :streams)
                  (getf (getf (getf value :snapshot) :state) :interactions) (getf components :interactions))
            (setf (getf value :interactions) (getf components :interactions)))
        value))
    value))

(-> world-mux-payload-hydrate-event (world-mux-route list) list)
(defun world-mux-payload-hydrate-event (route packet)
  "Restore the descriptor of the exact captured event PACKET for ROUTE."
  (let* ((connection (world-mux-route-connection route))
         (fields     (rest packet))
         (reference  (when (and (member (getf fields :topic) '(:interaction-opened :interaction-updated))
                                (world-mux--response-record-p (getf fields :data) nil))
                       (getf (getf fields :data) :payload-reference))))
    (if reference
        (progn
          (unless (and (member ':payload-events (getf (world-mux-connection-hello connection) :capabilities))
                       (member (getf fields :topic) '(:interaction-opened :interaction-updated)))
            (world-frame--fail ':syntax))
          (let* ((components (world-mux-payload--fetch route reference))
                 (event      (getf components :event)))
            (unless (and (world-mux--response-record-p components '(:event))
                         (consp event) (eq (first event) ':event)
                         (world-mux--response-record-p (rest event) '(:subscription-id :epoch :cursor :topic :data))
                         (loop for key in '(:subscription-id :channel-id :epoch :cursor :topic :operation-id)
                               always (equal (getf fields key) (getf (rest event) key))))
              (world-frame--fail ':syntax))
            event))
        packet)))
