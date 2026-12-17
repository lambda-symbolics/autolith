(in-package #:autolith)

;;;; -- Scoped Transcript Sources --

(defparameter *application-transcript-source-byte-limit* (* 64 1024 1024)
  "The byte target for shared durable regions and legacy writer leases.")

(defstruct application-transcript-source
  "An immutable body or bounded region scoped to one transcript record."
  (identifier "" :type string :read-only t)
  (scope "" :type string :read-only t)
  (cursor nil :type list :read-only t)
  (revision "" :type string :read-only t)
  (identity nil :type (option pathname) :read-only t)
  (pathname nil :type (option pathname) :read-only t)
  (status nil :type (option platform-file-status) :read-only t)
  (length 0 :type (integer 0) :read-only t)
  (start 0 :type (integer 0) :read-only t)
  (digest "" :type string :read-only t)
  (semantic-record nil :type list :read-only t)
  (text "" :type string :read-only t))

(defstruct (application-transcript-owned-source (:include application-transcript-source))
  "A volatile body whose ownership lasts until local transcript eviction or reset."
  (lock nil :read-only t)
  (owners nil :read-only t))

(defstruct (application-transcript-deferred-source (:include application-transcript-source))
  "An appended immutable body with storage validation deferred until a source read.")

(-> application-transcript-source--weight (t application-transcript-source) (integer 0))
(defun application-transcript-source--weight (key source)
  "Return the full character-storage charge of SOURCE and the reference metadata."
  (declare (ignore key))
  (+ 4096 (* 4 (array-total-size (application-transcript-source-text source)))))

(-> application-transcript-source--make-cache () fifo-cache)
(defun application-transcript-source--make-cache ()
  "Create a shared source cache bounded by count and character storage."
  (make-fifo-cache :test 'equal :maximum-count 128
                  :maximum-weight  *application-transcript-source-byte-limit*
                  :weight-function #'application-transcript-source--weight))

(defvar *application-transcript-source-lock* (make-lock "Autolith transcript sources")
  "The lock protecting shared source admission and lookup.")

(defvar *application-transcript-sources* (application-transcript-source--make-cache)
  "The bounded cache of immutable body regions shared by transcript readers.")

(defvar *application-transcript-owned-sources* (make-hash-table :test 'equal :weakness ':value)
  "The weak index of volatile bodies owned by retained local transcript records.")

(defvar *application-transcript-source-owners* (make-hash-table :test 'eq :weakness ':key)
  "The source ownership tables of resident applications and subscriptions.")

(defvar *application-transcript-pending-source* nil
  "The single unresolved snapshot body above the region-cache budget.")

(defvar *application-transcript-source-leases* (make-hash-table :test 'equal)
  "The source and reference count of each body retained for legacy writer preparation.")

(defvar *application-transcript-source-lease-weight* 0
  "The full storage charge of the distinct sources retained for legacy writers.")

(-> application-transcript-source--claim (list) (values list (option keyword)))
(defun application-transcript-source--claim (packet)
  "Retain the bounded shared bodies needed to reconstruct PACKET for a legacy peer."
  (with-lock-held (*application-transcript-source-lock*)
    (let ((sources nil) (charge 0))
      (dolist (record (application-transcript-source--packet-records packet))
        (let* ((reference  (getf (getf record :data) :source-reference))
               (identifier (getf reference :source-id))
               (cursor     (getf record :cursor)))
          (when (and reference (<= (getf reference :length) (world-frame--octet-limit))
                     (not (find identifier sources :test #'equal :key #'application-transcript-source-identifier)))
            (let* ((lease  (gethash identifier *application-transcript-source-leases*))
                   (source (or (first lease)
                               (gethash (list (second cursor) cursor) *application-transcript-owned-sources*)
                               (when (and *application-transcript-pending-source*
                                          (equal identifier (application-transcript-source-identifier *application-transcript-pending-source*)))
                                 *application-transcript-pending-source*)
                               (fifo-cache-get *application-transcript-sources* identifier))))
              (unless (and source (equal identifier (application-transcript-source-identifier source)))
                (return-from application-transcript-source--claim (values nil ':stale-source)))
              (unless lease (incf charge (application-transcript-source--weight nil source)))
              (push source sources)))))
      (when (> (+ *application-transcript-source-lease-weight* charge) *application-transcript-source-byte-limit*)
        (return-from application-transcript-source--claim (values nil ':slow-consumer)))
      (dolist (source sources)
        (let* ((identifier (application-transcript-source-identifier source))
               (lease      (gethash identifier *application-transcript-source-leases*)))
          (if lease
              (incf (rest lease))
              (setf (gethash identifier *application-transcript-source-leases*) (cons source 1)))))
      (incf *application-transcript-source-lease-weight* charge)
      (values (mapcar #'application-transcript-source-identifier sources) nil))))

(-> application-transcript-source--release (list) null)
(defun application-transcript-source--release (identifiers)
  "Release one legacy writer reference to each source in IDENTIFIERS."
  (with-lock-held (*application-transcript-source-lock*)
    (dolist (identifier identifiers)
      (when-let ((lease (gethash identifier *application-transcript-source-leases*)))
        (when (zerop (decf (rest lease)))
          (decf *application-transcript-source-lease-weight* (application-transcript-source--weight nil (first lease)))
          (remhash identifier *application-transcript-source-leases*)))))
  nil)

(-> application-transcript-source--put (application-transcript-source) application-transcript-source)
(defun application-transcript-source--put (source)
  "Admit SOURCE with its full charge, allowing one oversized pending snapshot body."
  (let ((pending *application-transcript-pending-source*))
    (cond
      ((> (application-transcript-source--weight nil source) *application-transcript-source-byte-limit*)
       (unless (or (null pending)
                   (equal (application-transcript-source-identifier pending)
                          (application-transcript-source-identifier source)))
         (world-mux-reject ':busy "Read the pending transcript source before requesting another oversized snapshot."))
       (setf *application-transcript-pending-source* source))
      (t
       (fifo-cache-put *application-transcript-sources* (application-transcript-source-identifier source) source)
       (when (and pending (equal (application-transcript-source-identifier pending)
                                 (application-transcript-source-identifier source)))
         (setf *application-transcript-pending-source* nil)))))
  source)

(-> application-transcript-source-forget-pending (string) null)
(defun application-transcript-source-forget-pending (scope)
  "Release an oversized pending snapshot body in SCOPE."
  (with-lock-held (*application-transcript-source-lock*)
    (when (and *application-transcript-pending-source*
               (equal scope (application-transcript-source-scope *application-transcript-pending-source*)))
      (setf *application-transcript-pending-source* nil)))
  nil)

(-> application-transcript-source-retained-weight () (integer 0))
(defun application-transcript-source-retained-weight ()
  "Return the cache, pending singleton and legacy lease charges."
  (with-lock-held (*application-transcript-source-lock*)
    (+ (fifo-cache-total-weight *application-transcript-sources*) *application-transcript-source-lease-weight*
       (if *application-transcript-pending-source*
           (application-transcript-source--weight nil *application-transcript-pending-source*)
           0))))

(-> application-transcript-source-projection (string list) (option list))
(defun application-transcript-source-projection (scope raw)
  "Return the compact cached projection of the durable RAW record in SCOPE."
  (let ((cursor (list ':durable scope (application--record-sequence raw))))
    (with-lock-held (*application-transcript-source-lock*)
      (let ((source (or (when (and *application-transcript-pending-source*
                                   (equal cursor (application-transcript-source-cursor *application-transcript-pending-source*)))
                          *application-transcript-pending-source*)
                        (nth-value 1 (fifo-cache-find-if
                                      (lambda (key source)
                                        (declare (ignore key))
                                        (equal cursor (application-transcript-source-cursor source)))
                                      *application-transcript-sources*)))))
        (when source (application-transcript-source-semantic-record source))))))

(-> application-transcript-source-prepare-append (string list) list)
(defun application-transcript-source-prepare-append (scope raw)
  "Project and hash oversized text candidates into a bounded initial source region."
  (let ((candidate (case (first raw)
                     (:message
                      (getf (rest raw) :content))
                     (:provider-item
                      (getf (rest raw) :wire-json)))))
    (when (and (stringp candidate) (> (length candidate) (application-transcript-source-window-limit)))
      (when-let ((record (application-transcript--durable scope (list* (first raw) :seq 1 (rest raw)))))
        (let ((text (getf (getf record :data) :text)))
          (when (and (member (getf record :kind) '(:message :thought)) (stringp text)
                     (> (length text) (application-transcript-source-window-limit)))
            (multiple-value-bind (region start) (application-transcript-source--region text 0)
              (list :record record :digest (application-transcript-source--revision text)
                    :region region :start start))))))))

(-> application-transcript-source--reference (application-transcript-source) list)
(defun application-transcript-source--reference (source)
  "Return the scoped wire reference for SOURCE."
  (list :source-id (application-transcript-source-identifier source)
        :cursor    (application-transcript-source-cursor source)
        :revision  (application-transcript-source-revision source)
        :length    (application-transcript-source-length source)))

(-> application-transcript-source-own
    (string list string &key (:lock t) (:application (option application)) (:route (option world-mux-route))) list)
(defun application-transcript-source-own (scope cursor text &key lock application route)
  "Retain TEXT for the lifetime of a volatile record or a subscription prefix."
  (unless (and (or application route) (eq (first cursor) ':volatile) (equal (second cursor) scope))
    (world-mux-reject ':invalid-arguments "Volatile source ownership requires a scoped volatile cursor."))
  (with-lock-held (*application-transcript-source-lock*)
    (let* ((key    (list scope cursor))
           (owner  (or route application))
           (owners (or (gethash owner *application-transcript-source-owners*)
                       (setf (gethash owner *application-transcript-source-owners*) (make-hash-table :test 'equal))))
           (prior  (gethash key *application-transcript-owned-sources*))
           (source (if (and prior (eq text (application-transcript-source-text prior)))
                       prior
                       (make-application-transcript-owned-source
                        :identifier (make-identifier) :scope scope :cursor cursor
                        :revision (make-identifier) :length (length text) :text text :lock lock
                        :owners (#+sbcl sb-ext:make-weak-pointer
                                 #+miser miser-ext:make-weak-pointer owners)))))
      (setf (gethash key *application-transcript-owned-sources*) source
            (gethash cursor owners) source)
      (application-transcript-source--reference source))))

(-> application-transcript-source-owned-weight (list) (integer 0))
(defun application-transcript-source-owned-weight (cursor)
  "Return the full retained array charge of the locally owned source at CURSOR."
  (with-lock-held (*application-transcript-source-lock*)
    (let ((source (gethash (list (second cursor) cursor) *application-transcript-owned-sources*)))
      (if source
          (application-transcript-source--weight nil source)
          0))))

(-> application-transcript-source-forget (list) null)
(defun application-transcript-source-forget (cursor)
  "Release local source ownership at CURSOR."
  (with-lock-held (*application-transcript-source-lock*)
    (when-let ((source (gethash (list (second cursor) cursor) *application-transcript-owned-sources*)))
      (when-let ((owners (#+sbcl sb-ext:weak-pointer-value
                          #+miser miser-ext:weak-pointer-value
                          (application-transcript-owned-source-owners source))))
        (remhash cursor owners)))
    (remhash (list (second cursor) cursor) *application-transcript-owned-sources*))
  nil)

(-> application-transcript-source-forget-generation (string string) null)
(defun application-transcript-source-forget-generation (scope generation)
  "Release the volatile sources in SCOPE that belong to GENERATION."
  (with-lock-held (*application-transcript-source-lock*)
    (let ((keys (loop for key being the hash-keys of *application-transcript-owned-sources*
                      for cursor = (second key)
                      when (and (equal (first key) scope) (equal (third cursor) generation))
                        collect key)))
      (dolist (key keys)
        (when-let ((source (gethash key *application-transcript-owned-sources*)))
          (when-let ((owners (#+sbcl sb-ext:weak-pointer-value
                              #+miser miser-ext:weak-pointer-value
                              (application-transcript-owned-source-owners source))))
            (remhash (application-transcript-source-cursor source) owners)))
        (remhash key *application-transcript-owned-sources*))))
  nil)

(-> application-transcript-source-window-limit () (integer 1))
(defun application-transcript-source-window-limit ()
  "Return the character budget after reserving frame metadata and worst-case character encoding."
  (max 1 (floor (- (world-frame--octet-limit) 4096) 6)))

(-> application-transcript-source--valid-p (application-transcript-source) boolean)
(defun application-transcript-source--valid-p (source)
  "Return true while the original segment exists unchanged or has only grown by appending."
  (let ((pathname (application-transcript-source-pathname source))
        (prior    (application-transcript-source-status source)))
    (or (null pathname)
        (let ((status (platform-path-status *platform* pathname :follow-links-p t)))
          (and status prior (platform-file-status-same-object-p status prior)
               (or (> (platform-file-status-size status) (platform-file-status-size prior))
                   (and (= (platform-file-status-size status) (platform-file-status-size prior))
                        (= (platform-file-status-modification-time status) (platform-file-status-modification-time prior))
                        (= (platform-file-status-change-time status) (platform-file-status-change-time prior))))
               t)))))

(-> application-transcript-source--region (string (integer 0)) (values string (integer 0)))
(defun application-transcript-source--region (text offset)
  "Return a bounded immutable region of TEXT containing OFFSET, and its absolute start."
  (let* ((capacity (max 1 (min (1+ (application-transcript-source-window-limit))
                              (floor (- *application-transcript-source-byte-limit* 4096) 4))))
         (start    (min offset (max 0 (- (length text) capacity))))
         (end      (min (length text) (+ start capacity))))
    (values (if (and (zerop start) (= end (length text))) text (subseq text start end)) start)))

(-> application-transcript-source--revision (string) string)
(defun application-transcript-source--revision (text)
  "Hash immutable TEXT with bounded temporary character and UTF-8 regions."
  (let ((digest (ironclad:make-digest ':sha256)))
    (loop for start from 0 below (length text) by 65536
          do (ironclad:update-digest digest (utf8-string-to-octets (subseq text start (min (length text) (+ start 65536))))))
    (ironclad:byte-array-to-hex-string (ironclad:produce-digest digest))))

(-> application-transcript-source-retain (string list string &key (:conversation (option conversation))) list)
(defun application-transcript-source-retain (scope cursor text &key conversation)
  "Retain a bounded region of immutable TEXT and its durable lookup identity."
  (let* ((revision (application-transcript-source--revision text))
         (identity (when conversation (conversation-pathname conversation)))
         (pathname (when identity
                     (find-if (lambda (path) (<= (or (conversation-chunk-start-sequence path) 1) (third cursor)))
                              (reverse (conversation-storage-pathnames identity)))))
         (status   (when pathname (platform-path-status *platform* pathname :follow-links-p t)))
         (prior    (with-lock-held (*application-transcript-source-lock*)
                     (nth-value 1
                       (fifo-cache-find-if
                        (lambda (key source)
                          (declare (ignore key))
                          (and (equal scope (application-transcript-source-scope source))
                               (equal cursor (application-transcript-source-cursor source))))
                        *application-transcript-sources*)))))
    (when (and prior (application-transcript-deferred-source-p prior))
      (setf prior (handler-case (application-transcript-source--resolve prior)
                    (world-mux-request-error (condition)
                      (unless (eq ':stale-source (world-mux-request-error-code condition))
                        (error condition))
                      nil))))
    (let ((source
            (if (and prior (application-transcript-source--valid-p prior)
                     (equal pathname (application-transcript-source-pathname prior))
                     (= (length text) (application-transcript-source-length prior))
                     (equal revision (if (non-empty-string-p (application-transcript-source-digest prior))
                                         (application-transcript-source-digest prior)
                                         (application-transcript-source-revision prior))))
                prior
                (multiple-value-bind (region start) (application-transcript-source--region text 0)
                  (make-application-transcript-source :identifier (make-identifier) :scope scope :cursor cursor
                                                      :revision revision :identity identity :pathname pathname :status status
                                                      :length (length text) :start start :text region)))))
      (with-lock-held (*application-transcript-source-lock*)
        (application-transcript-source--put source))
      (application-transcript-source--reference source))))

(-> application-transcript-source-record (list &key (:conversation (option conversation))) list)
(defun application-transcript-source-record (record &key conversation)
  "Replace a durable message body with a shared source reference after singleton framing fails."
  (let* ((data   (getf record :data))
         (text   (getf data :text))
         (cursor (getf record :cursor)))
    (if (and (member (getf record :kind) '(:message :thought))
             (eq (first cursor) ':durable) (stringp text))
        (let ((copy (copy-list record))
              (body (copy-list data)))
          (setf (getf body :text) ""
                (getf body :source-reference)
                (application-transcript-source-retain (second cursor) cursor text :conversation conversation)
                (getf copy :data) body)
          copy)
        record)))

(-> application-transcript-source-live-record
    (list &key (:conversation (option conversation)) (:lock t) (:application (option application))
               (:preparation list)) list)
(defun application-transcript-source-live-record (record &key conversation lock application preparation)
  "Replace large settled bodies with scoped references without inspecting storage."
  (let* ((data   (getf record :data))
         (text   (getf data :text))
         (cursor (getf record :cursor)))
    (if (and (member (getf record :kind) '(:message :thought))
             (stringp text) (> (length text) (application-transcript-source-window-limit))
             (not (getf data :active-p)))
        (let* ((copy (copy-list record))
               (body (copy-list data))
               (reference
                 (case (first cursor)
                   (:volatile
                    (application-transcript-source-own (second cursor) cursor text :lock lock :application application))
                   (:durable
                    (with-lock-held (*application-transcript-source-lock*)
                      (let* ((pending *application-transcript-pending-source*)
                             (prior   (or (when (and pending (equal cursor (application-transcript-source-cursor pending))) pending)
                                          (nth-value 1 (fifo-cache-find-if
                                                        (lambda (key source)
                                                          (declare (ignore key))
                                                          (equal cursor (application-transcript-source-cursor source)))
                                                        *application-transcript-sources*))))
                             (source  (or prior
                                          (application-transcript-source--put
                                           (make-application-transcript-deferred-source
                                            :identifier (make-identifier) :scope (second cursor) :cursor cursor
                                            :semantic-record copy
                                            :revision (make-identifier) :length (length text)
                                            :digest          (getf preparation :digest "")
                                            :text (getf preparation :region text) :start (getf preparation :start 0)
                                            :identity        (when conversation (conversation-pathname conversation)))))))
                       (application-transcript-source--reference source)))))))
          (if reference
              (progn
                (setf (getf body :text) "" (getf body :source-reference) reference (getf copy :data) body)
                copy)
              record))
        record)))

(-> application-transcript-source--resolve (application-transcript-source) application-transcript-source)
(defun application-transcript-source--resolve (source)
  "Validate a deferred source against durable storage outside publication locks."
  (if (application-transcript-deferred-source-p source)
      (let* ((identity (application-transcript-source-identity source))
             (cursor   (application-transcript-source-cursor source))
             (expected (if (non-empty-string-p (application-transcript-source-digest source))
                           (application-transcript-source-digest source)
                           (application-transcript-source--revision (application-transcript-source-text source))))
             (pathname (when identity
                         (find-if (lambda (path) (<= (or (conversation-chunk-start-sequence path) 1) (third cursor)))
                                  (reverse (conversation-storage-pathnames identity)))))
             (status   (when pathname (platform-path-status *platform* pathname :follow-links-p t)))
             (body     nil))
        (unless (and identity pathname status)
          (world-mux-reject ':stale-source "The durable transcript source changed."))
        (conversation--map-record-window
         (conversation-replay-load-identity identity)
         (lambda (raw)
           (when-let ((record (application-transcript--durable (second cursor) raw)))
             (setf body (getf (getf record :data) :text))))
         :low (third cursor) :high (third cursor))
        (unless (and (stringp body) (= (length body) (application-transcript-source-length source))
                     (equal expected (application-transcript-source--revision body)))
          (world-mux-reject ':stale-source "The durable transcript source changed."))
        (multiple-value-bind (region start) (application-transcript-source--region body 0)
          (let ((resolved (make-application-transcript-source
                           :identifier      (application-transcript-source-identifier source)
                           :semantic-record (application-transcript-source-semantic-record source)
                           :scope (application-transcript-source-scope source) :cursor cursor
                           :revision (application-transcript-source-revision source) :digest expected
                           :identity identity :pathname pathname :status status
                           :length (length body) :start start :text region)))
            (unless (application-transcript-source--valid-p resolved)
              (world-mux-reject ':stale-source "The durable transcript source changed."))
            (with-lock-held (*application-transcript-source-lock*)
              (application-transcript-source--put resolved))
            resolved)))
      source))

(-> application-transcript-source--body (application-transcript-source (integer 0) (integer 0))
    (values string (integer 0)))
(defun application-transcript-source--body (source start end)
  "Return a cached region covering START through END, rereading one durable record on a region miss."
  (let ((base (application-transcript-source-start source))
        (text (application-transcript-source-text source)))
    (if (and (<= base start) (<= end (+ base (length text))))
        (values text base)
        (let ((identity (application-transcript-source-identity source))
              (cursor   (application-transcript-source-cursor source))
              (body     nil))
          (unless (and identity (application-transcript-source--valid-p source))
            (world-mux-reject ':stale-source "The durable transcript source changed."))
          (conversation--map-record-window
           (conversation-replay-load-identity identity)
           (lambda (raw)
             (when-let ((record (application-transcript--durable (second cursor) raw)))
               (setf body (getf (getf record :data) :text))))
           :low (third cursor) :high (third cursor))
          (unless (and (stringp body) (= (length body) (application-transcript-source-length source))
                         (equal (application-transcript-source--revision body)
                                (if (non-empty-string-p (application-transcript-source-digest source))
                                    (application-transcript-source-digest source)
                                    (application-transcript-source-revision source)))
                       (application-transcript-source--valid-p source))
            (world-mux-reject ':stale-source "The durable transcript source changed."))
          (multiple-value-bind (region offset) (application-transcript-source--region body start)
            (let ((replacement
                    (make-application-transcript-source
                     :identifier      (application-transcript-source-identifier source)
                     :semantic-record (application-transcript-source-semantic-record source)
                     :scope (application-transcript-source-scope source) :cursor cursor
                     :revision        (application-transcript-source-revision source)
                     :digest          (application-transcript-source-digest source)
                     :identity identity :pathname (application-transcript-source-pathname source)
                     :status          (application-transcript-source-status source)
                     :length (length body) :start offset :text region)))
              (with-lock-held (*application-transcript-source-lock*)
                (application-transcript-source--put replacement)))
            (values region offset))))))

(-> application-transcript-source-read
    (string string list &key (:before (option integer)) (:after (option integer)) (:limit (option integer))
                            (:leased-p boolean)) list)
(defun application-transcript-source-read (scope identifier cursor &key (before nil before-p) (after nil after-p) limit leased-p)
  "Read exact characters and line boundaries from a scoped source. LEASED-P permits writer-only lookup."
  (unless (and (not (and before-p after-p))
               (or (not before-p) (typep before '(integer 0)))
               (or (not after-p) (typep after '(integer 0)))
               (or (null limit) (typep limit '(integer 1))))
    (world-mux-reject ':invalid-arguments "Source windows require one nonnegative offset and a positive limit."))
  (let* ((source (with-lock-held (*application-transcript-source-lock*)
                   (let ((source (or (gethash (list scope cursor) *application-transcript-owned-sources*)
                                    (when (and *application-transcript-pending-source*
                                               (equal identifier (application-transcript-source-identifier
                                                                  *application-transcript-pending-source*)))
                                      *application-transcript-pending-source*)
                                    (fifo-cache-get *application-transcript-sources* identifier)
                                    (when leased-p (first (gethash identifier *application-transcript-source-leases*))))))
                     (unless (and source (equal identifier (application-transcript-source-identifier source))
                                  (equal scope (application-transcript-source-scope source))
                                  (equal cursor (application-transcript-source-cursor source)))
                       (world-mux-reject ':stale-source "The scoped transcript source is no longer available."))
                     source)))
         (length (application-transcript-source-length source))
         (limit  (min (or limit (application-transcript-source-window-limit))
                      (application-transcript-source-window-limit)
                      (max 1 (1- (floor (- *application-transcript-source-byte-limit* 4096) 4)))))
         (offset (if after-p after (if before-p before length))))
    (setf source (application-transcript-source--resolve source))
    (unless (application-transcript-source--valid-p source)
      (world-mux-reject ':stale-source "The durable transcript source changed."))
    (when (> offset length)
      (world-mux-reject ':invalid-arguments "The source offset is past the end of the record."))
    (let* ((start (if after-p offset (max 0 (- offset limit))))
           (end   (if after-p (min length (+ start limit)) offset)))
      (flet ((read-window ()
               "Copy the bounded requested window from the retained body."
               (multiple-value-bind (text base) (application-transcript-source--body source (max 0 (1- start)) end)
                 (list :source-id identifier :cursor cursor :length length
                       :revision     (application-transcript-source-revision source)
                       :start start :end end :text (subseq text (- start base) (- end base))
                       :line-start-p (or (zerop start) (char= (char text (- start base 1)) #\Newline))
                       :line-end-p   (or (= end length) (and (plusp end) (char= (char text (- end base 1)) #\Newline)))
                       :previous (when (plusp start) start) :next (when (< end length) end)))))
        (if (and (application-transcript-owned-source-p source) (application-transcript-owned-source-lock source))
            (with-recursive-lock-held ((application-transcript-owned-source-lock source))
              (read-window))
            (read-window))))))

(-> application-transcript-source-inline-record (list) list)
(defun application-transcript-source-inline-record (record)
  "Reconstruct a source-bearing record within the physical frame allowance."
  (let* ((data      (getf record :data))
         (reference (getf data :source-reference)))
    (if reference
        (let* ((length     (getf reference :length))
               (cursor     (getf record :cursor))
               (identifier (getf reference :source-id)))
          (when (> length (world-frame--octet-limit))
            (world-mux-reject ':unsupported-payload "The transcript record requires source support."))
          (let ((text (with-output-to-string (output)
                        (loop with offset = 0
                              for page = (when (< offset length)
                                             (application-transcript-source-read (second cursor) identifier cursor :after offset :leased-p t))
                              for end = (getf page :end)
                              while (< offset length)
                              do (unless (and (eql offset (getf page :start)) (< offset end)
                                              (equal (getf reference :revision) (getf page :revision)))
                                   (world-mux-reject ':stale-source "The transcript source window changed."))
                                 (write-string (getf page :text) output)
                                 (setf offset end))))
                (copy (copy-list record))
                (body (copy-list data)))
            (remf body :source-reference)
            (setf (getf body :text) text (getf copy :data) body)
            copy))
        record)))

(-> application-transcript-source--packet-records (list) list)
(defun application-transcript-source--packet-records (packet)
  "Return the transcript records in an event or subscription snapshot."
  (case (first packet)
    (:event
     (when (eq (getf (rest packet) :topic) ':transcript)
       (getf (getf (rest packet) :data) :records)))
    (:reply
     (getf (getf (getf (getf (rest packet) :result) :snapshot) :history) :records))))

(-> application-transcript-source--inline-packet (list) list)
(defun application-transcript-source--inline-packet (packet)
  "Reconstruct only the source-bearing transcript records in PACKET."
  (let* ((copy    (copy-list packet))
         (records (mapcar #'application-transcript-source-inline-record
                          (application-transcript-source--packet-records packet))))
    (ecase (first packet)
      (:event
       (let ((data (copy-list (getf (rest packet) :data))))
         (setf (getf data :records) records (getf (rest copy) :data) data)))
      (:reply
       (let* ((result   (copy-list (getf (rest packet) :result)))
              (snapshot (copy-list (getf result :snapshot)))
              (history  (copy-list (getf snapshot :history))))
         (setf (getf history :records) records (getf snapshot :history) history
               (getf result :snapshot) snapshot (getf (rest copy) :result) result))))
    copy))

(-> application-transcript-source--legacy-item (world-mux-route list &key (:failure-code (option keyword)))
    (option world-mux-item))
(defun application-transcript-source--legacy-item (route packet &key failure-code)
  "Encode legacy transcript output outside publication and transport locks."
  (flet ((refuse ()
           "Retire the unsupported route and settle a subscription reply if necessary."
           (with-lock-held ((world-mux-connection-lock (world-mux-route-connection route)))
             (setf (world-mux-route-output-failed-p route) t)
             (world-mux--retire-locked route (or failure-code ':unsupported-payload) :cursor (getf (rest packet) :cursor)))
           (when (eq (first packet) ':reply)
             (world-mux--output-item
              (append (list :reply :id (getf (rest packet) :id))
                      (world-mux--public-error (or failure-code ':unsupported-payload) "The transcript cannot be delivered on this route."))))))
    (if failure-code
        (refuse)
        (handler-case (world-mux--output-item (application-transcript-source--inline-packet packet))
          (world-frame-error () (refuse))
          (world-mux-request-error () (refuse))))))

(defmethod world-mux-route-output-item :around ((route world-mux-route) packet)
  "Defer legacy source reconstruction to the physical writer."
  (if (and (not (getf (world-mux-route-fields route) :sources-p))
           (some (lambda (record) (getf (getf record :data) :source-reference))
                 (application-transcript-source--packet-records packet)))
      (let ((size (world-frame-size packet)))
        (multiple-value-bind (leases failure-code) (application-transcript-source--claim packet)
          (let* ((item    (make-world-mux-item :size size))
                 (release (lambda ()
                            (when leases
                              (application-transcript-source--release leases)
                              (setf leases nil)))))
            (setf (world-mux-item-after item) release
                  (world-mux-item-prepare item)
                  (lambda ()
                    (unwind-protect
                         (unless (world-mux-route-output-failed-p route)
                           (when-let ((prepared (application-transcript-source--legacy-item route packet :failure-code failure-code)))
                             (when (world-mux-route-resize-output-item route item prepared)
                               prepared)))
                      (funcall release))))
            item)))
      (call-next-method)))
