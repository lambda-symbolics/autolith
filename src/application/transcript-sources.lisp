(in-package #:autolith)

;;;; -- Scoped Transcript Sources --

(defparameter *application-transcript-source-byte-limit* (* 64 1024 1024)
  "The maximum character-storage charge of shared transcript sources.")

(defstruct application-transcript-source
  "A bounded immutable body region associated with one durable record and storage segment."
  (identifier "" :type string :read-only t)
  (scope "" :type string :read-only t)
  (cursor nil :type list :read-only t)
  (revision "" :type string :read-only t)
  (identity nil :type (option pathname) :read-only t)
  (pathname nil :type (option pathname) :read-only t)
  (status nil :type (option platform-file-status) :read-only t)
  (length 0 :type (integer 0) :read-only t)
  (start 0 :type (integer 0) :read-only t)
  (text "" :type string :read-only t))

(-> application-transcript-source--weight (t application-transcript-source) (integer 0))
(defun application-transcript-source--weight (key source)
  "Return a conservative charge for SOURCE, including the reference metadata."
  (declare (ignore key))
  (+ 4096 (* 4 (length (application-transcript-source-text source)))))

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
  (let* ((capacity (max 1 (floor (- *application-transcript-source-byte-limit* 4096) 4)))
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
    (let ((source
            (if (and prior (application-transcript-source--valid-p prior)
                     (equal pathname (application-transcript-source-pathname prior))
                     (= (length text) (application-transcript-source-length prior))
                     (equal revision (application-transcript-source-revision prior)))
                prior
                (multiple-value-bind (region start) (application-transcript-source--region text 0)
                  (make-application-transcript-source :identifier (make-identifier) :scope scope :cursor cursor
                                                      :revision revision :identity identity :pathname pathname :status status
                                                      :length (length text) :start start :text region)))))
      (with-lock-held (*application-transcript-source-lock*)
        (fifo-cache-put *application-transcript-sources* (application-transcript-source-identifier source) source))
      (list :source-id (application-transcript-source-identifier source)
            :cursor cursor :revision revision :length (length text)))))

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
                       (equal (application-transcript-source--revision body) (application-transcript-source-revision source))
                       (application-transcript-source--valid-p source))
            (world-mux-reject ':stale-source "The durable transcript source changed."))
          (multiple-value-bind (region offset) (application-transcript-source--region body start)
            (let ((replacement
                    (make-application-transcript-source
                     :identifier (application-transcript-source-identifier source)
                     :scope (application-transcript-source-scope source) :cursor cursor
                     :revision   (application-transcript-source-revision source)
                     :identity identity :pathname (application-transcript-source-pathname source)
                     :status     (application-transcript-source-status source)
                     :length (length body) :start offset :text region)))
              (with-lock-held (*application-transcript-source-lock*)
                (fifo-cache-put *application-transcript-sources* (application-transcript-source-identifier source) replacement)))
            (values region offset))))))

(-> application-transcript-source-read
    (string string list &key (:before (option integer)) (:after (option integer)) (:limit (option integer))) list)
(defun application-transcript-source-read (scope identifier cursor &key (before nil before-p) (after nil after-p) limit)
  "Read exact characters and line boundaries in either direction from a scoped durable source."
  (unless (and (not (and before-p after-p))
               (or (not before-p) (typep before '(integer 0)))
               (or (not after-p) (typep after '(integer 0)))
               (or (null limit) (typep limit '(integer 1))))
    (world-mux-reject ':invalid-arguments "Source windows require one nonnegative offset and a positive limit."))
  (let* ((source (with-lock-held (*application-transcript-source-lock*)
                   (let ((source (fifo-cache-get *application-transcript-sources* identifier)))
                     (unless (and source (equal scope (application-transcript-source-scope source))
                                  (equal cursor (application-transcript-source-cursor source)))
                       (world-mux-reject ':stale-source "The scoped transcript source is no longer available."))
                     source)))
         (length (application-transcript-source-length source))
         (limit  (min (or limit (application-transcript-source-window-limit))
                      (application-transcript-source-window-limit)
                      (max 1 (1- (floor (- *application-transcript-source-byte-limit* 4096) 4)))))
         (offset (if after-p after (if before-p before length))))
    (unless (application-transcript-source--valid-p source)
      (world-mux-reject ':stale-source "The durable transcript source changed."))
    (when (> offset length)
      (world-mux-reject ':invalid-arguments "The source offset is past the end of the record."))
    (let* ((start (if after-p offset (max 0 (- offset limit))))
           (end   (if after-p (min length (+ start limit)) offset)))
      (multiple-value-bind (text base) (application-transcript-source--body source (max 0 (1- start)) end)
        (list :source-id identifier :cursor cursor :length length
              :revision     (application-transcript-source-revision source)
              :start start :end end :text (subseq text (- start base) (- end base))
              :line-start-p (or (zerop start) (char= (char text (- start base 1)) #\Newline))
              :line-end-p   (or (= end length) (and (plusp end) (char= (char text (- end base 1)) #\Newline)))
              :previous (when (plusp start) start) :next (when (< end length) end))))))
