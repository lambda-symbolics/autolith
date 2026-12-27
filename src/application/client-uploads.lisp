(in-package #:autolith)

;;;; -- Connection File Uploads --

(defparameter *application-client-upload-chunk-limit* (* 2 1024 1024)
  "The maximum decoded size of one upload request.")

(defparameter *application-client-upload-byte-limit* (* 1024 1024 1024)
  "The maximum decoded size of one uploaded file.")

(defparameter *application-client-upload-store-limit* 8
  "The maximum number of partial and ready uploads per connection.")

(defparameter *application-client-upload-spool-limit* 128
  "The maximum number of staged and claimed images per world server lease.")

(defvar *application-client-upload-spool-lock* (make-lock "Client upload spool")
  "The lock used to reserve room in the shared upload spool.")

(defstruct application-client-upload-entry
  "A partial, ready or reserved upload for one connection."
  channel pathname name mime (kind ':image) (size 0) more-p reserved-p)

(defclass application-client-upload-store ()
  ((configuration
    :initarg       :configuration
    :reader        application-client-upload-store-configuration
    :documentation "The configuration used to locate the upload spool for the world server.")
   (lock
    :initform      (make-lock "Client upload store")
    :reader        application-client-upload-store-lock
    :documentation "The lock used to stage or claim uploads and close the store.")
   (entries
    :initform      (make-hash-table :test #'equal)
    :reader        application-client-upload-store-entries
    :documentation "The staged uploads keyed by resource identifier.")
   (closed-p
    :initform      nil
    :accessor      application-client-upload-store-closed-p
    :documentation "Whether the upload store is closed."))
  (:documentation "A store for staged image uploads on one connection."))

(-> application-client-upload-store-create (&key (:configuration (option configuration))) application-client-upload-store)
(defun application-client-upload-store-create (&key configuration)
  "Create an empty image upload store for CONFIGURATION."
  (make-instance 'application-client-upload-store :configuration configuration))

(-> application-client-upload--root (configuration) pathname)
(defun application-client-upload--root (configuration)
  "Return the upload staging directory for CONFIGURATION."
  (merge-pathnames "client-uploads/" (world-endpoint-directory configuration)))

(-> application-client-upload-reap (configuration) null)
(defun application-client-upload-reap (configuration)
  "Remove the upload staging directory for CONFIGURATION under the exclusive world lease."
  (platform-delete-directory-tree *platform* (application-client-upload--root configuration)
                                  :validate t :if-does-not-exist ':ignore)
  nil)

(-> application-client-upload-release-pathnames (list) null)
(defun application-client-upload-release-pathnames (pathnames)
  "Delete staged upload files among PATHNAMES."
  (dolist (pathname pathnames)
    (when (and (pathnamep pathname)
               (equal (first (last (pathname-directory pathname))) "client-uploads")
               (equal (pathname-type pathname) "upload"))
      (handler-case (platform-delete-file *platform* pathname)
        (platform-error (condition)
          (unless (eq (platform-error-reason condition) ':missing)
            (format *error-output* "~&Could not remove a staged client upload.~%"))))))
  nil)

(-> application-client-upload-store-close ((option application-client-upload-store)) null)
(defun application-client-upload-store-close (store)
  "Close STORE and discard all uploads except sources in an active handoff."
  (when store
    (with-lock-held ((application-client-upload-store-lock store))
      (setf (application-client-upload-store-closed-p store) t)
      (let ((entries (application-client-upload-store-entries store)))
        (maphash (lambda (identifier entry)
                   (unless (application-client-upload-entry-reserved-p entry)
                     (remhash identifier entries)
                     (application-client-upload-release-pathnames
                      (list (application-client-upload-entry-pathname entry)))))
                 entries))))
  nil)

(-> application-client-upload--decode (string &key (:empty-p boolean)) (vector (unsigned-byte 8)))
(defun application-client-upload--decode (content &key empty-p)
  "Decode strict base64 within the per-request byte limit, optionally accepting zero bytes."
  (when (and empty-p (zerop (length content)))
    (return-from application-client-upload--decode
      (make-array 0 :element-type '(unsigned-byte 8))))
  (unless (and (plusp (length content))
               (<= (length content) (* 4 (ceiling *application-client-upload-chunk-limit* 3)))
               (zerop (mod (length content) 4)))
    (world-mux-reject ':invalid-arguments "The base64 chunk exceeds the upload limit or is empty."))
  (let ((bytes (handler-case (base64-string-to-usb8-array content)
                 (error ()
                   nil))))
    (unless (and bytes (<= 1 (length bytes) *application-client-upload-chunk-limit*)
                 (string= content (usb8-array-to-base64-string bytes)))
      (world-mux-reject ':invalid-arguments "Invalid base64 upload chunk."))
    bytes))

(-> application-client-upload--stage (configuration string function) pathname)
(defun application-client-upload--stage (configuration identifier writer)
  "Create a private staging file and call WRITER with the octet stream."
  (let* ((root      (application-client-upload--root configuration))
         (target    (merge-pathnames (make-pathname :name identifier :type "upload") root))
         (created-p nil)
         (kept-p    nil))
    (unwind-protect
         (progn
           (with-lock-held (*application-client-upload-spool-lock*)
             (ensure-directories-exist target)
             (platform-make-private *platform* root)
             (unless (< (length (uiop:directory-files root)) *application-client-upload-spool-limit*)
               (world-mux-reject ':busy "There are too many staged images."))
             (with-open-file (stream target :direction ':output :if-exists ':error
                                            :element-type '(unsigned-byte 8))
                (setf created-p t))
             (platform-make-private *platform* target))
           (with-open-file (stream target :direction ':output :if-exists ':overwrite
                                          :element-type '(unsigned-byte 8))
             (funcall writer stream))
           (setf kept-p t)
           target)
      (when (and created-p (not kept-p))
        (application-client-upload-release-pathnames (list target))))))

(-> application-client-upload--mime (pathname (option string)) string)
(defun application-client-upload--mime (pathname expected)
  "Return the detected MIME type and check the declared MIME, if supplied."
  (let* ((format (handler-case (image-input--inspect pathname)
                   (image-input-error ()
                     (world-mux-reject ':invalid-arguments "The uploaded image format is invalid."))))
         (actual (yolokuva:image-mime-type format)))
    (unless (or (null expected) (string-equal expected actual))
      (world-mux-reject ':invalid-arguments "The uploaded image does not match the MIME type."))
    actual))

(-> application-client-upload--append (application-client-upload-entry (vector (unsigned-byte 8))) null)
(defun application-client-upload--append (entry bytes)
  "Append BYTES exactly at the last accepted offset of ENTRY."
  (with-open-file (stream (application-client-upload-entry-pathname entry)
                          :direction ':output :if-exists ':append :if-does-not-exist ':error
                          :element-type '(unsigned-byte 8))
    (unless (= (file-length stream) (application-client-upload-entry-size entry))
      (world-mux-reject ':conflict "The staged image changed on disk."))
    (write-sequence bytes stream))
  nil)

(-> application-client-upload
    (application (option application-client-upload-store) (option string)
     &key (:name (option string)) (:mime (option string)) (:content string)
          (:kind (member nil :image :file)) (:resource-id (option string))
          (:offset (option integer)) (:more-p boolean)) list)
(defun application-client-upload (application store channel-id &key name mime content kind resource-id offset more-p)
  "Accept one file chunk and return its upload identity, kind and cumulative byte count."
  (unless (and store channel-id)
    (world-mux-reject ':unsupported "This connection does not accept uploads."))
  (unless (if resource-id
              (and (null name) (null mime) (null kind) (typep offset '(integer 1)))
              (and (non-empty-string-p name) (<= (length name) 255) (null offset)
                   (member kind '(nil :image :file))))
    (world-mux-reject ':invalid-arguments "Start an upload with a name, or continue it with a resource ID and offset."))
  (with-lock-held ((application-client-upload-store-lock store))
    (when (application-client-upload-store-closed-p store)
      (world-mux-reject ':cancelled "The connection closed before the upload."))
    (let* ((entries    (application-client-upload-store-entries store))
           (identifier (or resource-id (make-identifier)))
           (entry      (and resource-id (gethash resource-id entries))))
      (if resource-id
          (progn
            (unless (and entry (equal channel-id (application-client-upload-entry-channel entry)))
              (world-mux-reject ':not-found "No partial upload has that resource ID."))
            (unless (application-client-upload-entry-more-p entry)
              (world-mux-reject ':conflict "The upload is already complete."))
            (unless (= offset (application-client-upload-entry-size entry))
              (world-mux-reject ':conflict "Use the byte count from the last upload reply as the next offset."
                                (list :size (application-client-upload-entry-size entry)))))
          (unless (< (hash-table-count entries) *application-client-upload-store-limit*)
            (world-mux-reject ':busy "There are too many unclaimed uploads on this connection.")))
      (let* ((file-p (eq (if entry (application-client-upload-entry-kind entry) kind) ':file))
             (bytes  (application-client-upload--decode content :empty-p (and file-p (not resource-id) (not more-p))))
             (size   (+ (or offset 0) (length bytes)))
             (kept-p nil))
        (unless (<= size (- (if file-p *application-client-upload-byte-limit* *image-input-maximum-source-bytes*)
                           (if more-p 1 0)))
          (world-mux-reject ':invalid-arguments "The file exceeds the upload size limit."))
        (unwind-protect
             (progn
               (if entry
                   (application-client-upload--append entry bytes)
                   (setf entry (make-application-client-upload-entry
                                :channel channel-id :name name :mime mime :kind (or kind ':image)
                                :pathname (application-client-upload--stage
                                           (or (application-client-upload-store-configuration store)
                                               (application-configuration application))
                                           identifier (lambda (stream) (write-sequence bytes stream))))))
               (unless more-p
                 (setf (application-client-upload-entry-mime entry)
                       (if file-p
                           (or (application-client-upload-entry-mime entry) "application/octet-stream")
                           (application-client-upload--mime (application-client-upload-entry-pathname entry)
                                                            (application-client-upload-entry-mime entry)))))
               (setf (application-client-upload-entry-size entry)   size
                     (application-client-upload-entry-more-p entry) more-p
                     (gethash identifier entries)                   entry
                     kept-p                                         t)
               (list :resource-id identifier :name (application-client-upload-entry-name entry)
                     :kind (application-client-upload-entry-kind entry)
                     :mime (application-client-upload-entry-mime entry) :size size :more-p more-p))
          (unless kept-p
            (remhash identifier entries)
            (when entry
              (application-client-upload-release-pathnames (list (application-client-upload-entry-pathname entry))))))))))

(-> application-client-upload-handoff
    ((option application-client-upload-store) string list &key (:function function)) *)
(defun application-client-upload-handoff (store channel-id uploads &key function)
  "Call FUNCTION with the reserved entries for UPLOADS and return its values.
Delete the staged files on normal return. If the call unwinds, make the uploads
available again unless the store is closed."
  (block nil
    (unless uploads
      (return (funcall function nil)))
    (unless (and store (proper-list-p uploads) (<= (length uploads) *application-client-upload-store-limit*)
                 (every #'non-empty-string-p uploads)
                 (= (length uploads) (length (remove-duplicates uploads :test #'equal))))
      (world-mux-reject ':invalid-arguments "Use a list of distinct uploaded image identifiers."))
    (let ((entries    (application-client-upload-store-entries store))
          (reserved   nil)
          (accepted-p nil))
      (unwind-protect
           (progn
             (with-lock-held ((application-client-upload-store-lock store))
               (when (application-client-upload-store-closed-p store)
                 (world-mux-reject ':cancelled "The connection closed before accepting the uploads."))
               (setf reserved
                     (loop for identifier in uploads
                           for entry = (gethash identifier entries)
                           unless (and entry (equal channel-id (application-client-upload-entry-channel entry)))
                             do (world-mux-reject ':not-found "An uploaded image is no longer available.")
                           when (application-client-upload-entry-more-p entry)
                             do (world-mux-reject ':conflict "An uploaded image is incomplete.")
                           when (application-client-upload-entry-reserved-p entry)
                             do (world-mux-reject ':busy "An uploaded image is being accepted.")
                           collect entry))
               (dolist (entry reserved)
                 (setf (application-client-upload-entry-reserved-p entry) t)))
             (multiple-value-prog1
                  (funcall function reserved)
               (setf accepted-p t)))
        (when reserved
          (with-lock-held ((application-client-upload-store-lock store))
            (if (or accepted-p (application-client-upload-store-closed-p store))
                (progn
                  (dolist (identifier uploads)
                    (remhash identifier entries))
                  (application-client-upload-release-pathnames
                   (mapcar #'application-client-upload-entry-pathname reserved)))
                (dolist (entry reserved)
                  (setf (application-client-upload-entry-reserved-p entry) nil)))))))))

(-> application-client-upload--copy (pathname stream) null)
(defun application-client-upload--copy (pathname output)
  "Copy one queued attachment using bounded memory."
  (handler-case
      (with-open-file (input pathname :element-type '(unsigned-byte 8))
        (let ((size   (file-length input))
              (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
          (unless (<= 0 size *application-client-upload-byte-limit*)
            (world-mux-reject ':invalid-arguments "A queued file exceeds the upload limit."))
          (loop with copied = 0
                for count = (read-sequence buffer input)
                while (plusp count)
                do (incf copied count)
                   (when (> copied size)
                     (world-mux-reject ':conflict "The queued file changed during the copy."))
                   (write-sequence buffer output :end count)
                finally (unless (= copied size)
                          (world-mux-reject ':conflict "The queued file changed during the copy.")))))
    (file-error ()
      (world-mux-reject ':not-found "A queued file is no longer available.")))
  nil)

(-> application-client-upload--retain (configuration application-client-upload-entry) pathname)
(defun application-client-upload--retain (configuration entry)
  "Save ENTRY beneath the durable attachment directory and return its pathname."
  (let* ((root      (merge-pathnames "attachments/" (config :data-root configuration)))
         (source    (application-client-upload-entry-pathname entry))
         (extension (pathname-type (uiop:parse-native-namestring (application-client-upload-entry-name entry))))
         (target    (merge-pathnames
                     (make-pathname :name (make-identifier)
                                    :type (and (stringp extension) (every #'alphanumericp extension) extension))
                     root))
         (created-p nil)
         (kept-p    nil))
    (when (uiop:subpathp source root)
      (return-from application-client-upload--retain source))
    (ensure-directories-exist target)
    (platform-make-private *platform* root)
    (unwind-protect
         (progn
           (with-open-file (stream target :direction ':output :if-exists ':error
                                          :element-type '(unsigned-byte 8))
             (setf created-p t)
             (platform-make-private *platform* target)
             (application-client-upload--copy source stream))
           (setf (application-client-upload-entry-pathname entry) target
                 kept-p t)
           (application-client-upload-release-pathnames (list source))
           target)
      (when (and created-p (not kept-p))
        (platform-delete-file *platform* target)))))

(-> application-client-upload-input (configuration string list &key (:submission list)) user-message-input)
(defun application-client-upload-input (configuration text entries &key submission)
  "Create user input from TEXT and ENTRIES, with saved file paths in the message."
  (let ((images nil))
    (let ((content
            (with-output-to-string (stream)
              (write-string text stream)
              (dolist (entry entries)
                (if (eq (application-client-upload-entry-kind entry) ':file)
                    (format stream "~%~%Attached file ~S (~S, ~D bytes): ~S"
                            (application-client-upload-entry-name entry)
                            (application-client-upload-entry-mime entry)
                            (application-client-upload-entry-size entry)
                            (namestring (application-client-upload--retain configuration entry)))
                    (push (application-client-upload-entry-pathname entry) images))))))
      (user-message-input-create :text content :image-pathnames (nreverse images) :submission submission))))

(-> application-client-upload-reinstate-pathnames
    ((option application-client-upload-store) string list &key (:configuration configuration)) list)
(defun application-client-upload-reinstate-pathnames (store channel-id pathnames &key (configuration *configuration*))
  "Copy queued PATHNAMES to new ready uploads and return their IDs in order."
  (block nil
    (unless pathnames
      (return nil))
    (unless store
      (world-mux-reject ':unsupported "This connection does not accept uploads."))
    (with-lock-held ((application-client-upload-store-lock store))
      (when (application-client-upload-store-closed-p store)
        (world-mux-reject ':cancelled "The connection closed before recalling the uploads."))
      (let ((entries (application-client-upload-store-entries store))
            (created nil)
            (ready-p nil))
        (unless (<= (+ (hash-table-count entries) (length pathnames)) *application-client-upload-store-limit*)
          (world-mux-reject ':busy "There are too many unclaimed uploads on this connection."))
        (unwind-protect
             (progn
               (dolist (pathname pathnames)
                 (let* ((identifier (make-identifier))
                        (copy       (application-client-upload--stage
                                     (or (application-client-upload-store-configuration store) configuration)
                                     identifier (lambda (stream) (application-client-upload--copy pathname stream)))))
                   (push (list identifier copy) created)))
               (setf created (nreverse created))
               (loop for (identifier pathname) in created
                     do (setf (gethash identifier entries)
                              (make-application-client-upload-entry :channel channel-id :pathname pathname)))
               (setf ready-p t)
               (mapcar #'first created))
          (unless ready-p
            (dolist (entry created)
              (remhash (first entry) entries))
            (application-client-upload-release-pathnames (mapcar #'second created))))))))

(-> application-client-upload-drop ((option application-client-upload-store) string list) null)
(defun application-client-upload-drop (store channel-id identifiers)
  "Discard the ready IDENTIFIERS owned by this connection and CHANNEL-ID."
  (when store
    (with-lock-held ((application-client-upload-store-lock store))
      (let ((entries (application-client-upload-store-entries store)))
        (dolist (identifier identifiers)
          (let ((entry (gethash identifier entries)))
            (when (and entry (equal (application-client-upload-entry-channel entry) channel-id)
                       (not (application-client-upload-entry-more-p entry))
                       (not (application-client-upload-entry-reserved-p entry)))
              (remhash identifier entries)
              (application-client-upload-release-pathnames (list (application-client-upload-entry-pathname entry)))))))))
  nil)
