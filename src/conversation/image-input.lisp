(in-package #:autolith)

;;;; -- User Input --

(defgeneric user-message-input-text (input)
  (:documentation "Return the editable text carried by user INPUT."))

(defgeneric user-message-input-image-pathnames (input)
  (:documentation "Return the absolute local image pathnames attached to user INPUT."))

(defgeneric user-message-input-submission (input)
  (:documentation "Return portable submission provenance for user INPUT, or NIL."))

(defmethod user-message-input-submission ((input string))
  "Plain string INPUT has no submission provenance."
  (declare (ignore input))
  nil)

(defclass user-message-input ()
  ((text
    :initarg       :text
    :reader        user-message-input-text
    :type          string
    :documentation "The editable user text, including visible image labels.")
   (image-pathnames
    :initarg       :image-pathnames
    :initform      nil
    :reader        user-message-input-image-pathnames
    :type          list
    :documentation "Absolute local image pathnames attached to this submission.")
   (submission
    :initarg       :submission
    :initform      nil
    :reader        user-message-input-submission
    :type          list
    :documentation "Portable submission identifier, client identity, and source.")
   (pending-input-identifier
    :initarg       :pending-input-identifier
    :initform      nil
    :reader        user-message-input-pending-input-identifier
    :type          (option non-empty-string)
    :documentation "The durable receipt of the human channel message."))
  (:documentation "One user submission containing text and local image attachments."))

(defmethod user-message-input-text ((input string))
  "Plain string INPUT is its own text."
  input)

(defmethod user-message-input-image-pathnames ((input string))
  "Plain string INPUT carries no image attachments."
  (declare (ignore input)))

(defmethod user-message-input-pending-input-identifier ((input string))
  "Plain string INPUT has no durable delivery receipt."
  (declare (ignore input)))

(deftype user-message-submission-source ()
  "How a client handed a message in: as its prompt, queued behind a turn, or steering one."
  '(member :prompt :queue :steering))

(-> user-message-submission-source (list) (option user-message-submission-source))
(defun user-message-submission-source (submission)
  "Return how SUBMISSION was handed in, or NIL when it does not say.

Clients and records from before 0.67.58 spell the source as a string; that
spelling is read until 0.69.0."
  (let ((source (getf submission :source)))
    (if (stringp source)
        (find source '(:prompt :queue :steering)
              :test (lambda (name keyword) (string= name (string-downcase keyword))))
        (and (typep source 'user-message-submission-source) source))))

(-> user-message-submission-p (t) boolean)
(defun user-message-submission-p (submission)
  "Return true for complete portable user submission provenance."
  (and (record-check submission :properties-p t :allow-other-keys nil
                     :maximum-length 6
                     :fields         '((:indicator :id :required t)
                                       (:indicator :client :required t)
                                       (:indicator :source :required t)))
       (non-empty-string-p (getf submission :id))
       (non-empty-string-p (getf submission :client))
       (not (null (user-message-submission-source submission)))))

(-> user-message-input-create
    (&key (:text string) (:image-pathnames list) (:submission list)
          (:pending-input-identifier (option non-empty-string)))
    user-message-input)
(defun user-message-input-create (&key (text "") image-pathnames submission pending-input-identifier)
  "Create validated user input with optional submission provenance and delivery receipt."
  (unless (or (non-empty-string-p text) image-pathnames)
    (error 'configuration-error
           :message "A user submission requires text or an image."))
  (unless (every #'pathnamep image-pathnames)
    (error 'configuration-error
           :message "Every attached image must have an absolute pathname."))
  (unless (every #'uiop:absolute-pathname-p image-pathnames)
    (error 'configuration-error
           :message "Every attached image pathname must be absolute."))
  (when (and submission (not (user-message-submission-p submission)))
    (error 'configuration-error :message "Invalid user submission provenance."))
  (unless (typep pending-input-identifier '(option non-empty-string))
    (error 'configuration-error :message "Invalid human message delivery receipt."))
  (make-instance 'user-message-input
                 :text                     text
                 :image-pathnames          (copy-list image-pathnames)
                 :pending-input-identifier (and pending-input-identifier (copy-seq pending-input-identifier))
                 :submission               (and submission
                                                (list :id     (getf submission :id)
                                                      :client (getf submission :client)
                                                      :source (user-message-submission-source submission)))))

(defgeneric user-message-input-copy (input)
  (:documentation "Return a detached copy of user INPUT."))

(defmethod user-message-input-copy ((input string))
  "Return a fresh copy of plain string INPUT."
  (copy-seq input))

(defmethod user-message-input-copy ((input user-message-input))
  "Return a detached copy of INPUT and its provenance."
  (user-message-input-create
   :text                     (copy-seq (user-message-input-text input))
   :image-pathnames          (copy-list (user-message-input-image-pathnames input))
   :submission               (copy-tree (user-message-input-submission input))
   :pending-input-identifier (user-message-input-pending-input-identifier input)))


;;;; -- Prepared Attachments --

(defparameter *image-input-maximum-source-bytes* (* 1024 1024 1024)
  "The Codex-compatible sanity limit for one source image.")

(defparameter *image-input-maximum-dimension* 2048
  "The maximum high-detail prompt-image width or height.")

(defparameter *image-input-patch-size* 32
  "The provider image-token patch width and height.")

(defparameter *image-input-maximum-patches* 2500
  "The maximum high-detail prompt-image patch count.")

(defparameter *image-input-jpeg-qualities* '(85 75 60 45)
  "JPEG quality ladder tried if a bounded image must shrink under its byte limit.")

(defparameter *image-input-jpeg-luminance-table*
  '((16 11 10 16 24 40 51 61)
    (12 12 14 19 26 58 60 55)
    (14 13 16 24 40 57 69 56)
    (14 17 22 29 51 87 80 62)
    (18 22 37 56 68 109 103 77)
    (24 35 55 64 81 104 113 92)
    (49 64 78 87 103 121 120 101)
    (72 92 95 98 112 100 103 99))
  "Standard ITU-T T.81 Annex K luminance quantization table.")

(defparameter *image-input-jpeg-chrominance-table*
  '((17 18 24 47 99 99 99 99)
    (18 21 26 66 99 99 99 99)
    (24 26 56 99 99 99 99 99)
    (47 66 99 99 99 99 99 99)
    (99 99 99 99 99 99 99 99)
    (99 99 99 99 99 99 99 99)
    (99 99 99 99 99 99 99 99)
    (99 99 99 99 99 99 99 99))
  "Standard ITU-T T.81 Annex K chrominance quantization table.")

(defparameter *image-input-view-maximum-dimension* 1280
  "The longest prepared side for an image attached by fs.view-image.")

(defparameter *image-input-view-maximum-patches* 1024
  "The maximum prepared patch count for an image attached by fs.view-image.")

(defparameter *image-input-view-maximum-base64-bytes* (* 1024 1024)
  "The maximum base64 payload for an image attached by fs.view-image.")

(defclass image-attachment ()
  ((identifier
    :initarg       :identifier
    :reader        image-attachment-identifier
    :type          non-empty-string
    :documentation "The stable identifier of this conversation artifact.")
   (pathname
    :initarg       :pathname
    :reader        image-attachment-pathname
    :type          pathname
    :documentation "The private prepared image artifact pathname.")
   (source-name
    :initarg       :source-name
    :reader        image-attachment-source-name
    :type          non-empty-string
    :documentation "The original absolute pathname shown to the model.")
   (mime-type
    :initarg       :mime-type
    :reader        image-attachment-mime-type
    :type          non-empty-string
    :documentation "The media type of the prepared artifact.")
   (width
    :initarg       :width
    :reader        image-attachment-width
    :type          (integer 1)
    :documentation "The prepared image width in pixels.")
   (height
    :initarg       :height
    :reader        image-attachment-height
    :type          (integer 1)
    :documentation "The prepared image height in pixels."))
  (:documentation "A validated provider-ready image stored outside conversation text."))

(setf yolokuva:*image-error-class* 'image-input-error)

(-> image-input--error (pathname &key (:stage keyword) (:message string) (:cause t)) nil)
(defun image-input--error (pathname &key stage message cause)
  "Signal a structured image failure for PATHNAME at STAGE."
  (error 'image-input-error
         :message  message
         :pathname pathname
         :stage    stage
         :cause    cause))

(-> image-input--limits-for (integer integer) list)
(defun image-input--limits-for (maximum-dimension maximum-patches)
  "Return image size limits for MAXIMUM-DIMENSION and MAXIMUM-PATCHES."
  (list :maximum-dimension maximum-dimension
        :patch-size        *image-input-patch-size*
        :maximum-patches   maximum-patches))

(-> image-input--limits () list)
(defun image-input--limits ()
  "Return the Codex high-detail size limits as yolokuva keyword arguments."
  (image-input--limits-for *image-input-maximum-dimension*
                           *image-input-maximum-patches*))

(-> image-input--view-limits () list)
(defun image-input--view-limits ()
  "Return the fs.view-image size limits as yolokuva keyword arguments."
  (image-input--limits-for *image-input-view-maximum-dimension*
                           *image-input-view-maximum-patches*))

(-> image-input--absolute (pathname) pathname)
(defun image-input--absolute (pathname)
  "Return PATHNAME resolved through the platform, or signal a recognition failure."
  (handler-case
      (platform-truename *platform* pathname)
    (error (condition)
      (image-input--error
       pathname
       :stage   ':recognition
       :message (format nil "Image ~A does not exist or cannot be read." pathname)
       :cause   condition))))

(-> image-input--inspect
    (pathname)
    (values keyword integer integer))
(defun image-input--inspect (pathname)
  "Identify PATHNAME, returning its image format and pixel dimensions."
  (yolokuva:image-inspect pathname
                          :maximum-octets *image-input-maximum-source-bytes*))

(defvar *image-input-publication-lock* (make-recursive-lock "Image publication roots")
  "Serialize image publication and optional reclamation.")

(defvar *image-input-publication-roots* (make-hash-table :test #'equal)
  "Prepared artifacts awaiting durable publication or explicit disposal.")

(-> image-input--release-publication-root (pathname) null)
(defun image-input--release-publication-root (pathname)
  "Release PATHNAME after durable reference publication or explicit disposal."
  (with-recursive-lock-held (*image-input-publication-lock*)
    (remhash pathname *image-input-publication-roots*))
  nil)

(-> image-input--file-size (pathname) integer)
(defun image-input--file-size (pathname)
  "Return the number of octets in PATHNAME."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (file-length stream)))

(-> image-input--base64-size (integer) integer)
(defun image-input--base64-size (octets)
  "Return the padded base64 size of OCTETS input bytes."
  (* 4 (ceiling octets 3)))

(-> image-input--jpeg-quantization-table (list integer) vector)
(defun image-input--jpeg-quantization-table (base quality)
  "Scale the 8x8 BASE quantization table for QUALITY between 1 and 100."
  (let ((scale (if (< quality 50)
                   (floor 5000 quality)
                   (- 200 (* 2 quality)))))
    (map 'vector
         (lambda (row)
           (let ((out (make-array 8 :element-type '(unsigned-byte 8))))
             (loop for value in row
                   for index from 0
                   do (setf (aref out index)
                            (max 1 (min 255 (floor (+ (* value scale) 50) 100)))))
             out))
         base)))

(-> image-input--jpeg-q-tabs (integer integer) vector)
(defun image-input--jpeg-q-tabs (components quality)
  "Return scaled JPEG quantization tables for COMPONENTS at QUALITY."
  (let ((luminance (image-input--jpeg-quantization-table
                    *image-input-jpeg-luminance-table* quality)))
    (if (= components 1)
        (vector luminance)
        (vector luminance
                (image-input--jpeg-quantization-table
                 *image-input-jpeg-chrominance-table* quality)))))

(-> image-input--decode-opticl (pathname keyword) t)
(defun image-input--decode-opticl (pathname format)
  "Decode FORMAT image file PATHNAME into an eight-bit opticl image."
  (handler-case
      (let ((image (with-open-file (stream pathname :element-type '(unsigned-byte 8))
                     (opticl:read-image-stream stream
                                               (ecase format
                                                 (:png
                                                  "png")
                                                 (:jpeg
                                                  "jpeg")
                                                 (:gif
                                                  "gif"))))))
        (etypecase image
          (opticl:rgba-image
           (opticl:coerce-image image 'opticl:8-bit-rgba-image))
          (opticl:rgb-image
           (opticl:coerce-image image 'opticl:8-bit-rgb-image))
          (opticl:gray-alpha-image
           (opticl:coerce-image image 'opticl:8-bit-gray-alpha-image))
          (opticl:gray-image
           (opticl:coerce-image image 'opticl:8-bit-gray-image))))
    (error (condition)
      (image-input--error
       pathname
       :stage   ':decoding
       :message (format nil "Image ~A could not be decoded: ~A" pathname condition)
       :cause   condition))))

(-> image-input--composite-white (integer integer) (unsigned-byte 8))
(defun image-input--composite-white (channel alpha)
  "Composite one eight-bit color CHANNEL with ALPHA over a white background."
  (floor (+ (* channel alpha) (* 255 (- 255 alpha)) 127) 255))

(-> image-input--opticl->jpeg-buffer (t) (values (simple-array (unsigned-byte 8) (*)) integer))
(defun image-input--opticl->jpeg-buffer (image)
  "Convert eight-bit opticl IMAGE into a cl-jpeg pixel buffer and component count."
  (let* ((height     (array-dimension image 0))
         (width      (array-dimension image 1))
         (components (etypecase image
                       ((or opticl:8-bit-gray-image opticl:8-bit-gray-alpha-image)
                        1)
                       ((or opticl:8-bit-rgb-image opticl:8-bit-rgba-image)
                        3)))
         (buffer     (make-array (* height width components) :element-type '(unsigned-byte 8))))
    (dotimes (row height)
      (dotimes (column width)
        (let ((offset (* components (+ (* row width) column))))
          (etypecase image
            (opticl:8-bit-gray-image
             (setf (aref buffer offset) (opticl:pixel image row column)))
            (opticl:8-bit-gray-alpha-image
             (multiple-value-bind (gray alpha) (opticl:pixel image row column)
               (setf (aref buffer offset) (image-input--composite-white gray alpha))))
            (opticl:8-bit-rgb-image
             (multiple-value-bind (red green blue) (opticl:pixel image row column)
               (setf (aref buffer offset)       blue
                     (aref buffer (+ offset 1)) green
                     (aref buffer (+ offset 2)) red)))
            (opticl:8-bit-rgba-image
             (multiple-value-bind (red green blue alpha) (opticl:pixel image row column)
               (setf (aref buffer offset)       (image-input--composite-white blue alpha)
                     (aref buffer (+ offset 1)) (image-input--composite-white green alpha)
                     (aref buffer (+ offset 2)) (image-input--composite-white red alpha))))))))
    (values buffer components)))

(-> image-input--write-jpeg-prepared
    (pathname pathname
     &key (:format keyword) (:width integer) (:height integer)
          (:limits list) (:maximum-base64-bytes integer))
    (values integer integer))
(defun image-input--write-jpeg-prepared
    (source output &key format width height limits maximum-base64-bytes)
  "Write a bounded JPEG preparation of SOURCE to OUTPUT through opticl and cl-jpeg.

Return the prepared width and height as two values."
  (let ((decoded (image-input--decode-opticl source format)))
    (multiple-value-bind (start-width start-height)
        (apply #'yolokuva:image-target-dimensions width height limits)
      (loop with current-width  = start-width
            with current-height = start-height
            repeat 32
            do (let ((resized (if (and (= (array-dimension decoded 1) current-width)
                                       (= (array-dimension decoded 0) current-height))
                                  decoded
                                  (opticl:resize-image decoded current-height current-width
                                                       :interpolate ':bilinear))))
                 (multiple-value-bind (buffer components)
                     (image-input--opticl->jpeg-buffer resized)
                   (dolist (quality *image-input-jpeg-qualities*)
                     (with-open-file (stream output
                                             :direction    ':output
                                             :element-type '(unsigned-byte 8)
                                             :if-exists    ':supersede)
                       ;; Pass scaled Annex K tables with the default q-factor (64)
                       ;; to avoid cl-jpeg's q-scale division bug at lower factors.
                       (jpeg:encode-image-stream stream buffer components
                                                 current-height current-width
                                                 :q-tabs (image-input--jpeg-q-tabs
                                                          components quality)))
                     (when (<= (image-input--base64-size (image-input--file-size output))
                               maximum-base64-bytes)
                       (return-from image-input--write-jpeg-prepared
                         (values current-width current-height))))))
               (when (and (= current-width 1) (= current-height 1))
                 (return))
               (setf current-width  (max 1 (floor (* current-width 3) 4))
                     current-height (max 1 (floor (* current-height 3) 4))))
      (image-input--error
       source
       :stage   ':resizing
       :message (format nil
                        "Image ~A could not be reduced below the ~:D-byte base64 image limit."
                        source maximum-base64-bytes)))))

(-> image-input--publish
    (pathname pathname &key (:extension string) (:mime-type string) (:writer function))
    image-attachment)
(defun image-input--publish (absolute artifact-root &key extension mime-type writer)
  "Publish an image written by WRITER beneath ARTIFACT-ROOT for ABSOLUTE."
  (let* ((identifier (make-identifier))
         (target     (merge-pathnames (make-pathname :name identifier :type extension)
                                      artifact-root))
         (width      1)
         (height     1))
    (ensure-directories-exist target)
    (platform-make-private *platform* artifact-root)
    (handler-case
        (progn
          (publish-pathname
           target
           (lambda (temporary)
             (multiple-value-setq (width height) (funcall writer temporary))))
          (platform-make-private *platform* target :read-only-p t))
      (image-input-error (condition)
        (error condition))
      (error (condition)
        (image-input--error
         absolute
         :stage   ':persistence
         :message (format nil "Image ~A could not be stored: ~A" absolute condition)
         :cause   condition)))
    (setf (gethash target *image-input-publication-roots*) t)
    (make-instance 'image-attachment
                   :identifier  identifier
                   :pathname    target
                   :source-name (namestring absolute)
                   :mime-type   mime-type
                   :width       width
                   :height      height)))

(-> image-input--publish-yolokuva
    (pathname pathname &key (:format keyword) (:width integer) (:height integer) (:limits list))
    image-attachment)
(defun image-input--publish-yolokuva (absolute artifact-root &key format width height limits)
  "Publish the yolokuva preparation of ABSOLUTE beneath ARTIFACT-ROOT with LIMITS."
  (multiple-value-bind (output-format target-width target-height)
      (apply #'yolokuva:image-preparation format width height
             :pathname absolute limits)
    (image-input--publish
     absolute artifact-root
     :extension (yolokuva:image-format-extension output-format)
     :mime-type (yolokuva:image-mime-type output-format)
     :writer    (lambda (temporary)
                  (yolokuva:image-write-prepared absolute temporary
                                                 :source-format format
                                                 :output-format output-format
                                                 :width         target-width
                                                 :height        target-height)
                  (values target-width target-height)))))

(-> image-input--prepare-bounded
    (pathname pathname &key (:format keyword) (:width integer) (:height integer))
    image-attachment)
(defun image-input--prepare-bounded (absolute artifact-root &key format width height)
  "Prepare ABSOLUTE for fs.view-image beneath ARTIFACT-ROOT.

An image that already fits the view limits and byte budget keeps its yolokuva
preparation. Larger PNG, JPEG, and GIF images are resized and encoded as JPEG
in pure Common Lisp."
  (let* ((limits          (image-input--view-limits))
         (maximum-bytes   *image-input-view-maximum-base64-bytes*)
         (encoded         (image-input--base64-size (image-input--file-size absolute)))
         (fits-directly-p (and (member format '(:png :jpeg :webp))
                               (<= encoded maximum-bytes)
                               (apply #'yolokuva:image-dimensions-fit-p
                                      width height limits))))
    (cond
      (fits-directly-p
       (image-input--publish-yolokuva absolute artifact-root
                                      :format format
                                      :width  width
                                      :height height
                                      :limits limits))
      ((eq format ':webp)
       (image-input--error
        absolute
        :stage   ':resizing
        :message (format nil
                         "WebP image ~A exceeds the fs.view-image limits and cannot be re-encoded."
                         absolute)))
      (t
       (image-input--publish
        absolute artifact-root
        :extension "jpg"
        :mime-type "image/jpeg"
        :writer    (lambda (temporary)
                     (image-input--write-jpeg-prepared
                      absolute temporary
                      :format               format
                      :width                width
                      :height               height
                      :limits               limits
                      :maximum-base64-bytes maximum-bytes)))))))

(-> image-input-prepare
    (pathname pathname &key (:bounded-p boolean))
    image-attachment)
(defun image-input-prepare (source artifact-root &key bounded-p)
  "Validate SOURCE and publish its prompt-ready form privately beneath ARTIFACT-ROOT.

If BOUNDED-P is true, prepare the image within the fs.view-image dimension,
patch, and base64 bounds. Other callers keep the Codex high-detail path,
which copies a fitting PNG, JPEG, or WebP image and converts other images to
a resized PNG."
  (with-recursive-lock-held (*image-input-publication-lock*)
    (let ((absolute (image-input--absolute source)))
      (multiple-value-bind (format width height) (image-input--inspect absolute)
        (if bounded-p
            (image-input--prepare-bounded absolute artifact-root
                                          :format format
                                          :width  width
                                          :height height)
            (image-input--publish-yolokuva absolute artifact-root
                                          :format format
                                          :width  width
                                          :height height
                                          :limits (image-input--limits)))))))


;;;; -- Paste Recognition --

(-> image-input-normalize-pasted-path (string) (option pathname))
(defun image-input-normalize-pasted-path (text)
  "Normalize one pasted local path or file URL into an absolute existing pathname."
  (let ((path (clinedi:pasted-path text)))
    (when (non-empty-string-p path)
      (let ((pathname (uiop:ensure-pathname (platform-pathname path)
                                            :defaults        (uiop:getcwd)
                                            :ensure-absolute t
                                            :want-non-wild   t)))
        (and (uiop:file-exists-p pathname) (platform-truename *platform* pathname))))))

(-> image-input-recognize-pasted-path (string) (option pathname))
(defun image-input-recognize-pasted-path (text)
  "Return the supported image named by pasted TEXT, or NIL."
  (handler-case
      (let ((pathname (image-input-normalize-pasted-path text)))
        (and pathname (image-input-validate-pathname pathname)))
    (image-input-error ()
      nil)
    (error ()
      nil)))

(-> image-input-validate-pathname ((or string pathname)) pathname)
(defun image-input-validate-pathname (location)
  "Return LOCATION as an absolute supported image pathname, or signal."
  (let ((pathname
          (handler-case
              (uiop:ensure-pathname (platform-pathname location)
                                    :defaults        (uiop:getcwd)
                                    :ensure-absolute t
                                    :want-non-wild   t)
            (error (condition)
              (image-input--error
               (pathname location)
               :stage   ':recognition
               :message (format nil "Image location ~A is not a valid local pathname."
                                location)
               :cause   condition)))))
    (let ((resolved (image-input--absolute pathname)))
      (image-input--inspect resolved)
      resolved)))


;;;; -- Durable Projection --

(-> image-attachment-record (image-attachment) list)
(defun image-attachment-record (attachment)
  "Return ATTACHMENT's portable durable descriptor."
  (list :id       (image-attachment-identifier attachment)
        :artifact (file-namestring (image-attachment-pathname attachment))
        :source   (image-attachment-source-name attachment)
        :mime     (image-attachment-mime-type attachment)
        :detail   "high"
        :width    (image-attachment-width attachment)
        :height   (image-attachment-height attachment)))

(-> image-input--artifact-name-p (string string) boolean)
(defun image-input--artifact-name-p (name identifier)
  "Return true when artifact NAME is a safe basename for IDENTIFIER."
  (let ((pathname (pathname name)))
    (and (string= (file-namestring pathname) name)
         (string= (or (pathname-name pathname) "") identifier)
         (member (string-downcase (or (pathname-type pathname) ""))
                 '("png" "jpg" "webp")
                 :test #'string=)
         (member (pathname-directory pathname) '(nil (:relative)) :test #'equal)
         (null (pathname-device pathname)))))

(-> image-attachment-from-record (list pathname) image-attachment)
(defun image-attachment-from-record (record artifact-root)
  "Validate durable attachment RECORD beneath ARTIFACT-ROOT."
  (let* ((identifier (getf record :id))
         (artifact   (getf record :artifact))
         (source     (getf record :source))
         (mime       (getf record :mime))
         (detail     (getf record :detail))
         (width      (getf record :width))
         (height     (getf record :height)))
    (unless (and (non-empty-string-p identifier)
                 (non-empty-string-p artifact)
                 (image-input--artifact-name-p artifact identifier)
                 (non-empty-string-p source)
                 (member mime '("image/png" "image/jpeg" "image/webp")
                         :test #'string=)
                 (string= (or detail "") "high")
                 (typep width '(integer 1))
                 (typep height '(integer 1)))
      (image-input--error
       artifact-root
       :stage   ':loading
       :message "A persisted conversation image descriptor is malformed."))
    (let ((pathname (merge-pathnames artifact artifact-root)))
      (unless (probe-file pathname)
        (image-input--error
         pathname
         :stage   ':loading
         :message (format nil "Conversation image artifact ~A is missing." pathname)))
      (make-instance 'image-attachment
                     :identifier  identifier
                     :pathname    pathname
                     :source-name source
                     :mime-type   mime
                     :width       width
                     :height      height))))

(-> image-input--data-url (image-attachment) string)
(defun image-input--data-url (attachment)
  "Return ATTACHMENT as a base64 data URL for one provider request."
  (yolokuva:image-data-url
   (yolokuva:image-read-octets (image-attachment-pathname attachment)
                               :maximum-octets *image-input-maximum-source-bytes*)
   (image-attachment-mime-type attachment)))

(-> image-input-content-item (image-attachment) json-object)
(defun image-input-content-item (attachment)
  "Return ATTACHMENT as one Codex-compatible provider image item."
  (clinker-transcript:input-image-item (image-input--data-url attachment)))

(-> image-input-content-items (image-attachment integer) list)
(defun image-input-content-items (attachment label-number)
  "Return Codex-compatible provider content for ATTACHMENT labelled LABEL-NUMBER."
  (list
   (clinker-transcript:input-text-item
    (format nil "<image name=[Image #~D] path=\"~A\">"
            label-number
            (image-attachment-source-name attachment)))
   (image-input-content-item attachment)
   (clinker-transcript:input-text-item "</image>")))
