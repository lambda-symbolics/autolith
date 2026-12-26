(in-package #:autolith)

;;;; -- Retained Image Content --

(defparameter *application-client-image-chunk-limit* (* 256 1024)
  "The maximum number of decoded image bytes returned by one request.")

(defparameter *application-client-image-chunk-default* (* 64 1024)
  "The default number of decoded image bytes returned by one request.")

(-> application-client-image-content (application t &key (:offset t) (:limit t)) list)
(defun application-client-image-content (application image-id &key (offset 0) (limit *application-client-image-chunk-default*))
  "Return a bounded base64 chunk of IMAGE-ID in APPLICATION's conversation."
  (unless (and (conversation-identifier-path-component-p image-id)
               (typep offset '(integer 0))
               (integerp limit)
               (<= 1 limit *application-client-image-chunk-limit*))
    (world-mux-reject ':invalid-arguments "Invalid image identifier or byte range."))
  (handler-case
      (let* ((conversation (application-conversation application))
             (descriptor   (application-client-image--find conversation image-id)))
        (unless descriptor
          (world-mux-reject ':not-found "No retained image with that identifier exists on this channel."))
        (application-client-image--read conversation descriptor :offset offset :limit limit))
    (world-mux-request-error (condition)
      (error condition))
    (error ()
      (world-mux-reject ':unavailable "The retained image could not be read."))))

(-> application-client-image--find (conversation string) (option list))
(defun application-client-image--find (conversation image-id)
  "Find validated metadata for IMAGE-ID in CONVERSATION's durable records."
  (block found
    (conversation-map-records-reverse
     conversation
     (lambda (record)
       (dolist (descriptor (image-attachment-public-records (conversation--record-image-descriptors record)))
         (when (string= image-id (getf descriptor :id))
           (return-from found descriptor)))))
    nil))

(-> application-client-image--read (conversation list &key (:offset (integer 0)) (:limit (integer 1))) list)
(defun application-client-image--read (conversation descriptor &key offset limit)
  "Read the requested byte window for a validated image DESCRIPTOR."
  (let* ((root     (uiop:ensure-directory-pathname
                    (platform-truename *platform* (conversation-image-artifact-root conversation))))
         (artifact (getf descriptor :artifact))
         (pathname (platform-truename *platform* (merge-pathnames artifact root))))
    (unless (and (equal (uiop:pathname-directory-pathname pathname) root)
                 (string= (file-namestring pathname) artifact))
      (world-mux-reject ':unavailable "The retained image could not be read."))
    (with-open-file (stream pathname :direction ':input :element-type '(unsigned-byte 8))
      (let ((size (file-length stream)))
        (unless (and (integerp size) (<= 0 size))
          (world-mux-reject ':unavailable "The retained image could not be read."))
        (when (> offset size)
          (world-mux-reject ':invalid-arguments "The image offset exceeds the image size."))
        (let* ((count (min limit (- size offset)))
               (bytes (make-array count :element-type '(unsigned-byte 8)))
               (next  (+ offset count)))
          (unless (and (file-position stream offset)
                       (= count (read-sequence bytes stream)))
            (world-mux-reject ':unavailable "The retained image could not be read."))
          (list :image-id    (getf descriptor :id)
                :mime        (getf descriptor :mime)
                :size        size
                :offset      offset
                :content     (if (zerop count) "" (usb8-array-to-base64-string bytes))
                :next-offset next
                :eof-p       (= next size)))))))
