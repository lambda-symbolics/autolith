(in-package #:autolith)

;;;; -- Markdown Presentation --

(-> terminal--markdown-link-url (string pathname) string)
(defun terminal--markdown-link-url (destination base-directory)
  "Resolve a local DESTINATION against BASE-DIRECTORY as an encoded file URI."
  (let ((uri (quri:uri destination)))
    (if (or (quri:uri-scheme uri) (quri:uri-host uri))
        destination
        (let* ((merged   (quri:merge-uris uri (platform-file-uri *platform* base-directory)))
               (path     (quri:uri-path merged))
               (decoded  (handler-case (resource-uri-decode destination path)
                           (resource-uri-malformed ()
                             path)))
               (file-uri (platform-file-uri
                          *platform* (platform-file-uri-pathname *platform* decoded))))
          (setf (quri:uri-path merged) (quri:uri-path (quri:uri file-uri)))
          (quri:render-uri merged)))))

(-> terminal-markdown-renderer
    (integer &key (:inline-decorator (option function)) (:base-directory pathname))
    termdown:markdown-renderer)
(defun terminal-markdown-renderer (width &key inline-decorator (base-directory (uiop:getcwd)))
  "Create a terminal renderer with local links relative to BASE-DIRECTORY."
  (termdown:markdown-renderer-create
   :width                     width
   :inline-decorator          inline-decorator
   :link-destination-function (lambda (destination)
                                (terminal--markdown-link-url destination base-directory))
   :heading-role-function     (lambda (role)
                                (case role
                                  ((:plain :strong)
                                   ':syntax-heading)
                                  (:emphasis
                                   ':heading-emphasis)
                                  (otherwise
                                   role)))
   :fence-widget-function     (lambda (source label)
                                (termdown:make-widget ':code-copy label (list ':copy source)))))


;;;; -- Semantic Markdown Publications --

(-> terminal-ui--mention-decorator (function) function)
(defun terminal-ui--mention-decorator (resolve)
  "Return a decorator for complete prose mentions.

RESOLVE returns a style and, optionally, a participant ID."
  (flet ((candidate-p (item)
           "Return true if ITEM contains an @ in a prose role eligible for decoration."
           (and (not (termdown:widget-p item))
                (member (termdown:item-role item)
                        '(:plain :strong :emphasis :syntax-heading :heading-emphasis))
                (not (null (find #\@ (termdown:item-text item)))))))
    (lambda (items)
      (if (some #'candidate-p items)
          (let ((text   (with-output-to-string (stream)
                          (dolist (item items)
                            (write-string (termdown:item-text item) stream))))
                (offset 0))
            (loop for item in items
                  for start = offset
                  for end = (incf offset (length (termdown:item-text item)))
                  append (if (candidate-p item)
                             (terminal-ui--mention-item item text start :end end :resolve resolve)
                             (list item))))
          items))))

(-> terminal-ui--mention-item (cons string integer &key (:end integer) (:resolve function)) list)
(defun terminal-ui--mention-item (item text start &key end resolve)
  "Decorate ITEM at START in TEXT, checking boundaries across adjacent inline items."
  (let ((pieces nil)
        (cursor start))
    (loop for at = (position #\@ text :start start :end end)
            then (position #\@ text :start (min stop end) :end end)
          while at
          for stop = (world-mention-end text at)
          when (and (<= stop end) (> stop (1+ at)) (world-mention-boundary-p text at))
            do (multiple-value-bind (role participant-id) (funcall resolve (subseq text (1+ at) stop))
                 (when role
                   (when (< cursor at)
                     (push (terminal-span (first item) (subseq text cursor at)) pieces))
                   (let ((label (subseq text at stop)))
                     (push (termdown:make-widget role label
                                                 (list ':open-mention (or participant-id label)))
                           pieces))
                   (setf cursor stop))))
    (cond
      ((null pieces)
       (list item))
      (t
       (when (< cursor end)
         (push (terminal-span (first item) (subseq text cursor end)) pieces))
       (nreverse pieces)))))

(-> terminal-ui--markdown-renderer
    (integer &key (:mentions list) (:base-directory pathname))
    termdown:markdown-renderer)
(defun terminal-ui--markdown-renderer (width &key mentions (base-directory (uiop:getcwd)))
  "Create a message renderer at WIDTH with mentions and local file links.

Each entry in MENTIONS contains a name, a style, and optionally a participant ID."
  (terminal-markdown-renderer
   (max 24 (1- width))
   :base-directory   base-directory
   :inline-decorator (when mentions
                       (let ((bindings (make-hash-table :test #'equal)))
                         (dolist (mention mentions)
                           (unless (gethash (first mention) bindings)
                             (setf (gethash (first mention) bindings) mention)))
                         (terminal-ui--mention-decorator
                          (lambda (name)
                            (let ((mention (gethash name bindings)))
                              (values (second mention) (third mention)))))))))

(-> terminal-ui--markdown-context () list)
(defun terminal-ui--markdown-context ()
  "Identify the rendering functions captured by an incremental Markdown parser."
  (list #'terminal-markdown-renderer #'terminal-ui--markdown-renderer #'terminal-ui--markdown-advance
        #'terminal-ui--mention-decorator #'terminal--markdown-link-url #'highlight-lines
        #'termdown:markdown-renderer-create #'termdown:markdown-render-chunk #'termdown:markdown-render-line
        #'termdown:markdown-render-partial #'termdown:markdown-render-finish
        #'termdown:markdown-stream-create #'termdown:markdown-stream-feed))

(-> terminal-ui--markdown-compatible-p
    (list integer &key (:mentions list) (:base-directory pathname)) boolean)
(defun terminal-ui--markdown-compatible-p (state width &key mentions (base-directory (uiop:getcwd)))
  "Return true when STATE has the same parser configuration as the next publication."
  (and (getf state :stream)
       (eql width (getf state :width))
       (equal mentions (getf state :mentions))
       (equal base-directory (getf state :base-directory))
       (eq #'highlight-lines (getf state :highlighter))
       (equal (terminal-ui--markdown-context) (getf state :context))
       t))

(-> terminal-ui--markdown-seal (list string) (values list boolean))
(defun terminal-ui--markdown-seal (state source)
  "Finish only the unsealed tail in STATE, returning rows and a supported-case flag.
Right trimming may remove the pending suffix or exactly one final LF. Other
changes to consumed logical lines require a fresh renderer. Invalidate STATE
before consuming its parser so a failed finalization cannot be retried on it."
  (let* ((renderer (getf state :renderer))
         (stream   (getf state :stream))
         (pending  (if stream (termdown:markdown-stream-pending stream) ""))
         (length   (getf state :source-length))
         (boundary (and length (- length (length pending))))
         (end      (1+ (or (position-if-not (lambda (character)
                                             (find character '(#\Space #\Tab #\Newline #\Return)))
                                           source :from-end t)
                          -1))))
    (unless (and stream renderer length (= length (length source))
                 (<= 0 boundary length)
                 (string= pending source :start2 boundary))
      (return-from terminal-ui--markdown-seal (values nil nil)))
    (cond
      ((>= end boundary)
       (setf (getf state :stream) nil (getf state :renderer) nil)
       (values (termdown:markdown-render-chunk renderer (subseq pending 0 (- end boundary))
                                              :finished-p t :trailing-empty-p t)
               t))
      ((and (zerop (length pending)) (plusp length) (= end (1- length))
            (char= (char source end) #\Newline))
       (setf (getf state :stream) nil (getf state :renderer) nil)
       (values (termdown:markdown-render-finish renderer) t))
      (t
       (values nil nil)))))

(-> terminal-ui--markdown-advance
    (list integer &key (:state list) (:base-directory pathname)) (values list list list boolean (integer 0)))
(defun terminal-ui--markdown-advance (publication width &key state (base-directory (uiop:getcwd)))
  "Return committed rows, new preview rows, parser state, reuse and retained preview row count."
  (let* ((stream-p        (getf publication :stream-p))
         (finished-p      (getf publication :finished-p))
         (source          (getf publication :source))
         (length          (length source))
         (mentions        (getf publication :mentions))
         (previous        (getf state :source ""))
         (previous-length (getf state :source-length (length previous)))
         (reuse-p         (and stream-p (not finished-p)
                               (terminal-ui--markdown-compatible-p
                                state width :mentions mentions :base-directory base-directory)
                               (<= previous-length (length previous) length)
                               (or (getf publication :append-only-p)
                                   (string= previous source :end1 previous-length :end2 previous-length))))
         (renderer        (if reuse-p (getf state :renderer)
                              (terminal-ui--markdown-renderer width :mentions      mentions
                                                                   :base-directory base-directory)))
         (text            (cond
                            (finished-p
                             (string-right-trim '(#\Space #\Tab #\Newline #\Return) source))
                            (reuse-p
                             (subseq source previous-length))
                            (t
                             source))))
    (if (and stream-p (not finished-p))
        (let ((stream (if reuse-p (getf state :stream) (termdown:markdown-stream-create renderer))))
          ;; Relinquish ownership before advancing. Retry from source if publication fails.
          (setf (getf state :stream) nil (getf state :renderer) nil)
          (multiple-value-bind (rows retained tail) (termdown:markdown-stream-feed stream text)
            (values rows tail
                    (list :width width :source source :source-length length :mentions mentions
                          :highlighter #'highlight-lines :context (terminal-ui--markdown-context)
                          :base-directory base-directory :renderer renderer :stream stream)
                    (not (null reuse-p)) retained)))
        (multiple-value-bind (rows tail)
            (termdown:markdown-render-chunk renderer text :finished-p      finished-p
                                                         :trailing-empty-p (not stream-p))
          (values rows tail nil nil 0)))))

(-> terminal-ui--markdown-render (list integer &key (:base-directory pathname)) list)
(defun terminal-ui--markdown-render (publication width &key (base-directory (uiop:getcwd)))
  "Return the header, the Markdown rows and the footer of the finished PUBLICATION at WIDTH."
  (append (getf publication :header)
          (loop for row in (terminal-ui--markdown-advance publication width :base-directory base-directory)
                append (append row (list (terminal-span ':plain (string #\Newline)))))
          (getf publication :footer)))
