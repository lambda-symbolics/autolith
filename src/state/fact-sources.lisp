(in-package #:autolith)

;;;; -- Fact Sources and Premises --

(defparameter *fact-content-limit* 5000
  "The maximum characters in one fact body.")

(defparameter *fact-source-count-limit* 8
  "The maximum sources cited by one fact.")

(defparameter *fact-premise-count-limit* 8
  "The maximum premises one fact may be derived from.")

(defparameter *fact-quote-limit* 400
  "The maximum characters in one quoted source passage.")

(defparameter *fact-quote-minimum* 1
  "The minimum characters in one whitespace-normalized quoted passage.")

(defparameter *fact-source-path-limit* 1024
  "The maximum characters in one cited file path.")

(defparameter *fact-source-url-limit* 2048
  "The maximum characters in one cited web address.")

(defparameter *fact-source-file-byte-limit* (* 4 1024 1024)
  "The largest cited file read when checking whether a source still holds.")


;;;; -- Quoted Passages --

(-> fact-source-quote-normalize (string) string)
(defun fact-source-quote-normalize (text)
  "Return TEXT with whitespace runs collapsed to single spaces and trimmed.

Quotes are compared in this form, so reindenting or rewrapping a cited passage
does not invalidate the fact that cites it."
  (serapeum:trim-whitespace (serapeum:collapse-whitespace text)))

(-> fact-source-quote-p (t) boolean)
(defun fact-source-quote-p (value)
  "Return true when VALUE is a bounded quote with enough normalized text."
  (and (stringp value)
       (<= (length value) *fact-quote-limit*)
       (>= (length (fact-source-quote-normalize value)) *fact-quote-minimum*)))

(-> fact-source-quote-found-p (string string) boolean)
(defun fact-source-quote-found-p (quote text)
  "Return true when QUOTE occurs in TEXT, ignoring whitespace differences."
  (and (search (fact-source-quote-normalize quote)
               (fact-source-quote-normalize text))
       t))


;;;; -- Digests --

(-> fact-source-text-digest (string &key (:babel-utf8-p boolean)) string)
(defun fact-source-text-digest (text &key babel-utf8-p)
  "Return the lowercase hexadecimal SHA-256 of TEXT's UTF-8 octets.

BABEL-UTF8-P preserves the encoding of keys originally written with Babel."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence ':sha256
                            (if babel-utf8-p
                                (babel:string-to-octets text :encoding ':utf-8)
                                (utf8-string-to-octets text)))))

(-> fact-content-digest ((option string) (option string)) string)
(defun fact-content-digest (title content)
  "Return the revision digest of TITLE and CONTENT, including their absence."
  (fact-source-text-digest
   (format nil "~A~C~A" title (code-char 0) content)))

(-> fact-source-digest-p (t) boolean)
(defun fact-source-digest-p (value)
  "Return true when VALUE is a lowercase hexadecimal SHA-256 digest."
  (and (stringp value)
       (= (length value) 64)
       (every (lambda (character)
                (find character "0123456789abcdef"))
              value)
       t))


;;;; -- Record Validation --

(-> fact-source--optional-quote-p (t) boolean)
(defun fact-source--optional-quote-p (value)
  "Return true when VALUE is absent or a valid quoted passage."
  (or (null value) (fact-source-quote-p value)))

(-> fact-source-record-p (t) boolean)
(defun fact-source-record-p (record)
  "Return true when RECORD is one complete portable fact source."
  (and (consp record)
       (plist-schema-p (rest record) :keyword-keys-p nil :allow-duplicate-keys t)
       (let ((properties (rest record)))
         (and (typep (getf properties :observed-at) 'timestamp)
              (case (first record)
                (:file
                 (let ((path (getf properties :path)))
                   (and (non-empty-string-p path)
                        (<= (length path) *fact-source-path-limit*)
                        (member (getf properties :relative) '(nil t))
                        (fact-source--optional-quote-p (getf properties :quote))
                        (fact-source-digest-p (getf properties :digest)))))
                (:url
                 (let ((url (getf properties :url)))
                   (and (non-empty-string-p url)
                        (<= (length url) *fact-source-url-limit*)
                        (fact-source--optional-quote-p (getf properties :quote)))))
                (:user
                 (let ((conversation (getf properties :conversation)))
                   (and (fact-source-quote-p (getf properties :quote))
                        (or (null conversation)
                            (non-empty-string-p conversation)))))
                (otherwise
                 nil))))
       t))

(-> fact-premise-record-p (t) boolean)
(defun fact-premise-record-p (record)
  "Return true when RECORD names one premise and its observed digest.

A premise is another fact, or with :KIND :CLAIM a structured knowledge claim."
  (and (plist-schema-p record :keyword-keys-p nil :allow-duplicate-keys t)
       (non-empty-string-p (getf record :id))
       (fact-source-digest-p (getf record :digest))
       (member (getf record :kind) '(nil :claim))
       (or (null (getf record :text))
           (and (stringp (getf record :text))
                (<= (length (getf record :text)) *fact-content-limit*)))
       t))

(-> fact-sources-valid-p (t fact-scope) boolean)
(defun fact-sources-valid-p (sources scope)
  "Return true when SOURCES is a bounded source list valid for SCOPE.

Global facts apply in every workspace, so their file sources are absolute."
  (and (proper-list-p sources)
       (<= (length sources) *fact-source-count-limit*)
       (every #'fact-source-record-p sources)
       (or (eq scope ':workspace)
           (notany (lambda (source)
                     (and (eq (first source) :file)
                          (getf (rest source) :relative)))
                   sources))
       t))

(-> fact-premises-valid-p (t) boolean)
(defun fact-premises-valid-p (premises)
  "Return true when PREMISES is a bounded list of distinct premise records."
  (and (proper-list-p premises)
       (<= (length premises) *fact-premise-count-limit*)
       (every #'fact-premise-record-p premises)
       (= (length premises)
          (length (remove-duplicates premises
                                     :key  (lambda (premise) (getf premise :id))
                                     :test #'string=)))
       t))


;;;; -- File Sources --

(-> fact-source-file-pathname (list (option string)) pathname)
(defun fact-source-file-pathname (source workspace)
  "Return the absolute pathname cited by file SOURCE of a fact in WORKSPACE.

A relative path needs the WORKSPACE it was recorded against."
  (let ((path (getf (rest source) :path)))
    (cond
      ((not (getf (rest source) :relative))
       (uiop:parse-native-namestring path))
      (workspace
       (uiop:merge-pathnames* (uiop:parse-unix-namestring path)
                              (uiop:ensure-directory-pathname workspace)))
      (t
       (error 'fact-error
              :message    (format nil "Relative cited path ~A has no workspace." path)
              :pathname   (uiop:parse-unix-namestring path)
              :identifier nil)))))

(-> fact-source-file-display (list) string)
(defun fact-source-file-display (source)
  "Return the path a person reads for file SOURCE."
  (getf (rest source) :path))

(-> fact-source-read-file (pathname) (values (option string) (option keyword)))
(defun fact-source-read-file (pathname)
  "Return PATHNAME's text, or NIL and why it could not be read.

The second value is :MISSING when nothing exists at PATHNAME, :TOO-LARGE
beyond the checked size limit, :NOT-TEXT for non-UTF-8 content, and
:UNREADABLE for any other failure."
  (handler-case
      (values (read-file-text pathname
                              :maximum-octets *fact-source-file-byte-limit*
                              :follow-links-p t)
              nil)
    (file-operation-failed (condition)
      (values nil (if (eq (file-operation-failed-reason condition) ':missing)
                      ':missing
                      ':unreadable)))
    (file-too-large ()
      (values nil ':too-large))
    (file-not-utf-8 ()
      (values nil ':not-text))
    (error ()
      (values nil ':unreadable))))


;;;; -- Per-pass Source Observations --

(defparameter *source-observation-file-limit* 256
  "Maximum distinct file observations retained by one assessment pass.")

(defparameter *source-observation-character-limit* (* 16 1024 1024)
  "Maximum file-text characters retained by one assessment pass.")

(defclass source-observation ()
  ((text :initarg :text :reader source-observation-text :type (option string)
         :documentation "The file text, or NIL after a failed or refused read.")
   (failure :initarg :failure :reader source-observation-failure :type (option keyword)
            :documentation "The read failure, including :OBSERVATION-LIMIT.")
   (status :initarg :status :reader source-observation-status
           :documentation "Filesystem identity and times captured before reading.")
   (digest :initarg :digest :reader source-observation-digest :type (option string)
           :documentation "The digest computed once from the retained text."))
  (:documentation "An immutable file observation shared by prose and structured evidence."))

(defclass source-observation-context ()
  ((files :initform      (make-hash-table :test #'equal)
          :reader source-observation-context-files :type hash-table
          :documentation "Admitted observations by absolute pathname namestring.")
   (file-limit :initarg :file-limit :type (integer 0 *)
               :reader        source-observation-context-file-limit
               :documentation "Maximum admitted observations, including failed reads.")
   (character-limit :initarg :character-limit :type (integer 0 *)
                    :reader        source-observation-context-character-limit
                    :documentation "Maximum retained file-text characters.")
   (characters :initform 0 :accessor source-observation-context-characters
               :type (integer 0 *) :documentation "Characters retained so far.")
   (exhausted-p :initform nil :accessor source-observation-context-exhausted-p
                :type boolean :documentation "Whether a source exceeded either bound."))
  (:documentation "One bounded assessment pass; never evicts or rereads an admitted file.

Ownership belongs to the caller, never to a global cache. Use a fresh context
for each pass. A saturated context returns unverified limit observations."))

(-> source-observation-context-create
    (&key (:file-limit (integer 0 *)) (:character-limit (integer 0 *)))
    source-observation-context)
(defun source-observation-context-create
    (&key (file-limit *source-observation-file-limit*)
          (character-limit *source-observation-character-limit*))
  "Return an empty pass bounded by FILE-LIMIT and CHARACTER-LIMIT."
  (make-instance 'source-observation-context
                 :file-limit file-limit :character-limit character-limit))

(-> source-observation-file-status (pathname) t)
(defun source-observation-file-status (pathname)
  "Return PATHNAME's identity, size and timestamps, or :MISSING."
  (if-let ((status (handler-case
                       (platform-path-status *platform* pathname :follow-links-p t)
                     (platform-error ()
                       nil))))
      (list (platform-file-status-identity status)
            (platform-file-status-size status)
            (platform-file-status-modification-time status)
            (platform-file-status-change-time status))
      ':missing))

(-> source-observation-context-file (source-observation-context pathname) source-observation)
(defun source-observation-context-file (context pathname)
  "Return the first observation of PATHNAME in CONTEXT, including failures.

Capture status before reading. Refuse new reads after either bound is reached;
when a read exceeds the remaining text budget, retain only its limit failure."
  (let* ((key   (namestring pathname))
         (files (source-observation-context-files context)))
    (or (gethash key files)
        (if (or (>= (hash-table-count files) (source-observation-context-file-limit context))
                (>= (source-observation-context-characters context)
                    (source-observation-context-character-limit context)))
            (progn
              (setf (source-observation-context-exhausted-p context) t)
              (make-instance 'source-observation :text nil :failure ':observation-limit
                             :status nil :digest nil))
            (let ((status (source-observation-file-status pathname)))
              (multiple-value-bind (text failure) (fact-source-read-file pathname)
                (when (and text
                           (> (+ (length text) (source-observation-context-characters context))
                              (source-observation-context-character-limit context)))
                  (setf text nil
                        failure ':observation-limit
                        (source-observation-context-exhausted-p context) t))
                (when text
                  (incf (source-observation-context-characters context) (length text)))
                (setf (gethash key files)
                      (make-instance 'source-observation :text text :failure failure
                                     :status status
                                     :digest (and text (fact-source-text-digest text))))))))))

(-> fact-source-file-holds
    (list (option string) (option keyword) &key (:digest (option string)))
    (values keyword (option keyword)))
(defun fact-source-file-holds (source text failure &key digest)
  "Return whether file SOURCE holds for file TEXT read with FAILURE.

The first value is :HOLDS, :FAILED, or :UNVERIFIED; the second names the
reason for any other outcome: :CHANGED, :MISSING, or the read FAILURE."
  (cond
    (text
     (let ((quote (getf (rest source) :quote)))
       (if (if quote
               (fact-source-quote-found-p quote text)
               (string= (or digest (fact-source-text-digest text))
                       (getf (rest source) :digest)))
           (values ':holds nil)
           (values ':failed ':changed))))
    ((eq failure ':missing)
     (values ':failed ':missing))
    (t
     (values ':unverified failure))))

(define-condition fact-source-unverified (fact-error) ()
  (:documentation "A cited file could not substantiate a well-formed source request."))

(-> fact-source-observe-file
    (pathname &key (:quote (option string)) (:time timestamp))
    list)
(defun fact-source-observe-file (pathname &key quote time)
  "Return an absolute file source record for PATHNAME as observed at TIME.

QUOTE must occur in the file. Storing the fact records a file inside its
workspace relatively, so the fact survives moving or importing the
workspace. Signal FACT-SOURCE-UNVERIFIED when the file cannot support the
request, or FACT-ERROR when the supplied quote is malformed."
  (when (and quote (not (fact-source-quote-p quote)))
    (error 'fact-error
           :message  (format nil "A quoted source passage needs ~D to ~D characters."
                             *fact-quote-minimum* *fact-quote-limit*)
           :pathname pathname))
  (flet ((fail (control &rest arguments)
           (error 'fact-source-unverified
                  :message  (apply #'format nil control arguments)
                  :pathname pathname)))
    (multiple-value-bind (text failure)
        (fact-source-read-file pathname)
      (unless text
        (fail (ecase failure
                (:missing
                 "Cited file ~A does not exist.")
                (:too-large
                 "Cited file ~A is larger than the checked limit.")
                (:not-text
                 "Cited file ~A is not UTF-8 text.")
                (:unreadable
                 "Cited file ~A cannot be read."))
              (uiop:native-namestring pathname)))
      (when (and quote (not (fact-source-quote-found-p quote text)))
        (fail "The quoted passage does not occur in ~A. Quote the file's current text exactly."
              (uiop:native-namestring pathname)))
      (list :file
            :path (uiop:native-namestring pathname)
            :relative    nil
            :quote       quote
            :digest      (fact-source-text-digest text)
            :observed-at time))))
