(in-package #:autolith)

;;;; -- Durable Conversation Record Search --

(defparameter *conversation-search-buffer-octets* (* 1024 1024)
  "The octets read from one segment at once while looking for a query fragment.")

(defparameter *conversation-search-octet-fold*
  (let ((table (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (octet 256 table)
      (setf (aref table octet)
            (if (<= (char-code #\A) octet (char-code #\Z))
                (+ octet (- (char-code #\a) (char-code #\A)))
                octet))))
  "Each octet mapped to itself with ASCII capital letters folded to lowercase.")

(defclass conversation-search-match ()
  ((record
    :initarg       :record
    :reader        conversation-search-match-record
    :type          list
    :documentation "The projected replay record that matched.")
   (text
    :initarg       :text
    :reader        conversation-search-match-text
    :type          string
    :documentation "The searchable text in which every query term occurs."))
  (:documentation "One durable conversation record matching a search."))


;;;; -- Searchable Text --

(-> conversation-search-terms (string) list)
(defun conversation-search-terms (query)
  "Return QUERY's whitespace-separated terms in order."
  (serapeum:tokens query))

(-> conversation-record-search-text (list) (option string))
(defun conversation-record-search-text (record)
  "Return the text RECORD stores verbatim for search, or NIL when it has none."
  (let ((fields (conversation-search--record-fields record)))
    (and fields
         (format nil "~{~A~^~%~}" fields))))

(-> conversation-search-text-matches-p (string list) boolean)
(defun conversation-search-text-matches-p (text terms)
  "Return true when every one of TERMS occurs in TEXT, folding ASCII letters."
  (and (every (lambda (term)
                (conversation-search-text-position text term))
              terms)
       t))

(-> conversation-search-text-position (string string) (option (integer 0)))
(defun conversation-search-text-position (text term)
  "Return the first position of TERM in TEXT, folding ASCII letters, or NIL."
  (search term text :test #'conversation-search--character-equal))

(-> conversation-search--record-fields (list) list)
(defun conversation-search--record-fields (record)
  "Return the searchable strings RECORD stores verbatim, oldest field first."
  (let ((properties (rest record)))
    (flet ((strings (&rest names)
             "Return the string values of NAMES in RECORD's properties."
             (loop for name in names
                   for value = (getf properties name)
                   when (stringp value)
                     collect value)))
      (case (first record)
        ((:message :summary)
         (strings :content))
        (:native-compaction
         (strings :summary))
        (:tool-result
         (strings :tool :output))
        (:turn-aborted
         (strings :message))
        ((:async-lisp-event :user-operation)
         (strings :source :result))
        (:provider-item
         (conversation-search--provider-item-fields
          (getf properties :wire-json)))
        (otherwise
         nil)))))

(-> conversation-search--provider-item-fields (t) list)
(defun conversation-search--provider-item-fields (wire-json)
  "Return the visible strings of the provider item encoded in WIRE-JSON."
  (handler-case
      (let ((item (and (stringp wire-json) (json-decode wire-json))))
        (when (json-object-p item)
          (let ((type (json-get item "type")))
            (flet ((strings (object &rest names)
                     "Return the string values of NAMES in OBJECT."
                     (and (json-object-p object)
                          (loop for name in names
                                for value = (json-get object name)
                                when (stringp value)
                                  collect value))))
              (cond
                ((json-string= type "message")
                 (let ((text (response-item-assistant-text item)))
                   (and text (list text))))
                ((json-string= type "reasoning")
                 (let ((summary (response-item-reasoning-summary item)))
                   (and summary (list summary))))
                ((json-string= type "function_call")
                 (strings item "arguments"))
                ((json-string= type "web_search_call")
                 (let* ((action  (json-get item "action"))
                        (queries (and (json-object-p action)
                                      (json-get action "queries"))))
                   (append (strings action "query" "url" "pattern")
                           (and (vectorp queries)
                                (remove-if-not #'stringp
                                               (coerce queries 'list))))))
                (t
                 nil))))))
    (json-error ()
      nil)))

(-> conversation-search--character-equal (character character) boolean)
(defun conversation-search--character-equal (left right)
  "Return true when LEFT and RIGHT are equal after folding ASCII letters."
  (flet ((fold (character)
           "Return CHARACTER with an ASCII capital letter folded to lowercase."
           (if (char<= #\A character #\Z)
               (char-downcase character)
               character)))
    (char= (fold left) (fold right))))


;;;; -- Segment Prefiltering --

(-> conversation-search--literal-character-p (character) boolean)
(defun conversation-search--literal-character-p (character)
  "Return true when CHARACTER is stored unescaped in every segment encoding."
  (let ((code (char-code character)))
    (and (<= #x20 code #xFFFF)
         (char/= character #\")
         (char/= character #\\))))

(-> conversation-search--fragment (string) (option (simple-array (unsigned-byte 8) (*))))
(defun conversation-search--fragment (term)
  "Return the folded UTF-8 octets of TERM's longest literal run, or NIL."
  (let ((longest nil)
        (start   nil))
    (loop for index from 0 to (length term)
          for literal-p = (and (< index (length term))
                               (conversation-search--literal-character-p
                                (char term index)))
          do (cond
               (literal-p
                (unless start
                  (setf start index)))
               (start
                (when (> (- index start) (length longest))
                  (setf longest (subseq term start index)))
                (setf start nil))))
    (and longest
         (let ((octets (utf8-string-to-octets longest)))
           (map-into octets
                     (lambda (octet)
                       (aref *conversation-search-octet-fold* octet))
                     octets)
           (coerce octets '(simple-array (unsigned-byte 8) (*)))))))

(-> conversation-search--fragments (list) list)
(defun conversation-search--fragments (terms)
  "Return the fragments of TERMS that have one, longest and most selective first."
  (sort (remove nil (mapcar #'conversation-search--fragment terms))
        #'>
        :key #'length))

(-> conversation-search--segment-contains-p
    (pathname (simple-array (unsigned-byte 8) (*)))
    boolean)
(defun conversation-search--segment-contains-p (pathname fragment)
  "Return true if PATHNAME contains FRAGMENT after ASCII case folding.
Read blocks from the end. Overlap them by one byte less than the fragment length."
  (let* ((length (length fragment))
         (buffer (make-array (max *conversation-search-buffer-octets*
                                  (* 2 length))
                             :element-type '(unsigned-byte 8)))
         (shift  (conversation-search--shift-table fragment)))
    (with-open-file (stream pathname :element-type '(unsigned-byte 8))
      (loop for end = (file-length stream) then (+ start (1- length))
            for start = (max 0 (- end (length buffer)))
            do (file-position stream start)
               (when (conversation-search--octets-position
                      fragment shift buffer :end (read-sequence buffer stream :end (- end start)))
                 (return t))
            until (zerop start)
            finally (return nil)))))

(-> conversation-search--shift-table
    ((simple-array (unsigned-byte 8) (*)))
    (simple-array fixnum (256)))
(defun conversation-search--shift-table (fragment)
  "Return the Horspool shift for each octet that ends a window over FRAGMENT."
  (let* ((length (length fragment))
         (table  (make-array 256 :element-type 'fixnum :initial-element length)))
    (loop for index from 0 below (1- length)
          do (setf (aref table (aref fragment index)) (- length 1 index)))
    table))

(-> conversation-search--octets-position
    ((simple-array (unsigned-byte 8) (*))
     (simple-array fixnum (256))
     (simple-array (unsigned-byte 8) (*))
     &key (:end (integer 0)))
    (option (integer 0)))
(defun conversation-search--octets-position (fragment shift buffer &key end)
  "Return where folded FRAGMENT first occurs in BUFFER below END, or NIL."
  (declare (type (simple-array (unsigned-byte 8) (*)) fragment buffer)
           (type (simple-array fixnum (256)) shift)
           (type fixnum end)
           (optimize speed))
  (let ((fold  *conversation-search-octet-fold*)
        (final (1- (length fragment))))
    (declare (type (simple-array (unsigned-byte 8) (256)) fold)
             (type fixnum final))
    (loop with start of-type fixnum = 0
          while (< (+ start final) end)
          do (let ((tail (aref fold (aref buffer (+ start final)))))
               (when (and (= tail (aref fragment final))
                          (loop for index of-type fixnum from (1- final) downto 0
                                always (= (aref fold (aref buffer (+ start index)))
                                          (aref fragment index))))
                 (return start))
               (incf start (aref shift tail))))))


;;;; -- Search and Record Windows --

(-> conversation-search
    (conversation list &key (:limit (integer 1)))
    list)
(defun conversation-search (conversation terms &key (limit 20))
  "Return up to LIMIT records in CONVERSATION that match all TERMS, newest first."
  (let ((identity  (conversation-storage-identity-pathname (conversation-pathname conversation)))
        (fragments (conversation-search--fragments terms))
        (matches   nil)
        (found     0)
        (next      nil))
    (flet ((match (record)
             (let ((text (conversation-record-search-text record)))
               (when (and text (conversation-search-text-matches-p text terms))
                 (when-let ((projected (conversation-replay-project-record record)))
                   (push (make-instance 'conversation-search-match :record projected :text text) matches)
                   (when (= (incf found) limit)
                     (return-from conversation-search (nreverse matches))))))))
      (dolist (segment (reverse (conversation-search--segments conversation)))
        (when (every (lambda (fragment) (conversation-search--segment-contains-p segment fragment)) fragments)
          (call-with-file-lock
           (conversation-picker-source-lock-pathname identity)
           (lambda ()
             (conversation--call-with-record-mapper
              #'match
              (lambda (visit)
                (conversation--map-window-segment identity segment visit :low 1 :next next))))))
        (setf next (conversation-chunk-start-sequence segment))))
    (nreverse matches)))

(-> conversation-records-from
    (conversation (integer 0) (integer 1))
    (values list boolean))
(defun conversation-records-from (conversation start-sequence count)
  "Return up to COUNT projected records of CONVERSATION from START-SEQUENCE on.

The second value is true when a further projected record follows them."
  (let ((records   nil)
        (collected 0))
    (conversation--map-record-window
     conversation
     (lambda (record)
       (when-let ((projected (conversation-replay-project-record record)))
         (when (= collected count)
           (return-from conversation-records-from (values (nreverse records) t)))
         (push projected records)
         (incf collected)))
     :forward-p t :low (max 1 start-sequence))
    (values (nreverse records) nil)))

(-> conversation-records-newest (conversation (integer 1)) list)
(defun conversation-records-newest (conversation count)
  "Return the newest COUNT projected records of CONVERSATION in chronological order."
  (let ((records   nil)
        (collected 0))
    (conversation--map-record-window
     conversation
     (lambda (record)
       (when-let ((projected (conversation-replay-project-record record)))
         (push projected records)
         (when (= (incf collected) count)
           (return-from conversation-records-newest records)))))
    records))

(-> conversation-compaction-sequences (conversation) list)
(defun conversation-compaction-sequences (conversation)
  "Return the sequences at which CONVERSATION's compactions began, oldest first."
  (loop for segment in (conversation-search--segments conversation)
        for start = (conversation-chunk-start-sequence segment)
        when (and start (> start 1))
          collect start))

(-> conversation-search--segments (conversation) list)
(defun conversation-search--segments (conversation)
  "Return CONVERSATION's durable log segments in chronological order."
  (conversation-storage-pathnames (conversation-pathname conversation)))
