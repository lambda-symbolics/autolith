(in-package #:autolith)

;;;; -- Continuation Checkpoints --

;;; A compaction checkpoint is typed. The model supplies an intent, notes and
;;; a next step through one compaction.submit call, and each may cite
;;; references the harness offered beforehand. The stored checkpoint keeps the
;;; cited references, so a reader can tell what a note rests on.
;;;
;;; A reference is a property list. Notes cite its :HANDLE, its :KIND and
;;; :LABEL describe it, :OBSERVED is its state at capture when that state can
;;; change, and its other properties name the thing it refers to. A reference
;;; to a durable record holds the record's :CONVERSATION and :SEQUENCE.

(defparameter *continuation-format* 1
  "The version of the stored checkpoint layout and of its rendering.")

(defparameter *continuation-note-headings*
  '((:decision . "Decisions")
    (:constraint . "Constraints")
    (:completed . "Completed")
    (:open . "Open")
    (:uncertainty . "Uncertain"))
  "The kinds of note a checkpoint holds, with their headings, in rendering order.")

(defparameter *continuation-submit-tool* '("compaction" "submit")
  "The namespace and name of the one tool a compaction request offers.")

(defparameter *continuation-maximum-octets* 65536
  "Maximum UTF-8 octets of one stored checkpoint.")

(defparameter *continuation-submission-maximum-octets* 32768
  "Maximum UTF-8 octets of the arguments of one compaction.submit call.")

(defparameter *continuation-intent-maximum-characters* 1024
  "Maximum characters of a checkpoint's intent.")

(defparameter *continuation-next-maximum-characters* 512
  "Maximum characters of a checkpoint's next step.")

(defparameter *continuation-note-maximum-characters* 768
  "Maximum characters of one note.")

(defparameter *continuation-maximum-notes* 16
  "Maximum notes in one checkpoint.")

(defparameter *continuation-row-maximum-references* 8
  "Maximum references one note or the next step cites.")

(defparameter *continuation-maximum-references* 64
  "Maximum distinct references one checkpoint cites, and one catalog offers.")

(defparameter *continuation-experience-limit* 7
  "The most distinct experience traces submitted with a checkpoint.")

(defparameter *continuation-experience-field-maximum-characters* 1024
  "Maximum characters retained in one experience narrative field.")

(defparameter *continuation-experience-maximum-references* 16
  "Maximum reference handles retained in one experience trace.")

(defparameter *continuation-experience-fields*
  '(:goal :circumstances :approaches :corrections :outcomes :uncertainty)
  "The bounded narrative fields of an experience trace.")

(defparameter *continuation-submission-schema*
  (flet ((object (&rest properties)
           "Return a closed object schema that requires each of PROPERTIES."
           (list :type                  ':object
                 :properties            properties
                 :required              (mapcar #'first properties)
                 :additional-properties nil)))
    (let ((handles '(:type :array :items (:type :string)))
          (kind    (list "kind"
                         (list :type ':string
                               :enum (mapcar (lambda (heading) (string-downcase (first heading)))
                                             *continuation-note-headings*)))))
      (cl-llm-provider-api:output-schema-normalize
       (object '("intent" (:type :string))
               (list "notes"
                     (list :type  ':array
                           :items (object kind '("text" (:type :string)) (list "refs" handles))))
               '("next" (:type :string))
                (list "next_refs" handles)
                (list "experiences"
                      (list :type  ':array
                            :items (apply #'object
                                          (append
                                           (mapcar (lambda (field)
                                                     (list (string-downcase field) '(:type :string)))
                                                   *continuation-experience-fields*)
                                           (list (list "refs" handles))))))))))
  "The arguments of a compaction.submit call, as a native output schema.

The next step is a plain string beside its handles. Models write it that way
even when a schema asks for an object, and then submit invalid JSON.")


;;;; -- Public Functions --

(-> continuation-tool-namespaces (&key (:experience-p boolean)) vector)
(defun continuation-tool-namespaces (&key (experience-p t))
  "Return compaction.submit declarations, with experience fields when EXPERIENCE-P."
  (let ((parameters (cl-llm-provider-api:output-schema->json
                     *continuation-submission-schema*)))
    ;; The native contract subset has no string-or-null union. Advertise the
    ;; provider-supported union on the wire and validate it separately below.
    (setf (gethash "title" (json-get parameters "properties"))
          (json-object "anyOf" (json-array (json-object "type" "string")
                                          (json-object "type" "null")))
          (gethash "required" parameters)
          (concatenate 'vector (json-get parameters "required") (vector "title")))
    (unless experience-p
      (remhash "experiences" (json-get parameters "properties"))
      (setf (gethash "required" parameters)
            (remove "experiences" (json-get parameters "required") :test #'equal)))
    (destructuring-bind (namespace name) *continuation-submit-tool*
      (json-array
       (json-object
        "type" "namespace"
        "name" namespace
        "description" "Checkpoint submission during compaction."
        "tools" (json-array
                 (json-object
                  "name" name
                  "description" "Submit the checkpoint that replaces the conversation so far. Autolith asks for this call when it compacts the conversation. Never call it otherwise."
                  "strict" t
                  "parameters" parameters)))))))

(-> make-continuation
    (&key (:intent (option string)) (:title (option string)) (:notes list) (:next list)
          (:references list) (:unsummarized list) (:experiences list))
    list)
(defun make-continuation (&key intent title notes next references unsummarized experiences)
  "Return a checkpoint of INTENT, NOTES and the NEXT step with the REFERENCES they cite.

A note lists its :KIND, :TEXT and the handles of its :REFS; NEXT lists :TEXT
and :REFS. UNSUMMARIZED lists the record ranges nobody summarized, each as a
conversation identifier with its first and last sequence."
  (let ((cited (continuation--cited-handles (append notes experiences) next)))
    (append
     (list :format       *continuation-format*
           :intent       intent
           :notes        notes
           :next         next
           :references   (remove-if-not (lambda (reference)
                                          (member (getf reference :handle) cited :test #'string=))
                                        references)
           :unsummarized unsummarized)
     (when title (list :title title))
     (when experiences (list :experiences experiences)))))

(-> continuation-without-summary ((option list) list) list)
(defun continuation-without-summary (prior evidence)
  "Return a checkpoint for records nobody summarized.

It keeps what PRIOR, the previous checkpoint or NIL, holds. EVIDENCE lists the
captured records, each with its :CONVERSATION and :SEQUENCE. The range of
those that do not stay after the checkpoint, in each conversation, joins the
unsummarized ranges."
  (make-continuation :intent       (getf prior :intent)
                     :notes        (getf prior :notes)
                     :next         (getf prior :next)
                     :experiences  (getf prior :experiences)
                     :references   (getf prior :references)
                     :unsummarized (append (getf prior :unsummarized)
                                           (continuation--ranges evidence))))

(-> continuation-submission
    (string list &key (:unsummarized list)) (values list (option string) list))
(defun continuation-submission (arguments references &key unsummarized)
  "Return the checkpoint, a rejection reason and diagnostics for omitted experiences.

ARGUMENTS is the JSON text of one compaction.submit call. REFERENCES are the
references it may cite. UNSUMMARIZED passes to MAKE-CONTINUATION. Invalid
experiences are omitted without rejecting an otherwise valid checkpoint."
  (let* ((object (handler-case (cl-llm-provider-api:output-json-decode arguments)
                   (cl-llm-provider-api:output-value-error ()
                     nil)))
         (core   (when (hash-table-p object)
                   (let ((copy (alexandria:copy-hash-table object)))
                     (setf (gethash "experiences" copy) #())
                     copy))))
    (cond
      ((null object)
       (values nil "the arguments are not valid JSON" nil))
      ((null core)
       (values nil "the arguments do not match the schema of compaction.submit" nil))
      ((let ((title (gethash "title" object ':null)))
         (not (or (stringp title) (eq title ':null))))
       (values nil "the title must be a string or null" nil))
      ((> (utf8-string-length (json-encode core)) *continuation-submission-maximum-octets*)
       (values nil (format nil "the checkpoint arguments are larger than ~:D bytes"
                           *continuation-submission-maximum-octets*) nil))
      ((not (cl-llm-provider-api:output-schema-valid-p
             (let ((copy (alexandria:copy-hash-table core)))
               (remhash "title" copy)
               copy)
             *continuation-submission-schema*))
       (values nil "the arguments do not match the schema of compaction.submit" nil))
      (t
       (let* ((continuation
                (make-continuation
                 :intent       (json-get object "intent")
                 :title        (let ((title (gethash "title" object)))
                                 (and (stringp title) (conversation-title-normalize title)))
                 :notes        (map 'list #'continuation--note (json-get object "notes"))
                 :next         (list :text (json-get object "next")
                                     :refs (coerce (json-get object "next_refs") 'list))
                 :references   references
                 :unsummarized unsummarized))
              (problem (continuation-problem continuation)))
         (if problem
             (values nil problem nil)
             (multiple-value-bind (checkpoint omissions)
                 (continuation--with-experiences object continuation references)
               (values checkpoint nil omissions))))))))

(-> continuation-problem (list) (option string))
(defun continuation-problem (continuation)
  "Return why CONTINUATION breaks a bound or cites a reference it does not keep, or NIL."
  (destructuring-bind (&key intent notes next references experiences &allow-other-keys) continuation
    (let* ((cited   (continuation--cited-handles (append notes experiences) next))
           (unknown (set-difference cited
                                    (mapcar (lambda (reference) (getf reference :handle))
                                            references)
                                    :test #'string=)))
      (flet ((note-text (note)
               "Return NOTE's text."
               (getf note :text))

             (reference-count (row)
               "Return how many references ROW cites."
               (length (getf row :refs))))
        (cond
          ;; Only a checkpoint without notes may leave the intent out.
          ((not (or (non-empty-string-p intent)
                    (and (null intent) (null notes))))
           "the intent is empty")
          ((> (length intent) *continuation-intent-maximum-characters*)
           (format nil "the intent has more than ~:D characters"
                   *continuation-intent-maximum-characters*))
          ((> (length (getf next :text)) *continuation-next-maximum-characters*)
           (format nil "the next step has more than ~:D characters"
                   *continuation-next-maximum-characters*))
          ((and experiences
                 (not (and (<= (length experiences) *continuation-experience-limit*)
                          (= (length experiences) (length (remove-duplicates experiences :test #'equal)))
                          (every #'continuation-experience-p experiences))))
           "experiences must contain at most seven distinct bounded traces")
          ((> (length notes) *continuation-maximum-notes*)
           (format nil "there are more than ~D notes" *continuation-maximum-notes*))
          ((notevery #'non-empty-string-p (mapcar #'note-text notes))
           "a note has no text")
          ((find *continuation-note-maximum-characters* notes
                 :key (lambda (note) (length (note-text note))) :test #'<)
           (format nil "a note has more than ~:D characters"
                   *continuation-note-maximum-characters*))
          ((find *continuation-row-maximum-references* (cons next notes)
                 :key #'reference-count :test #'<)
           (format nil "a note or the next step cites more than ~D references"
                   *continuation-row-maximum-references*))
          ((> (length cited) *continuation-maximum-references*)
           (format nil "the checkpoint cites more than ~D references"
                   *continuation-maximum-references*))
          (unknown
           (format nil "the reference catalog does not list ~{~A~^, ~}" unknown))
          ((> (utf8-string-length
               (with-standard-io-syntax (prin1-to-string continuation)))
              *continuation-maximum-octets*)
           (format nil "the checkpoint is larger than ~:D bytes"
                   *continuation-maximum-octets*)))))))

(-> continuation-p (t) boolean)
(defun continuation-p (value)
  "Return true when VALUE is a well-formed checkpoint within its bounds."
  (flet ((handles-p (handles)
           "Return true when HANDLES is a list of strings."
           (and (listp handles) (every #'stringp handles)))

         (properties-p (value &rest keys)
           "Return true when VALUE is a property list of exactly KEYS."
           (record-check value :properties-p t :allow-other-keys nil
                         :fields            (mapcar (lambda (key)
                                                      (list :indicator key :required t))
                                                    keys))))
    (handler-case
        (and (properties-p (alexandria:remove-from-plist value :experiences :title)
                           :format :intent :notes :next :references :unsummarized)
             (or (not (plist-key-present-p value :title))
                 (non-empty-string-p (getf value :title)))
             (or (not (member :experiences value))
                 (and (getf value :experiences)
                      (every #'continuation-experience-p (getf value :experiences))))
             (eql (getf value :format) *continuation-format*)
             (typep (getf value :intent) '(option string))
             (every (lambda (note)
                      (and (properties-p note :kind :text :refs)
                           (assoc (getf note :kind) *continuation-note-headings*)
                           (stringp (getf note :text))
                           (handles-p (getf note :refs))))
                    (getf value :notes))
             (let ((next (getf value :next)))
               (or (null next)
                   (and (properties-p next :text :refs)
                        (stringp (getf next :text))
                        (handles-p (getf next :refs)))))
             (every (lambda (reference)
                      (and (non-empty-string-p (getf reference :handle))
                           (keywordp (getf reference :kind))
                           (stringp (getf reference :label))))
                    (getf value :references))
             (every (lambda (range)
                      (typep range '(cons string (cons (integer 1) (cons (integer 1) null)))))
                    (getf value :unsummarized))
             (null (continuation-problem value)))
      (type-error ()
        nil))))

(-> continuation-render (list) string)
(defun continuation-render (continuation)
  "Return CONTINUATION as the text the continuing model reads.

The text depends on CONTINUATION alone, so a stored checkpoint always renders
the same. A completed note that cites nothing is marked unsubstantiated."
  (destructuring-bind (&key intent notes next references unsummarized &allow-other-keys)
      continuation
    (with-output-to-string (stream)
      (format stream "~@[Intent: ~A~2%~]" intent)
      (loop for (kind . heading) in *continuation-note-headings*
            for rows = (remove kind notes
                               :key      (lambda (note) (getf note :kind))
                               :test-not #'eq)
            when rows
              do (format stream "~A:~%" heading)
                 (dolist (row rows)
                   (format stream "- ~A~@[ [~{~A~^, ~}]~]~:[~; (unsubstantiated)~]~%"
                           (getf row :text)
                           (getf row :refs)
                           (and (eq kind ':completed) (null (getf row :refs)))))
                 (terpri stream))
      (when (non-empty-string-p (getf next :text))
        (format stream "Next: ~A~@[ [~{~A~^, ~}]~]~2%" (getf next :text) (getf next :refs)))
      (loop for (conversation first last) in unsummarized
            do (format stream "Records ~D to ~D of conversation ~A are not summarized here.~%"
                       first last conversation))
      (format stream "~@[References:~%~{~A~%~}~]"
              (mapcar #'continuation-reference-line references)))))

(-> continuation-catalog (list) string)
(defun continuation-catalog (references)
  "Return the catalog of REFERENCES a compaction request shows the model."
  (format nil "Reference catalog:~%~:[(empty)~;~:*~{~A~%~}~]"
          (mapcar #'continuation-reference-line references)))

(-> continuation-reference-line (list) string)
(defun continuation-reference-line (reference)
  "Return the line that shows REFERENCE's handle, its label and its state at capture."
  (format nil "~A: ~A~@[ (~A)~]"
          (getf reference :handle) (getf reference :label) (getf reference :observed)))


;;;; -- Private Functions --

(-> continuation--cited-handles (list list) list)
(defun continuation--cited-handles (notes next)
  "Return the distinct handles NOTES and the NEXT step cite, in their order."
  (remove-duplicates (loop for row in (cons next notes)
                           append (getf row :refs))
                     :test #'string= :from-end t))

(-> continuation--ranges (list) list)
(defun continuation--ranges (evidence)
  "Return each conversation with the first and last sequence EVIDENCE names there.

An entry that is :RETAINED-P stays after the checkpoint and is left out."
  (let ((ranges nil))
    (dolist (entry evidence (nreverse ranges))
      (destructuring-bind (&key conversation sequence retained-p &allow-other-keys) entry
        (unless retained-p
          (if-let ((range (assoc conversation ranges :test #'equal)))
              (setf (second range) (min sequence (second range))
                    (third range)  (max sequence (third range)))
              (push (list conversation sequence sequence) ranges)))))))

(-> continuation--note (hash-table) list)
(defun continuation--note (object)
  "Return a submitted note OBJECT as a property list."
  (list :kind (first (assoc (json-get object "kind") *continuation-note-headings*
                            :test #'string-equal))
        :text (json-get object "text")
        :refs (coerce (json-get object "refs") 'list)))

(-> continuation-experience-p (t) boolean)
(defun continuation-experience-p (value)
  "Return true when VALUE is a bounded six-field trace with reference handles."
  (and (proper-list-p value)
       (record-check value :properties-p t :allow-other-keys nil
                     :fields (mapcar (lambda (field) (list :indicator field :required t))
                                     (append *continuation-experience-fields* '(:refs))))
       (every (lambda (field)
                (let ((text (getf value field)))
                  (and (stringp text)
                       (<= (length text) *continuation-experience-field-maximum-characters*))))
              *continuation-experience-fields*)
       (non-empty-string-p (getf value :goal))
       (proper-list-p (getf value :refs))
       (every #'stringp (getf value :refs))
       (<= (length (getf value :refs)) *continuation-experience-maximum-references*)
       t))

(-> continuation--with-experiences (hash-table list list) (values list list))
(defun continuation--with-experiences (object checkpoint references)
  "Add valid experiences from OBJECT to CHECKPOINT, returning it and omission diagnostics."
  (let ((rows      (json-get object "experiences"))
        (accepted  nil)
        (omissions nil)
        (candidate (alexandria:copy-hash-table object)))
    (cond
      ((null rows)
       nil)
      ((not (and (vectorp rows) (not (stringp rows))))
       (push (list :problem "experiences is not an array") omissions))
      (t
       (loop for row across rows
             for index from 1
             do (when (> index *continuation-experience-limit*)
                  (push (list :index index :problem "the experience limit was reached") omissions)
                  (return))
                (setf (gethash "experiences" candidate) (vector row))
                (let* ((trace (when (cl-llm-provider-api:output-schema-valid-p
                                     candidate *continuation-submission-schema*)
                                (continuation--experience row)))
                       (next  (when trace
                                (make-continuation
                                 :intent       (getf checkpoint :intent)
                                 :notes        (getf checkpoint :notes)
                                 :next         (getf checkpoint :next)
                                 :references   references
                                 :unsummarized (getf checkpoint :unsummarized)
                                 :experiences  (append accepted (list trace)))))
                       (problem
                         (cond
                           ((null trace)
                            "the experience does not match the schema")
                           ((not (continuation-experience-p trace))
                            "the experience has an empty goal or invalid narrative fields or references")
                           ((member trace accepted :test #'equal)
                            "the experience is a duplicate")
                           (t
                            (continuation-problem next)))))
                  (if problem
                      (push (list :index index :problem (bounded-string problem :limit 512)) omissions)
                      (setf accepted   (append accepted (list trace))
                            checkpoint next))))))
    (values checkpoint (nreverse omissions))))

(-> continuation--experience (hash-table) list)
(defun continuation--experience (object)
  "Return OBJECT as a portable trace, truncating narrative fields and reference handles."
  (append (loop for field in *continuation-experience-fields*
                for text = (json-get object (string-downcase field))
                append (list field (subseq text 0 (min (length text)
                                                      *continuation-experience-field-maximum-characters*))))
          (let ((references (json-get object "refs")))
            (list :refs (coerce (subseq references 0 (min (length references)
                                                        *continuation-experience-maximum-references*))
                                'list)))))
