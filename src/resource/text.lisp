(in-package #:autolith)

;;;; -- Revision-Gated Text Resources --

(defparameter *workspace-file-resource-default-line-count* 400
  "The default text-resource line window.")

(defparameter *workspace-file-resource-maximum-line-count* 1000
  "The largest text-resource line window.")

(defparameter *workspace-file-resource-maximum-result-characters* 7600
  "The maximum characters in a numbered text window.")

(defparameter *workspace-file-resource-anchor-maximum-offset* 3
  "The largest line-number offset corrected by a hash anchor.")

(defclass text-resource (resource)
  ()
  (:documentation "A resource read and edited through observed logical lines."))

(defclass text-resource-observation (resource-observation)
  ((stored-lines
    :initarg :lines :initform nil
    :reader        text-resource-observation-stored-lines
    :type          (option vector)
    :documentation "Optional pre-split logical lines.")
   (line-ending
    :initarg :line-ending :reader text-resource-observation-line-ending
    :type          string
    :documentation "The line ending used when reconstructing edited content.")
   (final-newline-p
    :initarg :final-newline-p :reader text-resource-observation-final-newline-p
    :type          boolean
    :documentation "Whether the exact snapshot ends in a line ending."))
  (:documentation "An exact text snapshot independent of its storage backend."))

(defclass text-resource-observation-state (resource-observation-state)
  ((uri
    :reader        text-resource-observation-state-uri
    :type          non-empty-string
    :documentation "The canonical URI of the observed resource.")
   (revision
    :reader        text-resource-observation-state-revision
    :type          non-empty-string
    :documentation "The digest of the observed text.")
   (visible-ranges
    :initarg       :visible-ranges
    :accessor      text-resource-observation-state-visible-ranges
    :type          structlisp:integer-interval-set
    :documentation "Half-open one-based ranges fully shown in this conversation."))
  (:documentation "The URI, the digest and the shown lines of an observed text revision."))

(defgeneric text-resource-read-start (resource &key start-line line-count total-lines)
  (:documentation "Resolve a requested start line using RESOURCE's past-EOF policy."))

(defgeneric text-resource-edit-state (resource conversation revision)
  (:documentation "Find the exact URI-bound observed revision for an edit."))

(defgeneric text-resource-current-observation (resource context)
  (:documentation "Observe RESOURCE under CONTEXT without a request for permission."))

(defgeneric text-resource-check-edit-base (resource context state)
  (:documentation "Authorize an edit of the revision in STATE and return the current observation of RESOURCE.
Signal RESOURCE-REVISION-STALE if RESOURCE has another revision."))

(defgeneric text-resource-create (resource context operations)
  (:documentation "Create an absent RESOURCE and return its observation, normalized edits and visible ranges."))

(defgeneric text-resource-commit (resource context &key base content)
  (:documentation "Commit CONTENT only while RESOURCE still matches BASE; return its observation."))

(defgeneric text-resource-observation-annotations (observation)
  (:documentation "Return backend-specific metadata lines for an observation header."))

(defgeneric text-resource-source-pathname (observation)
  (:documentation "Return the optional source pathname used for delimiter annotations."))

(defgeneric text-resource-edit-notice (resource)
  (:documentation "Return backend-specific prose following a successful edit summary."))

(defgeneric text-resource-read-tool-result (observation content &key details)
  (:documentation "Wrap the bounded read content and details with the backend's read outcome."))

(defmethod initialize-instance :after ((state text-resource-observation-state) &key observation)
  "Copy the URI and the digest of OBSERVATION and normalize the inclusive renderer ranges."
  (setf (slot-value state 'uri)      (resource-observation-uri observation)
        (slot-value state 'revision) (resource-observation-revision observation))
  (let ((ranges (text-resource-observation-state-visible-ranges state)))
    (unless (typep ranges 'structlisp:integer-interval-set)
      (setf (text-resource-observation-state-visible-ranges state)
            (structlisp:make-integer-interval-set
             :intervals (mapcar (lambda (range) (cons (first range) (1+ (second range)))) ranges))))))

(defmethod resource-observation-state-family-and-key ((observation text-resource-observation))
  "Identify one exact text revision without depending on backend metadata."
  (values 'text-resource-observation-state
          (list (resource-observation-uri observation)
                (resource-observation-revision observation))))

(defmethod resource-observation-state-merge
    ((state text-resource-observation-state) (observation text-resource-observation) &rest initargs)
  "Accumulate only fully rendered line ranges."
  (declare (ignore observation))
  (dolist (range (getf initargs :visible-ranges))
    (structlisp:integer-interval-set-add
     (text-resource-observation-state-visible-ranges state) (first range) (1+ (second range))))
  state)

(defmethod text-resource-read-start ((resource text-resource) &key start-line line-count total-lines)
  "Refuse past-EOF windows unless the backend explicitly permits a fallback."
  (declare (ignore resource line-count))
  (when (and (plusp total-lines) (> start-line total-lines))
    (error 'tool-error :message (format nil "Start line ~D is beyond the resource's ~D lines. Request a valid window."
                                        start-line total-lines)))
  start-line)

(defmethod text-resource-current-observation ((resource text-resource) context)
  "Observe RESOURCE with the ordinary method."
  (resource-observe resource context))

(defmethod text-resource-edit-state ((resource text-resource) conversation revision)
  "Require a conversation-local observation of this exact URI."
  (text-resource/find-state conversation (resource-uri resource) revision))

(defmethod text-resource-source-pathname ((observation text-resource-observation))
  "Omit source annotations when the backend has no pathname."
  (declare (ignore observation))
  nil)

(defmethod text-resource-edit-notice ((resource text-resource))
  "Use no backend-specific edit notice by default."
  (declare (ignore resource))
  "")

(defmethod text-resource-read-tool-result ((observation text-resource-observation) content &key details)
  "Return a plain text result for backends without a source preview."
  (declare (ignore observation details))
  (tool-success content :limit (length content)))

(-> text-resource-observation-lines (text-resource-observation) vector)
(defun text-resource-observation-lines (observation)
  "Return supplied logical lines or split the exact snapshot lazily."
  (or (text-resource-observation-stored-lines observation)
      (text/split-lines (resource-observation-content observation))))

(-> text-resource/find-state
    (conversation non-empty-string non-empty-string &key (:overrides (option hash-table)))
    text-resource-observation-state)
(defun text-resource/find-state (conversation uri revision &key overrides)
  "Find a revision of URI, optionally using one guarded proposal's baselines."
  (let ((state (or (and overrides (gethash (list conversation uri revision) overrides))
                   (resource-observation-state-find (conversation-resource-observations conversation) revision
                                                    'text-resource-observation-state))))
    (unless (and state (string= uri (text-resource-observation-state-uri state)))
      (error 'resource-revision-stale :uri uri :expected-revision revision :actual-revision nil))
    state))

(-> text-resource/check-revision
    (text-resource text-resource-observation-state text-resource-observation) text-resource-observation)
(defun text-resource/check-revision (resource state observation)
  "Return OBSERVATION if it has the revision of STATE.
Otherwise signal RESOURCE-REVISION-STALE for RESOURCE."
  (let ((expected (text-resource-observation-state-revision state))
        (actual   (resource-observation-revision observation)))
    (unless (string= expected actual)
      (error 'resource-revision-stale
             :uri (resource-uri resource) :expected-revision expected :actual-revision actual))
    observation))

(-> text-resource/read-result
    (text-resource-observation-state text-resource-observation
     &key (:body string) (:total-lines (integer 0)) (:next (option (integer 1)))) string)
(defun text-resource/read-result (state observation &key body total-lines next)
  "Render the revision, visible ranges and BODY. Give the first omitted line in NEXT."
  (let* ((ranges   (text-resource-observation-state-visible-ranges state))
         (elisions (text-resource/elisions total-lines ranges (not (null next))))
         (header   (format nil "URI: ~A~%Revision: ~A~%~A~@[Next start-line: ~D~%~]"
                           (resource-observation-uri observation) (resource-observation-state-alias state)
                           (text-resource-observation-annotations observation) next))
         (summary  (format nil "Visible lines: ~A of ~D~%Elided: ~A~%"
                           (text-resource/format-ranges ranges) total-lines
                           (if elisions (format nil "~{~A~^; ~}" elisions) "none"))))
    ;; Sparse ranges can take more space than the lines. Keep complete source rows ahead of a long summary.
    (when (> (+ (length header) (length summary) (length body) (length "Content:") 1) 8000)
      (setf summary (format nil "Total lines: ~D~%" total-lines)))
    (format nil "~A~AContent:~%~A" header summary body)))

(-> text-resource/read-details (text-resource-observation vector &key (:ranges list) (:next (option integer))) list)
(defun text-resource/read-details (observation lines &key ranges next)
  "Return the source rows and gaps for this read, independent of earlier reads."
  (when ranges
    (let ((visible (structlisp:make-integer-interval-set
                    :intervals (loop for (start end) in ranges collect (cons start (1+ end))))))
      (list :resource-read
            (list :uri      (resource-observation-uri observation)
                  :lines    (loop for (start end) in ranges
                                  append (loop for number from start to end
                                               for text = (aref lines (1- number))
                                               collect (list number (cl-hashline:line-anchor text) text)))
                  :elisions (text-resource/elisions (length lines) visible (not (null next))))))))

(-> text-resource/window-result
    (tool-context text-resource-observation vector
     &key (:start-line (integer 1)) (:line-count (integer 1)) (:carried list) (:reading-p boolean)
          (:selection (option bit-vector)) (:max-chars (option (integer 1))))
    (values string list &optional))
(defun text-resource/window-result (context observation lines &key start-line line-count carried reading-p selection max-chars)
  "Render the selected window and return its source metadata for reads.
A read that starts with an overlong line fails before retaining its snapshot."
  (multiple-value-bind (body ranges next)
      (text/numbered-line-window
       lines :start-line start-line :line-count line-count :selection selection
       :maximum-characters
       (or max-chars
           (max 1 (- *workspace-file-resource-maximum-result-characters*
                     (length (resource-observation-uri observation))
                     (length (text-resource-observation-annotations observation)))))
       :line-anchor-function #'cl-hashline:line-anchor)
    (when (and reading-p next (null ranges))
      (error 'tool-error
             :message (format nil "Line ~D exceeds the resource.read result limit and was not observed. Increase max-chars or use search.content."
                              next)))
    (let ((state (resource-observation-state-ensure
                  (tool-context-conversation context) observation :visible-ranges (append carried ranges))))
      (values (text-resource/read-result state observation :body body :total-lines (length lines) :next next)
              (when reading-p
                (text-resource/read-details observation lines :ranges ranges :next next))))))

(defmethod resource-apply-operations
    ((resource text-resource) (context tool-context) &key base-revision operations)
  "Edit one exact observation; return its successor, normalized edits and unchanged visible ranges."
  (let ((conversation (tool-context-conversation context)))
    (with-recursive-lock-held ((conversation-resource-observation-lock conversation))
      (let* ((state (text-resource-edit-state resource conversation base-revision))
             (base  (text-resource-check-edit-base resource context state)))
        (multiple-value-bind (content normalized)
            (text-resource/edit-text
             (resource-observation-content base)
             (if (listp operations) (mapcar #'text-resource/json-operation operations) operations)
             (text-resource-observation-state-visible-ranges state))
          (values (text-resource-commit resource context :base base :content content) normalized
                  (text-resource/carried-visible-ranges
                   (text-resource-observation-state-visible-ranges state)
                   (resource-observation-content base) content)))))))

(-> text-resource/selection (vector json-object) (option bit-vector))
(defun text-resource/selection (lines arguments)
  "Return the union of the selected lines and literal matches with context, or NIL for a window."
  (let ((selectors (tool-argument arguments "select"))
        (radius    (tool-argument arguments "context")))
    (when (or selectors radius)
      (unless (and (vectorp selectors) (not (stringp selectors)) (plusp (length selectors))
                   (typep radius '(option (integer 0))))
        (error 'tool-argument-error :message "Pass a nonempty select array and an optional nonnegative context."))
      (let* ((count    (length lines))
             (selected (make-array count :element-type 'bit :initial-element 0))
             (patterns nil)
             (context  (or radius 0)))
        (loop for item across selectors
              do (cond
                   ((non-empty-string-p item)
                    (push item patterns))
                   ((typep item '(integer 1))
                    (when (<= item count)
                      (setf (bit selected (1- item)) 1)))
                   ((and (vectorp item) (= (length item) 2)
                         (every (lambda (n) (typep n '(integer 1))) item)
                         (<= (aref item 0) (aref item 1)))
                    (fill selected 1 :start (min count (1- (aref item 0))) :end (min count (aref item 1))))
                   (t
                    (error 'tool-argument-error :message "Select positive line numbers, inclusive [first,last] ranges or nonempty strings."))))
        (when patterns
          (loop with covered = 0
                for line across lines
                for index from 0
                when (some (lambda (pattern) (search pattern line)) patterns)
                  do (let ((end (min count (+ index context 1))))
                       (fill selected 1 :start (max covered (- index context)) :end end)
                       (setf covered end))))
        selected))))

(-> resource-read-line-count
    (json-object (integer 1) &key (:default (integer 1)) (:maximum (integer 1)))
    (values (integer 1) (option (integer 1))))
(defun resource-read-line-count (arguments start &key default maximum)
  "Return the row limit and the optional inclusive source line bound for a read from START."
  (let* ((end   (tool-integer-argument arguments "end-line"))
         (count (tool-integer-argument arguments "line-count" :minimum 1 :maximum maximum)))
    (when (and end (< end start))
      (error 'tool-argument-error :message "The end line must be at or after the start line."))
    (values (if end
                (min (or count maximum) (1+ (- end start)))
                (or count default))
            end)))

(defmethod resource-tool-read
    ((resource text-resource) (tool resource-read-tool) (context tool-context) (arguments hash-table))
  "Read one bounded text window and establish its fully visible edit ranges."
  (declare (ignore tool))
  (let ((start-line (tool-integer-argument arguments "start-line" :fallback 1 :minimum 1)))
    (multiple-value-bind (line-count end-line)
        (resource-read-line-count arguments start-line :default *workspace-file-resource-default-line-count*
                                                       :maximum *workspace-file-resource-maximum-line-count*)
      (let* ((observation (resource-observe resource context))
             (lines       (text-resource-observation-lines observation))
             (max-chars   (tool-integer-argument arguments "max-chars" :minimum 1))
             (selection   (text-resource/selection lines arguments))
             (start       (if selection
                              start-line
                              (text-resource-read-start resource :start-line  start-line
                                                                 :line-count  line-count
                                                                 :total-lines (length lines)))))
        (when (and selection end-line (< end-line (length selection)))
          (fill selection 0 :start end-line))
        (multiple-value-bind (content details)
            (text-resource/window-result context observation lines
                                          :start-line start :line-count line-count :max-chars max-chars
                                          :selection selection :reading-p t)
          (text-resource-read-tool-result observation content :details details))))))

(defmethod resource-tool-edit
    ((resource text-resource) (tool resource-edit-tool) (context tool-context) (arguments hash-table))
  "Apply original-line edits and render their successor observation."
  (declare (ignore tool))
  (let* ((uri             (tool-argument arguments "uri" :required t))
         (create-new      (let ((value (gethash "create-new" arguments)))
                           (or (eq value t) (json-true-p value))))
         (base-revision   (tool-argument arguments "base-revision" :required (not create-new)))
         (operation-array (tool-argument arguments "operations" :required t)))
    (unless (or create-new (non-empty-string-p base-revision))
      (error 'tool-argument-error :message "Resource edit base-revision must be a non-empty string."))
    (unless (and (vectorp operation-array) (not (stringp operation-array)) (plusp (length operation-array)))
      (error 'tool-argument-error :message "Resource edit operations must be a non-empty JSON array."))
    (when create-new
      (unless (and (= (length operation-array) 1)
                   (json-object-p (aref operation-array 0))
                   (equal (gethash "op" (aref operation-array 0)) "replace-empty"))
        (error 'tool-argument-error :message "Send one replace-empty operation with create-new.")))
    (handler-case
        (multiple-value-bind (observation normalized carried)
            (if create-new
                (text-resource-create resource context (coerce operation-array 'list))
                (resource-apply-operations resource context :base-revision base-revision :operations (coerce operation-array 'list)))
          (let ((lines (text-resource-observation-lines observation)))
            (multiple-value-bind (start-line line-count)
                (text-resource/operation-window normalized (length lines))
              (let* ((summary (format nil "Applied ~{~A~^; ~}."
                                      (mapcar (lambda (operation) (getf operation :summary)) normalized)))
                     (result  (format nil "~A~A~%~A"
                                      summary (text-resource-edit-notice resource)
                                      (text-resource/window-result context observation lines
                                                                    :start-line start-line
                                                                    :line-count line-count
                                                                    :carried    carried)))
                     (path    (text-resource-source-pathname observation))
                     (warning (and path (lisp-source-edit-result-content
                                         "" path (resource-observation-content observation)))))
                (tool-success (if warning (concatenate 'string result warning) result)
                              :details (list :resource-edit
                                             (list :summary             (resource-tool/detail-text summary)
                                                   :delimiter-warning-p (and warning (plusp (length warning))))))))))
      (resource-revision-stale ()
        (if create-new
            (tool-failure (format nil "Cannot create ~A because the path changed or already exists." uri)
                          :code ':already-exists)
            (tool-failure
             (format nil "Resource revision ~A is stale, expired, or was not observed in this conversation. Reread ~A with resource.read and retry against the returned revision."
                     base-revision uri)
             :details (resource-tool/stale-edit-details base-revision)))))))

(defmethod resource-edited-lines ((resource text-resource) (context tool-context) (arguments hash-table))
  "Resolve the operations against the observed revision and return the lines and optional diff."
  (let ((conversation (tool-context-conversation context))
        (revision     (tool-argument arguments "base-revision"))
        (operations   (tool-argument arguments "operations")))
    (when revision
      (multiple-value-bind (observation after edits)
          (with-recursive-lock-held ((conversation-resource-observation-lock conversation))
            (let* ((state (text-resource-edit-state resource conversation revision))
                   (base  (text-resource/check-revision
                           resource state (text-resource-current-observation resource context))))
              (multiple-value-bind (content normalized)
                  (text-resource/edit-text (resource-observation-content base)
                                           (map 'list #'text-resource/json-operation operations)
                                           (text-resource-observation-state-visible-ranges state))
                (values base content normalized))))
        (let ((path (text-resource-source-pathname observation)))
          (values (text-resource/replaced-lines (text-resource-observation-lines observation) edits)
                  (when path
                    (edit-diff-render (config :edit-diff-tool (tool-context-configuration context))
                                      :path path :before (resource-observation-content observation)
                                      :after after))))))))

(-> text-resource/replaced-lines (vector list) list)
(defun text-resource/replaced-lines (lines edits)
  "Return the replaced LINES and the resolved coordinates of EDITS in input order."
  (loop for edit in (sort (copy-list edits) #'< :key (lambda (edit) (getf edit :input-index)))
        for start = (getf edit :start)
        collect (list :start       start
                      :lines       (when (member (getf edit :kind) '(:replace :delete))
                                     (coerce (subseq lines (1- start) (getf edit :end)) 'list))
                      :added-start (getf edit :added-start))))


;;;; -- Line Operation Mechanics --

(-> text-resource/format-ranges (structlisp:integer-interval-set) string)
(defun text-resource/format-ranges (ranges)
  "Return inclusive visible ranges in concise form."
  (if (structlisp:integer-interval-set-empty-p ranges)
      "none"
      (format nil "~{~A~^, ~}"
              (loop for range across (structlisp:integer-interval-set->vector ranges)
                    for start = (structlisp:integer-interval-start range)
                    for end = (1- (structlisp:integer-interval-end range))
                    collect (if (= start end) (format nil "~D" start) (format nil "~D-~D" start end))))))

(-> text-resource/elisions ((integer 0) structlisp:integer-interval-set boolean) list)
(defun text-resource/elisions (total-lines ranges truncated-p)
  "Return gaps outside the accumulated visible ranges."
  (let* ((complete (structlisp:make-integer-interval-set :intervals (list (cons 1 (1+ total-lines)))))
         (gaps     (structlisp:integer-interval-set-difference complete ranges))
         (elisions (loop for gap across (structlisp:integer-interval-set->vector gaps)
                         for start = (structlisp:integer-interval-start gap)
                         for end = (1- (structlisp:integer-interval-end gap))
                         collect (format nil "~D-~D ~A" start end
                                         (cond
                                           ((= end total-lines)
                                            "after")
                                           ((= start 1)
                                            "before")
                                           (t
                                            "between visible ranges"))))))
    (when truncated-p
      (setf elisions (append elisions (list "current result truncated"))))
    elisions))

(-> text-resource/operation-window (list (integer 0)) (values (integer 1) (integer 1)))
(defun text-resource/operation-window (operations total-lines)
  "Return a bounded nearby window covering the edited lines."
  (let* ((first-line (reduce #'min operations :key (lambda (operation) (getf operation :start))))
         (last-line  (reduce #'max operations :key (lambda (operation) (getf operation :end))))
         (start      (max 1 (- first-line 2)))
         (count      (clamp (+ (- last-line start) 6) 1 120)))
    (values (if (zerop total-lines) 1 (min start total-lines)) count)))

(-> text-resource-edit-schema () (values list list &optional))
(defun text-resource-edit-schema ()
  "Return the operation names and properties for edits to original lines."
  (values '("replace-lines" "delete-lines" "insert-before" "insert-after" "replace-empty")
          (load-time-value
           (let ((line   (json-object "type" "integer" "minimum" 1))
                 (anchor (json-object "type" "string" "pattern" "^[0-9A-Fa-f]{4}$")))
             (list "start-line" line "end-line" line "line" line
                   "start-anchor" anchor "end-anchor" anchor "anchor" anchor
                   "content" (json-object "type" "string")))
           t)))

(-> text-resource/json-operation (t) list)
(defun text-resource/json-operation (operation)
  "Translate JSON operation fields into cl-hashline keyword data."
  (unless (json-object-p operation)
    (error 'tool-argument-error :message "Resource edit operations must be JSON objects."))
  (unless (non-empty-string-p (gethash "op" operation))
    (error 'tool-argument-error :message "Set the \"op\" field of each edit to the operation name."))
  (let ((fields '(("op" . :op) ("line" . :line)
                  ("start-line" . :start-line) ("end-line" . :end-line)
                  ("anchor" . :anchor) ("start-anchor" . :start-anchor)
                  ("end-anchor" . :end-anchor) ("content" . :content)))
        (result nil))
    (maphash
     (lambda (key value)
       (let ((field (assoc key fields :test #'equal)))
         (unless field
           (error 'tool-argument-error
                  :message (format nil "Unsupported field ~S in ~S." key (gethash "op" operation))))
         (when (eq (rest field) ':op)
           ;; Another resource's operation stays as written, for the refusal to quote.
           (setf value
                 (or (find (resource-edit-kind value)
                           '(:replace-lines :delete-lines :insert-before :insert-after
                             :replace-empty))
                     value)))
         (setf result (list* (rest field) value result))))
     operation)
    result))

(-> text-resource/edit-text (string t structlisp:integer-interval-set) (values string list &optional))
(defun text-resource/edit-text (content operations visible-ranges)
  "Return the edited content and normalized operations, translating hashline refusals."
  (handler-case
      (cl-hashline:edit-text content operations
                            :visible-lines         visible-ranges
                            :split-lines           #'text/split-lines
                            :anchor-maximum-offset *workspace-file-resource-anchor-maximum-offset*
                            :include-coordinates-p t)
    (cl-hashline:invalid-operation (condition)
      (error 'tool-argument-error :message (princ-to-string condition)))
    (cl-hashline:hashline-error (condition)
      (error 'tool-error :message (princ-to-string condition)))))

(-> text-resource/carried-visible-ranges (structlisp:integer-interval-set string string) list)
(defun text-resource/carried-visible-ranges (ranges old-content new-content)
  "Carry visible unchanged prefix and suffix lines into the edited revision."
  (let* ((old       (coerce (text/split-lines old-content) 'vector))
         (new       (coerce (text/split-lines new-content) 'vector))
         (limit     (min (length old) (length new)))
         (prefix    (or (mismatch old new :test #'string= :end1 limit :end2 limit) limit))
         (suffix    (loop for count from 0 below (- limit prefix)
                          while (string= (aref old (- (length old) count 1)) (aref new (- (length new) count 1)))
                          finally (return count)))
         (kept-from (1+ (- (length old) suffix)))
         (shift     (- (length new) (length old)))
         (carried   nil))
    (loop for range across (structlisp:integer-interval-set->vector ranges)
          for start = (structlisp:integer-interval-start range)
          for end = (1- (structlisp:integer-interval-end range))
          do (when (<= start prefix)
               (push (list start (min end prefix)) carried))
             (when (>= end kept-from)
               (push (list (+ (max start kept-from) shift) (+ end shift)) carried)))
    (nreverse carried)))
