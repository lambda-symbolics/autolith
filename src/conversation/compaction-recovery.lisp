(in-package #:autolith)

(defparameter *compaction-provider* nil
  "The provider whose compaction request is being checked or sent, or NIL.")

;;;; -- Detached Emergency Compaction --

(defstruct (compaction-recovery (:constructor make-compaction-recovery (&optional audit-function)))
  "One compaction operation's bounded recovery state, shared by all request paths."
  (audit-function nil :type (option function))
  (tier 0 :type (integer 0 3))
  (refused-p nil :type boolean)
  (captured-p nil :type boolean)
  (protected (make-hash-table :test #'eq) :type hash-table)
  (notes nil :type list)
  (replacements (clinker-transcript:make-projection-lineage)))

(defgeneric provider-compaction-recovery-window (provider)
  (:documentation
   "Return the context window the registry lists for PROVIDER's selected model, or NIL.

A compaction request is checked against it when it is larger than the
configured window. Read existing metadata only, without discovery or preparation."))

(defmethod provider-compaction-recovery-window ((provider model-provider))
  "Read only the selected model/provider's existing registry entry."
  (let ((configuration (provider-configuration provider)))
    (provider-model-context-window-for (config :model configuration)
                                       :provider (config :model-provider configuration))))

(-> compaction-recovery-note (compaction-recovery keyword &rest t) null)
(defun compaction-recovery-note (state tier &rest details)
  "Retain chronological, portable recovery audit details."
  (push (list* :tier tier details) (compaction-recovery-notes state))
  (when (compaction-recovery-audit-function state)
    (funcall (compaction-recovery-audit-function state)
             (list :stage tier :details (copy-tree details))))
  nil)

(-> compaction-recovery-audit (compaction-recovery keyword) (option list))
(defun compaction-recovery-audit (state outcome)
  "Return a detached durable audit, or NIL when no recovery was necessary."
  (when (compaction-recovery-refused-p state)
    (list :outcome outcome :stages (reverse (copy-tree (compaction-recovery-notes state))))))

(-> compaction-recovery-copy (t) t)
(defun compaction-recovery-copy (value)
  "Deep-copy JSON values through the transcript library."
  (clinker-transcript:transform-json value))

(-> compaction-recovery-view (compaction-recovery conversation) conversation)
(defun compaction-recovery-view (state source)
  "Detach SOURCE while carrying previous removals and replacements across paths."
  (let ((protected (compaction-recovery-protected state)))
    (unless (compaction-recovery-captured-p state)
      (setf (compaction-recovery-captured-p state) t)
      (dolist (item (nthcdr (compaction-recovery-last-user (conversation-input-items source))
                           (conversation-input-items source)))
        (setf (gethash item protected) t)))
    (multiple-value-bind (projection remap)
        (clinker-transcript:projection-transform
         (conversation-projection source)
         :lineage           (compaction-recovery-replacements state)
         :repaired-output-p #'conversation-compaction--repaired-output-p)
      (maphash (lambda (item copy)
                 (when (gethash item protected)
                   (setf (gethash copy protected) t)))
               remap)
      (conversation-compaction-summary-view source projection))))

(-> compaction-recovery-replace (compaction-recovery json-object t) null)
(defun compaction-recovery-replace (state item replacement)
  "Carry ITEM's replacement through the library's canonical origin index."
  (clinker-transcript:projection-lineage-replace
   (compaction-recovery-replacements state) item
   (if (eq replacement :removed) :drop :replace) :replacement replacement)
  nil)

(-> compaction-recovery-last-user (list) (integer 0))
(defun compaction-recovery-last-user (items)
  "Return the latest user boundary, or zero when no such boundary exists."
  (or (position-if (lambda (item) (eq (item-role item) ':user)) items :from-end t) 0))

(-> compaction-recovery-linked-p (json-object) boolean)
(defun compaction-recovery-linked-p (item)
  "Conservatively recognize protocol-correlated calls, outputs and opaque anchors."
  (not (null (or (native-compaction-item-p item)
                 (json-get item "call_id")
                 (member (json-get item "type") '("function_call" "function_call_output")
                         :test #'equal)))))

(-> compaction-recovery-strip-encrypted (compaction-recovery conversation) conversation)
(defun compaction-recovery-strip-encrypted (state view)
  "Remove old opaque reasoning outside the protected suffix and record changes in STATE.

Supported formats are standalone Responses encrypted reasoning with no linked
neighbors, and signed thinking or redacted thinking blocks in assistant
messages not adjacent to native compaction anchors. Return a view of VIEW
sharing unchanged items and preserving projection metadata for copied
messages."
  (let* ((items   (conversation-input-items view))
         (removed 0)
         (unknown 0)
         (remap   (make-hash-table :test #'eq))
         (result  nil))
    (loop for tail on items
          for previous = nil then item
          for item = (first tail)
          for next = (second tail)
          do (cond
               ((gethash item (compaction-recovery-protected state))
                (setf (gethash item remap) item)
                (push item result))
               ((and (encrypted-reasoning-item-p item)
                     (not (compaction-recovery-linked-p item))
                     (not (and previous (compaction-recovery-linked-p previous)))
                     (not (and next (compaction-recovery-linked-p next))))
                (incf removed)
                (compaction-recovery-replace state item ':removed))
               ((and (not (and previous (native-compaction-item-p previous)))
                     (not (and next (native-compaction-item-p next))))
                (multiple-value-bind (replacement count changed-p unknown-count)
                    (compaction-recovery--strip-assistant-parts
                     item #'compaction-recovery--encrypted-part-p)
                  (incf unknown unknown-count)
                  (cond
                    ((not changed-p)
                     (setf (gethash item remap) item)
                     (push item result))
                    ((eq replacement ':removed)
                     (incf removed count)
                     (compaction-recovery-replace state item ':removed))
                    (t
                     (incf removed count)
                     (setf (gethash item remap) replacement)
                     (compaction-recovery-replace state item replacement)
                     (push replacement result)))))
               (t
                (setf (gethash item remap) item)
                (push item result))))
    (let ((projection (clinker-transcript:make-projection :items (nreverse result))))
      (clinker-transcript:projection-copy-metadata
       (conversation-projection view) projection
       :remap          remap
       :value-function #'compaction-recovery-copy)
      (apply #'compaction-recovery-note state ':encrypted
             :removed-items removed
             (when (plusp unknown)
               (list ':unknown-parts unknown)))
      (conversation-compaction-summary-view view projection))))

(-> compaction-recovery-protected-start (compaction-recovery conversation) (integer 0))
(defun compaction-recovery-protected-start (state view)
  "Protect about 40K newest tokens, the latest user, and entire correlated groups."
  (let* ((items      (conversation-input-items view))
         (start      (length items))
         (characters 0))
    (loop for item in (reverse items)
          for index downfrom (1- (length items))
          while (< characters (* 40960 4))
          do (incf characters (length (json-encode item)))
             (setf start index))
    (when-let ((protected (position-if (lambda (item) (gethash item (compaction-recovery-protected state))) items))) (setf start (min start protected)))
    (let ((plan (clinker-transcript:make-compaction-plan
                 (conversation-projection view)
                 :cutoff            start
                 :repaired-output-p #'conversation-compaction--repaired-output-p)))
      (min start (clinker-transcript:compaction-plan-retained-start plan)))))

(-> compaction-recovery-output-notice (json-object) (option string))
(defun compaction-recovery-output-notice (item)
  "Return an elision notice only when it reduces the encoded output of ITEM."
  (let* ((output (json-get item "output"))
         (notice (and (stringp output)
                      (format nil "[Emergency compaction Tier2: old tool output elided; original ~D characters.]"
                              (length output)))))
    (when (and notice
               (let ((notice-size (length (json-encode notice))))
                 (or (> (length output) notice-size)
                     (< notice-size (length (json-encode output))))))
      notice)))

(-> compaction-recovery-stub-candidates (compaction-recovery conversation) list)
(defun compaction-recovery-stub-candidates (state view)
  "Return eligible old tool outputs newest-first, outside all protected groups."
  (let* ((items      (conversation-input-items view))
         (end        (compaction-recovery-protected-start state view))
         (candidates nil))
    (loop for tail on items
          for previous = nil then item
          for item = (first tail)
          for next = (second tail)
          repeat end
          when (and (json-string= (json-get item "type") "function_call_output")
                    (stringp (json-get item "output"))
                    (compaction-recovery-output-notice item)
                    (not (equal (json-get item "output") *conversation-interrupted-tool-output*))
                    (not (and previous (native-compaction-item-p previous)))
                    (not (and next (native-compaction-item-p next))))
            do (push item candidates))
    candidates))

(-> compaction-recovery-stub (compaction-recovery conversation json-object) conversation)
(defun compaction-recovery-stub (state view item)
  "Replace one old output without changing its identifier, batch or position."
  (let ((notice (compaction-recovery-output-notice item)))
    (unless notice
      (return-from compaction-recovery-stub view))
    (let* ((copy       (compaction-recovery-copy item))
           (size       (length (json-get item "output")))
           (items      (conversation-input-items view))
           (remap      (make-hash-table :test #'eq))
           (projection (clinker-transcript:make-projection
                        :items (substitute copy item items :test #'eq))))
      (setf (gethash "output" copy) notice)
      (dolist (original items)
        (setf (gethash original remap) (if (eq original item) copy original)))
      (clinker-transcript:projection-copy-metadata
       (conversation-projection view) projection
       :remap remap :value-function #'compaction-recovery-copy)
      (compaction-recovery-replace state item copy)
      (compaction-recovery-note state :tool-output   :call-id (json-get item "call_id")
                                :original-characters size)
      (conversation-compaction-summary-view view projection))))

(-> compaction-recovery-text-item (t) (values t (integer 0)))
(defun compaction-recovery-text-item (value)
  "Copy canonical VALUE for a text-only transcript, replacing media parts with bounded notices.

Return the copy and omitted image count. Ordinary strings and MIME metadata are
retained."
  (let ((images 0))
    (values
     (clinker-transcript:transform-json
      value :node-function
      (lambda (item)
        (if (and (hash-table-p item)
                 (equal (json-get item "type") "input_image"))
            (progn
              (incf images)
              (values :replace
                      (clinker-transcript:input-text-item
                       "[Emergency compaction: image omitted; visual content unavailable in this text transcript.]")))
            (values :retain nil))))
     images)))

(-> compaction-recovery-text-view (compaction-recovery conversation) conversation)
(defun compaction-recovery-text-view (state view)
  "Render whole exchanges as plain text, without clipping the newest exchange."
  (let ((groups  nil)
        (current nil)
        (anchors 0)
        (images  0)
        (unknown 0))
    (dolist (item (conversation-input-items view))
      (when (and current (eq (item-role item) ':user))
        (push (nreverse current) groups)
        (setf current nil))
      (if (or (native-compaction-item-p item)
              (json-string= (json-get item "type") "reasoning"))
          (incf anchors)
          (multiple-value-bind (stripped removed-parts changed-p unknown-count)
              (compaction-recovery--strip-assistant-parts
               item #'compaction-recovery--reasoning-part-p)
            (declare (ignore changed-p))
            (incf anchors removed-parts)
            (incf unknown unknown-count)
            (unless (eq stripped ':removed)
              (multiple-value-bind (text-item omitted) (compaction-recovery-text-item stripped)
                (incf images omitted)
                (push text-item current))))))
    (when current (push (nreverse current) groups))
    (apply #'compaction-recovery-note state ':plain-text
           :opaque-items-removed anchors
           :images-omitted       images
           :image-policy         ':unavailable
           :notice               "Native opaque anchors and reasoning are absent from the plain transcript."
           (when (plusp unknown)
             (list ':unknown-parts unknown)))
    (conversation-compaction-summary-view
     view (loop for group in (nreverse groups)
                collect (clinker-transcript:user-message-item
                         (json-encode (coerce group 'vector)))))))

(-> compaction-recovery-drop-exchange (conversation) (option conversation))
(defun compaction-recovery-drop-exchange (view)
  "Drop the oldest whole exchange; never discard the newest exchange."
  (let* ((items (conversation-input-items view))
         (next  (position-if (lambda (item) (eq (item-role item) ':user))
                            items :start (min 1 (length items)))))
    (when next
      (conversation-compaction-summary-view view (nthcdr next items)))))

(-> compaction-recovery-call
    (compaction-recovery model-provider conversation
     &key (:dispatch function) (:preflight function))
    (values t conversation))
(defun compaction-recovery-call (state provider source &key dispatch preflight)
  "Recover only a local compaction admission refusal, sharing all tier state.

DISPATCH and PREFLIGHT receive the exact detached candidate. Both run against
the window PROVIDER's model takes when that is larger than the configured one,
so a compaction loses history only when the model itself cannot read it.
Unrelated errors abort immediately. Exhaustion preserves the original
conversation and signals the final refusal."
  (let ((view                  (compaction-recovery-view state source))
        (failure               nil)
        (*compaction-provider* provider))
    (labels ((attempt ()
               "Dispatch through the caller's ordinary mission accounting wrapper."
               (handler-case (values (funcall dispatch view) t)
                 (provider-context-budget-error (condition)
                   (setf failure condition)
                   (values nil nil))
                 (error (condition)
                   (when (compaction-recovery-refused-p state)
                     (compaction-recovery-note state :aborted :condition-type (type-of condition)))
                   (error condition))))

             (fits-p ()
               "Recheck admission without dispatching."
               (handler-case (progn (funcall preflight view) t)
                 (provider-context-budget-error (condition)
                   (setf failure condition)
                   nil)))

             (try-fitting-candidate ()
               "Dispatch the candidate when it passes admission."
               (if (fits-p)
                   (attempt)
                   (values nil nil))))
      (multiple-value-bind (result success-p) (attempt)
        (when success-p
          (return-from compaction-recovery-call (values result view))))
      (setf (compaction-recovery-refused-p state) t)
      (when (< (compaction-recovery-tier state) 1)
        (setf (compaction-recovery-tier state) 1
              view                          (compaction-recovery-strip-encrypted state view))
        (multiple-value-bind (result success-p) (try-fitting-candidate)
          (when success-p
            (return-from compaction-recovery-call (values result view)))))
      (when (< (compaction-recovery-tier state) 2)
        (setf (compaction-recovery-tier state) 2)
        (compaction-recovery-note state :tool-output-stage)
        (dolist (item (compaction-recovery-stub-candidates state view))
          (setf view (compaction-recovery-stub state view item))
          (multiple-value-bind (result success-p) (try-fitting-candidate)
            (when success-p
              (return-from compaction-recovery-call (values result view))))))
      (when (< (compaction-recovery-tier state) 3)
        (setf (compaction-recovery-tier state) 3
              view                          (compaction-recovery-text-view state view))
        (loop
          (multiple-value-bind (result success-p) (try-fitting-candidate)
            (when success-p
              (return-from compaction-recovery-call (values result view))))
          (let ((next (compaction-recovery-drop-exchange view)))
            (unless next
              (return))
            (compaction-recovery-note state :oldest-exchange-dropped)
            (setf view next))))
      (compaction-recovery-note state :exhausted :message (princ-to-string failure))
      (error failure))))

(-> compaction-recovery-publication (compaction-recovery conversation-compaction) conversation-compaction)
(defun compaction-recovery-publication (state capture)
  "Apply approved losses to detached carry-forward state, preserving the original arrival guard."
  (if (zerop (compaction-recovery-tier state))
      capture
      (let* ((source    (conversation-compaction-view capture))
             (plan      (conversation-compaction--plan capture))
             (tail      (clinker-transcript:compaction-plan-items plan))
             (tail-view (conversation-compaction-summary-view source tail)))
        ;; The portable summary view excludes tail metadata; use the captured plan.
        (clinker-transcript:projection-copy-metadata
         (clinker-transcript:compaction-plan-projection
          plan :repair-output #'conversation-compaction--repair-output)
         (conversation-projection tail-view))
        (let ((view (compaction-recovery-view state tail-view)))
          (make-instance
           'conversation-compaction
           :conversation    (conversation-compaction--conversation capture)
           :view source :source-items (conversation-compaction--source-items capture)
           :cutoff-sequence (conversation-compaction-cutoff-sequence capture)
           :plan            (clinker-transcript:make-compaction-plan
                             (conversation-projection view) :cutoff 0
                             :repaired-output-p                     #'conversation-compaction--repaired-output-p))))))

(-> compaction-recovery-notice (list) (option string))
(defun compaction-recovery-notice (audit)
  "Describe durable recovery stages and losses in transcript and replay notices."
  (when audit
    (let ((counts nil))
      (dolist (stage (getf audit :stages))
        (let* ((tier  (getf stage :tier))
               (entry (assoc tier counts)))
          (if entry
              (incf (rest entry))
              (push (cons tier 1) counts))))
      (format nil "Emergency compaction recovery (~(~A~)): ~{~A~^, ~}."
              (getf audit :outcome)
              (mapcar (lambda (entry)
                        (if (= 1 (rest entry))
                            (format nil "~(~A~)" (first entry))
                            (format nil "~(~A~) (~D)" (first entry) (rest entry))))
                      (nreverse counts))))))


;;; Private helpers

(-> compaction-recovery--assistant-part-format (t)
    (member :text :media :anthropic-thinking :anthropic-redacted-thinking :unknown))
(defun compaction-recovery--assistant-part-format (part)
  "Classify an assistant message content PART into a recovery format keyword.

Return one of ':TEXT, ':MEDIA, ':ANTHROPIC-THINKING,
':ANTHROPIC-REDACTED-THINKING, or ':UNKNOWN."
  (let ((type (and (json-object-p part) (json-get part "type"))))
    (cond
      ((not (stringp type))
       ':unknown)
      ((member type '("input_text" "output_text" "text" "refusal") :test #'equal)
       ':text)
      ((string= type "input_image")
       ':media)
      ((string= type "thinking")
       ':anthropic-thinking)
      ((string= type "redacted_thinking")
       ':anthropic-redacted-thinking)
      (t
       ':unknown))))

(-> compaction-recovery--encrypted-part-p (t) boolean)
(defun compaction-recovery--encrypted-part-p (part)
  "Return true if PART carries opaque encrypted reasoning for a supported format."
  (ecase (compaction-recovery--assistant-part-format part)
    (:anthropic-thinking
     (not (null (non-empty-string-p (json-get part "signature")))))
    (:anthropic-redacted-thinking
     (not (null (non-empty-string-p (json-get part "data")))))
    ((:text :media :unknown)
     nil)))

(-> compaction-recovery--reasoning-part-p (t) boolean)
(defun compaction-recovery--reasoning-part-p (part)
  "Return true if PART is a reasoning content block in a supported format."
  (ecase (compaction-recovery--assistant-part-format part)
    ((:anthropic-thinking :anthropic-redacted-thinking)
     t)
    ((:text :media :unknown)
     nil)))

(-> compaction-recovery--strip-assistant-parts (json-object function) (values t (integer 0) boolean (integer 0)))
(defun compaction-recovery--strip-assistant-parts (item predicate)
  "Remove content parts matching PREDICATE from an assistant message ITEM.

Return four values: the replacement item or ':REMOVED if no parts remain,
the number of removed parts, true if ITEM changed, and the number of
unrecognized assistant content parts observed."
  (let ((content (and (message-item-p item)
                      (eq (item-role item) ':assistant)
                      (json-get item "content"))))
    (if (not (and (vectorp content)
                  (not (stringp content))))
        (values item 0 nil 0)
        (let ((unknown (count ':unknown content
                              :key #'compaction-recovery--assistant-part-format)))
          (cond
            ((not (some predicate content))
             (values item 0 nil unknown))
            ((every predicate content)
             (values ':removed (length content) t unknown))
            (t
             (let* ((copy    (compaction-recovery-copy item))
                    (kept    (remove-if predicate (json-get copy "content")))
                    (removed (- (length content) (length kept))))
               (setf (gethash "content" copy) kept)
               (values copy removed t unknown))))))))
