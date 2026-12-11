(in-package #:autolith)

;;;; -- Prompt-Cache Misses --

(defparameter *prompt-cache-lifetime-seconds* 300
  "The inactivity heuristic used to explain cache misses, not a provider expiry guarantee.")

(defparameter *prompt-cache-stall-minimum-characters* 16384
  "The minimum shared history growth behind non-advancing cache reads before a stall notice.")

(defparameter *prompt-cache-stall-ratio* 1/16
  "The reference history's share that shared growth must reach before a stall notice.")

(defparameter *prompt-cache-block-tokens* 128
  "The provider's cache granularity: the smallest drop in cache reads that counts as lost prefix.")

(deftype prompt-cache-anomaly-kind ()
  "How cache reads compare with the previous request's.

:SHRUNK means fewer tokens were read than before, so a cached prefix was lost.
:STALLED means reads did not advance despite substantial growth in a qualified lookup prefix."
  '(member :shrunk :stalled))

(deftype prompt-cache-miss-cause ()
  "A local observation accompanying low cache reads, or an unknown cause."
  '(member :model-changed :idle :prompt-shrank :resumed :unknown))

(defclass prompt-cache-episode ()
  ((conversation
    :initarg       :conversation
    :reader        prompt-cache-episode-conversation
    :type          conversation
    :documentation "The exact conversation served by this request.")
   (provider
    :initarg       :provider
    :reader        prompt-cache-episode-provider
    :type          model-provider
    :documentation "The provider instance whose cache may contain the prompt.")
   (model
    :initarg       :model
    :reader        prompt-cache-episode-model
    :type          string
    :documentation "The model selected when the request started.")
   (process-id
    :initform      (current-process-id)
    :reader        prompt-cache-episode-process-id
    :type          integer
    :documentation "The process that established the local monotonic cache clock.")
   (started-at
    :initarg       :started-at
    :reader        prompt-cache-episode-started-at
    :type          real
    :documentation "The monotonic request start in seconds, before response generation.")
   (prompt-tokens
    :initform      nil
    :accessor      prompt-cache-episode-prompt-tokens
    :type          (option (integer 0))
    :documentation "The completed request's prompt size, or NIL while in flight.")
   (history-characters
    :initform      0
    :accessor      prompt-cache-episode-history-characters
    :type          (integer 0)
    :documentation "The bounded textual history size eligible for summarization.")
   (sequence
    :initform      nil
    :accessor      prompt-cache-episode-sequence
    :type          (option (integer 0))
    :documentation "The durable conversation boundary after request completion."))
  (:documentation "One process-local cache opportunity, consumed before idle compaction."))

(defclass prompt-cache-baseline ()
  ((prompt-tokens
    :initarg       :prompt-tokens
    :reader        prompt-cache-baseline-prompt-tokens
    :type          (integer 0)
    :documentation "The previous request's full prompt size, including temporary context.")
   (cached-tokens
    :initarg       :cached-tokens
    :initform      nil
    :reader        prompt-cache-baseline-cached-tokens
    :type          (option (integer 0))
    :documentation "How much of that prompt the cache already served, when reported.")
   (loss-reference-tokens
    :initarg       :loss-reference-tokens
    :initform      nil
    :reader        prompt-cache-baseline-loss-reference-tokens
    :type          (option (integer 0))
    :documentation "The cache-read reference for accumulating unreported losses, or NIL to use actual reads.")
   (prefix
    :initarg       :prefix
    :initform      nil
    :reader        prompt-cache-baseline-prefix
    :type          list
    :documentation "The previous request's reusable-prefix fingerprints, or NIL when unknown.")
   (stall-reference-prefix
    :initarg       :stall-reference-prefix
    :initform      nil
    :reader        prompt-cache-baseline-stall-reference-prefix
    :type          list
    :documentation "The qualified prefix at the start of the current non-advancing stretch, or NIL.")
   (completed-at
    :initarg  :completed-at
    :initform nil
    :reader   prompt-cache-baseline-completed-at
    :type     (option timestamp)
    :documentation
    "When that request completed, or NIL when it belongs to a resumed conversation.")
   (model
    :initarg       :model
    :initform      nil
    :reader        prompt-cache-baseline-model
    :type          (option string)
    :documentation "The model that served that request, or NIL when unknown."))
  (:documentation "Previous request measurements, not proof of a reusable prefix."))

(-> prompt-cache--qualify-prefix (list (integer 0) (option (integer 0))) list)
(defun prompt-cache--qualify-prefix (prefix input cached)
  "Attach this completion's minimum-length witness to a mapped PREFIX."
  (let ((stall (getf prefix :stall)))
    (if (eq (getf stall :state) ':mapped)
        (let ((completed (copy-list prefix))
              (evidence  (copy-list stall)))
          ;; All possible matched endings are at or before the selected end.
          (setf (getf evidence :eligible-reads) (when (and cached (<= 1024 cached input)) cached)
                (getf completed :stall) evidence)
          completed)
        prefix)))

(-> prompt-cache--stall-extends-p (list list) boolean)
(defun prompt-cache--stall-extends-p (previous current)
  "Check qualified scope, durable history, and wire continuity through the old end."
  (let* ((old      (getf previous :stall))
         (new      (getf current :stall))
         (old-wire (getf previous :wire))
         (new-wire (getf current :wire)))
    (and (getf old :eligible-reads) (getf new :eligible-reads)
         (eq (getf old :policy) (getf new :policy))
         (equal (getf old :account) (getf new :account))
         (equal (getf old-wire :fields) (getf new-wire :fields))
         (<= (getf old :end) (getf new :end))
         (equal (subseq (getf old-wire :items) 0 (getf old :end))
                (subseq (getf new-wire :items) 0 (getf old :end)))
         (let ((old-items (getf old :items))
               (new-items (getf new :items)))
           (and (<= (length old-items) (length new-items))
                (every #'equal old-items new-items))))))

(-> prompt-cache-baseline-create
    (t &key (:completed-at (option timestamp)) (:model (option string)) (:prefix list))
    (option prompt-cache-baseline))
(defun prompt-cache-baseline-create (usage &key completed-at model prefix)
  "Return request measurements from USAGE and PREFIX, or NIL without a prompt size."
  (when-let ((prompt-tokens (conversation--usage-field usage "input_tokens")))
    (let* ((cached-tokens (conversation--usage-field usage "cached_input_tokens"))
           (completed     (prompt-cache--qualify-prefix prefix prompt-tokens cached-tokens)))
      (make-instance 'prompt-cache-baseline
                     :prompt-tokens          prompt-tokens
                     :cached-tokens          cached-tokens
                     :prefix                 completed
                     :stall-reference-prefix (when (getf (getf completed :stall) :eligible-reads) completed)
                     :completed-at           completed-at
                     :model                  model))))

(-> prompt-cache-baseline-advance
    ((option prompt-cache-baseline) t
     &key (:completed-at (option timestamp)) (:model (option string))
          (:prefix list) (:reported-p boolean))
    (option prompt-cache-baseline))
(defun prompt-cache-baseline-advance
    (baseline usage &key completed-at model prefix reported-p)
  "Return the baseline following BASELINE after a request completing with USAGE.

Preserve measured loss independently of the qualified stall reference."
  (let* ((next            (prompt-cache-baseline-create usage :completed-at completed-at
                                                             :model model :prefix prefix))
         (previous-cached (and baseline (prompt-cache-baseline-cached-tokens baseline)))
         (next-cached     (and next (prompt-cache-baseline-cached-tokens next)))
         (reference       (and baseline (prompt-cache-baseline-stall-reference-prefix baseline))))
    (cond
      ((null next)
       ;; An unmeasured completion breaks stall continuity, but not measured loss.
       (when reference
         (make-instance 'prompt-cache-baseline
                        :prompt-tokens         (prompt-cache-baseline-prompt-tokens baseline)
                        :cached-tokens         previous-cached
                        :loss-reference-tokens (prompt-cache-baseline-loss-reference-tokens baseline)
                        :prefix                (prompt-cache-baseline-prefix baseline)
                        :completed-at          (prompt-cache-baseline-completed-at baseline)
                        :model                 (prompt-cache-baseline-model baseline))))
      ((and baseline (not reported-p) previous-cached next-cached (<= next-cached previous-cached))
       (let ((previous (prompt-cache-baseline-prefix baseline))
             (current  (prompt-cache-baseline-prefix next)))
         (make-instance 'prompt-cache-baseline
                        :prompt-tokens          (prompt-cache-baseline-prompt-tokens next)
                        :cached-tokens          next-cached
                        :loss-reference-tokens  (or (prompt-cache-baseline-loss-reference-tokens baseline)
                                                    previous-cached)
                        :prefix                 current
                        :stall-reference-prefix (if (and (prompt-cache--stall-extends-p reference previous)
                                                         (prompt-cache--stall-extends-p previous current))
                                                    reference
                                                    (prompt-cache-baseline-stall-reference-prefix next))
                        :completed-at           completed-at
                        :model                  model)))
      (t
       next))))

(-> prompt-cache-baseline-from-conversation
    (conversation)
    (option prompt-cache-baseline))
(defun prompt-cache-baseline-from-conversation (conversation)
  "Return the baseline from CONVERSATION's checkpointed provider usage.

Persisted usage carries neither time nor model. A report against this baseline
can identify a resumed session, but cannot establish why cache reads were low."
  (prompt-cache-baseline-create (conversation-prompt-cache-usage conversation)))

(-> prompt-cache--miss-cause
    (&key (:model-changed-p boolean)
          (:idle-seconds (option (integer 0)))
          (:shrunk-p boolean)
          (:completed-at (option timestamp)))
    prompt-cache-miss-cause)
(defun prompt-cache--miss-cause
    (&key model-changed-p idle-seconds shrunk-p completed-at)
  "Return a known local observation, never infer a prefix change from token counts."
  (cond
    (model-changed-p
     ':model-changed)
    ((and idle-seconds (> idle-seconds *prompt-cache-lifetime-seconds*))
     ':idle)
    (shrunk-p
     ':prompt-shrank)
    ((null completed-at)
     ':resumed)
    (t
     ':unknown)))

(-> prompt-cache--usage-entry (t string) t)
(defun prompt-cache--usage-entry (usage name)
  "Return the nested value NAME carries in portable or wire USAGE data."
  (cond
    ((json-object-p usage)
     (json-get usage name))
    ((listp usage)
     (second (assoc name usage :test #'equal)))
    (t
     nil)))

(-> prompt-cache--attribution-uncached (t string) (option (integer 0)))
(defun prompt-cache--attribution-uncached (usage field)
  "Return measured uncached tokens for request FIELD from server attribution.

Attribution separates instruction and tool usage when the provider reports it.
It does not establish why those tokens were uncached. NIL means no attribution."
  (let* ((attribution (prompt-cache--usage-entry usage "attribution"))
         (fields      (and attribution
                           (prompt-cache--usage-entry attribution "request_fields")))
         (entry       (and fields (prompt-cache--usage-entry fields field)))
         (input       (and entry (prompt-cache--usage-entry entry "input_tokens")))
         (cached      (and entry (prompt-cache--usage-entry entry "cached_tokens"))))
    (when (and (integerp input) (integerp cached))
      (max 0 (- input cached)))))

(-> prompt-cache--stall-growth (list list list) (option (integer 0)))
(defun prompt-cache--stall-growth (reference previous current)
  "Measure shared durable growth through a guaranteed lookup end, or return NIL."
  (let ((old (getf previous :stall))
        (new (getf current :stall))
        (ref (getf reference :stall)))
    (when (and (prompt-cache--stall-extends-p reference previous)
               (prompt-cache--stall-extends-p previous current)
               (< (getf ref :end) (getf old :end))
               ;; Other historical endings are not guaranteed lookup candidates.
               (or (= (getf old :end) (getf new :end))
                   (= (getf old :end) (getf new :initial-end))))
      (max 0 (- (min (provider-cache-prefix-shared-characters old new) (getf old :characters))
                (getf ref :characters))))))

(-> prompt-cache--anomaly (prompt-cache-baseline (integer 0) (integer 0) &key (:prefix list))
    (values (option prompt-cache-anomaly-kind) (option (integer 0)) (integer 0)))
(defun prompt-cache--anomaly (baseline prompt-tokens cached-tokens &key prefix)
  "Return anomaly kind, lost cache reads, and qualified shared history growth."
  (let* ((previous-cached (prompt-cache-baseline-cached-tokens baseline))
         (loss-reference  (or (prompt-cache-baseline-loss-reference-tokens baseline) previous-cached)))
    (cond
      ((or (null previous-cached) (> cached-tokens previous-cached))
       (values nil nil 0))
      ((>= (- loss-reference cached-tokens) *prompt-cache-block-tokens*)
       (values ':shrunk (- loss-reference cached-tokens) 0))
      (t
       (let* ((reference (prompt-cache-baseline-stall-reference-prefix baseline))
              (growth    (prompt-cache--stall-growth
                          reference (prompt-cache-baseline-prefix baseline)
                          (prompt-cache--qualify-prefix prefix prompt-tokens cached-tokens))))
         (if (and growth
                  (>= growth (max *prompt-cache-stall-minimum-characters*
                                  (floor (* (getf (getf reference :stall) :characters) *prompt-cache-stall-ratio*)))))
             (values ':stalled nil growth)
             (values nil nil 0)))))))

(-> prompt-cache-miss-detect
    ((option prompt-cache-baseline) t
     &key (:started-at (option timestamp)) (:model (option string)) (:prefix list))
    (option list))
(defun prompt-cache-miss-detect (baseline usage &key started-at model prefix)
  "Return comparative cache measurements for completed USAGE and projected PREFIX.

:LOST-TOKENS is measured lost cache reads for :SHRUNK, NIL for :STALLED.
:HISTORY-GROWTH-CHARACTERS measures newly shared history behind a stalled cache,
not uncached tokens. :CAUSE is a local observation, not a proven cache cause.
Requests without comparable counters or sufficient evidence return NIL.
:WIRE-CHANGE compares the final requests as sent, separately from usage."
  (block nil
    (unless baseline
      (return nil))
    (let* ((prompt-tokens (conversation--usage-field usage "input_tokens"))
           (cached-tokens (conversation--usage-field usage "cached_input_tokens"))
           (expected      (prompt-cache-baseline-prompt-tokens baseline)))
      (unless (and prompt-tokens cached-tokens)
        (return nil))
      (multiple-value-bind (kind lost-tokens history-growth-characters)
          (prompt-cache--anomaly baseline prompt-tokens cached-tokens :prefix prefix)
        (unless kind
          (return nil))
        (let* ((completed-at   (prompt-cache-baseline-completed-at baseline))
               (baseline-model (prompt-cache-baseline-model baseline))
               (idle-seconds
                 (and completed-at
                      started-at
                      (max 0 (- started-at completed-at)))))
          (list :kind                      kind
                :lost-tokens               lost-tokens
                :history-growth-characters history-growth-characters
                :prompt-tokens             prompt-tokens
                :cached-tokens             cached-tokens
                :previous-cached-tokens    (prompt-cache-baseline-cached-tokens baseline)
                :cause                     (prompt-cache--miss-cause
                                            :model-changed-p (and model
                                                                  baseline-model
                                                                  (string/= model baseline-model)
                                                                  t)
                                            :idle-seconds    idle-seconds
                                            :shrunk-p        (< prompt-tokens expected)
                                            :completed-at    completed-at)
                :idle-seconds              idle-seconds
                :instructions-uncached
                (prompt-cache--attribution-uncached usage "instructions")
                :tools-uncached
                (prompt-cache--attribution-uncached usage "tools")
                :wire-change
                (provider-cache-wire-change
                 (getf (prompt-cache-baseline-prefix baseline) :wire)
                 (getf prefix :wire))))))))
