(in-package #:autolith)

;;;; -- Prompt Cache Retention --

(defgeneric provider-prompt-cache-lifetime (provider)
  (:documentation "Return PROVIDER's declared inactive cache lifetime, or NIL when unknown.

Unlike a scheduling estimate, this lifetime may permit rewriting served history."))

(defmethod provider-prompt-cache-lifetime ((provider model-provider))
  "Keep served history stable when PROVIDER declares no cache lifetime."
  (declare (ignore provider))
  nil)

(-> provider-prompt-cache-lifetime-seconds (model-provider) (option real))
(defun provider-prompt-cache-lifetime-seconds (provider)
  "Return the declared cache lifetime of PROVIDER in seconds, or NIL if unknown."
  (provider-prompt-cache-lifetime provider))

(defgeneric provider-prompt-cache-retention-estimate (provider)
  (:documentation "Return PROVIDER's estimated inactive cache lifetime, or NIL when unknown.

This scheduling hint is not a cache retention or pricing guarantee."))

(defmethod provider-prompt-cache-retention-estimate ((provider model-provider))
  "Require an explicit estimate for providers without a known caching policy."
  (declare (ignore provider))
  nil)

(defmethod provider-prompt-cache-retention-estimate ((provider codex-subscription-provider))
  "Use a conservative five-minute heuristic for the ChatGPT subscription route.

The public OpenAI API retention contract does not establish this route's TTL."
  (declare (ignore provider))
  300)

(-> provider-prompt-cache-retention-seconds (model-provider configuration) (option real))
(defun provider-prompt-cache-retention-seconds (provider configuration)
  "Return CONFIGURATION's retention override or PROVIDER's estimate, when known."
  (let ((override (config :prompt-cache-retention-seconds configuration)))
    (if (plusp override)
        override
        (provider-prompt-cache-retention-estimate provider))))

(-> provider-prompt-cache-ttl (configuration) (option string))
(defun provider-prompt-cache-ttl (configuration)
  "Return CONFIGURATION's requested wire cache lifetime, or NIL for the service default.

The lifetime asks the provider to keep cache entries; it is separate from the
local retention estimate, which only schedules idle compaction."
  (ecase (config :prompt-cache-ttl configuration)
    (:5m
     nil)
    (:1h
     "1h")))

(-> provider-prompt-cache-ttl-seconds (configuration) (integer 1))
(defun provider-prompt-cache-ttl-seconds (configuration)
  "Return the cache lifetime CONFIGURATION requests, in seconds."
  (ecase (config :prompt-cache-ttl configuration)
    (:5m
     300)
    (:1h
     3600)))


;;;; -- Reusable Request Prefixes --

(defparameter *provider-cache-prefix-function* nil
  "A request-local callback receiving prefix fingerprints, or NIL outside observation.")

(defparameter *provider-cache-request-prefix* nil
  "Request-local fingerprints captured before final provider encoding.")

(defparameter *provider-cache-volatile-history* nil
  "Projected history from the first one-response item onward, scoped to one request.")

(defparameter *provider-context-request* nil
  "Ordinary request-local projection and transport evidence for conversation accounting.")

(defmethod provider-request-object :around
    ((provider model-provider) (conversation conversation)
     (tool-namespaces vector) &key goal-context compaction-p)
  "Locate one-response history before the product projection and wire encoding."
  (declare (ignore goal-context))
  (let ((*provider-cache-volatile-history*
          (unless (or compaction-p (null *provider-cache-prefix-function*))
            (provider-cache-prefix--volatile-history provider conversation))))
    (call-next-method)))

(defparameter *prompt-cache-block-tokens* 128
  "The size of a prompt cache block, in tokens, for providers without a documented size.")

(defgeneric provider-prompt-cache-block-tokens (provider)
  (:documentation "Return the number of tokens in one block of the prompt cache of PROVIDER.

A smaller drop in cache reads is not a lost prefix."))

(defmethod provider-prompt-cache-block-tokens ((provider model-provider))
  "Return the common size of a cache block."
  (declare (ignore provider))
  *prompt-cache-block-tokens*)

(defgeneric provider-cache-stall-policy (provider)
  (:documentation "Return the supported implicit cache policy for PROVIDER's route, or NIL."))

(defmethod provider-cache-stall-policy ((provider model-provider))
  "Leave unmodeled cache policies unknown."
  (declare (ignore provider))
  nil)

(defgeneric provider-cache-stall-evidence (provider request wire &key conversation credentials)
  (:documentation "Describe the final request's implicit ending and durable mapping, or return NIL if unknown."))

(defmethod provider-cache-stall-evidence
    ((provider model-provider) request wire &key conversation credentials)
  "Leave unmodeled wire protocols unknown."
  (declare (ignore provider request wire conversation credentials))
  nil)

(-> provider-cache-prefix-observe
    (model-provider json-object &key (:conversation (option conversation)) (:credentials t))
    null)
(defun provider-cache-prefix-observe (provider request &key conversation credentials)
  "Report PROVIDER's final REQUEST alongside its reusable prefix fingerprints."
  (when (and *provider-cache-prefix-function* *provider-cache-request-prefix*)
    (let ((wire (provider-cache-wire-plan
                 provider request :volatile-items (getf *provider-cache-request-prefix* :volatile-items 0))))
      (funcall *provider-cache-prefix-function*
               (append *provider-cache-request-prefix*
                       (list :wire         wire
                             :block-tokens (provider-prompt-cache-block-tokens provider)
                             :stall        (provider-cache-stall-evidence
                                            provider request wire :conversation conversation
                                                                  :credentials  credentials))))))
  nil)

(-> provider--declared-tools (vector) list)
(defun provider--declared-tools (tools)
  "Index direct tool names by namespace, leaving ambiguous names unmapped."
  (let ((declared nil))
    (loop for entry across tools
          when (json-string= (json-get entry "type") "namespace")
            do (loop for tool across (json-get entry "tools")
                     for name = (json-get tool "name")
                     for namespace = (json-get entry "name")
                     for previous = (assoc name declared :test #'equal)
                     do (if previous
                            (unless (equal (rest previous) namespace)
                              (setf (rest previous) nil))
                            (push (cons name namespace) declared))))
    declared))

(-> provider--restore-call-namespaces (list vector) null)
(defun provider--restore-call-namespaces (calls tools)
  "Restore the namespace of each direct call in CALLS from the offered TOOLS."
  (let ((declared (provider--declared-tools tools)))
    (dolist (call calls)
      (unless (non-empty-string-p (json-get call "namespace"))
        (when-let ((namespace (rest (assoc (json-get call "name") declared :test #'equal))))
          (setf (gethash "namespace" call) namespace))))))

(-> provider--discovery-history (list list) list)
(defun provider--discovery-history (items declared)
  "Project canonical calls onto declared tools or use, omitting retired searches."
  (loop for item in items
        unless (and (json-object-p item)
                    (member (json-get item "type") '("tool_search_call" "tool_search_output") :test #'equal))
          collect (if (and (function-call-item-p item) (non-empty-string-p (json-get item "namespace")))
                      (let ((copy (json-object-copy item)))
                        (remhash "namespace" copy)
                        (remhash "responses_wire_name" copy)
                        (unless (equal (json-get item "namespace")
                                       (rest (assoc (json-get item "name") declared :test #'equal)))
                          (setf (gethash "name" copy) "use"
                                (gethash "arguments" copy)
                                (json-encode (json-object "name" (function-call-canonical-name item)
                                                          "arguments" (json-decode (json-get item "arguments"))))))
                        copy)
                      item)))

(-> provider--discovery-projection (cl-llm-provider-api:wire-request list) cl-llm-provider-api:wire-request)
(defun provider--discovery-projection (projection declared)
  "Copy the history segments of PROJECTION for the provider encoder."
  (let ((options (copy-list (cl-llm-provider-api:wire-request-options projection))))
    (flet ((project (items)
             (provider--discovery-history items declared)))
      (dolist (key '(:shared-items :durable-items :ephemeral-items))
        (when (getf options key)
          (setf (getf options key) (project (getf options key)))))
      (when (getf options :stall-durable-history)
        (setf (getf options :stall-durable-history)
              (mapcar #'project (getf options :stall-durable-history))))
      (make-instance 'cl-llm-provider-api:wire-request
                     :model   (cl-llm-provider-api:wire-request-model projection)
                     :prefix  (cl-llm-provider-api:wire-request-prefix projection)
                     :items   (project (cl-llm-provider-api:wire-request-items projection))
                     :suffix  (cl-llm-provider-api:wire-request-suffix projection)
                     :options options))))

(defmethod provider-request-object :around
    ((provider model-provider) (projection cl-llm-provider-api:wire-request)
     (tool-namespaces vector) &key goal-context compaction-p)
  "Capture reusable fingerprints before encoding; observe wire fields at transport.

The encoder's second value counts its volatile suffix. One-response history
may also change an earlier merged message, so compare its durable projection
before bounding the prefix the next request may reuse."
  (when (and *provider-context-request* (not compaction-p))
    (setf (getf *provider-context-request* :encoder) provider
          (getf *provider-context-request* :projection) projection
          (getf *provider-context-request* :tools) tool-namespaces))
  ;; Compare the original items by identity before making copies for the wire.
  (flet ((encode ()
           (call-next-method provider
                             (provider--discovery-projection projection (provider--declared-tools tool-namespaces))
                             ;; Only the Responses encoder accepts namespace groups itself.
                             (if (typep provider 'responses-api-provider)
                                 tool-namespaces
                                 (provider-wire-tools provider tool-namespaces))
                             :goal-context goal-context :compaction-p compaction-p)))
    (if (or compaction-p (null *provider-cache-prefix-function*))
        (encode)
        (multiple-value-bind (request volatile-items)
            (progn
              (setf *provider-cache-request-prefix*
                    (provider-cache-prefix-create projection tool-namespaces))
              (encode))
          (let ((volatile-items
                  (max (or volatile-items 0)
                       (provider-cache-prefix--volatile-count
                        provider projection tool-namespaces :request request))))
            (setf *provider-cache-request-prefix*
                  (append *provider-cache-request-prefix*
                          (list :volatile-items volatile-items)))
            (values request volatile-items))))))

(defgeneric provider-prepare-stream-request (provider request credentials)
  (:documentation
   "Finalize transport routing before output headroom, admission and cache observation.
Methods must preserve REQUEST, copying any fields they change."))

(defmethod provider-prepare-stream-request
    ((provider model-provider) (request hash-table) credentials)
  "Use the encoded request unchanged when no transport setup is required."
  (declare (ignore provider credentials))
  request)

(defmethod provider-open-response-stream :around
    ((provider model-provider) (request hash-table) &key credentials conversation)
  "Finalize mission headroom and observe the actual request before transport."
  (provider-call-with-mission-output-allowance
   provider (provider-prepare-stream-request provider request credentials)
   (lambda (final-request)
     (provider-cache-prefix-observe provider final-request :conversation conversation
                                                          :credentials   credentials)
     (call-next-method provider final-request :credentials credentials
                                            :conversation  conversation))))

(-> provider-shared-items-split (list list) (values list list))
(defun provider-shared-items-split (items durable-items)
  "Split projected ITEMS into the shared leading DURABLE-ITEMS and the rest.

*PROVIDER-SHARED-ITEM-COUNT* says how many durable items are shared. Only items
still in place in ITEMS count, so a projection that moved them shares nothing.
Return the shared items and the remaining items."
  (let ((count (loop for item in items
                     for durable in durable-items
                     for index below *provider-shared-item-count*
                     while (eq item durable)
                     count t)))
    (values (subseq items 0 count) (nthcdr count items))))

(-> provider-cache-prefix-create (cl-llm-provider-api:wire-request vector) list)
(defun provider-cache-prefix-create (projection tool-namespaces)
  "Fingerprint PROJECTION's instructions, tools and history, excluding its suffix.

Entries contain only a digest and serialized character count. These measurements
establish shared history growth, never the provider's token boundary."
  (let ((options (cl-llm-provider-api:wire-request-options projection)))
    (list :header
          (first
           (provider-cache-prefix--entry
            (vector (cl-llm-provider-api:wire-request-model projection)
                    (coerce (cl-llm-provider-api:wire-request-prefix projection) 'vector)
                    tool-namespaces
                    (getf options :reasoning-context)
                    (getf options :reasoning-effort))))
          :items
          (map 'list #'provider-cache-prefix--entry
               (provider-cache-prefix--durable-items
                (append (getf options :shared-items)
                        (cl-llm-provider-api:wire-request-items projection)))))))

(-> provider-history-items
    (model-provider conversation &key (:include-ephemeral-p boolean)) list)
(defun provider-history-items (provider conversation &key (include-ephemeral-p t))
  "Select compatible history using the encoder's model, including for a detached request."
  (conversation-input-items-for-family
   conversation (provider-family provider) :include-ephemeral-p include-ephemeral-p
   :model                                                       (when (typep provider 'responses-api-provider)
                                                                  (config :model (provider-configuration provider)))))

(-> provider-cache-prefix--volatile-history (model-provider conversation) list)
(defun provider-cache-prefix--volatile-history (provider conversation)
  "Return projected history from the first difference without one-response items."
  (with-recursive-lock-held ((conversation-append-lock conversation))
    (when (conversation-ephemeral-input-entries conversation)
      (let* ((history (provider-history-items provider conversation))
             (durable (provider-history-items provider conversation :include-ephemeral-p nil))
             (shared  (loop for item in history
                            for stable in durable
                            while (eq item stable)
                            count t)))
        (nthcdr shared history)))))

(-> provider-cache-prefix--durable-items (list) list)
(defun provider-cache-prefix--durable-items (items)
  "Return the prefix of ITEMS before the first request-local exchange."
  (if *provider-cache-volatile-history*
      (loop for item in items
            until (member item *provider-cache-volatile-history* :test #'eq)
            collect item)
      items))

(-> provider-cache-prefix--volatile-count
    (model-provider cl-llm-provider-api:wire-request vector &key (:request json-object))
    (integer 0))
(defun provider-cache-prefix--volatile-count (provider projection tool-namespaces &key request)
  "Count REQUEST's items after the wire prefix unaffected by one-response exchanges.

Encode the durable source prefix separately because Chat and Gemini can merge
adjacent source items into one message. Do not move items in the sent request."
  (let* ((options (cl-llm-provider-api:wire-request-options projection))
         (shared  (getf options :shared-items))
         (items   (append shared (cl-llm-provider-api:wire-request-items projection)))
         (durable (provider-cache-prefix--durable-items items)))
    (if (= (length items) (length durable))
        0
        (let* ((options                          (copy-list options))
               (count                            (min (length shared) (length durable)))
               (*provider-cache-prefix-function* nil)
               (*provider-context-request*       nil))
          (setf (getf options :shared-items) (subseq durable 0 count)
                (getf options :ephemeral-items) nil)
          (let* ((projection
                   (make-instance 'cl-llm-provider-api:wire-request
                                  :model   (cl-llm-provider-api:wire-request-model projection)
                                  :items   (nthcdr count durable)
                                  :prefix  (cl-llm-provider-api:wire-request-prefix projection)
                                  :options options))
                 (stable (provider-request-object provider projection tool-namespaces))
                 (old    (getf (provider-cache-wire-plan provider stable) :items))
                 (new    (getf (provider-cache-wire-plan provider request) :items)))
            (- (length new)
               (loop for stable in old
                     for item in new
                     while (equal stable item)
                     count t)))))))

(-> provider-cache-prefix-characters (list) (integer 0))
(defun provider-cache-prefix-characters (prefix)
  "Return the serialized history character count of PREFIX."
  (reduce #'+ (getf prefix :items) :key #'second :initial-value 0))

(-> provider-cache-prefix-shared-characters (list list) (integer 0))
(defun provider-cache-prefix-shared-characters (previous current)
  "Count unchanged leading history characters when instructions and tools match."
  (if (and previous current (equal (getf previous :header) (getf current :header)))
      (loop for old in (getf previous :items)
            for new in (getf current :items)
            while (equal old new)
            sum (second old))
      0))

(-> provider-cache-wire-plan (model-provider json-object &key (:volatile-items (integer 0))) list)
(defun provider-cache-wire-plan (provider request &key (volatile-items 0))
  "Fingerprint the final request using the owning wire protocol."
  (cl-llm-provider-api:provider-cache-wire-plan provider request :volatile-items volatile-items))

(-> provider-cache-wire-change (list list) list)
(defun provider-cache-wire-change (previous current)
  "Describe reusable wire changes using the owning request analysis."
  (cl-llm-provider-api:provider-cache-wire-change previous current))

(-> provider-cache-wire--array-p (t) boolean)
(defun provider-cache-wire--array-p (value)
  "Return true when VALUE is a JSON array."
  (and (vectorp value) (not (stringp value))))

(-> provider-cache-prefix--entry (t) list)
(defun provider-cache-prefix--entry (value)
  "Return a detached fingerprint without retaining encoded prompt text."
  (cl-llm-provider-api:provider-request-fingerprint value))


;;;; -- Request Tool Filtering --

(-> provider-hosted-web-search-tool-p (t) boolean)
(defun provider-hosted-web-search-tool-p (tool)
  "Return true when TOOL declares provider-hosted web or social search."
  (and (json-object-p tool)
       (let ((type (json-get tool "type")))
         (and (stringp type)
              (or (uiop:string-prefix-p "web_search" type)
                  (string= type "x_search"))))
       t))

(-> provider-hosted-web-search-tools-p (list) boolean)
(defun provider-hosted-web-search-tools-p (tools)
  "Return true when TOOLS contains a provider-hosted search declaration."
  (and (some #'provider-hosted-web-search-tool-p tools) t))

(-> provider-request--map-web-run (vector function) vector)
(defun provider-request--map-web-run (namespaces function)
  "Apply FUNCTION to web.run declarations in NAMESPACES. Drop NIL results."
  (coerce (loop for entry across namespaces
                for projected =
                   (if (and (json-object-p entry)
                            (json-string= (json-get entry "type") "namespace")
                            (json-string= (json-get entry "name") "web"))
                       (let ((tools (loop for tool in (coerce (json-get entry "tools") 'list)
                                          for result = (if (and (json-object-p tool)
                                                                (json-string= (json-get tool "name") "run"))
                                                           (funcall function tool) tool)
                                          when result collect result)))
                         (when tools
                           (let ((copy (json-object-copy entry)))
                             (setf (gethash "tools" copy) (coerce tools 'vector))
                             copy)))
                       entry)
                when projected collect projected)
          'vector))

(defgeneric provider-request-hosted-tools (provider)
  (:documentation "Return the hosted tools for the current request to PROVIDER."))

(defmethod provider-request-hosted-tools ((provider model-provider))
  "Return NIL for providers without hosted tools."
  (declare (ignore provider))
  nil)

(defmethod provider-request-hosted-tools ((provider responses-api-provider))
  "Return the Responses hosted tools subject to the current tool choice."
  (unless (and (consp *provider-tool-choice*) (not *provider-hosted-tools-enabled-p*))
    (provider-responses-hosted-tools provider (provider-configuration provider))))

(-> provider-request-hosted-web-search-p (model-provider) boolean)
(defun provider-request-hosted-web-search-p (provider)
  "Return true if the current request to PROVIDER declares hosted search."
  (provider-hosted-web-search-tools-p (provider-request-hosted-tools provider)))

(defgeneric provider--standalone-web-search-base (provider)
  (:documentation "Return the base URL for standalone search on PROVIDER, or NIL."))

(defmethod provider--standalone-web-search-base ((provider model-provider))
  "Derive the standalone search base from a configured Responses endpoint."
  (let ((configuration (provider-configuration provider)))
    (unless (eq (config :web-search-mode configuration) ':disabled)
      (let ((endpoint (config :provider-endpoint configuration)))
        (when (non-empty-string-p endpoint)
          (let ((trimmed (string-right-trim '(#\/) endpoint)))
            (when (uiop:string-suffix-p trimmed "/responses")
              (subseq trimmed 0 (- (length trimmed) (length "/responses"))))))))))

(-> provider-standalone-web-search-endpoint
    (model-provider &key (:hosted-web-search-p boolean))
    (option string))
(defun provider-standalone-web-search-endpoint
    (provider &key (hosted-web-search-p (provider-request-hosted-web-search-p provider)))
  "Return the usable standalone search URL for PROVIDER, or NIL."
  (unless hosted-web-search-p
    (when-let ((path (provider-standalone-web-search-path provider)))
      (when-let ((base (provider--standalone-web-search-base provider)))
        (concatenate 'string base path)))))

(defgeneric provider-request-web-run-schema (provider declaration)
  (:documentation "Return the web.run DECLARATION to expose to PROVIDER."))

(defmethod provider-request-web-run-schema ((provider model-provider) declaration)
  "Use the existing web.run declaration for PROVIDER."
  (declare (ignore provider))
  declaration)

(-> provider-request--without-web-run-namespaces (vector) vector)
(defun provider-request--without-web-run-namespaces (tool-namespaces)
  "Return TOOL-NAMESPACES without web.run or a namespace emptied by removing that tool."
  (provider-request--map-web-run tool-namespaces (constantly nil)))

(-> provider-request-tool-namespaces
    (model-provider vector &key (:hosted-web-search-p boolean))
    vector)
(defun provider-request-tool-namespaces
    (provider tool-namespaces &key (hosted-web-search-p (provider-request-hosted-web-search-p provider)))
  "Project web.run for PROVIDER or omit it when standalone search is unavailable."
  (if (provider-standalone-web-search-endpoint provider :hosted-web-search-p hosted-web-search-p)
      (provider-request--map-web-run
       tool-namespaces (lambda (declaration) (provider-request-web-run-schema provider declaration)))
      (provider-request--without-web-run-namespaces tool-namespaces)))

(-> provider-system-prompt ((option model-provider) configuration) string)
(defun provider-system-prompt (provider configuration)
  "Render the system prompt for CONFIGURATION and the selected PROVIDER."
  (let ((hosted-web-search-p (and provider (provider-request-hosted-web-search-p provider))))
    (system-prompt configuration
                   :web-run-p           (and provider
                                             (provider-standalone-web-search-endpoint
                                              provider :hosted-web-search-p hosted-web-search-p)
                                             t)
                   :hosted-web-search-p hosted-web-search-p)))


;;;; -- Responses Protocol --

(defmethod provider-responses-wire-effort
    ((provider codex-subscription-provider) configuration)
  "Return CONFIGURATION's Codex reasoning effort."
  (declare (ignore provider))
  (configuration-wire-effort configuration))

(defmethod provider-responses-reasoning-summary
    ((provider codex-subscription-provider) configuration)
  "Request automatic Codex summaries when visible reasoning is enabled."
  (declare (ignore configuration))
  (when (provider-reasoning-summaries-p provider)
    "auto"))

(defgeneric provider-responses-reasoning-context (provider configuration)
  (:documentation
   "Return the reasoning retention mode PROVIDER requests for CONFIGURATION's model, or NIL.

NIL leaves the service default in place."))

(defmethod provider-responses-reasoning-context
    ((provider responses-api-provider) (configuration configuration))
  "Leave reasoning retention at the service default."
  (declare (ignore provider configuration))
  nil)

(defmethod provider-responses-reasoning-context
    ((provider codex-subscription-provider) (configuration configuration))
  "Keep reasoning from every turn for the models Codex itself requests it for."
  (declare (ignore provider))
  (and (member (config :model configuration) *codex-all-turns-reasoning-models*
               :test #'string=)
       "all_turns"))

(-> provider--responses-suffix-field-p (responses-api-provider string string) boolean)
(defun provider--responses-suffix-field-p (provider name endpoint)
  "Return true if PROVIDER uses split instructions on the named built-in Responses route."
  (let ((registration (model-provider-registration provider)))
    (and registration
         (eq (provider-registration-source registration) ':builtin)
         (equal (provider-registration-name registration) name)
         (let ((configuration (provider-configuration provider)))
           (and (equal (config :provider-endpoint configuration) endpoint)
                (member (config :model configuration) '("gpt-6.3-astra" "gpt-6.2-astra" "gpt-6.2-sol")
                        :test #'equal)
                t)))))

(defmethod provider-responses-instructions-placement
    ((provider codex-subscription-provider))
  "Split stable and temporary instructions on supported built-in Codex routes."
  (if (provider--responses-suffix-field-p provider "chatgpt" "https://chatgpt.com/backend-api/codex/responses")
      ':input-prefix-and-top-level-suffix
      ':top-level))

(defmethod provider-responses-request-fields
    ((provider codex-subscription-provider)
     (conversation conversation)
     &key compaction-p)
  "Return the fields sent by one Codex Responses request."
  (declare (ignore compaction-p))
  (provider--codex-responses-request-fields provider conversation))

(defmethod provider-request-object
    ((provider responses-api-provider) (conversation conversation)
     (tool-namespaces vector)
     &key goal-context compaction-p)
  "Project product history, prompt policy, and context into a Responses request.

Return the ordinary context delivery as a second value. Put request-local
context after history or in the top-level instructions field, according to the
provider placement policy. Compaction uses the compaction instructions instead."
  (let* ((configuration       (provider-configuration provider))
         (hosted-tools        (provider-request-hosted-tools provider))
         (hosted-web-search-p (provider-hosted-web-search-tools-p hosted-tools))
         (web-run-p           (and (provider-standalone-web-search-endpoint
                                    provider :hosted-web-search-p hosted-web-search-p)
                                   t))
         ;; The standalone search path is currently specialized only for Codex Responses.
         (request-namespaces  (if web-run-p tool-namespaces
                                  (provider-request--without-web-run-namespaces tool-namespaces)))
         (effective-namespaces
           (concatenate 'vector
                         (provider-responses-request-namespaces provider request-namespaces)
                         (coerce hosted-tools 'vector)))
         (delivery
           (unless compaction-p
             (context-resolve-request configuration conversation request-namespaces
                                       :goal-context goal-context))))
    (multiple-value-bind (history durable)
        (with-recursive-lock-held ((conversation-append-lock conversation))
          ;; Select both histories from the same append snapshot. An empty durable
          ;; history is still a snapshot, so wrap it in a list.
          (values (provider-history-items provider conversation :include-ephemeral-p (not compaction-p))
                  (when (and (not compaction-p) *provider-cache-prefix-function* *provider-context-request*
                             (eq conversation (getf *provider-context-request* :conversation))
                             (provider-cache-stall-policy provider))
                    (list (provider-history-items provider conversation :include-ephemeral-p nil)))))
      (multiple-value-bind (turn-context request-context) (context-delivery-suffix delivery)
        (let* ((suffix (if compaction-p
                           (list *compaction-instructions*)
                           (append (list goal-context) turn-context (list request-context))))
               (projection
                 (make-instance
                  'cl-llm-provider-api:wire-request
                  :model  (config :model configuration)
                  :items  history
                  :prefix (list (system-prompt configuration :web-run-p           web-run-p
                                                             :hosted-web-search-p hosted-web-search-p))
                  :suffix suffix
                  :options
                  (list :tool-choice *provider-tool-choice*
                        :stall-durable-history (when durable (list (first durable)))
                        :responses-instructions-placement
                        (provider-responses-instructions-placement provider)
                        :reasoning-effort
                        (provider-responses-wire-effort provider configuration)
                        :reasoning-summary
                        (and (not compaction-p)
                             (provider-responses-reasoning-summary provider configuration))
                        :reasoning-context
                        (provider-responses-reasoning-context provider configuration)
                        :maximum-output-tokens
                        (and (provider-output-ceiling-p provider)
                             (provider-output-ceiling provider))
                        :fields
                        (provider-responses-request-fields provider conversation
                                                           :compaction-p compaction-p)))))
          (values
           (provider-request-object provider projection effective-namespaces
                                    :compaction-p compaction-p)
           (and (not compaction-p) delivery)))))))
