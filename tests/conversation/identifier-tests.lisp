(in-package #:autolith)

;;;; -- Conversation Identifier Tests --

(-> test-conversation-identifier-format () null)
(defun test-conversation-identifier-format ()
  "Test the stored identifier format Autolith relies on for conversation files.

The pinned vectors guard the on-disk format across idsmall upgrades. A changed
scramble would orphan every stored conversation, so relaxing these cases to
match a new library version is never the correct repair."
  (let ((cases '((0  . "13VNGTr")
                 (10 . "B4JFq84")
                 (57 . "z7435Cs"))))
    (dolist (case cases)
      (test-assert
       (string= (identifier-from-seed 3994000000 (first case))
                (rest case))
       "the stored identifier format is unchanged")))
  (test-assert (string= (conversation-identifier-display "K8vQ2mp")
                        "K-8vQ2mp")
               "stored identifiers display with one visual hyphen")
  (test-assert (string= (conversation-identifier-display "arbitrary-legacy-name")
                        "arbitrary-legacy-name")
               "a legacy identifier displays verbatim")
  (dolist (invalid '("K-8vQ2m" "K08vQ2m" 42))
    (test-assert
     (handler-case
         (progn (conversation-identifier-normalize invalid) nil)
       (conversation-identifier-error ()
         t))
     "malformed identifiers signal the Autolith condition"))
  nil)

(-> test-user-identifier-allocation () null)
(defun test-user-identifier-allocation ()
  "Test short user identifiers, reservation probing, and opaque UUID allocation."
  (let ((*random-index-function* (lambda (limit)
                                   (declare (ignore limit))
                                   10))
        (occupied                nil))
    (unwind-protect
         (progn
           (identifier-clear-reservations)
           (let* ((first  (make-user-identifier
                           :namespace  "test-user"
                           :occupied-p (lambda (identifier)
                                         (member identifier occupied :test #'string=))))
                  (second (progn
                            (push first occupied)
                            (make-user-identifier
                             :namespace  "test-user"
                             :occupied-p (lambda (identifier)
                                           (member identifier occupied :test #'string=))))))
             (test-assert (and (identifier-p first)
                               (= (length first) 7)
                               (not (string= first second)))
                          "user-addressable allocation returns short collision-free IDs")
             (test-assert (and (stringp (make-identifier))
                               (= (length (make-identifier)) 36))
                          "opaque protocol allocation retains UUID format")))
      (identifier-clear-reservations)))
  nil)

(-> test-conversation-identifier-allocation () null)
(defun test-conversation-identifier-allocation ()
  "Test seeded allocation, storage collision probing, and structured exhaustion."
  (let* ((configuration           (test-configuration))
         (root                    (test-configuration-root configuration))
         (storage                 (configuration-conversation-root configuration))
         (timestamp               3994000000)
         (*random-index-function* (lambda (limit)
                                    (declare (ignore limit))
                                    10)))
    (unwind-protect
         (progn
           (identifier-clear-reservations)
           (let ((first  (conversation-identifier-generate
                          storage :timestamp timestamp))
                 (second (conversation-identifier-generate
                          storage :timestamp timestamp)))
             (test-assert (string= first "B4JFq84")
                          "allocation begins at the seeded index")
             (test-assert (string= second (identifier-from-seed timestamp 11))
                          "allocation probes the next seed after a reservation"))
           (let ((reserved
                   (loop for seed below (identifier-base)
                         collect (identifier-from-seed timestamp seed))))
             (test-assert
              (handler-case
                  (progn
                    (conversation-identifier-generate
                     storage
                     :timestamp            timestamp
                     :reserved-identifiers reserved)
                    nil)
                (conversation-identifier-space-exhausted (condition)
                  (= (conversation-identifier-space-exhausted-timestamp
                      condition)
                     timestamp)))
              "occupying every seed signals structured exhaustion")))
      (identifier-clear-reservations)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-conversation-cache-reconstruction () null)
(defun test-conversation-cache-reconstruction ()
  "Test that input recall is rebuilt from archived records without a change to the anchors or the sources."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (identity     (conversation-pathname conversation))
           (anchor       (conversation-context-anchors-pathname identity))
           (inputs       '("archived input" "active input" "(+ 1 2)")))
      (conversation-append-user-message conversation "archived input")
      (conversation-append-summary conversation (make-continuation :intent "checkpoint"))
      (conversation-append-user-message conversation "active input")
      (conversation-append-user-operation
       conversation :kind ':lisp :source "(+ 1 2)" :status ':ok :result "3")
      (test-assert (equal (test-conversation-inputs conversation) inputs)
                   "input recall contains user messages and operations across rotation")
      (with-open-file (stream anchor :direction ':output :if-exists ':supersede
                                     :if-does-not-exist ':create)
        (write-string "(:authoritative-context-anchor)" stream))
      (let* ((sources  (conversation-storage-pathnames identity))
             (contents (mapcar #'uiop:read-file-string sources))
             (sidecars (conversation-picker-sidecar-pathnames identity)))
        (test-assert
         (and sidecars
              (every (lambda (pathname)
                       (uiop:subpathp pathname (config :cache-root configuration)))
                     sidecars))
         "all regenerable index payloads use the independent cache root")
        (mapc #'delete-file sidecars)
        (test-assert (member identity (conversation-storage-identities (configuration-conversation-root configuration))
                             :test #'equal)
                     "conversation discovery uses authoritative data, not cache files")
        (test-assert (equal (test-conversation-inputs (conversation-load identity)) inputs)
                     "input recall is rebuilt after the deletion of all cache files")
        (test-assert
         (and (equal contents (mapcar #'uiop:read-file-string sources))
              (string= "(:authoritative-context-anchor)" (uiop:read-file-string anchor)))
         "the reconstruction preserves every source and the authoritative anchor"))))
  nil)

(-> test-conversation-cache-namespaces () null)
(defun test-conversation-cache-namespaces ()
  "Keep identical identifiers in independently configured and custom roots distinct."
  (with-test-configuration (configuration root)
    (let* ((identifier  "K8vQ2mp")
           (first       (conversation-create configuration :identifier identifier))
           (custom      (merge-pathnames "archived/conversations/" root))
           (second      (conversation-create configuration :identifier  identifier
                                                          :storage-root custom))
           (other       (configuration-copy configuration))
           (other-data  (merge-pathnames "other-data/" root))
           (other-cache (merge-pathnames "independent-cache/" root)))
      (setf (config :data-root other) other-data
            (config :cache-root other) other-cache)
      (let ((third (conversation-create other :identifier identifier)))
        (loop for conversation in (list first second third)
              for input in '("first" "second" "third")
              do (conversation-append-user-message conversation input))
        (test-assert
         (= 3 (length (remove-duplicates
                       (mapcar (lambda (conversation)
                                 (conversation-picker-metadata-pathname
                                  (conversation-pathname conversation)))
                               (list first second third))
                       :test #'equal)))
         "complete source-directory namespaces isolate repeated identifiers")
        (test-assert
         (uiop:subpathp (conversation-picker-metadata-pathname (conversation-pathname third))
                       other-cache)
         "data and cache configuration roots are independent")
        (loop for conversation in (list first second third)
              for input in '("first" "second" "third")
              do (test-assert
                  (equal (test-conversation-inputs conversation) (list input))
                  "equal identifiers never share the input index of another source")))))
  nil)

(-> test-conversation-cache-unavailable () null)
(defun test-conversation-cache-unavailable ()
  "Test that input recall, writes and rotation work without generated cache storage."
  (dolist (existing-cache-p '(nil t))
    (with-test-configuration (configuration)
      (let ((conversation (conversation-create configuration)))
        (conversation-append-user-message conversation "archived")
        (conversation-append-summary conversation (make-continuation :intent "checkpoint"))
        (conversation-append-user-message conversation "active")
        (let* ((identity (conversation-pathname conversation))
               (anchor   (conversation-context-anchors-pathname identity))
               (lock     (conversation-picker-source-lock-pathname identity))
               (cache    (merge-pathnames "conversation-picker/"
                                          (config :cache-root configuration)))
               (saved    (merge-pathnames "conversation-picker.saved/"
                                          (config :cache-root configuration)))
               (blocker  (merge-pathnames "conversation-picker"
                                          (config :cache-root configuration))))
          (with-open-file (stream anchor :direction ':output :if-exists ':supersede
                                         :if-does-not-exist ':create)
            (write-string "(:authoritative-context-anchor)" stream))
          (test-conversation-inputs (conversation-load identity))
          (if existing-cache-p
              (rename-file cache saved)
              (platform-delete-directory-tree *platform* cache :validate t))
          (ensure-directories-exist blocker)
          (with-open-file (stream blocker :direction ':output :if-does-not-exist ':create)
            (write-string "Cache storage unavailable." stream))
          (unwind-protect
               (progn
                 (let ((sources (mapcar #'uiop:read-file-string
                                        (conversation-storage-pathnames identity))))
                   (test-assert
                    (equal (test-conversation-inputs (conversation-load identity))
                           '("archived" "active"))
                    "input recall is rebuilt without a writable cache")
                   (test-assert
                    (equal sources (mapcar #'uiop:read-file-string
                                           (conversation-storage-pathnames identity)))
                    "cache fallback reads preserve every authoritative source byte"))
                 (let ((new (conversation-load identity)))
                   (conversation-append-user-message new "during outage")
                   (conversation-append-summary new (make-continuation :intent "outage checkpoint"))
                   (conversation-append-user-message new "after rotation")
                   (test-assert
                    (equal (test-conversation-inputs new)
                           '("archived" "active" "during outage" "after rotation"))
                    "rotation retains complete editable history while cache publication fails")
                   (test-assert
                    (block found
                      (conversation-map-input-history
                       new (lambda (input)
                             (when (string= input "active")
                               (return-from found t))))
                      nil)
                    "fallback history streaming permits early exit")))
            (delete-file blocker)
            (when existing-cache-p
              (rename-file saved cache)))
          (test-assert
           (null (conversation-picker-metadata-read identity))
           "restored pre-outage metadata is rejected rather than returned stale")
          (let ((sources (mapcar #'uiop:read-file-string
                                 (conversation-storage-pathnames identity))))
            (test-assert
             (equal (test-conversation-inputs (conversation-load identity))
                    '("archived" "active" "during outage" "after rotation"))
             "restored cache storage supports the complete reconstruction of input recall")
            (test-assert
             (and (equal sources (mapcar #'uiop:read-file-string
                                        (conversation-storage-pathnames identity)))
                  (string= "(:authoritative-context-anchor)" (uiop:read-file-string anchor))
                  (probe-file lock)
                  (equal lock (conversation-picker-source-lock-pathname identity)))
             "reconstruction preserves source bytes, anchor bytes and persistent DATA lock"))))))
  nil)

(-> test-conversation-cache-write-failures () null)
(defun test-conversation-cache-write-failures ()
  "Reject readable stale payloads while read-only or full cache storage refuses writes."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (identity     (conversation-pathname conversation))
           (cache-root   (config :cache-root configuration))
           (failures     0))
      (conversation-append-user-message conversation "before")
      (test-conversation-inputs conversation)
      (let ((payloads (mapcar #'uiop:read-file-string
                              (conversation-picker-sidecar-pathnames identity))))
        (flet ((refuse-cache-write (name)
                 (let ((original (symbol-function name)))
                   (list name
                         (lambda (pathname &rest arguments)
                           (when (uiop:subpathp pathname cache-root)
                             (incf failures)
                             (error "Simulated read-only or full cache storage."))
                           (apply original pathname arguments))))))
          (test-call-with-function-replacements
           (mapcar #'refuse-cache-write '(snapshot-write log-write-streaming log-append))
           (lambda ()
             (conversation-append-user-message conversation "during failure")
             (test-assert
              (and (null (conversation-picker-metadata-read identity))
                   (equal payloads
                          (mapcar #'uiop:read-file-string
                                  (conversation-picker-sidecar-pathnames identity))))
              "writable DATA invalidates unchanged, still-readable CACHE payloads")
             (test-assert
              (equal (test-conversation-inputs conversation)
                     '("before" "during failure"))
              "failed payload publication returns fresh scans, never readable stale cache")
             (test-assert
              (handler-case
                  (progn
                    (conversation-map-input-history
                     conversation
                     (lambda (input)
                       (declare (ignore input))
                       (error 'simple-error :format-control "Consumer failure.")))
                    nil)
                (simple-error () t))
              "fallback history callbacks propagate their own errors")
             (conversation-append-summary conversation (make-continuation :intent "failure checkpoint"))
             (conversation-append-user-message conversation "after rotation")
             (test-assert
              (equal (test-conversation-inputs (conversation-load identity))
                     '("before" "during failure" "after rotation"))
              "readable stale history does not hide inputs retired during cache failure"))))
        (test-assert (plusp failures) "the cache fault injection exercised publication failures")
        (test-assert
         (equal (test-conversation-inputs (conversation-load identity))
                '("before" "during failure" "after rotation"))
         "restored writable cache storage rebuilds the complete input index"))))
  nil)
