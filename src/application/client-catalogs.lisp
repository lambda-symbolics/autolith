(in-package #:autolith)

;;;; -- Native Operation Catalog and Invocation --

(-> application-client-catalog--operation-schema (application-operation) t)
(defun application-client-catalog--operation-schema (operation)
  "Return the native argument schema for OPERATION."
  (if (typep operation 'application-tool-operation)
      (if-let ((schema (tool-parameters (application-operation-backend operation))))
        (application-client--json-data schema)
        (json-object "type" "object"))
      (list :type  :list
            :items (list :type :any))))

(-> application-client-catalog--operation-row (application-operation boolean) list)
(defun application-client-catalog--operation-row (operation busy-p)
  "Return the native metadata for OPERATION and whether the operation can be admitted."
  (let ((command (and (typep operation 'application-command-operation)
                      (application-operation-backend operation))))
    (list :name            (application-operation-name operation)
          :kind            (application-operation-kind operation)
          :description     (application-operation-description operation)
          :argument-schema (application-client-catalog--operation-schema operation)
          :admitted-p      (or (not busy-p) (application-client-operation-queueable-p operation))
          :accepts-empty-p (and command
                                (not (eq (application-command-terminal-behavior command)
                                         ':exclusive-without-arguments)))
          :argument-hint   (and command (application-command-argument command))
          :help            (and command (application-command-tip command))
          :choices         (and command (copy-list (application-command-static-options command)))
          :aliases         (and command (copy-list (application-command-aliases command))))))

(-> application-client-operations (application) list)
(defun application-client-operations (application)
  "Return the registered operations available for headless invocation."
  (let* ((controller (application-input-controller application))
         (busy-p     (and controller (application-input-controller-busy-p controller))))
    (list :items (loop for operation in (application-operation-list application)
                       when (application-client-operation-admitted-p operation)
                         collect (application-client-catalog--operation-row operation busy-p)))))

(-> application-client--tool-arguments (list) json-object)
(defun application-client--tool-arguments (arguments)
  "Decode unique string keys and native JSON values into one tool argument object."
  (unless (evenp (length arguments))
    (error 'application-client-invalid-argument :message "Tool arguments require unique string keys."))
  (let ((object (json-object)))
    (loop for (key value) on arguments by #'cddr
          do (unless (and (non-empty-string-p key) (not (nth-value 1 (gethash key object))))
               (error 'application-client-invalid-argument :message "Tool arguments require unique string keys."))
             (setf (gethash key object)
                   (cond
                     ((null value)
                      (json-false))
                     ((eq value ':null)
                      nil)
                     (t
                      value))))
    (application-client--json-data object)))

(-> application-client--read-invocation (string) (option list))
(defun application-client--read-invocation (input)
  "Read one parenthesized operation without evaluating the source."
  (when (input-lisp-p input)
    (handler-case
        (let ((form (with-standard-io-syntax
                      (let ((*package* (find-package '#:autolith)))
                        (self-read-form input :read-eval nil)))))
          (when (and (consp form) (proper-list-p form) (symbolp (first form)))
            form))
      (error ()
        nil))))

(-> application-client--source-argument (t) t)
(defun application-client--source-argument (argument)
  "Return a literal command argument without evaluating Lisp."
  (unless (typep argument '(or string number character pathname keyword boolean))
    (error 'application-client-invalid-argument
           :message "Use literal command arguments or submit the source for Lisp evaluation."))
  argument)

(-> application-client-invoke
    (application &key (:operation (option string)) (:arguments list) (:input (option string))
                      (:admit-function (option function))) t)
(defun application-client-invoke (application &key operation (arguments nil arguments-p) input admit-function)
  "Decode one operation and return the result of admitting it as channel work."
  (unless (or (and input (not operation) (not arguments-p))
              (and operation arguments-p (not input)))
    (error 'application-client-invalid-argument
           :message "Provide input or an operation name and arguments."))
  (unless admit-function
    (error 'application-client-operation-unavailable))
  (let* ((form    (and input (application-client--read-invocation input)))
         (name    (or operation (and form (string-downcase (symbol-name (first form))))))
         (backend (if name
                      (application-client-operation-find application name)
                      (error 'application-client-invalid-argument
                             :message "Input must contain one registered command.")))
         (decoded (cond
                    ((typep backend 'application-command-operation)
                     (let* ((command   (application-operation-backend backend))
                            (arguments (if form
                                           (mapcar #'application-client--source-argument (rest form))
                                           (mapcar #'application-client--command-value arguments))))
                       (when (and (eq (application-command-definition-name command)
                                      'application--builtin-settings-command)
                                  (rest arguments)
                                  (typep (first arguments) '(or string symbol)))
                         (setf (second arguments)
                               (application-client--setting-value (first arguments) (second arguments))))
                       (application-operation--command-invocation command arguments)))
                    (input
                     (error 'application-client-invalid-argument
                            :message "Call a tool by name with structured arguments."))
                    (t
                     (application-client--tool-arguments arguments)))))
    (unless (application-client-operation-admitted-p backend decoded)
      (error 'application-client-operation-unavailable))
    (funcall admit-function backend decoded :queue-p (application-client-operation-queueable-p backend decoded))))

(-> application-client-input-complete-type (application string) list)
(defun application-client-input-complete-type (application input)
  "Classify INPUT and report whether it requires more text."
  (let* ((prefix (input-async-lisp-prefix-length input))
         (source (if prefix (subseq input prefix) input))
         (lisp-p (or prefix (input-lisp-p input)))
         (form   (and (not prefix) (application-client--read-invocation input)))
         (kind   (cond
                   ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) input)))
                    ':empty)
                   ((and form (typep (application-operation-find application (first form))
                                     'application-command-operation))
                    ':command)
                   (lisp-p
                    ':lisp)
                   (t
                    ':message))))
    (list :type kind :complete-p (not (and lisp-p (application-lisp-input-incomplete-p source))))))

(-> application-client--operation-completions (application string) (values list string))
(defun application-client--operation-completions (application prefix)
  "Return admitted entries matching PREFIX and their registry revision."
  (with-extension-registry-transaction
    (let* ((operations (remove-if-not #'application-client-operation-admitted-p
                                      (application-operation-list application :include-aliases-p t)))
           (entries    (mapcar #'application-operation-completion-entry operations))
           (names      (make-hash-table :test 'equal))
           (query      (string-downcase prefix)))
      (dolist (entry entries)
        (setf (gethash (getf entry :name) names) t))
      (let ((options (remove-if-not
                      (lambda (entry) (gethash (getf entry :primary) names))
                      (application-operation--command-option-completion-entries))))
        (values (loop for row in (append entries options)
                      when (uiop:string-prefix-p query (string-downcase (getf row :name)))
                        collect row)
                (application-client--completion-revision application))))))

(-> application-client--completion-prefix (list (integer 0)) string)
(defun application-client--completion-prefix (rows end)
  "Return a digest of the ordered names in ROWS before END."
  (let ((digest (ironclad:make-digest ':sha256)))
    (loop for row in rows
          repeat end
          do (let ((name (getf row :name)))
               (ironclad:update-digest digest (utf8-string-to-octets (format nil "~D:" (length name))))
               (ironclad:update-digest digest (utf8-string-to-octets name))))
    (ironclad:byte-array-to-hex-string (ironclad:produce-digest digest))))

(-> application-client--completion-items (list (integer 0)) list)
(defun application-client--completion-items (rows count)
  "Return COUNT portable entries from ROWS."
  (loop for row in rows repeat count
        collect (list :name        (getf row :name)
                      :argument    (getf row :argument)
                      :description (getf row :description)
                      :primary     (getf row :primary))))

(-> application-client-complete
    (application &key (:input string) (:cursor (option integer)) (:kind (option keyword))
                      (:offset (option integer)) (:limit (option integer)) (:revision (option string))
                      (:request-id (option (integer 1 #xffffffffffffffff)))) list)
(defun application-client-complete
    (application &key input cursor kind offset limit revision request-id)
  "Return a completion page without clipping names or descriptions.

OFFSET counts raw ranked paths for path queries and matching rows otherwise.
REVISION identifies the preceding path or mention prefix. A changed prefix
starts a replacement page at offset zero. LIMIT defaults to 64."
  (let ((end    (or cursor (length input)))
        (offset (or offset 0))
        (limit  (or limit 64)))
    (unless (<= 0 end (length input))
      (error 'application-client-invalid-argument :message "The completion cursor is outside the input."))
    (unless (and (<= 0 offset) (<= 1 limit) (<= (+ offset limit) #xffffffff))
      (error 'application-client-invalid-argument :message "Invalid completion window."))
    (let ((query (subseq input 0 end)))
      (multiple-value-bind (rows catalogue-revision more-p)
          (case kind
            (:path
             (multiple-value-bind (paths more-p)
                 (application-path--search-window application query :limit (+ offset limit))
               (values (mapcar (lambda (path) (list :name path)) paths) nil more-p)))
            (:mention
             (values (funcall (application-world-mention-function (application-configuration application))
                              (string-left-trim "@" query)) nil nil))
            (otherwise
             (application-client--operation-completions application query)))
        (let ((prefix-p (member kind '(:path :mention))))
          (when (and prefix-p revision
                     (not (equal revision (application-client--completion-prefix rows offset))))
            (setf offset 0))
          (let ((eligible nil)
                (consumed offset))
            (loop for row in (nthcdr offset rows)
                  for index from offset
                  do (setf consumed (1+ index))
                  when (or (not (eq kind ':path))
                           (application-path--query-match-p (getf row :name) query))
                    collect (cons row consumed) into matches
                    and count t into matched
                  when (>= matched limit)
                    do (return (setf eligible matches))
                  finally (setf eligible matches))
            (when (and more-p (= consumed offset))
              (error 'application-client-unavailable :reason "The path search did not advance."))
            (let* ((count (length eligible))
                   (page  (mapcar #'first eligible)))
              (loop
                for through = (if (= count (length eligible))
                                  consumed
                                  (if (plusp count) (rest (nth (1- count) eligible)) offset))
                for next = (when (or more-p (nthcdr through rows) (< count (length eligible))) through)
                for token = (if prefix-p
                                (application-client--completion-prefix rows through)
                                catalogue-revision)
                for reply = (list :items (application-client--completion-items page count)
                                  :offset offset :revision token :next-offset next)
                do (handler-case
                       (progn
                         (world-frame-size (list :reply :id (or request-id #xffffffffffffffff) :result reply))
                         (return reply))
                     (world-frame-error ()
                       (when (<= count 1)
                         (error 'application-client-invalid-argument
                                :message "A completion entry exceeds the frame limits."))
                       (setf count (max 1 (floor count 2)))))))))))))
