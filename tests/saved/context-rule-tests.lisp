(in-package #:autolith)

;;;; -- Persistent Saved Context Rule Boundaries --

(-> saved-context-rule-tests--rule (string string) list)
(defun saved-context-rule-tests--rule (id instruction)
  "Return a turn-lifetime saved rule plist with ID and INSTRUCTION."
  (list :id id :when '(:languages ("common-lisp")) :instruction instruction
        :priority 10 :lifetime ':turn))

(-> test-saved-context-rule-scope-and-precedence () null)
(defun test-saved-context-rule-scope-and-precedence ()
  "Exercise global/workspace isolation and workspace ID precedence."
  (with-test-configuration (configuration root)
    (let* ((workspace  (configuration-copy configuration :working-directory root))
           (other-root (test-make-temporary-root root))
           (other      (configuration-copy configuration :working-directory other-root)))
      (saved-context-rule-tests--write-rules
       workspace ':workspace (list (saved-context-rule-tests--rule "same" "Workspace")))
      (saved-context-rule-tests--write-rules
       workspace ':global (list (saved-context-rule-tests--rule "same" "Global")))
      (test-assert (equal '("same") (mapcar (lambda (r) (getf r ':id))
                                            (context-rule-saved workspace)))
                   "workspace rules override global IDs")
      (test-assert (string= "Global"
                            (getf (first (context-rule-saved other)) ':instruction))
                   "workspace files are isolated by canonical directory")))
  nil)

(-> test-saved-context-rule-corruption-is-reported () null)
(defun test-saved-context-rule-corruption-is-reported ()
  "Reject malformed existing data without treating it as an empty collection."
  (with-test-configuration (configuration)
    (let ((path (context-rule-saved-path configuration ':global)))
      (ensure-directories-exist path)
      (with-open-file (stream path :direction ':output :if-exists ':supersede
                             :if-does-not-exist ':create :external-format ':utf-8)
        (write-string "(progn (format t \"unsafe\"))" stream))
      (test-assert (handler-case
                       (progn (context-rule-saved configuration) nil)
                     (context-rule-corruption-error () t))
                   "corrupt saved data signals a typed error")))
  nil)

(defparameter *saved-context-rule-tests-read-evaluated-p* nil
  "Whether an unsafe persisted reader form ran during a storage test.")

(-> saved-context-rule-tests--write-form (pathname t &key (:raw-p boolean)) null)
(defun saved-context-rule-tests--write-form (pathname form &key raw-p)
  "Write a readable FORM, or raw reader input when RAW-P is true."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction ':output :if-exists ':supersede
                          :if-does-not-exist ':create :external-format ':utf-8)
    (if raw-p
        (write-string form stream)
        (let ((*print-readably* t))
          (write form :stream stream))))
  nil)

(-> saved-context-rule-tests--write-rules (configuration keyword list) null)
(defun saved-context-rule-tests--write-rules (configuration scope rules)
  "Write RULES as the saved rule collection of SCOPE."
  (saved-context-rule-tests--write-form
   (context-rule-saved-path configuration scope)
   (list :context-rules :version *context-rule-saved-version* :rules rules)))

(-> saved-context-rule-tests--instructions (configuration conversation) list)
(defun saved-context-rule-tests--instructions (configuration conversation)
  "Return advice actually selected by the ordinary request resolver."
  (mapcar #'context-contribution-instruction
          (context-delivery-contributions
           (context-resolve-request configuration conversation #()))))

(-> test-saved-context-rule-resolution-boundaries () null)
(defun test-saved-context-rule-resolution-boundaries ()
  "Deliver live saved output rules through the shared resolver budget and lifecycle."
  (with-test-configuration (configuration root)
    (let* ((configuration          (configuration-copy configuration :working-directory root))
           (conversation           (conversation-create configuration))
           (*context-contributors* nil)
           (*context-resolver*     (cl-llm-provider-api:make-context-resolver))
           (rule                   (list :id "output" :when '(:output-contains ("distinctive output"))
                                         :instruction "Saved output advice.")))
      (register-context-contributor "saved-test" #'context-rule-saved-contributions)
      (saved-context-rule-tests--write-rules configuration ':workspace (list rule))
      (test-assert (null (saved-context-rule-tests--instructions configuration conversation))
                   "saved output predicates require observed assistant evidence")
      (conversation-append-provider-item
       conversation (json-object "type" "message" "role" "assistant"
                                 "content" (vector (json-object "type" "output_text"
                                                                "text" "Distinctive output"))))
      (test-assert (equal '("Saved output advice.")
                           (saved-context-rule-tests--instructions configuration conversation))
                   "a saved literal trigger delivers advice on the next request")
      (setf (getf rule :instruction) "Replacement advice.")
      (saved-context-rule-tests--write-rules configuration ':workspace (list rule))
      (test-assert (equal '("Replacement advice.")
                           (saved-context-rule-tests--instructions configuration conversation))
                   "a changed rule file is visible to the live resolver")
      (let ((*context-advice-token-budget* 0))
        (test-assert (null (saved-context-rule-tests--instructions configuration conversation))
                     "saved advice uses the ordinary shared token budget"))
      (test-assert (null (context-rule-saved-contributions
                          (make-instance 'request-context :configuration configuration
                                         :conversation conversation :tool-namespaces #()
                                         :compaction-p                   t)))
                   "compaction excludes saved advisory rules")))
  nil)

(-> test-saved-context-rule-corrupt-input-boundaries () null)
(defun test-saved-context-rule-corrupt-input-boundaries ()
  "Reject unsafe reader input, invalid record shapes and duplicate rule IDs."
  (with-test-configuration (configuration)
    (let ((path                                        (context-rule-saved-path configuration ':global))
          (*saved-context-rule-tests-read-evaluated-p* nil))
      (saved-context-rule-tests--write-form
       path "#.(progn (setf autolith::*saved-context-rule-tests-read-evaluated-p* t) nil)"
       :raw-p t)
      (test-assert (handler-case (progn (context-rule-saved configuration) nil)
                     (context-rule-corruption-error () t))
                   "reader evaluation syntax is rejected")
      (test-assert (not *saved-context-rule-tests-read-evaluated-p*)
                   "persisted input cannot execute reader code")
      (dolist (form (list '(:context-rules :version 1 :bogus nil)
                         '(:context-rules :version 1 :rules 7)
                         '(:context-rules :version 1 :rules nil :rules nil)
                         '(:context-rules :version 99 :rules nil)
                         (list :context-rules :version 1
                               :rules         (list (saved-context-rule-tests--rule "x" "one")
                                                    (saved-context-rule-tests--rule "x" "two")))))
        (saved-context-rule-tests--write-form path form)
        (test-assert (handler-case (progn (context-rule-saved configuration) nil)
                       (context-rule-corruption-error () t))
                     "malformed collections are rejected as corruption"))))
  nil)
