(in-package #:autolith)

;;;; -- Lode Command Tests --

(-> lode-command-tests--ranked-names () list)
(defun lode-command-tests--ranked-names ()
  "Return the command name and help order of each lode operation."
  '(("lodes"         . 5)
    ("lode.info"     . 6)
    ("lode.reload"   . 7)
    ("lode.define"   . 8)
    ("lode.diff"     . 9)
    ("lode.discard" . 10)
    ("lode.commit"  . 11)
    ("lode.rollback" . 12)))

(-> test-lode-command-registration () null)
(defun test-lode-command-registration ()
  "Test that every lode operation registers one prompt command with a help rank."
  (let ((ranked (lode-command-tests--ranked-names)))
    (test-assert (= (length ranked) (length *lode-command-declarations*))
                 "one command is declared for each lode operation")
    (dolist (entry ranked)
      (let* ((name    (car entry))
             (command (application-command-find name)))
        (test-assert command (format nil "~A is registered" name))
        (when command
          (test-assert (eq (application-command-help-topic command) ':runtime)
                       (format nil "~A belongs to the runtime help section" name))
          (test-assert (eql (application-command-help-order command) (cdr entry))
                       (format nil "~A has help order ~D" name (cdr entry))))))))

(-> test-lode-command-presentation () null)
(defun test-lode-command-presentation ()
  "Test that only the lodes command presents plain text."
  (let ((declarations (copy-list *lode-command-declarations*)))
    (test-assert (= (length (lode-command-tests--ranked-names))
                    (length declarations))
                 "every lode command is declared")
    (dolist (declaration declarations)
      (let ((name (lode-command-declaration-name declaration)))
        (test-assert
         (eq (lode-command-declaration-presentation declaration)
             (if (string= name "lodes") ':text ':markdown))
         (format nil "~A uses the expected presentation" name))))))

(-> test-lode-command-missing-operation () null)
(defun test-lode-command-missing-operation ()
  "Test that a declaration without a lode operation fails registration."
  (let ((*lode-command-declarations* '()))
    (lode-command-declare
     :operation         "lode-command-tests--missing"
     :name              "lode-command-tests--missing"
     :definition-name   'lode-command-tests--missing-command
     :argument          nil
     :description       "A probe command without a lode operation."
     :tip               "Probe the registration failure."
     :busy-behavior     ':inspect
     :terminal-behavior ':shared)
    (test-assert (handler-case (progn (lode-register-commands) nil)
                   (configuration-error () t))
                 "an undeclared operation signals configuration-error")
    (test-assert (null (application-command-find "lode-command-tests--missing"))
                 "the rejected command is not registered")))

(-> test-lode-command-mixed-case-operation () null)
(defun test-lode-command-mixed-case-operation ()
  "Test that a mixed-case operation name matches its lowercase operation."
  (let ((*lode-command-declarations* '()))
    (let ((declaration
            (lode-command-declare
             :operation         "LIST"
             :name              "lode-command-tests--mixed-case"
             :definition-name   'lode-command-tests--mixed-case-command
             :argument          nil
             :description       "A probe command with a mixed-case operation."
             :tip               "Probe the operation lookup."
             :busy-behavior     ':inspect
             :terminal-behavior ':shared))
          (operation (lode-operation-find "list")))
      (test-assert (string= "list" (lode-command-declaration-operation-name declaration))
                   "the declaration stores the downcased operation name")
      (test-assert (eq declaration (lode-command-for-operation "list"))
                   "the mixed-case declaration matches its operation")
      (test-assert (eq declaration (lode-command-for-operation "LIST"))
                   "the lookup normalizes its probe")
      (let ((tool (make-instance 'lode-operation-tool
                                 :namespace   "lode"
                                 :name        "list"
                                 :description "Probe tool."
                                 :parameters  (json-object)
                                 :operation   operation)))
        (test-assert (not (tool-user-callable-p tool))
                     "the tool of a commanded operation is not user-callable")))))
