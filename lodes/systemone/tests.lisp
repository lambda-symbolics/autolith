(in-package #:autolith)

;;;; -- System One Permission Tests --

(-> systemone-tests/response (string t &optional string) string)
(defun systemone-tests/response (choice probability &optional (type "choice"))
  "Return a decision response with a separate confidence score."
  (json-encode
   (json-object "answers"
                (json-object "decision"
                             (json-object "type" type "choice" choice "confidence" 1
                                          "probabilities" (json-object "full" probability))))))

(-> test-systemone-permissions () null)
(defun test-systemone-permissions ()
  "Test that only an active classifier can grant access through the selected service."
  (with-test-configuration (configuration root)
    (with-test-environment ((*openrouter-environment-variable* "fixture"))
      (let ((application  (make-instance 'application
                                         :configuration    configuration
                                         :permission-state (permissions-load configuration)
                                         :provider         (make-instance 'rlm-inference-test-provider :results nil)))
            (reply        (systemone-tests/response "full" 0.8d0))
            (status       200)
            (before-reply nil)
            (requests     nil))
        (setf (config :classifier-model configuration) "lode:autolith-systemone/ollama/d3:2b")
        (flet ((request (url &key method headers content max-redirects &allow-other-keys)
                 (push (list url method max-redirects (rest (assoc "Authorization" headers :test #'string-equal))
                             (json-decode content)) requests)
                 (when before-reply (funcall before-reply))
                 (values reply status))
               (classify (&optional (command "make"))
                 (application/model-command-permission application command root)))
          (test-call-with-function-replacements
           (list (list 'dexador:request #'request)
                 (list 'application/current-user-instructions
                       (lambda (app) (declare (ignore app)) (values "Build the project." nil))))
           (lambda ()
             (test-assert (and (eq (classify) ':deny) (null requests)) "An inactive selection denies locally.")
             (let ((run (lode-activate "autolith-systemone" :configuration configuration)))
               (unwind-protect
                    (progn
                      (test-assert (eq (classify) ':full-access) "The threshold includes 0.8.")
                      (destructuring-bind (url method redirects authorization request) (first requests)
                        (let ((state    (json-get request "state"))
                              (question (json-get (json-get request "questions") "decision")))
                          (test-assert
                           (and (equal url "http://127.0.0.1:11434/v1/systemone") (eq method ':post)
                                (zerop redirects) (null authorization) (equal (json-get request "model") "d3:2b")
                                (equal (json-get state "user_instructions") "Build the project.")
                                (equal (json-get state "working_directory") (namestring root))
                                (equal (json-get state "command") "make")
                                (equal (json-get question "type") "choice")
                                (equal (json-get question "instructions") *permissions-model-decision-guidance*))
                           "Ollama receives separate state and policy without a key.")))
                      (setf (config :classifier-model configuration)
                            "lode:autolith-systemone/openrouter/~typesafe/jev-latest")
                      (test-assert (eq (classify) ':full-access) "The hosted model can authorize the same operation.")
                      (destructuring-bind (url method redirects authorization request) (first requests)
                        (test-assert
                         (and (equal url "https://openrouter.ai/api/v1/decisions") (eq method ':post)
                              (zerop redirects) (equal authorization "Bearer fixture")
                              (equal (json-get request "model") "~typesafe/jev-latest"))
                         "A change of model requires a fresh authenticated decision."))
                      (dolist (response (list (systemone-tests/response "deny" 1)
                                              (systemone-tests/response "full" 1 "refusal")
                                              (systemone-tests/response "full" 0.79d0)
                                              (systemone-tests/response "full" 2)
                                              (systemone-tests/response "full" nil)
                                              "invalid"))
                        (setf reply response)
                        (test-assert (eq (permissions-model-classify-command "make" root :configuration configuration)
                                         ':deny)
                                     "An invalid or insufficient choice denies even with high confidence."))
                      (setf reply (systemone-tests/response "full" 1) status 302)
                      (test-assert (eq (permissions-model-classify-command "make" root :configuration configuration)
                                       ':deny)
                                   "A redirect cannot grant access.")
                      (setf status       200
                            before-reply (lambda () (lode-deactivate run)))
                      (test-assert (eq (classify "make test") ':deny)
                                   "A grant that arrives after deactivation is discarded."))
                 (when (eq (autolith-manager:run-status run) ':active)
                   (lode-deactivate run))))
             (test-assert (eq (classify) ':deny) "Deactivation invalidates the cached grant.")))))))
  nil)

(define-test-suite systemone
  test-systemone-permissions)
