(in-package #:autolith)

(-> test-structural-lsp-proposal-isolation () null)
(defun test-structural-lsp-proposal-isolation ()
  "Test that structural and semantic proposals have independent retention and consumption."
  (structural-tests--fixture
   (lambda (configuration registry context commands)
     (declare (ignore registry commands))
     (let* ((root                           (config :working-directory configuration))
            (source                         (test-write-text (merge-pathnames "source.js" root) "foo(1);"))
            (revision                       (structural-tests--revision context "workspace:source.js"))
            (structural-proposal            (structural-tests--call
                                             context "rewrite"
                                             (structural-tests--arguments revision :replacement "bar($A)")))
            (*lsp-semantic-maximum-entries* 1)
            (semantic-state                 (make-instance 'lsp-semantic-state))
            (semantic-client                (lsp-client-tests--client root))
            (semantic-edit                  (json-object "changes"
                                                         (json-object (cl-lsp:lsp-path-uri source)
                                                                      (vector (lsp-semantic-tests--text-edit 0 3 "semantic")))))
            (old-identifier                 (lsp-semantic--store
                                             semantic-state context
                                             (lsp-semantic-tests--proposal context semantic-client semantic-edit)))
            (semantic-identifier            (lsp-semantic--store
                                             semantic-state context
                                             (lsp-semantic-tests--proposal context semantic-client semantic-edit))))
       (test-assert (test-signals-p '(or lsp-error cl-resources:resource-error tool-error)
                      (lambda () (lsp-semantic--find semantic-state context
                                                    :identifier old-identifier :kind ':proposal)))
                    "semantic choices enforce their independent entry budget")
       (structural-tests--call context "apply" (json-object "proposal" (json-get structural-proposal "proposal")))
       (test-assert (equal semantic-identifier
                           (edit-proposal-identifier
                            (lsp-semantic--find semantic-state context
                                                :identifier semantic-identifier :kind ':proposal)))
                    "structural consumption does not consume retained semantic choices"))))
  nil)

(define-test-suite "structural-lsp"
  test-structural-lsp-proposal-isolation)
