(in-package #:autolith)

;;;; -- Resumed Conversation Notice Tests --

(-> resume-context-tests--contribution
    (configuration conversation)
    (option context-contribution))
(defun resume-context-tests--contribution (configuration conversation)
  "Return the resumed-conversation contribution for CONVERSATION, if active."
  (find "resumed-conversation"
        (context-delivery-contributions
         (context-resolve-request configuration conversation #()))
        :key  #'context-contribution-identifier
        :test #'string=))

(-> test-resume-context () null)
(defun test-resume-context ()
  "Test that only the first ordinary request after resuming prior work gets a notice."
  (with-test-configuration (configuration)
    (let ((child
            (conversation-create configuration
                                 :identifier        "resume-note"
                                 :parent-identifier "parent"
                                 :agent-name        "child"))
          (*context-contributors*        nil)
          (*context-last-deliveries*     (make-hash-table :test #'equal))
          (*context-last-delivery-order* nil))
      (register-context-contributor "resumed-conversation" 'resume-context :source ':built-in)
      (conversation-append-record child (list :configuration
                                              :model            (conversation-model child)
                                              :reasoning-effort (conversation-reasoning-effort child)))
      (conversation-append-inherited-reference child "parent" nil)
      (dolist (phase '(:fresh :resumed))
        (let ((loaded (conversation-load-by-id configuration "resume-note")))
          (conversation-append-user-message loaded "Check the task" :automatic-p t)
          (test-assert (zerop (conversation-user-turn-count loaded))
                       "Automatic work does not advance the user turn count.")
          (test-assert (null (context-delivery-contributions
                              (context-resolve-request configuration loaded #() :compaction-p t)))
                       "Compaction does not deliver the resume notice.")
          (let ((notice (resume-context-tests--contribution configuration loaded)))
            (test-assert (if (eq phase ':fresh)
                             (null notice)
                             (and notice (eq (context-contribution-lifetime notice) ':next-request)))
                         (format nil "The first ordinary request has the wrong notice in phase ~A." phase)))
          (dotimes (index 2)
            (let ((id (format nil "~A-~D" phase index)))
              (conversation-append-provider-item
               loaded (json-object "type" "function_call" "call_id" id "namespace" "job"
                                   "name" "continuity" "arguments" "{\"action\":\"list\"}"))
              (conversation-append-tool-result loaded id
                                               :tool-name "job.continuity"
                                               :output    "[]"
                                               :success-p t)
              (test-assert (null (resume-context-tests--contribution configuration loaded))
                           "A successful tool call must not repeat the notice.")))))))
  nil)
