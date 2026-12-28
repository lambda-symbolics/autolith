(in-package #:autolith)

;;;; -- Resumed Conversation Notice --

(defparameter *resume-context-instruction*
    "Autolith resumed this conversation from disk. If earlier work is unfinished, inspect job.continuity to classify it. Reattach owned live jobs or reconstruct compatible saved worker images where appropriate. Restart only explicitly safe specifications. Do not replay side effects without explicit authority and a fresh deduplication claim. Use ordinary job operations for currently owned jobs and job.get for durable completed child results."
  "The continuity instructions for the first ordinary request after a resume.")

(-> resume-context (request-context) (option context-contribution))
(defun resume-context (request)
  "Return the pending resume notice once, on the first ordinary request."
  (let ((conversation (request-context-conversation request)))
    (when (and (not (request-context-compaction-p request))
               (conversation-resume-notice-pending-p conversation))
      (setf (conversation-resume-notice-pending-p conversation) nil)
      (make-context-contribution
       :identifier        "resumed-conversation"
       :instruction       *resume-context-instruction*
       :priority          60
       :lifetime          ':next-request
       :class             ':mandatory
       :deduplication-key "resumed-conversation"))))

(register-context-contributor "resumed-conversation"
                              'resume-context
                              :source ':built-in)
