(in-package #:autolith)

;;;; -- Verbatim Portable Compaction Tail --

(defparameter *conversation-compaction-tail-characters* 32768
  "Maximum ordinary recent-tail characters retained beside a portable checkpoint.

The current user request and protocol-required call/reasoning groups are retained
even when larger. Request admission checks the resulting projection before I/O.")

(defparameter *conversation-compaction-tail-user-turns* 2
  "Maximum recent user turns considered for the ordinary verbatim tail.")

(-> conversation-compaction--checkpoint-summary-p
    (clinker-transcript:projection json-object) boolean)
(defun conversation-compaction--checkpoint-summary-p (projection item)
  "Identify checkpoints by projection metadata rather than their prose."
  (not (null (gethash item (clinker-transcript:projection-metadata-table
                            projection ':checkpoint-summary)))))

(-> conversation-compaction-portable-capture
    (conversation-compaction) (values conversation-compaction conversation))
(defun conversation-compaction-portable-capture (capture)
  "Return a portable compaction capture and a detached view for the request.

The capture contains the items selected for summarization and the plan for
retaining recent history. The request view contains the original prefix through
the last selected item, or no items if none were selected. The prefix includes
the retained user message if it precedes that boundary."
  (let* ((source     (conversation-compaction--source-items capture))
         (view       (conversation-compaction-view capture))
         (raw-view   (conversation-compaction-summary-view view source))
         (projection (conversation-projection raw-view)))
    (multiple-value-bind (summary-items tail-projection plan)
        (clinker-transcript:partition-compaction
         projection
         :maximum-size       *conversation-compaction-tail-characters*
         :maximum-user-turns *conversation-compaction-tail-user-turns*
         :measure            (lambda (item) (length (json-encode item)))
         :barrier-p          (lambda (item)
                               (or (conversation-compaction--checkpoint-summary-p projection item)
                                   (native-compaction-item-p item)))
         :pinned-p           (lambda (item)
                               (and (eq (item-role item) ':user)
                                    (not (conversation-compaction--checkpoint-summary-p projection item))))
         :repaired-output-p  #'conversation-compaction--repaired-output-p)
      (declare (ignore tail-projection))
      (let* ((last-summary-item (lastcar summary-items))
             (prefix-end
               (when last-summary-item
                 (1+ (position last-summary-item source :test #'eq :from-end t)))))
        (values
         (make-instance
          'conversation-compaction
          :conversation    (conversation-compaction--conversation capture)
          :view            (conversation-compaction-summary-view view summary-items)
          :source-items    source
          :plan            plan
          :cutoff-sequence (conversation-compaction-cutoff-sequence capture))
         (conversation-compaction-summary-view
          raw-view (when prefix-end (subseq source 0 prefix-end))))))))
