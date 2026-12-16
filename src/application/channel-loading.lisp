(in-package #:autolith)

(define-condition channel-loading-progress (condition)
  ((step :initarg :step :reader channel-loading-progress-step :type (integer 1 6)
         :documentation "The loading milestone currently in progress.")
   (description :initarg :description :reader channel-loading-progress-description :type string
                :documentation "The operation currently in progress."))
  (:documentation "An optional notification of actual channel-opening work."))

(-> channel-loading-report ((integer 1 6) string) null)
(defun channel-loading-report (step description)
  "Notify interested callers of loading STEP and DESCRIPTION."
  (signal 'channel-loading-progress :step step :description description)
  nil)
