(in-package #:autolith)

(pushnew "client/shared/" *runtime-source-directories* :test #'equal)

;;;; -- Panel Lifecycle --

(defgeneric screen-panel-refresh (panel)
  (:documentation "Gather PANEL's current content and return whether it changed since the last call."))

(defgeneric screen-panel-set-visible (panel visible-p)
  (:documentation "Set whether the screen displays PANEL."))

(defmethod screen-panel-set-visible ((panel t) visible-p)
  "Leave PANEL unchanged if it has no visibility state."
  (declare (ignore visible-p))
  nil)
