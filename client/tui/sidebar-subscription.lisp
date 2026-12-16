(in-package #:autolith)

(-> world-client-sidebar (t) (values t t))
(defun world-client-sidebar (connection)
  "Start a sidebar and subscribe to world changes. Return the sidebar and the subscription route."
  (let ((panel (world-sidebar-create
                (lambda (method fields) (world-mux-call connection method :fields fields))))
        (route nil))
    ;; Wait for the first screen layout before requesting catalogue pages.
    (screen-panel-set-visible panel nil)
    (world-sidebar-start panel)
    (unwind-protect
         (progn
           (setf route
                 (world-mux-subscribe
                  connection :topics           '(:world-changed)
                             :prepare-function (lambda (cut)
                                                 (unless (eq (getf cut :status) ':resumed)
                                                   (world-sidebar-invalidate panel nil)))
                             :event-function   (lambda (event)
                                                 (world-sidebar-invalidate panel (getf (getf (rest event) :data) :domains)))
                             :close-function   (lambda (reason)
                                                 (declare (ignore reason))
                                                 (world-sidebar-disconnected panel))))
           (values panel route))
      (unless route (world-sidebar-stop panel)))))
