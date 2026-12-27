(require :asdf)

;;; Build the platform helper.
#+(or linux darwin freebsd netbsd openbsd)
(let ((variables '("CL_EXEC_SANDBOX_PROCESS_GROUP_HELPER"
                   #+linux "CL_EXEC_SANDBOX_HELPER")))
  (unless (every (lambda (variable)
                   (let ((path (uiop:getenv variable)))
                     (and path (plusp (length path)) (probe-file path))))
                 variables)
    (let* ((system-root (asdf:system-source-directory :cl-exec-sandbox))
           (builder     (merge-pathnames "scripts/build-helper" system-root)))
      (unless (probe-file builder)
        (error "cl-exec-sandbox helper builder is missing at ~A." builder))
      (uiop:run-program (list "/usr/bin/env" "bash" (namestring builder))
                        :output       ':interactive
                        :error-output ':interactive))))

#-(or linux darwin freebsd netbsd openbsd)
(format t "~&Skipping the cl-exec-sandbox native helper on this platform.~%")
