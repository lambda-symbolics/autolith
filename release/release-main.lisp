(in-package #:autolith)

;;;; -- Release Archive Entry --

(-> release-archive-main (&key (:aui-stage (option (or string pathname)))) null)
(defun release-archive-main (&key (aui-stage (uiop:getenv "AUTOLITH_RELEASE_AUI_STAGE")))
  "Build the release archive of this source tree into the directory given on the command line.

The directory defaults to dist/ in the source tree. AUI-STAGE defaults to
AUTOLITH_RELEASE_AUI_STAGE. A nonempty value names an absolute AUI stage."
  (let ((arguments   (uiop:command-line-arguments))
        (source-root (asdf:system-source-directory :autolith)))
    (when (rest arguments)
      (error 'configuration-error
             :message "Usage: script/build-release [DIRECTORY]"))
    (release-archive-build
     :source-root      source-root
     :aui-stage        (unless (equal aui-stage "") aui-stage)
     :output-directory (if (first arguments)
                           (pathname (first arguments))
                           (merge-pathnames "dist/" source-root))))
  nil)
