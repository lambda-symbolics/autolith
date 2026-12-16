(in-package #:autolith)

;;;; -- Release Archive Entry --

(-> release-archive-main () null)
(defun release-archive-main ()
  "Build the release archive of this source tree into the directory given on the command line.

The directory defaults to dist/ in the source tree."
  (let ((arguments   (uiop:command-line-arguments))
        (source-root (asdf:system-source-directory :autolith)))
    (when (rest arguments)
      (error 'configuration-error
             :message "Usage: script/build-release [DIRECTORY]"))
    (release-archive-build
     :source-root      source-root
     :output-directory (if (first arguments)
                           (pathname (first arguments))
                           (merge-pathnames "dist/" source-root))))
  nil)
