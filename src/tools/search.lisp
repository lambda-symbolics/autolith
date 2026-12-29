(in-package #:autolith)

;;;; -- Search Tool Configuration --

(defparameter *fff-source-commit*
  "9a7b1c8fc1d20236a255bf3ddb24eeb761bd6bd9"
  "The reviewed fff v0.11.0 source revision built by Autolith bootstrap.")

(defparameter *search-default-result-limit* 20
  "The default number of fff results returned to the model.")

(defparameter *search-maximum-result-limit* 100
  "The largest fff result page returned to the model.")

(defclass search-tool (workspace-tool)
  ((engine
    :initarg       :engine
    :reader        search-tool-engine
    :type          worker
    :documentation "The isolated clifff worker shared by one tool registry."))
  (:documentation "A workspace search operation backed by an isolated fff index."))

(defclass search-files-tool (search-tool)
  ()
  (:documentation "Fuzzy-search indexed workspace file paths."))

(defclass search-glob-tool (search-tool)
  ()
  (:documentation "Filter indexed workspace file paths by one literal glob."))

(defclass search-content-tool (search-tool)
  ()
  (:documentation "Search indexed workspace file contents."))

(-> search--validated-library-path (configuration) pathname)
(defun search--validated-library-path (configuration)
  "Return CONFIGURATION's private fff library path after clifff verifies the pinned revision.

AUTOLITH_FFF_LIBRARY overrides the library path; the Nix package uses this override."
  (let ((override (uiop:getenv "AUTOLITH_FFF_LIBRARY")))
    (handler-case
        (platform-truename
         *platform*
         (fff-library-locate (merge-pathnames "native/fff/" (config :data-root configuration))
                             *fff-source-commit*
                             :override (and (non-empty-string-p override)
                                            (pathname override))))
      (clifff-error (condition)
        (error 'search-error
               :message   (format nil "~A Run ~A."
                                  condition
                                  (merge-pathnames "script/bootstrap"
                                                   (config :source-root configuration)))
               :operation ':load
               :pathname  (clifff-error-pathname condition)
               :cause     nil)))))


;;;; -- Tool Arguments --

(-> search-tool--common-content-options (json-object) list)
(defun search-tool--common-content-options (arguments)
  "Return validated keyword options shared by content search tools."
  (list :file-offset
        (tool-integer-argument arguments "file-offset" :fallback 0 :maximum #xffffffff)
        :maximum-results
        (tool-integer-argument
         arguments
         "max-results"
         :fallback *search-default-result-limit*
         :minimum  1
         :maximum  *search-maximum-result-limit*)
        :maximum-matches-per-file
        (tool-integer-argument arguments "max-matches-per-file" :fallback 20 :minimum 1 :maximum 100)
        :context-lines
        (tool-integer-argument arguments "context" :fallback 0 :maximum 10)))


;;;; -- Dependency Source Search --

(-> search-tool--asdf-content
    (tool-context string list &key (:file-offset integer) (:maximum-results integer)
                                  (:maximum-matches-per-file integer) (:context-lines integer))
    string)
(defun search-tool--asdf-content
    (context root patterns &key file-offset maximum-results maximum-matches-per-file context-lines)
  "Search the declared files of ROOT in URI order and return one page of literal matches."
  (multiple-value-bind (scheme identifier) (resource-uri-parse root)
    (unless (string= scheme "asdf")
      (error 'tool-error :message "Use asdf:SYSTEM as the search root."))
    (resource-check-readable-scheme root scheme)
    (let* ((primary   (string-right-trim "/" (workspace-file--decode-identifier scheme identifier)))
           (files     (asdf-source-files primary))
           (directory (uiop:native-namestring (asdf-source-root (first files))))
           (allowed   (workspace-tool-path context directory :tool-name "search.content"))
           (*workspace-tool-readable-roots* (list allowed))
           (searched  0)
           (matches   nil)
           (truncated nil))
      (loop for file in (nthcdr (min file-offset (length files)) files)
            while (< (length matches) maximum-results)
            do (incf searched)
               (multiple-value-bind (rows more-p)
                   (search-tool--source-matches (resource-observe file context) patterns
                                                :limit maximum-matches-per-file :context-lines context-lines)
                 (when more-p
                   (push (resource-uri file) truncated))
                 (setf matches (nconc matches rows))))
      (let ((next (+ file-offset searched)))
        (clifff:render-content-result
         (list :count                    (length matches)
               :matches                  matches
               :searched                 searched
               :eligible                 (length files)
               :total-files              (length files)
               :maximum-matches-per-file maximum-matches-per-file
               :truncated-paths          (nreverse truncated)
               :next-file-offset         (if (< next (length files)) next 0)))))))

(-> search-tool--source-matches
    (text-resource-observation list &key (:limit integer) (:context-lines integer))
    (values list boolean))
(defun search-tool--source-matches (observation patterns &key limit context-lines)
  "Return the first LIMIT matching lines of OBSERVATION and whether any matches were omitted."
  (let ((lines   (text-resource-observation-lines observation))
        (matches nil))
    (flet ((context (start end)
             (loop for index from (max 0 start) below (min (length lines) end)
                   collect (aref lines index))))
      (loop for line across lines
            for index from 0
            for column = (loop with best = nil
                               for pattern in patterns
                               for position = (search pattern line)
                               when (and position (or (not best) (< position best)))
                                 do (setf best position)
                               finally (return best))
            when column
              do (when (zerop limit)
                   (return-from search-tool--source-matches (values (nreverse matches) t)))
                 (push (list :path           (resource-observation-uri observation)
                             :line-number    (1+ index)
                             :column         column
                             :line-content   line
                             :context-before (context (- index context-lines) index)
                             :context-after  (context (1+ index) (+ index 1 context-lines)))
                       matches)
                 (decf limit)))
    (values (nreverse matches) nil)))
