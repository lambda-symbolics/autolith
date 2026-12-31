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

(-> search/validated-library-path (configuration) pathname)
(defun search/validated-library-path (configuration)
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

(defmethod tool-decode-arguments ((tool search-content-tool) source)
  "Decode dotted and nested constraints.path arguments as string filters.
Use constraints if both spellings occur in SOURCE."
  (let ((arguments (call-next-method)))
    (when (json-object-p arguments)
      (let ((constraints (gethash "constraints" arguments)))
        (cond
          ((and (json-object-p constraints) (= 1 (hash-table-count constraints)))
           (setf (gethash "constraints" arguments)
                 (tool-string-argument constraints "path" :required t :empty-p nil)))
          ((and (null constraints) (nth-value 1 (gethash "constraints.path" arguments)))
           (setf (gethash "constraints" arguments)
                 (tool-string-argument arguments "constraints.path" :required t :empty-p nil))))
        (remhash "constraints.path" arguments)))
    arguments))

(-> search-tool/common-content-options (json-object) list)
(defun search-tool/common-content-options (arguments)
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

(-> search-tool/asdf-content
    (tool-context string list &key (:file-offset integer) (:maximum-results integer)
                                  (:maximum-matches-per-file integer) (:context-lines integer))
    string)
(defun search-tool/asdf-content
    (context root patterns &key file-offset maximum-results maximum-matches-per-file context-lines)
  "Search the declared files of ROOT in URI order and return one page of literal matches."
  (multiple-value-bind (scheme identifier) (resource-uri-parse root)
    (unless (string= scheme "asdf")
      (error 'tool-error :message "Use asdf:SYSTEM as the search root."))
    (resource-check-readable-scheme root scheme)
    (let* ((primary                         (string-right-trim "/" (workspace-file/decode-identifier scheme identifier)))
           (declared                        (asdf-source-files primary))
           (directory                       (uiop:native-namestring (asdf-source-root (first declared))))
           (allowed                         (workspace-tool-path context directory :tool-name "search.content"))
           (files                           (remove-if-not #'tool-path-visible-p declared :key #'asdf-source-pathname))
           (*workspace-tool-readable-roots* (list allowed)))
      (search-tool/content-page
       files (lambda (file) (text-resource-observation-lines (resource-observe file context)))
       (search-tool/literal-matcher patterns)
       :path-function #'resource-uri :total-files (length files) :file-offset file-offset
       :maximum-results maximum-results :maximum-matches-per-file maximum-matches-per-file
       :context-lines context-lines))))


;;;; -- Shared Content Pages --

(-> search-tool/literal-matcher (list) function)
(defun search-tool/literal-matcher (patterns)
  "Return a function that finds the first column of any of the literal PATTERNS."
  (lambda (line)
    (loop with best = nil
          for pattern in patterns
          for position = (search pattern line)
          when (and position (or (not best) (< position best)))
            do (setf best position)
          finally (return best))))

(-> search-tool/content-page
    (list function function &key (:path-function function) (:total-files integer) (:file-offset integer)
                                 (:maximum-results integer) (:maximum-matches-per-file integer)
                                 (:context-lines integer) (:regex-fallback-error (option string)))
    string)
(defun search-tool/content-page
    (files read-lines match-column &key path-function total-files file-offset maximum-results
                                      maximum-matches-per-file context-lines regex-fallback-error)
  "Render a page of FILES with READ-LINES and MATCH-COLUMN. Resume at the next complete file."
  (let ((searched  0)
        (matches   nil)
        (truncated nil)
        (eligible  (length files)))
    (loop for file in (nthcdr (min file-offset eligible) files)
          while (< (length matches) maximum-results)
          do (incf searched)
             (when-let ((lines (funcall read-lines file)))
               (let ((path (funcall path-function file)))
                 (multiple-value-bind (rows more-p)
                     (search-tool/line-matches path lines match-column
                                                :limit maximum-matches-per-file :context-lines context-lines)
                   (when more-p
                     (push path truncated))
                   (setf matches (nconc matches rows))))))
    (let ((next (+ file-offset searched)))
      (clifff:render-content-result
       (list :count                    (length matches)
             :matches                  matches
             :searched                 searched
             :eligible                 eligible
             :total-files              total-files
             :maximum-matches-per-file maximum-matches-per-file
             :truncated-paths          (nreverse truncated)
             :regex-fallback-error     regex-fallback-error
             :next-file-offset         (if (< next eligible) next 0))))))

(-> search-tool/line-matches
    (string vector function &key (:limit integer) (:context-lines integer)) (values list boolean))
(defun search-tool/line-matches (path lines match-column &key limit context-lines)
  "Return up to LIMIT matching LINES of PATH and whether any matches were omitted."
  (let ((matches nil))
    (flet ((context (start end)
             (loop for index from (max 0 start) below (min (length lines) end)
                   collect (aref lines index))))
      (loop for line across lines
            for index from 0
            for column = (funcall match-column line)
            when column
              do (when (zerop limit)
                   (return-from search-tool/line-matches (values (nreverse matches) t)))
                 (push (list :path           path
                             :line-number    (1+ index)
                             :column         column
                             :line-content   line
                             :context-before (context (- index context-lines) index)
                             :context-after  (context (1+ index) (+ index 1 context-lines)))
                       matches)
                 (decf limit)))
    (values (nreverse matches) nil)))
