(in-package #:autolith)

;;;; -- Search Paths --

(-> search-tree--glob (string &key (:anywhere-p boolean)) function)
(defun search-tree--glob (pattern &key anywhere-p)
  "Return a predicate on relative paths. Match a bare filename at any depth."
  (let* ((pattern (if (uiop:string-prefix-p "./" pattern) (subseq pattern 2) pattern))
         (parts   (uiop:split-string (string-left-trim "/" pattern) :separator '(#\/)))
         (tokens  (loop for part in parts collect (if (string= part "**") ':star part))))
    (when (and (or anywhere-p (not (find #\/ pattern))) (not (eq (first tokens) ':star)))
      (push ':star tokens))
    (lambda (path)
      (tool-path-blacklist--match-p tokens (coerce (uiop:split-string path :separator '(#\/)) 'vector)
                                    #'search-tree--component-p))))

(-> search-tree--component-p (string string) boolean)
(defun search-tree--component-p (pattern component)
  "Match one glob component, including brace alternatives such as *.{lisp,asd}."
  (let* ((start (position #\{ pattern))
         (end   (and start (position #\} pattern :start start))))
    (if end
        (loop for part in (uiop:split-string (subseq pattern (1+ start) end) :separator '(#\,))
              thereis (tool-path-blacklist--component-p
                       (concatenate 'string (subseq pattern 0 start) part (subseq pattern (1+ end))) component))
        (tool-path-blacklist--component-p pattern component))))

(-> search-tree--read-lines (pathname pathname) (option vector))
(defun search-tree--read-lines (path root)
  "Read a stable text file beneath ROOT. Skip binary, oversized and unavailable files."
  (handler-case
      (progn
        (tool-tree-check-path path root)
        (let ((text (file--read-bounded-utf-8
                     path :maximum-bytes (* 10 1024 1024) :tool-name "search.content"
                     :description "Workspace file" :validation-function (lambda () (tool-tree-check-path path root)))))
          (unless (find #\Null text)
            (text--split-lines text))))
    ((or tool-error file-error platform-error) ()
      nil)))

(-> search-tree--ignore-rules (pathname list) list)
(defun search-tree--ignore-rules (directory names)
  "Return local ignore rules in descending priority. Read only entries in NAMES."
  (let ((rules nil))
    (dolist (name '(".gitignore" ".ignore" ".fffignore"))
      (when (member name names :test #'string=)
        (let ((path (tool-directory-entry-path directory name)))
          (loop for line across (or (search-tree--read-lines path directory) #())
                for rule = (string-right-trim " " line)
                unless (or (zerop (length rule)) (char= (char rule 0) #\#))
                  do (let* ((negated-p (char= (char rule 0) #\!))
                            (pattern   (if (or negated-p (uiop:string-prefix-p "\\#" rule)
                                               (uiop:string-prefix-p "\\!" rule))
                                           (subseq rule 1)
                                           rule)))
                       (push (list (search-tree--glob (string-right-trim "/" pattern))
                                   (uiop:string-suffix-p pattern "/") negated-p)
                             rules))))))
    rules))

(-> search-tree--directory-filter (pathname list (option function)) function)
(defun search-tree--directory-filter (directory names inherited)
  "Combine the local ignore files of DIRECTORY with the INHERITED predicate."
  (let ((rules (search-tree--ignore-rules directory names)))
    (lambda (path kind)
      (unless (string= (file-namestring path) ".git")
        (let ((relative (when rules (workspace-tool--relative-identifier path directory))))
          (loop for (matches directory-p negated-p) in rules
                when (and (or (not directory-p) (eq kind ':directory)) (funcall matches relative))
                  return negated-p
                finally (return (or (not inherited) (funcall inherited path kind)))))))))

(-> search-tree--files (pathname) list)
(defun search-tree--files (root)
  "Return visible regular files under ROOT in stable traversal order."
  (let ((files nil))
    (tool-map-visible-files
     root (lambda (path status)
            (push (list :path (workspace-tool--relative-identifier path root)
                        :pathname path :size (platform-file-status-size status) :frecency 0)
                  files))
     :directory-filter #'search-tree--directory-filter :skip-inaccessible-p t)
    (nreverse files)))

(-> search-tree--path (list) string)
(defun search-tree--path (file)
  "Return the relative name of FILE."
  (getf file :path))

(-> search-tree--file-page (list string &key (:glob-p boolean) (:page integer) (:page-size integer)) list)
(defun search-tree--file-page (files query &key glob-p page page-size)
  "Return one structured page of matching FILES for glob or fuzzy QUERY."
  (let* ((matched (if glob-p
                      (remove-if-not (search-tree--glob query) files :key #'search-tree--path)
                      (sito:rank query files :key #'search-tree--path)))
         (total   (length matched))
         (start   (min total (* page page-size)))
         (end     (min total (+ start page-size))))
    (list :items (subseq matched start end) :count (- end start)
          :total-matched total :total-files (length files) :page page
          :next-page (when (< end total) (1+ page)))))


;;;; -- Content Filters --

(-> search-tree--split-query ((or string list) string) (values (or string list) list))
(defun search-tree--split-query (query constraints)
  "Separate a leading inline path filter from QUERY. Keep literal pattern lists intact."
  (let* ((filters (clifff::structured--tokens constraints))
         (end     (and (stringp query) (position-if #'clifff::structured--blank-p query)))
         (token   (and end (subseq query 0 end)))
         (start   (and end (position-if-not #'clifff::structured--blank-p query :start end))))
    (if (and start (plusp end)
             (or (clifff::structured--location-p token)
                 (uiop:string-prefix-p "!" token)
                 (and (clifff::structured--wildcard-p token)
                      (not (uiop:string-prefix-p "\\" (clifff::structured--escape-query token)))
                      (or (find #\/ token) (find #\. token)))))
        (values (subseq query start) (cons token filters))
        (values query filters))))

(-> search-tree--eligible (list list) (values list (option string)))
(defun search-tree--eligible (files filters)
  "Select FILES by location, glob and exclusion. Return the optional missing-file note."
  (let ((locations nil)
        (globs     nil)
        (excluded  nil)
        (missing   nil))
    (dolist (token filters)
      (let* ((negative-p (char= (char token 0) #\!))
             (pattern    (if negative-p (subseq token 1) token))
             (location-p (clifff::structured--location-p pattern))
             (matcher    (search-tree--glob (if (uiop:string-suffix-p pattern "/")
                                                (concatenate 'string pattern "**")
                                                pattern)
                                            :anywhere-p location-p)))
        (cond
          (negative-p
           (push matcher excluded))
          ((and (clifff::structured--file-p token) (not (find-if matcher files :key #'search-tree--path)))
           (push token missing))
          (location-p
           (push matcher locations))
          (t
           (push matcher globs)))))
    (when (and missing (not locations))
      (error 'tool-error :message (format nil "No indexed file matches the constraint ~{~A~^, ~}; check the path, or search its directory instead."
                                          (reverse missing))))
    (values
     (loop for file in files
           for path = (search-tree--path file)
           when (and (or (null locations) (some (lambda (test) (funcall test path)) locations))
                     (or (null globs) (some (lambda (test) (funcall test path)) globs))
                     (notany (lambda (test) (funcall test path)) excluded))
             collect file)
     (when missing
       (format nil "No indexed file matches ~{~A~^, ~}, so the search covered the other locations." (reverse missing))))))

(-> search-tree--matcher ((or string list) keyword) (values function (option string)))
(defun search-tree--matcher (query mode)
  "Return the line matcher for QUERY and any regular expression fallback diagnostic."
  (ecase mode
    (:plain
     (values (search-tool--literal-matcher (if (stringp query) (list query) query)) nil))
    (:fuzzy
     (values (lambda (line) (first (sito:positions query line))) nil))
    (:regex
     (handler-case
         (let ((scanner (cl-ppcre:create-scanner query)))
           (values (lambda (line) (cl-ppcre:scan scanner line)) nil))
       (cl-ppcre:ppcre-syntax-error (condition)
         (values (search-tool--literal-matcher (list query)) (princ-to-string condition)))))))

(-> search-tree--content
    (pathname list (or string list) &key (:mode keyword) (:constraints string) (:file-offset integer)
                                        (:maximum-results integer) (:maximum-matches-per-file integer)
                                        (:context-lines integer))
    string)
(defun search-tree--content
    (root files query &key (mode ':plain) constraints file-offset maximum-results maximum-matches-per-file context-lines)
  "Search the eligible FILES under ROOT from FILE-OFFSET, with context for each matching line."
  (multiple-value-bind (text filters) (search-tree--split-query query constraints)
    (multiple-value-bind (eligible note) (search-tree--eligible files filters)
      (multiple-value-bind (matcher diagnostic) (search-tree--matcher text mode)
        (let ((content (search-tool--content-page
                        eligible (lambda (file) (search-tree--read-lines (getf file :pathname) root)) matcher
                        :path-function #'search-tree--path :total-files (length files) :file-offset file-offset
                        :maximum-results maximum-results :maximum-matches-per-file maximum-matches-per-file
                        :context-lines context-lines :regex-fallback-error diagnostic)))
          (if note (format nil "~A~%Note: ~A" content note) content))))))

(-> search-tree-request (pathname keyword list) (or string list))
(defun search-tree-request (root operation arguments)
  "Run a search or completion on a visible file list without starting an unfiltered watcher."
  (let ((files (search-tree--files root)))
    (ecase operation
      (:files
       (clifff:render-file-result (apply #'search-tree--file-page files arguments)))
      (:structured-files
       (apply #'search-tree--file-page files arguments))
      ((:structured-content :structured-multi-content)
       (apply #'search-tree--content root files arguments)))))
