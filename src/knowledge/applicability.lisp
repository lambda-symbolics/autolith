(in-package #:autolith)

;;;; -- Evidence Applicability --

(defparameter *knowledge-url-lifetime* (* 7 86400)
  "Seconds a web observation supports claims before it expires.")

(defparameter *knowledge-tool-lifetime* 86400
  "Seconds a tool output observation supports claims before it expires.")

(defvar *knowledge-clock* #'get-universal-time
  "A function returning the current universal time for knowledge observations and checks.

Replays and fixtures bind it to evaluate expiry deterministically.")

(-> knowledge-now () timestamp)
(defun knowledge-now ()
  "Return the current time from *KNOWLEDGE-CLOCK*."
  (funcall *knowledge-clock*))

(deftype knowledge-applicability ()
  "Whether evidence or a support applies now."
  '(member :current :changed :missing :expired :retracted :pending :unverified))

(defclass evidence-check ()
  ((now
    :initarg       :now
    :reader        evidence-check-now
    :type          timestamp
    :documentation "The time the check evaluates validity and expiry against.")
   (base
    :initform      nil
    :accessor      evidence-check-base
    :type          (option knowledge-base)
    :documentation "The common folded store used by prerequisite checks.")
   (view
    :initform      nil
    :accessor      evidence-check-view
    :documentation "The evaluation in progress, including rule-derived facts.")
   (facts
    :initarg       :facts
    :initform      (make-hash-table :test #'equal)
    :reader        evidence-check-facts
    :type          hash-table
    :documentation "Accessible stored facts by exact identifier.")
   (sources
    :initarg       :sources
    :initform      (source-observation-context-create)
    :reader        evidence-check-sources
    :type          source-observation-context
    :documentation "The bounded observations shared with prose assessment in this pass.")
   (results
    :initform      (make-hash-table :test #'equal)
    :reader        evidence-check-results
    :type          hash-table
    :documentation "Evidence outcomes by identifier, computed at most once."))
  (:documentation "One consistent pass deciding which evidence applies now."))


;;;; -- Lifetimes --

(-> knowledge-source-lifetime (list) (option integer))
(defun knowledge-source-lifetime (source)
  "Return the seconds evidence from SOURCE stays valid, or NIL when it does not expire."
  (case (first source)
    (:url
     *knowledge-url-lifetime*)
    (:tool
     *knowledge-tool-lifetime*)
    (otherwise
     nil)))

(-> knowledge-observe
    (&key (:source list) (:workspace (option string)) (:digest (option string))
          (:excerpt (option string)) (:adapter string) (:time timestamp))
    list)
(defun knowledge-observe (&key source workspace digest excerpt adapter (time (knowledge-now)))
  "Return evidence of observing SOURCE at TIME, expiring after the source's lifetime."
  (let ((lifetime (knowledge-source-lifetime source)))
    (knowledge-make-evidence :source      source
                             :workspace   workspace
                             :digest      digest
                             :observed-at time
                             :valid-until (and lifetime (+ time lifetime))
                             :excerpt     excerpt
                             :adapter     adapter)))


;;;; -- Checking --

(-> evidence-check-create
    (&key (:now timestamp) (:facts list) (:sources source-observation-context)) evidence-check)
(defun evidence-check-create (&key (now (knowledge-now)) facts
                                   (sources (source-observation-context-create)))
  "Return a check at NOW resolving FACTS and sharing file observations in SOURCES."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (fact facts)
      (setf (gethash (node-identifier fact) table) fact))
    (make-instance 'evidence-check :now now :facts table :sources sources)))

(-> knowledge-file-status-key (pathname) t)
(defun knowledge-file-status-key (pathname)
  "Return a value that changes whenever the file at PATHNAME changes, or :MISSING."
  (source-observation-file-status pathname))

(-> evidence-check--file-source
    (evidence-check list &key (:workspace (option string)) (:digest (option string)))
    (values keyword (option keyword)))
(defun evidence-check--file-source (check source &key workspace digest)
  "Return whether file SOURCE still has the observed DIGEST and quoted passage."
  (let* ((pathname (fact-source-file-pathname source workspace))
         (entry    (source-observation-context-file (evidence-check-sources check) pathname))
         (text     (source-observation-text entry))
         (failure  (source-observation-failure entry)))
    (let ((quote (getf (rest source) :quote)))
      (cond
        ((and text (null digest))
         (values ':unverified ':missing-digest))
        ((and text (equal (source-observation-digest entry) digest)
              (or (null quote) (fact-source-quote-found-p quote text)))
         (values ':current nil))
        (text
         (values ':changed ':changed))
        ((eq failure ':missing)
         (values ':missing ':missing))
        (t
         (values ':unverified failure))))))

(-> evidence-check--fact (evidence-check list) (values keyword (option keyword)))
(defun evidence-check--fact (check source)
  "Check the cited revision and all prerequisites of the fact in SOURCE."
  (let* ((identifier (getf (rest source) :id))
         (view       (evidence-check-view check))
         (fact       (or (gethash identifier (evidence-check-facts check))
                         (and view (view-node view identifier))))
         (base       (evidence-check-base check)))
    (cond
      ((null fact)
       (values ':missing ':forgotten))
      ((not (equal (getf (rest source) :digest)
                   (case (getf (rest source) :digest-kind)
                     (:identity
                      (fact-source-text-digest identifier))
                     (:prose
                      (fact-content-digest (fact-title fact) (fact-content fact)))
                     (otherwise
                      (fact-revision-digest fact)))))
       (values ':changed ':changed))
      ((and view (when-let ((node (view-node view identifier)))
                   (node-derived-p node)))
       (values ':current nil))
      ((null base)
       (values ':unverified ':unchecked-premise))
      (t
       (let ((outcomes (loop for support in (fact-supports fact)
                             collect (multiple-value-list
                                      (evidence-check-support check base support)))))
         (if (find ':current outcomes :key #'first)
             (values ':current nil)
             (let ((outcome (or (find ':unverified outcomes :key #'first)
                                (first outcomes) '(:missing :unsupported))))
               (values (first outcome) (second outcome)))))))))

(-> evidence-check-evidence (evidence-check list) (values keyword (option keyword)))
(defun evidence-check-evidence (check evidence)
  "Return whether EVIDENCE applies in CHECK, and a reason when it does not."
  (let* ((identifier (getf evidence :id))
         (results    (evidence-check-results check))
         (cached     (gethash identifier results)))
    (if cached
        (values (first cached) (second cached))
        (progn
          (setf (gethash identifier results) '(:unverified :premise-cycle))
          (multiple-value-bind (state reason)
              (let ((source      (getf evidence :source))
                    (valid-until (getf evidence :valid-until)))
                (cond
                  ((and valid-until (> (evidence-check-now check) valid-until))
                   (values ':expired nil))
                  ((eq (first source) ':file)
                   (evidence-check--file-source check source
                                                :workspace (getf evidence :workspace)
                                                :digest    (getf evidence :digest)))
                  ((eq (first source) ':fact)
                   (evidence-check--fact check source))
                  (t
                   (values ':current nil))))
            (setf (gethash identifier results) (list state reason))
            (values state reason))))))

(-> evidence-check-support (evidence-check knowledge-base list)
    (values keyword (option keyword)))
(defun evidence-check-support (check base support)
  "Return whether SUPPORT, a support plist, applies at CHECK's time, and why not."
  (let ((now (evidence-check-now check)))
    (cond
      ((getf support :retracted-at)
       (values ':retracted nil))
      ((and (getf support :valid-from) (< now (getf support :valid-from)))
       (values ':pending nil))
      ((and (getf support :valid-until) (> now (getf support :valid-until)))
       (values ':expired nil))
      (t
       (dolist (identifier (knowledge-support-evidence-identifiers support) (values ':current nil))
         (let ((evidence (knowledge-base-evidence-record base identifier)))
           (unless evidence (return (values ':missing ':missing-evidence)))
           (multiple-value-bind (state reason) (evidence-check-evidence check evidence)
             (unless (eq state ':current) (return (values state reason))))))))))

(-> knowledge-observe-file
    (pathname &key (:quote (option string)) (:workspace (option string)) (:time timestamp))
    list)
(defun knowledge-observe-file (pathname &key quote workspace (time (knowledge-now)))
  "Return evidence for file PATHNAME, requiring QUOTE when supplied.

Record files inside WORKSPACE using relative paths. Signal FACT-ERROR with
a corrective message if no evidence can be obtained."
  (let* ((observed (fact-source-observe-file pathname :quote quote :time time))
         (relative (and workspace
                        (uiop:subpathp pathname (uiop:ensure-directory-pathname workspace)))))
    (knowledge-observe :source    (list :file
                                        :path (if relative
                                                  (uiop:unix-namestring relative)
                                                  (getf (rest observed) :path))
                                        :relative (and relative t)
                                        :quote    quote)
                       :workspace (and relative workspace)
                       :digest    (getf (rest observed) :digest)
                       :excerpt   quote
                       :adapter   "file/1"
                       :time      time)))
