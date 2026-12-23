(in-package #:autolith)

;;;; -- Lode Preflight --

(defparameter *lode-preflight-manifest-keys*
  '(:defsystem-depends-on :class :version :depends-on
    :activate :capabilities :activation-depends-on :components
    :description :serial :in-order-to)
  "The ASD system options an Autolith lode manifest may carry.

The worker script inlines this list, so the accepted option set stays owned by
this parameter rather than by a second copy.")

(define-condition lode-preflight-error (autolith-error)
  ((stage
    :initarg       :stage
    :reader        lode-preflight-error-stage
    :type          (member :worker :manifest :result)
    :documentation "The preflight phase that failed: the worker, its manifest, or its result.")
   (system
    :initarg       :system
    :initform      nil
    :reader        lode-preflight-error-system
    :type          (option string)
    :documentation "The lode system name, when known.")
   (pathname
    :initarg       :pathname
    :initform      nil
    :reader        lode-preflight-error-pathname
    :type          (option pathname)
    :documentation "The ASD, script, or result pathname involved in the failure, when known.")
   (detail
    :initarg       :detail
    :initform      nil
    :reader        lode-preflight-error-detail
    :type          (option string)
    :documentation "Bounded worker diagnostics, when available."))
  (:documentation "One lode manifest could not be read or trusted.")
  (:report
   (lambda (condition stream)
     (format stream "Lode preflight ~A failed~@[ for ~S~]~@[ at ~A~]: ~A~@[~%Detail: ~A~]"
             (lode-preflight-error-stage condition)
             (lode-preflight-error-system condition)
             (lode-preflight-error-pathname condition)
             (autolith-error-message condition)
             (lode-preflight-error-detail condition)))))


;;; -- Worker Records --

(-> lode-preflight--proper-plist-p (t) boolean)
(defun lode-preflight--proper-plist-p (value)
  "Return true when VALUE is a proper list of keyword keys and values."
  (and (proper-list-p value)
       (evenp (length value))
       (loop for (key) on value by #'(lambda (tail) (rest (rest tail)))
             always (keywordp key))))

(-> lode-preflight--exact-keys-p (list list) boolean)
(defun lode-preflight--exact-keys-p (plist expected)
  "Return true when PLIST carries exactly the keywords EXPECTED, once each."
  (let ((keys (loop for (key) on plist by #'(lambda (tail) (rest (rest tail))) collect key)))
    (and (= (length keys) (length expected))
         (every (lambda (key) (member key expected)) keys)
         (every (lambda (key) (member key keys)) expected))))

(-> lode-preflight--dependency-keys-p (list) boolean)
(defun lode-preflight--dependency-keys-p (plist)
  "Return true when PLIST uses only dependency entry keys, once each."
  (let ((keys (loop for (key) on plist by #'(lambda (tail) (rest (rest tail))) collect key)))
    (and (= (length keys) (length (remove-duplicates keys)))
         (every (lambda (key) (member key '(:name :form :source :version))) keys))))

(-> lode-preflight--dependency-entry-p (t) boolean)
(defun lode-preflight--dependency-entry-p (value)
  "Return true when VALUE is one complete portable dependency entry.

The :FORM decides the remaining keys: a plain entry carries only a name, a
versioned entry adds a version string, and a sourced entry adds a valid generic
source specification and an optional version string."
  (and (consp value)
       (eq (first value) :dependency)
       (let ((options (rest value)))
         (and (lode-preflight--proper-plist-p options)
              (lode-preflight--dependency-keys-p options)
              (non-empty-string-p (getf options :name))
              (case (getf options :form)
                (:plain
                 (and (null (getf options :source))
                      (null (getf options :version))))
                (:versioned
                 (and (stringp (getf options :version))
                      (null (getf options :source))))
                (:sourced
                 (let ((version (getf options :version)))
                   (and (lode-source-spec-p (getf options :source))
                        (or (null version) (stringp version)))))
                (otherwise
                 nil))))))

(-> lode-preflight-record-p (t) boolean)
(defun lode-preflight-record-p (value)
  "Return true when VALUE is one complete portable lode preflight record."
  (and (consp value)
       (eq (first value) ':lode-preflight)
       (lode-preflight--proper-plist-p (rest value))
       (lode-preflight--exact-keys-p
        (rest value)
        '(:version :name :system-version :dependencies
          :activate :capabilities :activation-depends-on))
       (eql (getf (rest value) :version) 1)
       (non-empty-string-p (getf (rest value) :name))
       (let ((system-version (getf (rest value) :system-version))
             (activate       (getf (rest value) :activate))
             (capabilities   (getf (rest value) :capabilities))
             (order          (getf (rest value) :activation-depends-on))
             (dependencies   (getf (rest value) :dependencies)))
         (and (or (null system-version) (stringp system-version))
              (or (null activate) (stringp activate))
              (proper-list-p capabilities)
              (every (lambda (capability)
                       (or (keywordp capability) (stringp capability)))
                     capabilities)
              (proper-list-p order)
              (every #'non-empty-string-p order)
              (proper-list-p dependencies)
              (every #'lode-preflight--dependency-entry-p dependencies)))))


;;; -- Manifest Location --

(-> lode-preflight--manifest-path (lode-checkout string) pathname)
(defun lode-preflight--manifest-path (checkout system-name)
  "Return the ASD pathname CHECKOUT provides for SYSTEM-NAME.

Signal a :MANIFEST preflight error before any child process runs when the
checkout carries no ASD for the primary system of SYSTEM-NAME."
  (let* ((primary (asdf:primary-system-name system-name))
         (path    (when (uiop:directory-exists-p (lode-checkout-directory checkout))
                    (find primary
                          (lode--manifest-pathnames (lode-checkout-directory checkout))
                          :key #'pathname-name :test #'string-equal))))
    (unless path
      (error 'lode-preflight-error
             :stage    ':manifest
             :system   system-name
             :pathname (lode-checkout-directory checkout)
             :message  (format nil "The lode checkout provides no ASD manifest for ~S."
                               system-name)))
    path))

(-> lode-preflight--autolith-asdf-root (string) pathname)
(defun lode-preflight--autolith-asdf-root (system-name)
  "Return the source directory that holds the autolith-asdf library."
  (let ((root (handler-case (asdf:system-source-directory "autolith-asdf")
                (error () nil))))
    (unless root
      (error 'lode-preflight-error
             :stage   ':worker
             :system  system-name
             :message "The autolith-asdf library is unavailable to the preflight worker."))
    root))


;;; -- Worker Script --

(-> lode-preflight--runner-output-form (pathname) list)
(defun lode-preflight--runner-output-form (fasl-root)
  "Return the worker form that sends every ASDF output below FASL-ROOT.

The source pattern is T, which matches every pathname. An explicit pattern such
as #P\"/**/*.*\" carries no device, so a source on another device does not
match it. ASDF then falls through to the user cache it appends after the
configured translations, and the FASL leaves FASL-ROOT. The destination keeps
the wildcard directory, so same-named sources in different directories keep
distinct outputs."
  `(asdf:initialize-output-translations
    (list :output-translations
          (list t (merge-pathnames "**/*.*" ,fasl-root))
          :ignore-inherited-configuration)))

(-> lode-preflight--runner-source-form (pathname) list)
(defun lode-preflight--runner-source-form (autolith-asdf-root)
  "Return the worker form that finds systems only below AUTOLITH-ASDF-ROOT."
  `(asdf:initialize-source-registry
    (list :source-registry (list :directory ,autolith-asdf-root)
          :ignore-inherited-configuration)))

(-> lode-preflight--runner-proper-list-form () list)
(defun lode-preflight--runner-proper-list-form ()
  "Return the worker form that tests for a finite proper list."
  '(defun lode-preflight-worker-proper-list-p (value)
     "Return true when VALUE is a finite proper list."
     (loop with slow = value
           with fast = value
           do (cond ((null fast)
                     (return t))
                    ((not (consp fast))
                     (return nil))
                    ((null (rest fast))
                     (return t))
                    ((not (consp (rest fast)))
                     (return nil))
                    (t
                     (setf slow (rest slow)
                           fast (nthcdr 2 fast))
                     (when (eq slow fast) (return nil)))))))

(-> lode-preflight--runner-defsystem-predicate-form () list)
(defun lode-preflight--runner-defsystem-predicate-form ()
  "Return the worker form that recognizes one DEFSYSTEM declaration."
  '(defun lode-preflight-worker-defsystem-form-p (form)
     "Return true when FORM declares a system."
     (and (consp form)
          (symbolp (first form))
          (string= (symbol-name (first form)) "DEFSYSTEM"))))

(-> lode-preflight--runner-dependency-form () list)
(defun lode-preflight--runner-dependency-form ()
  "Return the worker form that projects one parsed dependency as portable data."
  '(defun lode-preflight-worker-dependency-entry (dependency)
     "Return DEPENDENCY as one portable dependency entry."
     (let ((name        (autolith-asdf:dependency-name dependency))
           (form        (autolith-asdf:dependency-form dependency))
           (min-version (autolith-asdf:dependency-min-version dependency)))
       (case form
         (:plain
          (list :dependency :name name :form :plain))
         (:versioned
          (list :dependency :name name :form :versioned :version min-version))
         (:sourced
          (let ((ref (autolith-asdf:dependency-ref dependency))
                (pin (autolith-asdf:dependency-pin dependency)))
            (append
             (list :dependency :name name :form :sourced
                   :source (append
                            (list (autolith-asdf:dependency-source-kind dependency)
                                  (autolith-asdf:dependency-location dependency))
                            (when ref
                              (list :ref (list (autolith-asdf:ref-kind ref)
                                               (autolith-asdf:ref-designator ref))))
                            (when pin
                              (list :hash (autolith-asdf:pin-value pin)))))
             (when min-version
               (list :version min-version)))))
         (otherwise
          (error "The dependency ~S carries the unsupported form ~S." name form))))))

(-> lode-preflight--runner-options-form () list)
(defun lode-preflight--runner-options-form ()
  "Return the worker form that validates the manifest DEFSYSTEM options."
  `(defun lode-preflight-worker-check-options (options)
     "Validate the manifest DEFSYSTEM options and return them."
     (unless (and (lode-preflight-worker-proper-list-p options)
                  (evenp (length options)))
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
       (error "The DEFSYSTEM options must form a proper plist, not ~S." options))
     (let ((keys (loop for (key) on options by #'(lambda (tail) (rest (rest tail))) collect key)))
       (dolist (key keys)
         (unless (keywordp key)
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
           (error "A DEFSYSTEM option key must be a keyword, not ~S." key)))
       (unless (= (length keys) (length (remove-duplicates keys)))
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
         (error "A DEFSYSTEM option appears more than once in ~S." keys))
       (let ((unsupported
               (remove-if (lambda (key) (member key ',*lode-preflight-manifest-keys*))
                          keys)))
         (unless (null unsupported)
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
           (error "The manifest carries unsupported DEFSYSTEM options ~S." unsupported))))
     (let ((class (getf options :class)))
       (unless (or (and (stringp class)
                        (string-equal class "autolith-asdf:system"))
                   (and (symbolp class)
                        (string= (symbol-name class) "SYSTEM")
                        (let ((package (symbol-package class)))
                          (and package (string= (package-name package) "AUTOLITH-ASDF")))))
         (error "The manifest must name autolith-asdf:system as :class, not ~S."
                class)))
     (let ((specification (getf options :defsystem-depends-on)))
       (unless (and (lode-preflight-worker-proper-list-p specification)
                    (= (length specification) 1)
                    (let ((entry (first specification)))
                      (and (typep entry '(or string symbol))
                           (string-equal (if (stringp entry) entry (symbol-name entry))
                                         "autolith-asdf"))))
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
         (error "The manifest must depend on autolith-asdf, not ~S." specification)))
     options))

(-> lode-preflight--runner-record-form (pathname string) list)
(defun lode-preflight--runner-record-form (manifest-path system-name)
  "Return the worker form that validates the manifest and returns its record."
  `(defun lode-preflight-worker-record (definitions)
     "Return the preflight record for the requested primary and its secondary systems."
     (let* ((names      (mapcar (lambda (definition)
                                 (asdf:coerce-name (second definition)))
                               definitions))
            (matches    (loop for definition in definitions
                              for name in names
                              when (string-equal name ,system-name)
                                collect definition))
            (prefix     (concatenate 'string ,system-name "/"))
            (definition (first matches)))
       (unless (= (length matches) 1)
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
         (error "The manifest must declare ~S exactly once, found ~D definitions."
                ,system-name (length matches)))
       (unless (= (length names) (length (remove-duplicates names :test #'string-equal)))
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
         (error "The manifest repeats a system name in ~S." names))
       (dolist (name names)
         (unless (or (string-equal name ,system-name)
                     (uiop:string-prefix-p prefix name))
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
           (error "The manifest declares unrelated system ~S beside ~S." name ,system-name)))
       (lode-preflight-worker-check-options (rest (rest definition)))
       (let ((*default-pathname-defaults*
               (uiop:pathname-directory-pathname ,manifest-path)))
         (asdf:load-asd ,manifest-path))
       (let ((system (asdf:registered-system ,system-name)))
         (unless (and system (typep system 'autolith-asdf:system))
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
           (error "The source does not provide the declared system ~S." ,system-name))
         (list :lode-preflight
               :version 1
               :name                  ,system-name
               :system-version        (asdf:component-version system)
               :dependencies          (mapcar #'lode-preflight-worker-dependency-entry
                                              (autolith-asdf:dependencies system))
               :activate              (autolith-asdf:activation system)
               :capabilities          (autolith-asdf:capabilities system)
               :activation-depends-on (autolith-asdf:activation-depends-on system))))))

(-> lode-preflight--runner-main-form (pathname pathname) list)
(defun lode-preflight--runner-main-form (manifest-path result-path)
  "Return the worker form that reads the manifest and writes the outcome.

Manifest failures become an error record, so the worker still exits cleanly.
Errors outside this form, including the result write, end in a nonzero exit."
  `(let ((outcome
           (handler-case
               (let* ((*read-eval* nil)
                      (*package*   (or (find-package "ASDF-USER") *package*))
                      (eof         (gensym "LODE-PREFLIGHT-EOF"))
                      (forms       nil))
                 (with-open-file (stream ,manifest-path :direction :input)
                   (loop for form = (read stream nil eof)
                         until (eq form eof)
                         do (push form forms)))
                 (let ((definitions
                         (remove-if-not #'lode-preflight-worker-defsystem-form-p
                                        (nreverse forms))))
                   (lode-preflight-worker-record definitions)))
             (error (condition)
               (list :lode-preflight-error
                     :stage ':manifest
                     :report (princ-to-string condition))))))
      (with-open-file (stream ,result-path :direction ':output
                              :if-exists              ':supersede
                              :if-does-not-exist      ':create)
       (with-standard-io-syntax
         (prin1 outcome stream))
       (terpri stream))
     (sb-ext:exit :code 0)))

(-> lode-preflight--write-runner (&rest t) null)
(defun lode-preflight--write-runner (&rest arguments)
  "Write the standalone preflight worker script to SCRIPT-PATH.

Every pathname is written as a readable literal, so the script carries no
reference to the active image's package or ASDF configuration."
  (destructuring-bind (script-path manifest-path result-path fasl-root
                       autolith-asdf-root system-name)
      arguments
   (let ((forms
           (list '(require :asdf)
                 (lode-preflight--runner-output-form fasl-root)
                 (lode-preflight--runner-source-form autolith-asdf-root)
                 '(asdf:load-system "autolith-asdf")
                 (lode-preflight--runner-proper-list-form)
                 (lode-preflight--runner-defsystem-predicate-form)
                 (lode-preflight--runner-dependency-form)
                 (lode-preflight--runner-options-form)
                 (lode-preflight--runner-record-form manifest-path system-name)
                 (lode-preflight--runner-main-form manifest-path result-path))))
       (with-open-file (stream script-path :direction ':output
                               :if-exists             ':supersede
                               :if-does-not-exist     ':create)
         (with-standard-io-syntax
           (let ((*package*      (find-package '#:autolith))
                 (*print-pretty* nil))
             (dolist (form forms)
               (prin1 form stream)
               (terpri stream)))))
       nil)))


;;; -- Worker Execution --

(-> lode-preflight--output-excerpt (string) (option string))
(defun lode-preflight--output-excerpt (text)
  "Return a bounded excerpt of worker TEXT for condition detail."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
    (when (plusp (length trimmed))
      (subseq trimmed 0 (min (length trimmed) 2048)))))

(-> lode-preflight--run-worker
    (configuration pathname pathname &key (:read-roots list))
    (values (option integer) string string keyword))
(defun lode-preflight--run-worker (configuration private-directory script-path &key read-roots)
  "Run SCRIPT-PATH with READ-ROOTS readable and PRIVATE-DIRECTORY writable.

Return the exit code, standard output, error output, and execution status. A
launch or sandbox failure becomes a :WORKER preflight error."
  (handler-case
      (platform-call-with-command-sandbox
       *platform*
       (config :working-directory configuration)
       (lambda (policy environment)
           (let ((result
                   (run-sandboxed
                    (sbcl-command)
                    (list "--noinform" "--no-userinit" "--no-sysinit"
                          "--script" (namestring script-path))
                    :policy              policy
                    :working-directory   private-directory
                    :clear-environment-p t
                    :environment         (append environment
                                                (list (format nil "PATH=~A"
                                                              (or (uiop:getenv "PATH") ""))
                                                      (format nil "HOME=~A"
                                                              (namestring private-directory))
                                                      (format nil "SBCL_HOME=~A"
                                                              (namestring (uiop:lisp-implementation-directory)))
                                                      "LANG=en_US.UTF-8"))
                    :output-limit        65536
                    :error-output-limit  65536)))
            (values (sandbox-result-exit-code result)
                    (sandbox-result-output result)
                    (cl-exec-sandbox:sandbox-result-error-output result)
                    (cl-exec-sandbox:sandbox-result-status result))))
       :writable-roots (list private-directory)
       :read-roots     (list* (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*)
                              (uiop:lisp-implementation-directory)
                              read-roots))
    (error (condition)
      (error 'lode-preflight-error
             :stage    ':worker
             :pathname script-path
             :message  (format nil "The lode preflight worker could not run: ~A" condition)))))

(-> lode-preflight--result-record (string pathname pathname) list)
(defun lode-preflight--result-record (system-name manifest-path result-path)
  "Return the record the worker wrote to RESULT-PATH for SYSTEM-NAME."
  (multiple-value-bind (form complete-p)
      (if (probe-file result-path)
          (snapshot-read result-path)
          (values nil nil))
    (unless complete-p
      (error 'lode-preflight-error
             :stage    ':result
             :system   system-name
             :pathname result-path
             :message  "The lode preflight worker left no complete result."))
    (when (and (consp form) (eq (first form) :lode-preflight-error))
      (let ((report (getf (rest form) :report)))
        (error 'lode-preflight-error
               :stage    ':manifest
               :system   system-name
               :pathname manifest-path
               :message  (or report "The lode preflight worker rejected the manifest."))))
    (unless (lode-preflight-record-p form)
      (error 'lode-preflight-error
             :stage    ':result
             :system   system-name
             :pathname result-path
             :message  "The lode preflight worker returned a malformed record."))
    (unless (string-equal (getf (rest form) :name) system-name)
      (error 'lode-preflight-error
             :stage    ':result
             :system   system-name
             :pathname result-path
             :message  (format nil "The lode preflight worker reported the system ~S."
                               (getf (rest form) :name))))
    form))


;;; -- Preflight --

(-> lode-preflight (configuration lode-checkout string) list)
(defun lode-preflight (configuration checkout system-name)
  "Read the ASD manifest CHECKOUT provides for SYSTEM-NAME and return its record.

The manifest is read in a disposable worker; no lode code runs and no system
registers in the active image. The candidate ASD must exist before any child
starts, and the private worker directory is removed on every exit."
  (let* ((manifest-path  (lode-preflight--manifest-path checkout system-name))
         (asdf-root      (lode-preflight--autolith-asdf-root system-name))
         (preflight-root (merge-pathnames "plugins/preflight/"
                                          (config :cache-root configuration))))
    (ensure-directories-exist preflight-root)
    (let ((private-directory
            (platform-make-temporary-directory *platform* preflight-root
                                               "autolith-lode-preflight-")))
      (unwind-protect
           (let* ((script-path (merge-pathnames "preflight-runner.lisp" private-directory))
                  (result-path (merge-pathnames "result.sexp" private-directory))
                  (fasl-root   (merge-pathnames "fasl/" private-directory)))
             (ensure-directories-exist fasl-root)
             (lode-preflight--write-runner script-path manifest-path result-path
                                           fasl-root asdf-root system-name)
             (multiple-value-bind (exit-code output error-output status)
                 (lode-preflight--run-worker
                  configuration private-directory script-path
                  :read-roots (list asdf-root (lode-checkout-directory checkout)))
               (declare (ignore output status))
               (unless (eql exit-code 0)
                 (error 'lode-preflight-error
                        :stage    ':worker
                        :system   system-name
                        :pathname manifest-path
                        :message  (format nil "The lode preflight worker exited with ~A."
                                          exit-code)
                        :detail   (lode-preflight--output-excerpt error-output))))
             (lode-preflight--result-record system-name manifest-path result-path))
        (platform-delete-directory-tree *platform* private-directory
                                        :validate t :if-does-not-exist ':ignore)))))
