(in-package #:cl-user)

(require :sb-posix)
(require :asdf)
(load (merge-pathnames "roots.lisp" (uiop:pathname-directory-pathname *load-truename*)))

(defvar *check-script-library-mode* nil
  "Bind true when loading CLI helpers without running the command.")

(define-condition check-error (error)
  ((message :initarg :message :reader check-error-message
            :documentation "The actionable CLI or worker failure."))
  (:documentation "A test command or worker protocol failure.")
  (:report (lambda (condition stream)
             (write-string (check-error-message condition) stream))))

(defun check--fail (control &rest arguments)
  "Signal a structured check failure formatted from CONTROL and ARGUMENTS."
  (error 'check-error :message (apply #'format nil control arguments)))

(defun check--processor-count ()
  "Return the available logical CPU count, falling back to one worker.

Prefer the Windows NUMBER_OF_PROCESSORS variable, then affinity-aware nproc,
then the online CPU count from getconf or sysctl."
  (let ((environment-count (ignore-errors
                            (parse-integer
                             (or (uiop:getenv "NUMBER_OF_PROCESSORS") "")))))
    (when (typep environment-count '(integer 1 *))
      (return-from check--processor-count environment-count)))
  (loop for command in '(("nproc") ("getconf" "_NPROCESSORS_ONLN")
                         ("sysctl" "-n" "hw.ncpu"))
        for count = (handler-case
                        (multiple-value-bind (output diagnostics status)
                            (uiop:run-program command :output              ':string
                                                      :error-output        nil
                                                      :ignore-error-status t)
                          (declare (ignore diagnostics))
                          (and (eql status 0) (parse-integer output)))
                      (error () nil))
        when (typep count '(integer 1 *))
          return count
        finally (return 1)))

(defun check--parse-arguments (arguments)
  "Parse selectors and concurrency, rejecting invalid command arguments."
  (let ((suites nil) (tests nil) (jobs nil) (list-p nil) (help-p nil)
        (source-p nil) (fix-p nil))
    (labels ((argument (option)
               (or (pop arguments) (check--fail "~A requires a value." option)))

             (positive-integer (option)
               (let ((value (argument option)))
                 (unless (and (plusp (length value))
                              (every #'digit-char-p value)
                              (plusp (parse-integer value)))
                   (check--fail "~A requires a positive integer, received ~S."
                                option value))
                 (parse-integer value))))
      (loop while arguments
            for option = (pop arguments)
            do (cond
                 ((string= option "--suite")
                  (push (argument option) suites))
                 ((string= option "--test")
                  (push (argument option) tests))
                 ((string= option "--jobs")
                  (setf jobs (positive-integer option)))
                 ((string= option "--list")
                  (setf list-p t))
                 ((string= option "--source")
                  (setf source-p t))
                 ((string= option "--fix")
                  (setf fix-p t))
                 ((string= option "--help")
                  (setf help-p t))
                 (t
                  (check--fail "Unknown argument ~S. Use --help." option)))))
    (when (and (or source-p fix-p) (or suites tests list-p))
      (check--fail "--source and --fix do not combine with --suite, --test, or --list."))
    (list :suites (nreverse suites) :tests (nreverse tests)
          :jobs (or jobs (check--processor-count))
          :list list-p :help help-p :source source-p :fix fix-p)))

(defun check--usage (&optional (stream *standard-output*))
  "Print the supported test command options."
  (write-string "Usage: ./script/check [options]

  --suite NAME   Select a suite (repeatable).
  --test NAME    Select a case (repeatable).
  --list         List selected suites and cases without running them.
  --source       Run only the source checks and the clean-compile warning check.
  --fix          Repair what the source checks can repair, then report the rest.
  --jobs N       Maximum concurrent test processes (default: available logical CPUs).
  --help         Show this help.

With no selectors, run the source checks, the clean-compile warning check,
every case, and the recovery checks. Selectors and --list run only cases.
" stream))

(defun check--read-single-form (pathname)
  "Read PATHNAME's only form with reader evaluation disabled."
  (let ((*read-eval* nil))
    (with-open-file (stream pathname :external-format ':utf-8)
      (let ((form       (read stream t nil))
            (end-marker (gensym "CHECK-END-")))
        (unless (eq (read stream nil end-marker) end-marker)
          (check--fail "Check data at ~A contains trailing forms." pathname))
        form))))

(defun check--write-form (pathname form)
  "Write portable FORM to a fresh PATHNAME."
  (with-open-file (stream pathname :direction ':output :if-exists ':error
                                  :external-format ':utf-8)
    (let ((*print-readably* t) (*print-pretty* nil))
      (write form :stream stream)
      (terpri stream))))

(defun check--proper-list-p (value)
  "Return true for finite proper lists, including NIL."
  (and (listp value)
       (handler-case (integerp (list-length value))
         (type-error ()
           nil))))

(defun check--plist-p (value keys)
  "Return true when VALUE contains each of KEYS exactly once."
  (and (check--proper-list-p value)
       (= (length value) (* 2 (length keys)))
       (let ((actual (loop for tail on value by (lambda (tail) (nthcdr 2 tail)) collect (first tail))))
         (and (= (length actual) (length (remove-duplicates actual)))
              (every (lambda (key) (member key keys)) actual)
              t))))

(defun check--validate-result (result names)
  "Validate the result schema and exact assigned case coverage; return RESULT."
  (unless (and (check--plist-p result '(:version :cases :checks :failures :timings))
               (eql (getf result :version) 1)
               (eql (getf result :cases) (length names))
               (typep (getf result :checks) '(integer 0 *))
               (check--proper-list-p (getf result :failures))
               (check--proper-list-p (getf result :timings))
               (= (length (getf result :timings)) (length names))
               (every (lambda (timing)
                        (and (check--proper-list-p timing)
                             (= (length timing) 2)
                             (stringp (first timing))
                             (typep (second timing) '(real 0 *))))
                      (getf result :timings))
               (equal (mapcar #'first (getf result :timings)) names)
               (every (lambda (failure)
                        (and (check--plist-p failure '(:test :detail))
                             (stringp (getf failure :test))
                             (member (getf failure :test) names :test #'string=)
                             (stringp (getf failure :detail))))
                      (getf result :failures))
               (= (length (getf result :failures))
                  (length (remove-duplicates (getf result :failures)
                                             :key  (lambda (failure) (getf failure :test))
                                             :test #'string=))))
    (check--fail "Worker result has an invalid schema or case coverage."))
  result)

(defun check--partition-cases (cases jobs)
  "Partition CASES into at most JOBS nonempty deterministic round-robin shards."
  (unless (and cases (typep jobs '(integer 1 *)))
    (check--fail "Test execution needs at least one case and a positive job count."))
  (let ((partitions (make-array (min jobs (length cases)) :initial-element nil)))
    (loop for case in cases for index from 0
          do (push case (aref partitions (mod index (length partitions)))))
    (map 'list #'nreverse partitions)))

(defstruct check-process
  "One isolated subprocess, its captured output, and its terminal status."
  label command output names result-path process status problem
  environment)

(defun check--runtime-command (source-root)
  "Return the command prefix that runs a Lisp script under the checked runtime.

POSIX hosts go through the stable runtime launcher; Windows runs the SBCL
that is running this check, since the launcher is a Bash script."
  #-win32
  (list (namestring (merge-pathnames "bin/autolith-runtime" source-root)) "--script")
  #+win32
  (progn
    source-root
    (list (or (uiop:getenv "AUTOLITH_SBCL")
              (namestring sb-ext:*runtime-pathname*))
          "--noinform" "--script")))

(defun check--kill-process-group (process)
  "Kill PROCESS's process group where the host has process groups."
  #-win32
  (let ((pid (uiop:process-info-pid process)))
    (handler-case (sb-posix:kill (- pid) sb-posix:sigkill)
      (sb-posix:syscall-error (condition)
        (unless (= (sb-posix:syscall-errno condition) sb-posix:esrch)
          (error condition)))))
  #+win32
  process
  nil)

(defun check--stop-process (entry)
  "Kill ENTRY's process group and reap its leader, including on unwind."
  (let ((process (check-process-process entry)))
    (check--kill-process-group process)
    (when (uiop:process-alive-p process)
      (uiop:terminate-process process :urgent t))
    (setf (check-process-status entry) (uiop:wait-process process))))

(defun check--run-processes (entries &key (jobs (check--processor-count)))
  "Run ENTRIES with bounded concurrency and reap children on completion or unwind."
  (unless (typep jobs '(integer 1 *))
    (check--fail "Jobs must be a positive integer."))
  (let ((pending (copy-list entries)) (running nil))
    (unwind-protect
         (loop while (or pending running)
               do (loop while (and pending (< (length running) jobs))
                        for entry = (pop pending)
                        do (handler-case
                               (progn
                                 (setf (check-process-process entry)
                                       (apply #'uiop:launch-program
                                              (check-process-command entry)
                                              :input nil :output (check-process-output entry)
                                              :error-output ':output
                                              (when (check-process-environment entry)
                                                (list :environment
                                                      (check-process-environment entry)))))
                                 (push entry running))
                             (error (condition)
                               (setf (check-process-problem entry) (princ-to-string condition)
                                     (check-process-status entry) -1))))
                  (dolist (entry running)
                    (unless (uiop:process-alive-p (check-process-process entry))
                      (check--stop-process entry)))
                  (setf running (remove-if #'check-process-status running))
                  (when running
                    (sleep 0.05)))
      (dolist (entry entries)
        (when (and (check-process-process entry)
                   (null (check-process-status entry)))
          (check--stop-process entry)))))
  entries)

(defun check--print-process-log (entry)
  "Print ENTRY's failure and captured output without hiding worker diagnostics."
  (format *error-output* "~&~A (exit ~A)~@[ : ~A~]~%~A~%"
          (check-process-label entry) (check-process-status entry)
          (check-process-problem entry)
          (if (probe-file (check-process-output entry))
              (uiop:read-file-string (check-process-output entry))
              "Worker log is missing.")))

(defun check--environment-with (overrides)
  "Return the process environment with OVERRIDES replacing same-named entries.

A duplicate later in the environment list wins in child processes, so an
inherited XDG or HOME entry would silently defeat an override placed first."
  (let ((names (mapcar (lambda (entry) (subseq entry 0 (position #\= entry))) overrides)))
    (append (remove-if (lambda (entry)
                         (let ((name (subseq entry 0 (or (position #\= entry) (length entry)))))
                           (member name names :test #'string=)))
                       (sb-ext:posix-environ))
            overrides)))

(defun check--colorlisp-native-library-path ()
  "Resolve ColorLisp's native library before worker cache isolation begins."
  (uiop:native-namestring
   (uiop:symbol-call '#:colorlisp '#:native-library-path)))

(defun check--ensure-core (name source-root &key inputs build)
  "Return the cached core NAME of SOURCE-ROOT.

INPUTS is a function that returns the source files of the core. BUILD is called
with the core pathname if the cached core does not match those files or this
runtime. Cores are cached beside the FASL files, so runtimes do not share them."
  (let ((core (asdf:apply-output-translations
               (merge-pathnames (format nil "check-images/~A/~:*~A.core" name) source-root))))
    (unless (uiop:symbol-call '#:sbcl-generations '#:image-current-core core source-root
                              :inputs inputs)
      (format t "~&Building the ~A image.~%" name)
      (finish-output)
      (funcall build core))
    core))

(defun check--active-core (source-root)
  "Return a core of the active image that matches SOURCE-ROOT.

Cases that start a fresh Autolith, such as pristine Lisp workers, boot this core
instead of loading every FASL. A fresh process saves it, so it holds nothing
from this runner's heap."
  (check--ensure-core
   "active" source-root
   :inputs (symbol-function (find-symbol "ACTIVE-IMAGE-SOURCE-PATHS" '#:autolith))
   :build  (lambda (core)
             (uiop:symbol-call '#:autolith '#:active-image-install source-root core
                               :saver ':fresh-process))))

(defun check--worker-core (source-root)
  "Return a core of the test image that matches SOURCE-ROOT."
  (let ((script                      (merge-pathnames "script/test-worker.lisp" source-root))
        (*check-script-library-mode* t))
    (load script)
    (check--ensure-core
     "test-worker" source-root
     :inputs (symbol-function 'test-worker-source-paths)
     :build
     (lambda (core)
       (uiop:symbol-call
        '#:sbcl-generations '#:image-install source-root core
        :inputs         (symbol-function 'test-worker-source-paths)
        :toplevel       (symbol-function 'test-worker--toplevel)
        :prepare        (lambda ()
                          (uiop:symbol-call '#:autolith '#:active-image--prepare-saver))
        :saver          ':fresh-process
        :fresh-process-command
        (lambda (temporary)
          (append (check--runtime-command source-root)
                  (list (uiop:native-namestring script) "--save-core"
                        (uiop:native-namestring temporary))))
        :probe-runner   (uiop:symbol-call
                         '#:sbcl-generations '#:make-sbcl-core-probe-runner
                         :command (uiop:native-namestring sb-ext:*runtime-pathname*))
        :probe-argument (symbol-value
                         (find-symbol "*TEST-WORKER-PROBE-ARGUMENT*" '#:cl-user)))))))

(defun check--worker-command (&key source-root worker-core request result)
  "Return a preloaded worker command, or the raw-script command used by CLI fixtures."
  (if worker-core
      (progn
        (unless (probe-file worker-core)
          (check--fail "The generated test image is missing: ~A." worker-core))
        (list (uiop:native-namestring sb-ext:*runtime-pathname*) "--noinform"
              "--core" (uiop:native-namestring worker-core) "--end-runtime-options"
              (uiop:native-namestring source-root)
              (uiop:native-namestring request) (uiop:native-namestring result)))
      (append (check--runtime-command source-root)
              (list (namestring (merge-pathnames "script/test-worker.lisp" source-root))
                    (namestring request) (namestring result)))))

(defun check--run-workers (cases &key source-root temporary-root active-core worker-core
                                     (jobs (check--processor-count)))
  "Run CASES in isolated images and remove their owned fixture directories.
Parent cleanup follows process-group termination, including crashes and cancellation.
WORKER-CORE contains the test system; ACTIVE-CORE is passed separately for cases
that start fresh Autolith processes. Private XDG roots isolate user preferences."
  (let ((entries nil) (results nil) (fixture-roots nil) (successful-p t)
        (colorlisp-native-library (check--colorlisp-native-library-path)))
    (unwind-protect
         (progn
           (loop for partition in (check--partition-cases cases jobs) for index from 1
                 for directory = (merge-pathnames (format nil "worker-~D/" index) temporary-root)
                 for request = (merge-pathnames "request.sexp" directory)
                 for result = (merge-pathnames "result.sexp" directory)
                 for names = (mapcar #'string-downcase partition)
                 for fixture-root = (uiop:symbol-call '#:autolith '#:test-make-temporary-root)
                 do (push fixture-root fixture-roots)
                    (ensure-directories-exist request)
                    (check--write-form request (list :version 1 :cases names
                                                    :temporary-root fixture-root))
                    (push (make-check-process
                           :label       (format nil "Test worker ~D" index)
                           :names names :result-path result
                           :output      (merge-pathnames "output.log" directory)
                           :environment (check--environment-with
                                         (append
                                          (loop for (variable child) in '(("XDG_CONFIG_HOME" "config/")
                                                                          ("XDG_STATE_HOME" "state/")
                                                                          ("XDG_CACHE_HOME" "cache/"))
                                                collect (format nil "~A=~A" variable
                                                                (uiop:native-namestring
                                                                 (merge-pathnames child fixture-root))))
                                          (list (format nil "AUTOLITH_TEST_ACTIVE_CORE=~A"
                                                        (uiop:native-namestring active-core))
                                                (format nil "AUTOLITH_TEST_BUILD_CACHE=~A"
                                                        (or (uiop:getenv "XDG_CACHE_HOME") "")))
                                          #+darwin (list "TMPDIR=/private/tmp/")
                                          (when colorlisp-native-library
                                            (list (format nil "COLORLISP_NATIVE_LIBRARY=~A"
                                                          colorlisp-native-library)))
                                          (when worker-core
                                            (list (format nil "AUTOLITH_TEST_WORKER_CORE=~A"
                                                          (uiop:native-namestring worker-core))))))
                           :command     (check--worker-command :source-root source-root
                                                              :worker-core  worker-core
                                                              :request request :result result))
                          entries))
           (setf entries (nreverse entries))
           (format t "~&Running ~D cases in ~D isolated workers.~%" (length cases) (length entries))
           (check--run-processes entries :jobs jobs)
           (dolist (entry entries)
             (handler-case
                 (let ((result (check--validate-result
                                (check--read-single-form (check-process-result-path entry))
                                (check-process-names entry))))
                   (push result results)
                   (unless (or (check-process-problem entry)
                               (= (check-process-status entry)
                                  (if (getf result :failures) 1 0)))
                     (setf (check-process-problem entry) "Unexpected worker exit status."))
                   (when (getf result :failures)
                     (setf successful-p nil)))
               (error (condition)
                 (unless (check-process-problem entry)
                   (setf (check-process-problem entry) (princ-to-string condition)))))
             (when (or (check-process-problem entry) (not (zerop (check-process-status entry))))
               (setf successful-p nil)
               (check--print-process-log entry)))
           (let* ((reported-names (remove-duplicates
                                    (loop for result in (reverse results)
                                          append (mapcar #'first (getf result :timings)))
                                    :test #'string=))
                  (missing-names  (set-difference (mapcar #'string-downcase cases)
                                                  reported-names :test #'string=))
                  (invalid-shards (loop for entry in entries
                                        when (check-process-problem entry)
                                          collect (check-process-label entry))))
             (format t "~&Coverage: assigned ~D cases in ~D shards; validated reported ~D cases in ~D shards.~%"
                     (length cases) (length entries) (length reported-names) (length results))
             (when (or missing-names invalid-shards)
               (format t "Coverage gaps: ~D missing cases, ~D invalid shards.~%"
                       (length missing-names) (length invalid-shards))
               (when missing-names
                 (format t "Missing cases: ~{~A~^, ~}~%" missing-names))
               (when invalid-shards
                 (format t "Invalid shards: ~{~A~^, ~}~%" invalid-shards)))
             (finish-output))
           (let* ((timings   (loop for result in results append (getf result :timings)))
                  (aggregate (list :version  1
                                   :cases    (loop for result in results sum (getf result :cases))
                                   :checks   (loop for result in results sum (getf result :checks))
                                   :failures (loop for result in (reverse results)
                                                   append (getf result :failures))
                                   :timings  (loop for case in cases
                                                   for timing = (assoc (string-downcase case) timings
                                                                       :test #'string=)
                                                   when timing collect timing))))
             (and (uiop:symbol-call '#:autolith '#:tests-report aggregate) successful-p)))
      (dolist (root fixture-roots)
        (check--delete-temporary-root root)))))

(defun check--committed-version (source-root)
  "Return the parent/HEAD VERSION used by pristine source fallback."
  (let ((version
          (string-right-trim
           '(#\Newline #\Return)
           (uiop:run-program
            (if (probe-file (merge-pathnames ".jj/" source-root))
                (list "jj" "--no-pager" "--color" "never"
                      "--repository" (namestring source-root)
                      "file" "show" "-r" "@-" "VERSION")
                (list "git" "-C" (namestring source-root) "show" "HEAD:VERSION"))
            :directory source-root :output ':string))))
    (unless (uiop:symbol-call :autolith '#:release-tag-valid-p
                              (format nil "v~A" version))
      (check--fail "Committed VERSION does not contain one semantic version."))
    version))

(defun check--run-recovery (&key source-root temporary-root quicklisp-setup jobs)
  "Run the pristine probe and clean source boot with bounded concurrency."
  (let* ((data-root      (autolith-application-root :data))
         (core           (pathname (or (uiop:getenv "AUTOLITH_RECOVERY_CORE")
                                       (merge-pathnames "recovery/autolith-recovery.core" data-root))))
         (manifest-path  (merge-pathnames "manifest.sexp" core))
         (temporary-home (merge-pathnames "home/" temporary-root))
         (command        (list (or (uiop:getenv "AUTOLITH_SBCL") "sbcl")
                               "--noinform" "--core" (namestring core)
                               "--end-runtime-options" (namestring source-root))))
    (unless (and (probe-file core) (probe-file manifest-path))
      (check--fail "Autolith's pristine recovery image is missing; run ./script/bootstrap."))
    (let ((manifest (check--read-single-form manifest-path)))
      (unless (and (listp manifest) (eq (first manifest) :recovery-image)
                   (eql (getf (rest manifest) :version) 2)
                   (equal (truename (getf (rest manifest) :core)) (truename core)))
        (check--fail "Autolith's pristine recovery manifest is invalid.")))
    (ensure-directories-exist temporary-home)
    (let ((pointer
            (merge-pathnames
             "state/autolith/current-image-commit.sexp" temporary-root)))
      (ensure-directories-exist pointer)
      (with-open-file (stream pointer
                              :direction         :output
                              :if-exists         :supersede
                              :if-does-not-exist :create)
        (write-line "This is not a private commit pointer." stream)))
    (let ((entries
            (loop for label in '("Recovery probe" "Recovery boot")
                  for filename in '("probe.log" "boot.log")
                  for arguments in
                  (list (append command '("--probe"))
                        (append command '("--" "--version")))
                  for environment in
                  (list nil
                        (check--environment-with
                         (list (format nil "HOME=~A" temporary-home)
                               (format nil "XDG_CONFIG_HOME=~Aconfig/" temporary-root)
                               (format nil "XDG_DATA_HOME=~Adata/" temporary-root)
                               (format nil "XDG_STATE_HOME=~Astate/" temporary-root)
                               (format nil "XDG_CACHE_HOME=~Acache/" temporary-root)
                               (format nil "AUTOLITH_PROJECT_SETUP=~A" quicklisp-setup))))
                  collect (make-check-process
                           :label label :command arguments
                           :environment environment
                           :output      (merge-pathnames filename temporary-root)))))
      (check--run-processes entries :jobs jobs)
      (let ((failed-p nil))
        (dolist (entry entries)
          (when (or (check-process-problem entry) (not (zerop (check-process-status entry))))
            (setf failed-p t)
            (check--print-process-log entry)))
        (when failed-p
          (check--fail "Recovery subprocess checks failed.")))
      (let ((probe (check--read-single-form (check-process-output (first entries))))
            (boot  (uiop:read-file-string (check-process-output (second entries)))))
        (unless (and (listp probe) (eq (first probe) :recovery-probe)
                     (eql (getf (rest probe) :version) 2))
          (check--print-process-log (first entries))
          (check--fail "Autolith's pristine recovery probe is invalid."))
        (unless (and (search "Starting clean committed source" boot)
                     (search (format nil "autolith version ~A"
                                     (check--committed-version source-root))
                             boot))
          (check--print-process-log (second entries))
          (check--fail "Recovery did not boot clean committed source."))))
    (format t "~&Recovery checks passed.~%")
    t))

(defun check--test-load-lock-pathname (source-root)
  "Return the shared test-loader lock in the writable FASL-cache directory."
  (merge-pathnames "test-load.lock"
                   (or (autolith-script-environment-directory "AUTOLITH_ASDF_CACHE")
                       (merge-pathnames ".qlot/" source-root))))

(defun check--load-test-system (source-root)
  "Load core and repository lode tests under the FASL lock."
  (asdf:load-system :ls-flock)
  (uiop:symbol-call '#:ls-flock '#:call-with-file-lock
                    (check--test-load-lock-pathname source-root)
                    (lambda ()
                      (autolith-script-register-repository-lodes source-root)
                      (asdf:load-system :autolith/repository-tests))))

(defun check--load-dependencies (source-root)
  "Make the locked dependencies of SOURCE-ROOT loadable and return their setup pathname."
  (let ((setup (merge-pathnames ".qlot/setup.lisp" source-root)))
    (let ((required (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 (uiop:read-file-string
                                  (merge-pathnames "sbcl.version" source-root)))))
      (unless (string= (lisp-implementation-version) required)
        (check--fail "Checks require SBCL ~A, but this process is SBCL ~A. Set AUTOLITH_SBCL to the required runtime."
                     required (lisp-implementation-version))))
    (unless (autolith-script-load-dependencies setup)
      (check--fail "Locked dependencies are missing; run ./script/bootstrap."))
    (asdf:load-system :ls-compat/posix)
    setup))

(defun check--load-tests (source-root &key build-sandbox)
  "Load the test system of SOURCE-ROOT, and first build the sandbox helpers with BUILD-SANDBOX."
  (when build-sandbox
    (load (merge-pathnames "script/build-sandbox.lisp" source-root)))
  (autolith-script-configure-locked-cffi)
  (asdf:load-asd (merge-pathnames "autolith.asd" source-root))
  (check--load-test-system source-root))

(defun check--load-source-checks (source-root)
  "Install the development tools and load cheque, the source checker, into this process.

Only this process runs the source checks, so test images never carry cheque."
  (load (merge-pathnames "script/check-dependencies.lisp" source-root))
  (autolith-ensure-check-dependencies source-root (check--runtime-command source-root))
  (autolith-register-check-dependencies source-root)
  (asdf:load-system :cheque))

(defun check--select-tests (suites tests)
  "Return the test cases SUITES and TESTS select; unknown selectors signal an error."
  (uiop:symbol-call '#:autolith '#:tests-select :suites suites :tests tests))

(defun check--project (source-root)
  "Return the cheque project SOURCE-ROOT's cheque.sexp describes."
  (uiop:symbol-call '#:cheque '#:project-read source-root))

(defun check--source-findings (source-root &key fix)
  "Return the source rules' findings in SOURCE-ROOT, repairing what they can first with FIX.

cheque builds its private parinfer library on first use rather than every
bootstrap and release build."
  (uiop:symbol-call '#:cheque '#:source-check-run (check--project source-root)
                    :fix              fix
                    :parinfer-library (uiop:symbol-call '#:cheque
                                                        '#:source-parinfer-library-ensure)
                    :stream           *standard-output*))

(defun check--start-warnings (source-root temporary-root)
  "Start the clean compile that records SOURCE-ROOT's unsilenced warnings."
  (uiop:symbol-call '#:cheque '#:source-warning-run-start (check--project source-root)
                    :command   (check--runtime-command source-root)
                    :directory (merge-pathnames "warnings/" temporary-root)))

(defun check--stop-warnings (run)
  "Stop the clean compile RUN when it is still running."
  (let ((process (uiop:symbol-call '#:cheque '#:source-warning-run-process run)))
    (when (uiop:process-alive-p process)
      (uiop:terminate-process process :urgent t)
      (uiop:wait-process process))))

(defun check--report-findings (findings)
  "Print the source and warning FINDINGS and their summary."
  (uiop:symbol-call '#:cheque '#:source-check-report findings *standard-output*))

(defun check--run-fix (source-root)
  "Repair what the source rules can, report the rest, and return the exit status."
  (let ((findings (check--source-findings source-root :fix t)))
    (check--report-findings findings)
    (if findings 1 0)))

(defun check--run (options source-root)
  "Run the checks OPTIONS select and return the exit status.

Complete runs and source checks load cheque. All runs except source checks load
the test system."
  (let* ((suites          (getf options :suites))
         (tests           (getf options :tests))
         (list-p          (getf options :list))
         (source-only-p   (getf options :source))
         (complete-p      (not (or suites tests)))
         (quicklisp-setup (check--load-dependencies source-root))
         (cases           (unless source-only-p
                            ;; Compile once before concurrent processes load the same FASL cache.
                            (check--load-tests source-root :build-sandbox (not list-p))
                            (check--select-tests suites tests))))
    (unless (or source-only-p cases)
      (check--fail "No test cases matched the selection."))
    (when list-p
      (uiop:symbol-call '#:autolith '#:tests-list :suites suites :tests tests)
      (return-from check--run 0))
    (when complete-p
      (check--load-source-checks source-root))
    (let ((temporary-root (merge-pathnames
                           (format nil "autolith-check-~D-~D/" (sb-posix:getpid)
                                   (random most-positive-fixnum))
                           (uiop:temporary-directory)))
          (jobs           (getf options :jobs))
          (warnings       nil))
      (unwind-protect
           (progn
             (when complete-p
               (setf warnings (check--start-warnings source-root temporary-root)))
             (let* ((findings (and complete-p (check--source-findings source-root)))
                    (passed-p (or source-only-p
                                  (check--run-workers
                                   cases
                                   :source-root    source-root
                                   :temporary-root temporary-root
                                   :active-core    (check--active-core source-root)
                                   :worker-core    (check--worker-core source-root)
                                   :jobs           jobs))))
               (when (and complete-p (not source-only-p))
                 (check--run-recovery :source-root     source-root
                                      :temporary-root  temporary-root
                                      :quicklisp-setup quicklisp-setup
                                      :jobs            jobs))
               (when complete-p
                 (setf findings
                       (append findings
                               (uiop:symbol-call '#:cheque '#:source-warning-run-finish
                                                 warnings)))
                 (check--report-findings findings))
               (if (and passed-p (null findings))
                   0
                   1)))
        (when warnings
          (check--stop-warnings warnings))
        (check--delete-temporary-root temporary-root)))))

(defun check--delete-temporary-root (pathname)
  "Delete the directory tree at PATHNAME if it exists."
  (uiop:symbol-call '#:ls-compat.posix '#:delete-directory-tree pathname
                    :validate t :if-does-not-exist ':ignore))

(defun check-main (arguments source-root)
  "Execute the test CLI and return its exit status."
  (handler-case
      (let ((options (check--parse-arguments arguments)))
        (cond
          ((getf options :help)
           (check--usage)
           0)
          ((getf options :fix)
           (check--load-dependencies source-root)
           (check--load-source-checks source-root)
           (check--run-fix source-root))
          (t
           (check--run options source-root))))
    (error (condition)
      (format *error-output* "~&Test command failed: ~A~%" condition)
      1)))

(unless *check-script-library-mode*
  (uiop:quit
   (check-main (uiop:command-line-arguments)
               (uiop:pathname-parent-directory-pathname
                (uiop:pathname-directory-pathname (truename *load-truename*))))))
