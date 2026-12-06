(in-package #:autolith)

;;;; -- Supervised One-Shot Processes --

(defstruct (supervised-process (:constructor supervised-process-create))
  "One child and its I/O thread, with serialized synchronous teardown."
  process thread (lock (bt:make-lock "supervised process lifecycle")) stopped-p)

(-> supervised-process-environment () list)
(defun supervised-process-environment ()
  "Return the environment for a supervised child.

Use a fixed locale and forward any set runtime paths, certificate paths and
DO_NOT_TRACK. The runtime paths include PATH, LD_LIBRARY_PATH,
DYLD_LIBRARY_PATH and DYLD_FALLBACK_LIBRARY_PATH."
  (cons "LANG=en_US.UTF-8"
        (loop for name in '("PATH" "LD_LIBRARY_PATH" "DYLD_LIBRARY_PATH" "DYLD_FALLBACK_LIBRARY_PATH"
                            "SYSTEMROOT" "WINDIR" "TEMP" "TMP" "TMPDIR" "SBCL_HOME"
                            "SSL_CERT_FILE" "SSL_CERT_DIR" "NIX_SSL_CERT_FILE" "DO_NOT_TRACK")
              for value = (uiop:getenv name)
              when value collect (concatenate 'string name "=" value))))

(defparameter *supervised-process-loader-variables*
  '("AUTOLITH_PROJECT_SETUP" "ASDF" "CL_SOURCE_REGISTRY" "ASDF_OUTPUT_TRANSLATIONS")
  "Variables that select where a source-loaded Autolith finds its ASDF and dependency systems.")

(defvar *supervised-process-loader-environment* ':unrecorded
  "The loader variables this image was started with, as NAME=VALUE strings.
MAIN records them on entry, before it restores the caller's own ASDF variables,
because the restored process environment no longer says how this image loaded.")

(-> supervised-process-capture-loader-environment () list)
(defun supervised-process-capture-loader-environment ()
  "Return the loader variables set in the current process environment as NAME=VALUE strings."
  (loop for name in *supervised-process-loader-variables*
        for value = (uiop:getenv name)
        when value collect (concatenate 'string name "=" value)))

(-> supervised-process-record-loader-environment () null)
(defun supervised-process-record-loader-environment ()
  "Record how this image loaded its systems for children that load Autolith from source."
  (setf *supervised-process-loader-environment* (supervised-process-capture-loader-environment))
  nil)

(-> supervised-process-command-environment (list) list)
(defun supervised-process-command-environment (command)
  "Return the environment for a one-shot child running COMMAND.
A child that boots a core gets only SUPERVISED-PROCESS-ENVIRONMENT. A child that
loads Autolith from source, with no --core in COMMAND, also inherits the loader
selection this image was started with, so it finds the same dependency systems."
  (if (member "--core" command :test #'equal)
      (supervised-process-environment)
      (append (supervised-process-environment)
              (if (eq *supervised-process-loader-environment* ':unrecorded)
                  (supervised-process-capture-loader-environment)
                  *supervised-process-loader-environment*))))

(-> git-process-environment (&key (:overrides list) (:absolute-xdg-p boolean)) list)
(defun git-process-environment (&key overrides absolute-xdg-p)
  "Assemble process-local Git bindings, excluding inherited repository selectors.
OVERRIDES take precedence. ABSOLUTE-XDG-P restricts forwarded XDG_CONFIG_HOME
when the caller also uses it to grant sandbox read access."
  (append overrides
          (loop for name in '("PATH" "HOME" "USERPROFILE" "SYSTEMROOT" "WINDIR"
                              "TMPDIR" "TMP" "TEMP" "LANG" "LC_ALL" "XDG_CONFIG_HOME")
                for value = (uiop:getenv name)
                for prefix = (concatenate 'string name "=")
                when (and value
                          (or (not absolute-xdg-p) (not (string= name "XDG_CONFIG_HOME"))
                              (and (plusp (length value))
                                   (uiop:absolute-pathname-p (uiop:parse-native-namestring value))))
                          (notany (lambda (binding) (uiop:string-prefix-p prefix binding)) overrides))
                  collect (concatenate 'string prefix value))))

(-> supervised-process-read-data (stream) t)
(defun supervised-process-read-data (stream)
  "Read one bounded printer-compatible data response without owning STREAM.

The process owner retains cancellation, EOF handling and teardown authority."
  (sexp-config:read-next-source
   stream
   (make-source-grammar
    :label                     "One-shot process data"
    :maximum-depth 128 :maximum-nodes 65536 :maximum-string-characters (* 16 1024 1024)
    :improper-lists-permitted-p t :readable-strings-permitted-p t
    :octet-vectors-permitted-p t :qualified-common-lisp-symbols-permitted-p t
    :read-default-float-format 'single-float
    :allowed-atom-predicate
    (lambda (value)
      (or (null value) (eq value t) (keywordp value) (stringp value)
          (numberp value) (typep value '(vector (unsigned-byte 8))))))
   :maximum-octets (* 32 1024 1024)))

(-> supervised-process-exchange (t t) t)
(defun supervised-process-exchange (process request)
  "Write REQUEST and read one response without reader evaluation."
  (handler-case
      (progn
        (let ((*print-readably* t) (*print-pretty* nil)
              (input (uiop:process-info-input process)))
          (write request :stream input)
          (terpri input)
          (finish-output input)
          (close input))
        (supervised-process-read-data (uiop:process-info-output process)))
    (error () nil)))

(-> supervised-process-terminate (t) null)
(defun supervised-process-terminate (process)
  "Kill and reap a UIOP child; its request owner closes streams after joining I/O."
  (when process
    (uiop:terminate-process process :urgent t)
    (uiop:wait-process process))
  nil)

(-> supervised-process--close-streams (t) null)
(defun supervised-process--close-streams (process)
  "Abort protocol streams after their I/O thread has finished."
  (when process
    (dolist (stream (list (uiop:process-info-error-output process)
                         (uiop:process-info-input process)
                         (uiop:process-info-output process)))
      (when (streamp stream)
        (handler-case (close stream :abort t)
          (stream-error () nil)))))
  nil)

(-> supervised-process-stop (supervised-process &key (:terminate function)) null)
(defun supervised-process-stop (record &key (terminate #'supervised-process-terminate))
  "Serialize child termination for RECORD using TERMINATE."
  (bt:with-lock-held ((supervised-process-lock record))
    (unless (supervised-process-stopped-p record)
      (funcall terminate (supervised-process-process record))
      (setf (supervised-process-stopped-p record) t)))
  nil)

(-> supervised-process--join-io (supervised-process) null)
(defun supervised-process--join-io (record)
  "Cancel owned I/O after child retirement, and wait for its unwind."
  (let ((thread      (supervised-process-thread record))
        (cancelled-p nil))
    (when thread
      (when (bt:thread-alive-p thread)
        (setf cancelled-p t)
        (handler-case (bt:destroy-thread thread)
          (sb-thread:interrupt-thread-error () nil)))
      (handler-case (bt:join-thread thread)
        (sb-thread:join-thread-error (condition)
          (unless (and cancelled-p
                       (eq (sb-thread:join-thread-problem condition) ':abort))
            (error condition))))))
  nil)

(-> supervised-process-request
    (supervised-process t &key (:start function)
                              (:active-p (option function)) (:accept (option function))
                              (:stop function) (:complete (option function))) t)
(defun supervised-process-request (record request &key start active-p accept
                                                      (stop #'supervised-process-stop) complete)
  "Exchange REQUEST until completion or explicit retirement.
START receives an installer function accepting the newly launched process. Owners
must install its process and I/O thread and register RECORD atomically with their
admission check. ACTIVE-P checks continuing authority. ACCEPT, when supplied,
receives a response thunk to call under the owner's authorization lock. STOP kills
and reaps the child. The owner cancels and joins I/O before closing streams;
COMPLETE then releases owner records."
  (let ((result      nil)
        (done        nil)
        (result-lock (bt:make-lock "supervised process response")))
    (unwind-protect
         (progn
           (funcall start
                    (lambda (process)
                      (setf (supervised-process-process record) process
                            (supervised-process-thread record)
                            (bt:make-thread
                             (lambda ()
                               (let ((response (supervised-process-exchange process request)))
                                 (bt:with-lock-held (result-lock)
                                   (setf result response done t))))
                             :name "supervised subprocess I/O"))))
           (when (supervised-process-process record)
             (loop
               (when (bt:with-lock-held (result-lock) done) (return))
               (unless (or (null active-p) (funcall active-p)) (return))
               (sleep 0.005))
             (let ((response (lambda ()
                               (bt:with-lock-held (result-lock)
                                 (when done result)))))
               (if accept
                   (funcall accept response)
                   (when (or (null active-p) (funcall active-p))
                     (funcall response))))))
      (unwind-protect
           (funcall stop record)
        (unwind-protect
             (supervised-process--join-io record)
          (unwind-protect
               (supervised-process--close-streams (supervised-process-process record))
            (when complete (funcall complete record))))))))
