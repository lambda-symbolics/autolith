(in-package #:cl-user)

(require :asdf)
(require :sb-bsd-sockets)

;;;; -- Release Smoke Check --
;;; Start a packaged launcher with empty state roots and submit prose through
;;; script mode. The first session has no selected model. The second session
;;; uses a local stub of an OpenAI-compatible Chat Completions provider.

(defparameter *release-smoke-session-seconds* 300
  "The number of seconds that one script-mode session may run before the check fails.")

(defparameter *release-smoke-reply* "Release smoke reply."
  "The assistant text that the stub provider streams for every completion request.")

(defparameter *release-smoke-key* "release-smoke-placeholder"
  "The placeholder API key that the session sends to the stub provider as a bearer token.")

(defparameter *release-smoke-provider-registration*
  "(register-openai-compatible-provider
 :name                         \"release-smoke\"
 :endpoint                     \"http://127.0.0.1:~D/v1/chat/completions\"
 :models                       '(\"smoke-model\")
 :api-key-environment-variable \"AUTOLITH_RELEASE_SMOKE_KEY\"
 :stream-usage-p               nil)
"
  "The init.lisp form that registers the stub provider. The directive receives the stub port.")

(defclass release-smoke-provider ()
  ((listener
    :initarg       :listener
    :reader        release-smoke-provider-listener
    :documentation "The loopback socket that accepts completion requests.")
   (authorizations
    :initform      '()
    :accessor      release-smoke-provider-authorizations
    :documentation "The Authorization header of each completion request, newest first.")
   (lock
    :initform      (sb-thread:make-mutex :name "Release smoke provider")
    :reader        release-smoke-provider-lock
    :documentation "The lock that guards the recorded authorizations.")
   (stopping-p
    :initform      nil
    :accessor      release-smoke-provider-stopping-p
    :documentation "True after the check asks the serving thread to stop.")
   (thread
    :initform      nil
    :accessor      release-smoke-provider-thread
    :documentation "The thread that answers accepted connections."))
  (:documentation "A local stub of an OpenAI-compatible Chat Completions endpoint."))


;;;; -- Checks --

(defun release-smoke-run (launcher root)
  "Run both smoke sessions of LAUNCHER below the directory ROOT."
  (release-smoke--check-without-model launcher (merge-pathnames "fresh/" root))
  (format t "~&Release smoke: prose without a selected model left no crash capsule.~%")
  (release-smoke--check-provider-turn launcher (merge-pathnames "stub/" root))
  (format t "~&Release smoke: a provider turn showed the stub reply.~%")
  nil)

(defun release-smoke--check-without-model (launcher root)
  "Check that prose on a fresh installation under ROOT leaves no crash capsule."
  (let* ((environment (release-smoke--session-environment root))
         (log         (merge-pathnames "session.log" root))
         (status      (release-smoke--run-session launcher
                                                  :environment environment
                                                  :input       (format nil "Hello from the release smoke check.~%")
                                                  :log         log)))
    (release-smoke--check-crash-capsules root log)
    (unless (zerop status)
      (release-smoke--fail "a session without a selected model exited with status ~D.~%~A"
                           status (uiop:read-file-string log))))
  nil)

(defun release-smoke--check-provider-turn (launcher root)
  "Check that a session under ROOT shows the reply of the stub provider."
  (let ((provider (release-smoke--start-provider))
        (init     (merge-pathnames "config/autolith/init.lisp" root))
        (log      (merge-pathnames "session.log" root)))
    (unwind-protect
         (let ((status nil)
               (output nil))
           (ensure-directories-exist init)
           (with-open-file (stream init :direction ':output :if-exists ':supersede)
             (format stream *release-smoke-provider-registration*
                     (release-smoke--provider-port provider)))
           (setf status (release-smoke--run-session
                         launcher
                         :environment (release-smoke--session-environment
                                       root
                                       (format nil "AUTOLITH_RELEASE_SMOKE_KEY=~A"
                                               *release-smoke-key*))
                         :arguments   '("--model" "release-smoke/smoke-model")
                         :input       (format nil "Reply with the release smoke text.~%")
                         :log         log)
                 output (uiop:read-file-string log))
           (release-smoke--check-crash-capsules root log)
           (unless (zerop status)
             (release-smoke--fail "a provider session exited with status ~D.~%~A" status output))
           (unless (search *release-smoke-reply* output)
             (release-smoke--fail "the provider session did not show the stub reply.~%~A" output))
           (unless (member (format nil "Bearer ~A" *release-smoke-key*)
                           (sb-thread:with-mutex ((release-smoke-provider-lock provider))
                             (copy-list (release-smoke-provider-authorizations provider)))
                           :test #'string=)
             (release-smoke--fail "the stub provider received no request with the configured key.")))
      (release-smoke--stop-provider provider)))
  nil)


;;;; -- Sessions --

(defun release-smoke--session-environment (root &rest overrides)
  "Return a child environment with a private home and state roots below ROOT.

OVERRIDES are additional NAME=VALUE entries."
  (flet ((entry (name directory)
           "Return NAME=DIRECTORY for a new directory below ROOT."
           (let ((pathname (merge-pathnames directory root)))
             (ensure-directories-exist pathname)
             (format nil "~A=~A" name (uiop:native-namestring pathname)))))
    (release-smoke--environment-with
     (append (list (entry "HOME"            "home/")
                   (entry "XDG_CONFIG_HOME" "config/")
                   (entry "XDG_DATA_HOME"   "data/")
                   (entry "XDG_STATE_HOME"  "state/")
                   (entry "XDG_CACHE_HOME"  "cache/")
                   "AUTOLITH_NO_UPDATE_CHECK=1")
             overrides))))

(defun release-smoke--environment-with (overrides)
  "Return the process environment with OVERRIDES replacing entries with the same names.

A duplicate later in the environment list wins in child processes, so the
inherited entries with the same names are removed."
  (flet ((name (entry)
           "Return the variable name of the NAME=VALUE ENTRY."
           (subseq entry 0 (or (position #\= entry) (length entry)))))
    (let ((names (mapcar #'name overrides)))
      (append (remove-if (lambda (entry)
                           (member (name entry) names :test #'string=))
                         (sb-ext:posix-environ))
              overrides))))

(defun release-smoke--run-session (launcher &key environment arguments input log)
  "Run LAUNCHER with ARGUMENTS and INPUT on standard input, then stop its world server.

Run the session in the home directory beside LOG. Write standard output and
standard error to LOG. Return the exit status of the session. Fail if the
session runs longer than *RELEASE-SMOKE-SESSION-SECONDS*."
  (let ((input-file (make-pathname :type "input" :defaults log)))
    (with-open-file (stream input-file :direction ':output :if-exists ':supersede)
      (write-string input stream))
    (unwind-protect
         (let ((process  (uiop:launch-program (cons (uiop:native-namestring launcher) arguments)
                                              :input             input-file
                                              :output            log
                                              :if-output-exists  ':supersede
                                              :error-output      ':output
                                              :environment       environment
                                              :directory         (merge-pathnames "home/" (uiop:pathname-directory-pathname log))))
               (deadline (+ (get-internal-real-time)
                            (* *release-smoke-session-seconds* internal-time-units-per-second))))
           (loop while (uiop:process-alive-p process)
                 do (when (>= (get-internal-real-time) deadline)
                      (uiop:terminate-process process :urgent t)
                      (uiop:wait-process process)
                      (release-smoke--fail "a session ran longer than ~D seconds.~%~A"
                                           *release-smoke-session-seconds*
                                           (uiop:read-file-string log)))
                    (sleep 0.1))
           (uiop:wait-process process))
      (uiop:run-program (list (uiop:native-namestring launcher) "stop")
                        :output              ':interactive
                        :error-output        ':interactive
                        :environment         environment
                        :ignore-error-status t))))

(defun release-smoke--check-crash-capsules (root log)
  "Fail if a session under ROOT wrote a crash capsule. Include the session LOG in the report."
  (let ((capsules (directory (merge-pathnames "state/autolith/crashes/*.sexp" root))))
    (when capsules
      (release-smoke--fail "a session wrote a crash capsule.~%~{~A~%~}~A"
                           (mapcar #'uiop:read-file-string capsules)
                           (uiop:read-file-string log))))
  nil)


;;;; -- Stub Provider --

(defun release-smoke--start-provider ()
  "Start a stub provider on a free loopback port and return it."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket
                                 :type     ':stream
                                 :protocol ':tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
    (sb-bsd-sockets:socket-bind listener (sb-bsd-sockets:make-inet-address "127.0.0.1") 0)
    (sb-bsd-sockets:socket-listen listener 8)
    (let ((provider (make-instance 'release-smoke-provider :listener listener)))
      (setf (release-smoke-provider-thread provider)
            (sb-thread:make-thread (lambda () (release-smoke--serve provider))
                                   :name "Release smoke provider"))
      provider)))

(defun release-smoke--provider-port (provider)
  "Return the loopback port on which PROVIDER accepts connections."
  (nth-value 1 (sb-bsd-sockets:socket-name (release-smoke-provider-listener provider))))

(defun release-smoke--stop-provider (provider)
  "Stop the serving thread of PROVIDER and close its listener."
  (setf (release-smoke-provider-stopping-p provider) t)
  ;; A connection wakes the blocking accept so that the thread sees the flag.
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp)))
    (handler-case
        (sb-bsd-sockets:socket-connect socket
                                       (sb-bsd-sockets:make-inet-address "127.0.0.1")
                                       (release-smoke--provider-port provider))
      (sb-bsd-sockets:socket-error ()
        nil))
    (sb-bsd-sockets:socket-close socket))
  (sb-thread:join-thread (release-smoke-provider-thread provider) :default nil :timeout 10)
  (sb-bsd-sockets:socket-close (release-smoke-provider-listener provider))
  nil)

(defun release-smoke--serve (provider)
  "Answer connections to PROVIDER one at a time until the check stops it."
  (loop
    (let ((socket (sb-bsd-sockets:socket-accept (release-smoke-provider-listener provider))))
      (when (release-smoke-provider-stopping-p provider)
        (sb-bsd-sockets:socket-close socket)
        (return nil))
      (unwind-protect
           (handler-case
               (release-smoke--answer provider
                                      (sb-bsd-sockets:socket-make-stream
                                       socket
                                       :input        t
                                       :output       t
                                       :element-type '(unsigned-byte 8)
                                       :buffering    ':full))
             (error (condition)
               (format *error-output* "~&The stub provider could not answer a request: ~A~%"
                       condition)))
        (sb-bsd-sockets:socket-close socket)))))

(defun release-smoke--answer (provider stream)
  "Read one HTTP request from STREAM and answer it as the stub provider."
  (block nil
    (let* ((head    (release-smoke--read-head stream))
           (lines   (and head (release-smoke--head-lines head)))
           (request (first lines))
           (headers (rest lines)))
      (unless request
        (return nil))
      (let ((length (release-smoke--header-value headers "Content-Length")))
        (when length
          (let ((body (make-array (parse-integer length) :element-type '(unsigned-byte 8))))
            (read-sequence body stream))))
      (unless (and (eql 0 (search "POST " request))
                   (search "/v1/chat/completions " request))
        (release-smoke--write-response stream "404 Not Found" "text/plain" "")
        (return nil))
      (sb-thread:with-mutex ((release-smoke-provider-lock provider))
        (push (or (release-smoke--header-value headers "Authorization") "")
              (release-smoke-provider-authorizations provider)))
      (release-smoke--write-response stream "200 OK" "text/event-stream"
                                     (release-smoke--completion-events)))))

(defun release-smoke--read-head (stream)
  "Read one HTTP request head from octet STREAM and return it as a string.

Return NIL if STREAM ends before the blank line that ends the head."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop
      (let ((octet (read-byte stream nil nil)))
        (unless octet
          (return nil))
        (vector-push-extend octet octets)
        (when (and (>= (length octets) 4)
                   (equalp (subseq octets (- (length octets) 4)) #(13 10 13 10)))
          (return (sb-ext:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))
                                           :external-format ':latin-1)))))))

(defun release-smoke--head-lines (head)
  "Return the nonempty CRLF-separated lines of the HTTP request HEAD."
  (loop with start = 0
        for end = (search (coerce '(#\Return #\Newline) 'string) head :start2 start)
        while end
        when (> end start)
          collect (subseq head start end)
        do (setf start (+ end 2))))

(defun release-smoke--header-value (headers name)
  "Return the value of the header NAME in the HTTP header lines HEADERS, or NIL."
  (loop for line in headers
        for colon = (position #\: line)
        when (and colon (string-equal name (string-trim " " (subseq line 0 colon))))
          return (string-trim " " (subseq line (1+ colon)))))

(defun release-smoke--completion-events ()
  "Return the server-sent events that stream *RELEASE-SMOKE-REPLY* as one completion."
  (flet ((chunk (delta finish-reason)
           "Return one Chat Completions chunk with DELTA and FINISH-REASON as JSON text."
           (format nil "{\"id\":\"chatcmpl-release-smoke\",\"object\":\"chat.completion.chunk\",~
                        \"created\":0,\"model\":\"smoke-model\",\"choices\":[{\"index\":0,~
                        \"delta\":~A,\"finish_reason\":~A}]}"
                   delta finish-reason)))
    (format nil "data: ~A~%~%data: ~A~%~%data: [DONE]~%~%"
            (chunk (format nil "{\"role\":\"assistant\",\"content\":\"~A\"}" *release-smoke-reply*)
                   "null")
            (chunk "{}" "\"stop\""))))

(defun release-smoke--write-response (stream status content-type body)
  "Write an HTTP response with STATUS, CONTENT-TYPE and the text BODY to octet STREAM."
  (let* ((octets (sb-ext:string-to-octets body :external-format ':utf-8))
         (head   (format nil "HTTP/1.1 ~A~C~CContent-Type: ~A~C~CCache-Control: no-cache~C~C~
                              Content-Length: ~D~C~CConnection: close~C~C~C~C"
                         status #\Return #\Newline
                         content-type #\Return #\Newline
                         #\Return #\Newline
                         (length octets) #\Return #\Newline
                         #\Return #\Newline #\Return #\Newline)))
    (write-sequence (sb-ext:string-to-octets head :external-format ':latin-1) stream)
    (write-sequence octets stream)
    (finish-output stream))
  nil)

(defun release-smoke--fail (control &rest arguments)
  "Signal a release smoke failure with a message formatted from CONTROL and ARGUMENTS."
  (error 'release-smoke-error :message (apply #'format nil control arguments)))


;;;; -- Conditions --

(define-condition release-smoke-error (error)
  ((message
    :initarg       :message
    :reader        release-smoke-error-message
    :documentation "The description of the failed expectation."))
  (:documentation "A failed expectation of the release smoke check.")
  (:report (lambda (condition stream)
             (write-string (release-smoke-error-message condition) stream))))


;;;; -- Entry --

(let ((arguments (uiop:command-line-arguments)))
  (handler-case
      (progn
        (unless (<= 1 (length arguments) 2)
          (release-smoke--fail "usage: release-smoke.lisp LAUNCHER [ROOT]"))
        (let ((launcher (uiop:ensure-absolute-pathname (uiop:parse-native-namestring (first arguments))
                                                       (uiop:getcwd)))
              (root     (uiop:ensure-directory-pathname
                         (uiop:ensure-absolute-pathname
                          (uiop:parse-native-namestring
                           (or (second arguments)
                               (format nil "~Aautolith-release-smoke-~D/"
                                       (uiop:native-namestring (uiop:temporary-directory))
                                       (get-universal-time))))
                          (uiop:getcwd)))))
          (when (probe-file root)
            (release-smoke--fail "the smoke root ~A already exists." (uiop:native-namestring root)))
          (handler-bind ((release-smoke-error
                           (lambda (condition)
                             (declare (ignore condition))
                             (format *error-output* "~&The session state remains in ~A.~%"
                                     (uiop:native-namestring root)))))
            (release-smoke-run launcher root))
          (uiop:delete-directory-tree root :validate t :if-does-not-exist ':ignore)))
    (release-smoke-error (condition)
      (format *error-output* "~&Release smoke check failed: ~A~%" condition)
      (finish-output *error-output*)
      (uiop:quit 1))))
