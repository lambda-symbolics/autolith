(in-package #:cl-user)

(require :asdf)
(require :sb-bsd-sockets)
(require :sb-posix)

;;;; -- Release Smoke Check --

(defparameter *release-smoke-reply* "Release smoke reply."
  "The assistant text that the stub provider streams for every completion request.")

(defparameter *release-smoke-key* "release-smoke-placeholder"
  "The placeholder API key that the session sends to the stub provider.")

(defparameter *release-smoke-provider-registration*
  "(register-openai-compatible-provider
 :name                         \"release-smoke\"
 :endpoint                     \"http://127.0.0.1:~D/v1/chat/completions\"
 :models                       '(\"smoke-model\")
 :api-key-environment-variable \"AUTOLITH_RELEASE_SMOKE_KEY\"
 :stream-usage-p               nil)
"
  "The init.lisp form that registers the stub provider.")

(defparameter *release-smoke-inherited-environment-names*
  '("PATH" "LANG" "LC_ALL" "LC_CTYPE" "TERM" "SBCL_HOME")
  "The non-secret environment entries allowed into a release smoke child.")

(defstruct release-smoke-provider
  "The process, loopback port and request receipt of the provider fixture."
  process port receipt-path)

(define-condition release-smoke-error (error)
  ((message
    :initarg       :message
    :reader        release-smoke-error-message
    :documentation "The description of the failed release smoke expectation."))
  (:documentation "A failed expectation of the release smoke check.")
  (:report (lambda (condition stream)
             (write-string (release-smoke-error-message condition) stream))))

(defun release-smoke--fail (control &rest arguments)
  "Signal a release smoke failure formatted from CONTROL and ARGUMENTS."
  (error 'release-smoke-error :message (apply #'format nil control arguments)))


;;;; -- Checks --

(defun release-smoke-run (launcher root socket-root)
  "Run both smoke sessions of LAUNCHER below ROOT with sockets below SOCKET-ROOT."
  (release-smoke--check-without-model launcher (merge-pathnames "fresh/" root)
                                     (merge-pathnames "fresh.sock" socket-root))
  (format t "~&Release smoke: the fresh session continued after rejecting model-less input.~%")
  (release-smoke--check-provider-turn launcher (merge-pathnames "stub/" root)
                                     (merge-pathnames "stub.sock" socket-root))
  (format t "~&Release smoke: the provider reply was visible and persisted.~%")
  nil)

(defun release-smoke--check-without-model (launcher root socket)
  "Check that a fresh session accepts a Lisp submission after rejecting model-less prose."
  (let* ((input       "release smoke fresh input")
         (evaluation  '(concatenate 'string "release smoke " "continued"))
         (marker      "release smoke continued")
         (environment (release-smoke--session-environment root socket))
         (log         (merge-pathnames "session.log" root))
         (status      (release-smoke--run-session launcher
                                                  :environment environment
                                                  :input       (format nil "~A~%~S~%" input evaluation)
                                                  :log         log)))
    (release-smoke--check-crash-capsules root)
    (unless (zerop status)
      (release-smoke--fail "a fresh session exited with status ~D.~%~A"
                           status (uiop:read-file-string log)))
    (let* ((output (uiop:read-file-string log))
           (echo   (search input output)))
      (unless (and echo (search marker output :start2 (+ echo (length input))))
        (release-smoke--fail "the session did not evaluate a second submission after model-less input.~%~A"
                             output)))
    (when (release-smoke--find-record root (release-smoke--user-record-matcher input))
      (release-smoke--fail "the failed fresh input was written to durable conversation records.")))
  nil)

(defun release-smoke--check-provider-turn (launcher root socket)
  "Check that a provider turn shows and persists the stub reply."
  (let* ((input       "release smoke provider input")
         (environment (release-smoke--session-environment
                        root socket
                       (format nil "AUTOLITH_RELEASE_SMOKE_KEY=~A"
                               *release-smoke-key*)))
         (provider    (release-smoke--start-provider root environment))
         (init        (merge-pathnames "config/autolith/init.lisp" root))
         (log         (merge-pathnames "session.log" root)))
    (unwind-protect
         (progn
           (ensure-directories-exist init)
           (with-open-file (stream init :direction ':output :if-exists ':supersede)
             (format stream *release-smoke-provider-registration*
                      (release-smoke-provider-port provider)))
           (let ((status (release-smoke--run-session
                          launcher
                          :environment environment
                          :arguments   '("--model" "release-smoke/smoke-model")
                          :input       (format nil "~A~%" input)
                          :log         log)))
             (release-smoke--check-crash-capsules root)
             (unless (zerop status)
               (release-smoke--fail "a provider session exited with status ~D.~%~A"
                                    status (uiop:read-file-string log)))
             (unless (search *release-smoke-reply* (uiop:read-file-string log))
               (release-smoke--fail "the provider reply was not visible.~%~A"
                                    (uiop:read-file-string log)))
             (unless (release-smoke--find-record root (release-smoke--user-record-matcher input))
               (release-smoke--fail "the provider input was not persisted."))
             (unless (release-smoke--find-record root #'release-smoke--reply-record-p)
               (release-smoke--fail "the provider reply was not persisted."))
             (unless (release-smoke--provider-authorized-p provider)
               (release-smoke--fail "the stub provider received no request with the configured key."))))
      (release-smoke--reap (release-smoke-provider-process provider))))
  nil)

(defun release-smoke--check-crash-capsules (root)
  "Fail when ROOT contains a crash capsule and report only its pathnames."
  (let ((capsules (directory (merge-pathnames "state/autolith/crashes/*.sexp" root))))
    (when capsules
      (release-smoke--fail "a session wrote crash capsules:~%~{~A~%~}"
                           (mapcar #'uiop:native-namestring capsules))))
  nil)

(defun release-smoke--find-record (root predicate)
  "Return true if PREDICATE matches a durable conversation record below ROOT."
  (let ((directory (merge-pathnames "data/autolith/conversations/" root)))
    (and (uiop:directory-exists-p directory)
         (some (lambda (conversation)
                 (some (lambda (file)
                         (with-open-file (stream file :external-format ':utf-8)
                           (let ((*read-eval* nil))
                             (loop for record = (read stream nil ':eof)
                                   until (eq record ':eof)
                                   thereis (funcall predicate record)))))
                       (directory (merge-pathnames "*.sexp" conversation))))
               (uiop:subdirectories directory)))))

(defun release-smoke--user-record-matcher (text)
  "Return a predicate that matches an ordinary durable user message with TEXT."
  (lambda (record)
    (and (consp record)
         (eq (first record) ':message)
         (eq (getf (rest record) :role) ':user)
         (equal (getf (rest record) :content) text))))

(defun release-smoke--reply-record-p (record)
  "Return true if RECORD contains the fixture's canonical assistant message."
  (and (consp record)
       (eq (first record) ':provider-item)
       ;; The fixture emits a single controlled ASCII text block. Compare its
       ;; canonical wire item without loading dependencies into the plain core.
       (equal (getf (rest record) :wire-json)
              (format nil
                      "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[~
                      {\"type\":\"output_text\",\"text\":\"~A\"}]}"
                      *release-smoke-reply*))))


;;;; -- Sessions --

(defun release-smoke--session-environment (root socket &rest overrides)
  "Return an allowlisted child environment with private roots and SOCKET."
  (flet ((entry (name directory)
           (let ((pathname (merge-pathnames directory root)))
             (ensure-directories-exist pathname)
             (format nil "~A=~A" name (uiop:native-namestring pathname)))))
    (release-smoke--environment-with
     (append (list (entry "HOME"            "home/")
                   (entry "XDG_CONFIG_HOME" "config/")
                   (entry "XDG_DATA_HOME"   "data/")
                   (entry "XDG_STATE_HOME"  "state/")
                   (entry "XDG_CACHE_HOME"  "cache/")
                   (format nil "AUTOLITH_MANAGEMENT_REPL_UNIX_SOCKET=~A"
                           (uiop:native-namestring socket))
                   "AUTOLITH_NO_UPDATE_CHECK=1")
             overrides))))

(defun release-smoke--environment-with (overrides)
  "Return only the allowlisted environment entries plus OVERRIDES."
  (labels ((name (entry)
             (subseq entry 0 (or (position #\= entry) (length entry))))

           (allowed-p (entry)
             (member (name entry) *release-smoke-inherited-environment-names*
                     :test #'string-equal)))
    (let ((names (mapcar #'name overrides)))
      (append (remove-if (lambda (entry)
                           (or (member (name entry) names :test #'string=)
                               (not (allowed-p entry))))
                         (sb-ext:posix-environ))
              overrides))))

(defun release-smoke--run-session (launcher &key environment arguments input log)
  "Run LAUNCHER with INPUT, then stop its world in the same environment and directory."
  (let* ((input-file (make-pathname :type "input" :defaults log))
         (directory  (uiop:pathname-directory-pathname log))
         (stop-log   (make-pathname :name "stop" :type "log" :defaults log))
         (process    nil)
         (status     nil)
         (cleanup    nil))
    (ensure-directories-exist input-file)
    (with-open-file (stream input-file :direction ':output :if-exists ':supersede)
      (write-string input stream))
    (unwind-protect
         (progn
           (setf process
                 (uiop:launch-program
                  (cons (uiop:native-namestring launcher) arguments)
                  :input            input-file
                  :output           log
                  :if-output-exists ':supersede
                  :error-output     ':output
                  :environment      environment
                  :directory        directory))
           (setf status (uiop:wait-process process)))
      (unwind-protect (release-smoke--reap process)
        (setf cleanup (release-smoke--stop-world launcher :environment environment
                                                           :directory  directory
                                                           :log        stop-log))))
    (unless (zerop cleanup)
      (release-smoke--fail "the launcher world cleanup exited with status ~D.~%~A"
                           cleanup (uiop:read-file-string stop-log)))
    status))

(defun release-smoke--stop-world (launcher &key environment directory log)
  "Run LAUNCHER stop in the same directory and environment as the session."
  (let ((process (uiop:launch-program
                  (list (uiop:native-namestring launcher) "stop")
                  :output           log
                  :if-output-exists ':supersede
                  :error-output     ':output
                  :environment      environment
                  :directory        directory)))
    (unwind-protect (uiop:wait-process process)
      (release-smoke--reap process))))

(defun release-smoke--reap (process)
  "Terminate PROCESS if it still runs, then reap it and close its output pipe."
  (when process
    (unwind-protect
         (progn
           (when (uiop:process-alive-p process)
             (uiop:terminate-process process :urgent t))
           (uiop:wait-process process))
      (when (uiop:process-info-output process)
        (close (uiop:process-info-output process))))))

(defun release-smoke--start-provider (root environment)
  "Start an owned provider child and read its ready port without polling."
  (let* ((receipt   (merge-pathnames "provider-receipt.sexp" root))
         (error-log (merge-pathnames "provider.log" root))
         (runtime   (uiop:native-namestring sb-ext:*runtime-pathname*))
         (script    (uiop:native-namestring *load-truename*))
         (process   (uiop:launch-program
                     (list runtime "--noinform" "--no-userinit" "--no-sysinit"
                           "--script" script "--provider" (uiop:native-namestring receipt))
                     :output                 ':stream
                     :error-output           error-log
                     :if-error-output-exists ':supersede
                     :environment            environment
                     :directory              root))
         (provider  nil))
    (unwind-protect
         (let* ((line (read-line (uiop:process-info-output process) nil nil))
                (port (and line (parse-integer line :junk-allowed t))))
           (unless (typep port '(integer 1 65535))
             (release-smoke--fail "the provider child did not publish a loopback port. See ~A." error-log))
           (setf provider (make-release-smoke-provider :process process :port port :receipt-path receipt)))
      (unless provider
        (release-smoke--reap process)))))

(defun release-smoke--provider-authorized-p (provider)
  "Return true if the fixture received the configured placeholder key."
  (with-open-file (stream (release-smoke-provider-receipt-path provider)
                          :if-does-not-exist nil :external-format ':utf-8)
    (when stream
      (let ((*read-eval* nil))
        (equal (read stream nil nil) '(:authorized t))))))

(defun release-smoke--provider-main (receipt-path)
  "Serve one completion request and write its structured authorization receipt."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket
                                :type ':stream :protocol ':tcp)))
    (unwind-protect
         (progn
           (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
           (sb-bsd-sockets:socket-bind listener
                                       (sb-bsd-sockets:make-inet-address "127.0.0.1")
                                       0)
           (sb-bsd-sockets:socket-listen listener 1)
           (format t "~D~%"
                   (nth-value 1 (sb-bsd-sockets:socket-name listener)))
           (finish-output)
           (let ((socket (sb-bsd-sockets:socket-accept listener)))
             (unwind-protect
                (release-smoke--answer
                 receipt-path
                 (sb-bsd-sockets:socket-make-stream
                  socket :input t :output t :element-type '(unsigned-byte 8)
                  :buffering ':full))
               (ignore-errors (sb-bsd-sockets:socket-close socket)))))
      (ignore-errors (sb-bsd-sockets:socket-close listener)))))

(defun release-smoke--answer (receipt-path stream)
  "Read one complete HTTP request from STREAM and answer it as the stub provider."
  (let* ((head    (release-smoke--read-head stream))
         (lines   (and head (release-smoke--head-lines head)))
         (request (first lines))
         (headers (rest lines)))
    (let* ((length (release-smoke--header-value headers "Content-Length"))
           (count  (and length (parse-integer length))))
      (unless request
        (release-smoke--fail "the provider received no HTTP request head."))
      (unless (typep count '(integer 1 1048576))
        (release-smoke--fail "the provider request has an invalid Content-Length."))
      (let ((body (make-array count :element-type '(unsigned-byte 8))))
        (unless (= count (read-sequence body stream))
          (release-smoke--fail "the provider received an incomplete request body."))))
    (unless (member request '("POST /v1/chat/completions HTTP/1.1"
                              "POST /v1/chat/completions HTTP/1.0") :test #'equal)
      (release-smoke--fail "the provider received an unexpected request target."))
    (let ((authorized-p (equal (release-smoke--header-value headers "Authorization")
                               (format nil "Bearer ~A" *release-smoke-key*))))
      (with-open-file (receipt receipt-path :direction ':output :if-exists ':error)
        (write (list :authorized authorized-p) :stream receipt)))
    (release-smoke--write-response stream (release-smoke--completion-events))))

(defun release-smoke--read-head (stream)
  "Read an HTTP request head from octet STREAM through its blank line."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0)))
    (loop
      (let ((octet (read-byte stream nil nil)))
        (unless octet
          (return nil))
        (vector-push-extend octet octets)
        (when (and (>= (length octets) 4)
                   (equalp (subseq octets (- (length octets) 4)) #(13 10 13 10)))
          (return (sb-ext:octets-to-string
                   (coerce octets '(simple-array (unsigned-byte 8) (*)))
                   :external-format ':latin-1)))))))

(defun release-smoke--head-lines (head)
  "Return the nonempty CRLF-separated lines of HEAD."
  (loop with start = 0
        for end = (search (coerce '(#\Return #\Newline) 'string) head :start2 start)
        while end
        when (> end start)
          collect (subseq head start end)
        do (setf start (+ end 2))))

(defun release-smoke--header-value (headers name)
  "Return the value of header NAME in HEADERS, or NIL."
  (loop for line in headers
        for colon = (position #\: line)
        when (and colon (string-equal name (string-trim '(#\Space #\Tab)
                                                       (subseq line 0 colon))))
          return (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))

(defun release-smoke--completion-events ()
  "Return server-sent events that stream the configured smoke reply."
  (flet ((chunk (delta finish-reason)
           (format nil
                   "{\"id\":\"chatcmpl-release-smoke\",\"object\":\"chat.completion.chunk\",~
\"created\":0,\"model\":\"smoke-model\",\"choices\":[{\"index\":0,~
\"delta\":~A,\"finish_reason\":~A}]}"
                   delta finish-reason)))
    (format nil "data: ~A~%~%data: ~A~%~%data: [DONE]~%~%"
            (chunk (format nil "{\"role\":\"assistant\",\"content\":\"~A\"}"
                           *release-smoke-reply*) "null")
            (chunk "{}" "\"stop\""))))

(defun release-smoke--write-response (stream body)
  "Write the provider's successful streaming response with BODY to octet STREAM."
  (let* ((octets (sb-ext:string-to-octets body :external-format ':utf-8))
         (head   (format nil
                         "HTTP/1.1 200 OK~C~CContent-Type: text/event-stream~C~C~
                         Content-Length: ~D~C~CConnection: close~C~C~C~C"
                         #\Return #\Newline #\Return #\Newline
                         (length octets) #\Return #\Newline
                         #\Return #\Newline #\Return #\Newline)))
    (write-sequence (sb-ext:string-to-octets head :external-format ':latin-1) stream)
    (write-sequence octets stream)
    (finish-output stream))
  nil)


;;;; -- Entry --

(defun release-smoke--create-root (root)
  "Create ROOT exactly once and fail when another owner already created it."
  (ensure-directories-exist (uiop:pathname-parent-directory-pathname root))
  (handler-case
      (sb-posix:mkdir (uiop:native-namestring root) #o700)
    (error (condition)
      (release-smoke--fail "could not create fresh smoke root ~A: ~A"
                           (uiop:native-namestring root) condition)))
  root)

(defun release-smoke--run-provider (arguments)
  "Run the provider child mode described by ARGUMENTS."
  (handler-case
      (progn
        (unless (second arguments)
          (release-smoke--fail "usage: release-smoke.lisp --provider RECEIPT"))
        (release-smoke--provider-main (second arguments))
        (uiop:quit 0))
    (error (condition)
      (format *error-output* "~&Release smoke provider failed: ~A~%" condition)
      (finish-output *error-output*)
      (uiop:quit 1))))

(defun release-smoke--requested-root (arguments)
  "Return the absolute smoke root requested by ARGUMENTS."
  (uiop:ensure-directory-pathname
   (uiop:ensure-absolute-pathname
    (uiop:parse-native-namestring
     (or (second arguments)
         (format nil "~Aautolith-release-smoke-~D/"
                 (uiop:native-namestring (uiop:temporary-directory))
                 (get-universal-time))))
    (uiop:getcwd))))

(defun release-smoke--create-socket-root ()
  "Create a private temporary directory for management socket addresses."
  (let ((template (merge-pathnames "asock.XXXXXX" (uiop:temporary-directory))))
    (uiop:ensure-directory-pathname
     (uiop:parse-native-namestring (sb-posix:mkdtemp (uiop:native-namestring template))))))

(defun release-smoke--run-main (arguments)
  "Run the two release smoke sessions described by ARGUMENTS."
  (unless (<= 1 (length arguments) 2)
    (release-smoke--fail "usage: release-smoke.lisp LAUNCHER [ROOT]"))
  (let* ((launcher (uiop:ensure-absolute-pathname
                    (uiop:parse-native-namestring (first arguments))
                    (uiop:getcwd)))
         (root     (release-smoke--requested-root arguments)))
    (release-smoke--create-root root)
    (let ((socket-root nil))
      (handler-bind ((error (lambda (condition)
                              (declare (ignore condition))
                              (format *error-output* "~&The session state remains in ~A.~%"
                                      (uiop:native-namestring root)))))
        (unwind-protect
             (progn
               (setf socket-root (release-smoke--create-socket-root))
               (release-smoke-run launcher root socket-root))
          (when socket-root
            (uiop:delete-directory-tree socket-root :validate t)))
        (uiop:delete-directory-tree root :validate t)))))

(let ((arguments (uiop:command-line-arguments)))
  (handler-case
      (if (and (first arguments) (string= (first arguments) "--provider"))
          (release-smoke--run-provider arguments)
          (release-smoke--run-main arguments))
    (release-smoke-error (condition)
      (format *error-output* "~&Release smoke check failed: ~A~%" condition)
      (finish-output *error-output*)
      (uiop:quit 1))))
