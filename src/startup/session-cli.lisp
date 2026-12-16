(in-package #:autolith)

;;;; -- World CLI --

(-> main--world-configuration () configuration)
(defun main--world-configuration ()
  "Read local client configuration without loading the server extensions for this site."
  (let ((configuration (configuration-create :defer-provider-validation-p t)))
    (configuration-ensure-directories configuration)
    configuration))

(-> main--map-catalogue (t function &key (:runtime-p boolean)) null)
(defun main--map-catalogue (connection function &key runtime-p)
  "Call FUNCTION on each row of one consistent paged catalogue."
  (loop with revision = nil
        with topology = nil
        for offset = 0 then next
        for page = (world-mux-call connection ':catalogue
                                   :fields (append (list :offset offset)
                                                   (when runtime-p (list :runtime-p t))
                                                   (when revision
                                                     (list :revision revision :topology-revision topology))))
        for next = (getf page :next-offset)
        do (when (getf page :stale-p)
             (error 'configuration-error :message "The catalogue changed while listing it. Retry the command."))
           (setf revision (getf page :revision)
                 topology (getf page :topology-revision))
           (map nil function (getf page :records))
        while next)
  nil)


;;;; -- Independent Clients --

(-> main--client-command () clingon:command)
(defun main--client-command ()
  "Return the external client command."
  (make-command
   :name        "client"
   :description "launch a program with the local world endpoint on standard input"
   :usage       "[--immutable] -- PROGRAM [ARG ...]"
   :handler     (lambda (command)
                  (declare (ignore command))
                  (error 'configuration-error :message "Use client [--immutable] -- PROGRAM [ARG ...]."))))

(-> main--launch-client-program (list list integer) integer)
(defun main--launch-client-program (arguments locator version)
  "Launch the program specified by ARGUMENTS, write the locator frame to standard input, and return the exit status."
  (let ((process    (handler-case
                        (uiop:launch-program arguments :input ':stream :element-type '(unsigned-byte 8)
                                                       :output ':interactive :error-output ':interactive)
                      (error ()
                        (error 'configuration-error :message "Could not launch the client program."))))
        (finished-p nil))
    (unwind-protect
         (handler-case
             (let ((input (uiop:process-info-input process)))
               (unwind-protect
                    (world-frame-write input
                                       (list :endpoint :host (getf locator :host)
                                             :port     (getf locator :port)
                                             :version version :server-id (getf locator :server-id)))
                 (close input :abort t))
               (prog1 (uiop:wait-process process)
                 (setf finished-p t)))
           (error ()
             (error 'configuration-error :message "Could not deliver the world endpoint or collect the client program's exit status.")))
      (unless finished-p
        ; mallet:suppress no-ignore-errors -- the child may already have exited
        (ignore-errors (uiop:terminate-process process :urgent t))
        (uiop:wait-process process)))))

(-> main--run-independent-client (list configuration &key (:immutable-p boolean)) integer)
(defun main--run-independent-client (arguments configuration &key immutable-p)
  "Verify the local server and pass its endpoint to the client program in ARGUMENTS.
If IMMUTABLE-P is true, require an immutable server. Return the client exit status."
  (let* ((locator (world-startup-ensure-locator configuration :immutable-p immutable-p))
         (status  (world-startup--locator-status locator)))
    (unless (and status (not (getf status :stopping-p))
                 (equal (getf status :server-id) (getf locator :server-id)))
      (error 'configuration-error :message "Could not verify the local world endpoint."))
    (when (and immutable-p (not (eq (getf locator :immutable-p) t)))
      (error 'configuration-error
             :message "Could not verify that the local world is immutable. Stop it and retry."))
    (main--launch-client-program arguments locator 1)))
