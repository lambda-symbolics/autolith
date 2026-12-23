(in-package #:autolith)

(defstruct world-ready-initializer
  "A function to call for each ready world, with its registration source."
  (name nil :type symbol)
  (source (current-registration-source) :type registration-source-designator)
  (function (constantly nil) :type function))

(defvar *world-ready-initializers* nil
  "The initializers in publication order, protected by the extension lock.")

(defvar *world-ready-servers* (make-hash-table :test #'eq)
  "Ready worlds and their cleanup functions, protected by the extension lock.")

(defvar *world-ready-pending-initializers* nil
  "When non-NIL, a list cell whose tail holds the registrations to publish together.")

(-> world-ready--take-cleanups (world-server function) list)
(defun world-ready--take-cleanups (server predicate)
  "Detach cleanup functions from SERVER for initializers matching PREDICATE."
  (let ((actions nil))
    (setf (gethash server *world-ready-servers*)
          (remove-if (lambda (entry)
                       (when (funcall predicate (first entry))
                         (push (second entry) actions)
                         t))
                     (gethash server *world-ready-servers*)))
    (nreverse actions)))

(-> world-ready--source-p (registration-source) boolean)
(defun world-ready--source-p (source)
  "Return true if SOURCE owns a published initializer. Hold the extension lock."
  (not (null (find source *world-ready-initializers* :key #'world-ready-initializer-source))))

(-> world-ready--detach (function) list)
(defun world-ready--detach (predicate)
  "Unpublish matching initializers and return their cleanup functions."
  (setf *world-ready-initializers* (remove-if predicate *world-ready-initializers*))
  (loop for server being the hash-keys of *world-ready-servers*
        nconc (world-ready--take-cleanups server predicate)))

(-> world-ready--detach-source (registration-source) list)
(defun world-ready--detach-source (source)
  "Unpublish SOURCE and return the detached cleanup functions."
  (world-ready--detach (lambda (initializer) (eq source (world-ready-initializer-source initializer)))))

(-> world-ready--apply (world-server world-ready-initializer) null)
(defun world-ready--apply (server initializer)
  "Apply INITIALIZER to SERVER under the extension lock."
  (let* ((*extension-registration-source* (world-ready-initializer-source initializer))
         (cleanup                         (funcall (world-ready-initializer-function initializer) server)))
    (unless (or (null cleanup) (functionp cleanup))
      (error 'configuration-error :message "A world-ready initializer must return a function or NIL."))
    (when cleanup
      (push (list initializer cleanup) (gethash server *world-ready-servers*))))
  nil)

(-> world-ready--publish (list) null)
(defun world-ready--publish (initializers)
  "Apply INITIALIZERS to ready worlds and record them for future worlds."
  (dolist (initializer initializers)
    (when (find (world-ready-initializer-name initializer) *world-ready-initializers*
                :key #'world-ready-initializer-name)
      (error 'configuration-error
             :message (format nil "World-ready initializer ~S is already registered."
                              (world-ready-initializer-name initializer))))
    (loop for server being the hash-keys of *world-ready-servers*
          do (world-ready--apply server initializer))
    (setf *world-ready-initializers* (append *world-ready-initializers* (list initializer))))
  nil)

(-> world-ready-register-initializer (symbol function) symbol)
(defun world-ready-register-initializer (name function)
  "Register FUNCTION under NAME and the current registration source.

Call FUNCTION with each ready world server. During a lode activation, publish
its registration only if the entry point succeeds. Otherwise publish it immediately. FUNCTION may
return a no-argument cleanup. An initializer runs under the extension lock,
so it must arrange blocking work asynchronously. If it signals before it
returns a cleanup, it must undo its own effects. Run cleanup after releasing
the extension lock."
  (let ((initializer (make-world-ready-initializer
                      :name name :source (registration-source-coerce (current-registration-source))
                      :function function)))
    (if *world-ready-pending-initializers*
        (push initializer (rest *world-ready-pending-initializers*))
        (let ((actions nil))
          (unwind-protect
               (with-extension-registry-transaction
                 (handler-case (world-ready--publish (list initializer))
                   (serious-condition (condition)
                     (setf actions (world-ready--detach (lambda (candidate) (eq candidate initializer))))
                     (error condition))))
            (tool-registry--clean actions)))))
  name)

(-> world-ready-unregister-initializer (symbol) list)
(defun world-ready-unregister-initializer (name)
  "Unregister NAME from current and future worlds and return cleanup failures."
  (tool-registry--clean
   (with-extension-registry-transaction
     (world-ready--detach (lambda (initializer) (eq name (world-ready-initializer-name initializer)))))))

(-> world-ready--open (world-server) null)
(defun world-ready--open (server)
  "Mark SERVER ready and apply its initializers. The caller closes SERVER on failure."
  (with-extension-registry-transaction
    (unless (nth-value 1 (gethash server *world-ready-servers*))
      (setf (gethash server *world-ready-servers*) nil)
      (dolist (initializer *world-ready-initializers*)
        (world-ready--apply server initializer))))
  nil)

(-> world-ready--close (world-server) null)
(defun world-ready--close (server)
  "Stop applying initializers to SERVER and run its detached cleanup functions."
  (let ((failures (tool-registry--clean
                   (with-extension-registry-transaction
                     (prog1 (mapcar #'second (gethash server *world-ready-servers*))
                       (remhash server *world-ready-servers*))))))
    (when failures
      (error (first failures))))
  nil)
