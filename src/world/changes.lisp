(in-package #:autolith)

;;;; -- World Change Notifications --

(defvar *world-change-listeners* nil
  "Process-local (DATA-ROOT . FUNCTION) registrations for world changes.")

(defvar *world-change-lock* (make-lock "Autolith world changes")
  "Protects listener registration, never callbacks or transport I/O.")

(defparameter *world-change-relay-function* nil
  "The cross-process notification adapter, installed by the world transport.")

(defparameter *world-change-channel-id* nil
  "The identifier of the affected channel, if known, during callbacks for the notification.")

(defparameter *world-change-domains* '(:catalogue :history :inbox :status :agent-name)
  "The domains invalidated by an unspecified world change.")

(-> world-change-domains (t) list)
(defun world-change-domains (domains)
  "Return known DOMAINS or conservatively invalidate everything."
  (loop with remaining = domains
        repeat (length *world-change-domains*)
        while (and (consp remaining) (member (first remaining) *world-change-domains*))
        do (pop remaining)
        finally (return (if (and domains (null remaining)) domains *world-change-domains*))))

(-> world-change-listen (configuration function) cons)
(defun world-change-listen (configuration function)
  "Register FUNCTION for CONFIGURATION's changes and return its removable registration."
  (let ((registration (cons (namestring (config :data-root configuration)) function)))
    (with-lock-held (*world-change-lock*)
      (push registration *world-change-listeners*))
    registration))

(-> world-change-unlisten (cons) null)
(defun world-change-unlisten (registration)
  "Remove REGISTRATION without waiting for callbacks already in progress."
  (with-lock-held (*world-change-lock*)
    (setf *world-change-listeners* (cl:delete registration *world-change-listeners* :test #'eq)))
  nil)

(-> world-change-notify (configuration &key (:relay-p boolean) (:domains t) (:channel-id (option string))) null)
(defun world-change-notify (configuration &key (relay-p t) domains channel-id)
  "Announce a committed world or runtime change outside storage and presentation locks.

Local observers receive invalidations, not snapshots. CHANNEL-ID scopes this
notification when known. Without local observers, RELAY-P permits the transport
to notify the process serving this world."
  (let* ((*world-change-channel-id* channel-id)
         (domains                   (world-change-domains domains))
         (key                       (namestring (config :data-root configuration)))
         (listeners                 (with-lock-held (*world-change-lock*)
                                      (loop for registration in *world-change-listeners*
                                            when (string= (first registration) key)
                                              collect (rest registration)))))
    (dolist (listener listeners)
      (funcall listener domains))
    (when (and (null listeners) relay-p *world-change-relay-function*)
      (funcall *world-change-relay-function* configuration domains)))
  nil)
