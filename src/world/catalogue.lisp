(in-package #:autolith)

;;;; -- Channel Catalogue --

(-> world-channel-statuses (configuration &key (:server (option world-server))) list)
(defun world-channel-statuses (configuration &key server)
  "Return live channel identities and any hosted-only metadata, or NIL when unavailable."
  (let* ((application (and (boundp '*active-application*) (symbol-value '*active-application*)))
         (local       (or server (and application
                                     (equal (config :data-root configuration)
                                            (config :data-root (application-configuration application)))
                                     (application-world-server application)))))
    (if local
        (world-server--channel-snapshots local)
        (handler-case
            (when-let ((locator (world-startup-locator configuration)))
              (let ((connection (world-mux-connect locator)))
                (unwind-protect
                     (world-channel--catalogue-statuses connection)
                  (world-mux-close connection))))
          ((or autolith-error world-protocol-error) () nil)))))

(-> world-channel--catalogue-statuses (t) list)
(defun world-channel--catalogue-statuses (connection)
  "Join hosted identities to metadata from one complete catalogue revision."
  (let ((offset   0)
        (revision nil)
        (topology nil)
        (channels (make-hash-table :test #'equal))
        (hosted   nil))
    (loop
      (let ((page (world-mux-call connection ':catalogue
                                 :fields (list :revision revision :topology-revision topology :offset offset))))
        (when (getf page :stale-p) (return nil))
        (setf revision (getf page :revision) topology (getf page :topology-revision))
        (dolist (record (getf page :records))
          (let ((identifier (getf record :channel-id)))
            (case (getf record :kind)
              (:channel
               (setf (gethash identifier channels) record))
              (:status
               (when (getf record :state) (push identifier hosted))))))
        (setf offset (getf page :next-offset))
        (unless offset
          (return (loop for identifier in (nreverse hosted)
                        for channel = (gethash identifier channels)
                        collect (list :session-id identifier :cwd (getf channel :workspace)
                                      :conversation-title (getf channel :title)))))))))

(-> world-channel-catalogue
    (configuration &key (:world world) (:server (option world-server)) (:statuses list)) world)
(defun world-channel-catalogue (configuration &key (world (world-load configuration)) server
                                                 (statuses (world-channel-statuses configuration :server server)))
  "Project WORLD and live hosted STATUSES into one read-only channel catalogue.

The returned world has its own index. Newly hosted channels can precede their
first durable world record; durable channels always win over those projections.
No presentation discovery is written back to the world store."
  (world-channel--project world statuses))

(-> world-channel--project (world list) world)
(defun world-channel--project (world statuses)
  "Add hosted channels that have no durable channel record."
  (let* ((catalogue (world--copy world))
         (person    (world-human-participant world))
         (now       (get-universal-time)))
    (dolist (status statuses)
      (let ((identifier (getf status :session-id))
            (directory  (getf status :cwd)))
        (when (and (stringp identifier) (stringp directory)
                   (not (world-channel-find catalogue identifier)))
          (setf (gethash identifier (world--channel-table catalogue))
                (make-instance 'channel
                               :identifier identifier
                               :owner      (if person (participant-identifier person) identifier)
                               :workspace  (world-workspace-name directory)
                               :title      (getf status :conversation-title)
                               :created-at now
                               :updated-at now)))))
    catalogue))

(-> world-channel-served-identifiers (configuration &key (:server (option world-server))) list)
(defun world-channel-served-identifiers (configuration &key server)
  "Return the identifiers of channels hosted by the running server for CONFIGURATION."
  (mapcar (lambda (status) (getf status :session-id))
          (world-channel-statuses configuration :server server)))
