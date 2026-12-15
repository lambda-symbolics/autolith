(in-package #:autolith)

;;;; -- Native Channel Service --

(-> world-mux--check-channel-subscription (t list) null)
(defun world-mux--check-channel-subscription (route fields)
  "Require negotiated dialog and evaluator capabilities for the requested grants."
  (let* ((topics       (world-mux-route-topics route))
         (capabilities (world-mux-connection-capabilities (world-mux-route-connection route)))
         (interactions (intersection topics *application-interaction-topics*)))
    (when (and (getf fields :sources-p)
               (not (subsetp '(:transcript-sources :transcript-source-events) capabilities)))
      (world-mux-reject ':permission-denied "Negotiate transcript source events before requesting them."))
    (when (and interactions (not (subsetp *application-interaction-topics* topics)))
      (world-mux-reject ':invalid-arguments "Subscribe to opened, updated and settled interaction topics together."))
    (when (and (or (getf fields :approves-p) interactions)
               (not (intersection capabilities '(:approvals :interactions))))
      (world-mux-reject ':permission-denied "Negotiate an interaction capability first."))
    (when (or (and (or (getf fields :evaluates-p) (member ':evaluation topics))
                   (not (member ':evaluation capabilities)))
              (and (member ':evaluation-cancelled topics) (not (member ':evaluation-cancel capabilities))))
      (world-mux-reject ':permission-denied "Negotiate the requested evaluation capabilities first.")))
  nil)

(-> world-mux-channel-subscribe (t t list &key (:epoch t) (:cursor t)) boolean)
(defun world-mux-channel-subscribe (target route fields &key epoch cursor)
  "Commit ROUTE for the channel selected by TARGET at the subscription cut."
  (world-mux--check-channel-subscription route fields)
  (let* ((application (world-channel-target-application target))
         (server      (application-world-server application)))
    (when (and server (member ':state (world-mux-route-topics route)))
      (world-server-person-unread-changed server))
    (when (application-client-subscribe
           application :route route :epoch epoch :cursor cursor
           :commit-function (lambda (function)
                              (with-lock-held ((world-channel-target-lock target))
                                (unless (funcall (world-channel-target-admit-p target))
                                  (world-mux-reject ':busy "The channel is not admitting subscriptions."))
                                (funcall function))))
      (when (and server (application-world-inbox-p application) (application-client-interactive-p route))
        (application-world-attached application))
      t)))

(-> world-mux--check-channel-admission (t t keyword &key (:submit-origin t)) null)
(defun world-mux--check-channel-admission (target route method &key submit-origin)
  "Check that TARGET admits METHOD from ROUTE.
An already admitted submission may proceed after unexpected loss of SUBMIT-ORIGIN
only when ROUTE is exactly SUBMIT-ORIGIN."
  (with-lock-held ((world-channel-target-lock target))
    (unless (funcall (world-channel-target-admit-p target))
      (world-mux-reject ':busy "The channel is not admitting requests.")))
  (when (and route (not (application-client-route-attached-p (world-channel-target-application target) route))
             (not (and (eq route submit-origin) (world-mux-route-unexpected-loss-p route))))
    (world-mux-reject ':conflict "The subscription is no longer admitted."))
  (when (world-mux--method-policy method ':input-required-p t)
    (unless route
      (world-mux-reject ':permission-denied "Attach an input-capable subscription first."))
    (when (world-mux-route-watches-p route)
      (world-mux-reject ':permission-denied "Watch subscriptions cannot modify a channel.")))
  nil)

(-> application-client-onboarding (configuration keyword list) list)
(defun application-client-onboarding (configuration method fields)
  "Record any acknowledgements in FIELDS for METHOD and return the lesson IDs by status."
  (let ((pages (onboarding-pages configuration)))
    (when (eq method ':onboarding-record)
      (let ((lessons (getf fields :lessons))
            (status  (getf fields :status)))
        (unless (and (consp lessons) (proper-list-p lessons) (every #'stringp lessons)
                     (typep status 'onboarding-state-status))
          (world-mux-reject ':invalid-arguments "Supply lesson identifiers and a completion or refusal."))
        (let ((selected (loop for id in lessons
                              collect (find id pages :key (lambda (page) (getf page :id)) :test #'equal))))
          (unless (onboarding-state--pages-p selected)
            (world-mux-reject ':invalid-arguments "Supply distinct identifiers of current lessons."))
          (onboarding-state-record configuration selected status))))
    (multiple-value-bind (pending completed refused) (onboarding-state-pending configuration pages)
      (list :enabled-p (config :onboarding-p configuration) :completed completed :refused refused
            :pending (mapcar (lambda (page) (getf page :id)) pending)))))

(-> world-mux-dispatch-channel
    (t t keyword &key (:fields list) (:upload-store t) (:ledger (option world-operation-ledger))
                     (:handle (option world-operation-handle)) (:request-id (option (integer 1 #xffffffffffffffff)))) t)
(defun world-mux-dispatch-channel (target route method &key fields upload-store ledger handle request-id)
  "Run a channel method in the interaction scope of ROUTE."
  (world-mux--check-channel-admission target route method
                                     :submit-origin (when handle (world-operation-handle-submit-origin handle)))
  (let* ((application                            (world-channel-target-application target))
         (*active-application*                   application)
         (*configuration*                        (application-configuration application))
         (*default-pathname-defaults*            (config :working-directory *configuration*))
         (*application-client-route*             route)
         (*application-interaction-owner*        (when route (world-mux-route-principal route)))
         (*application-interaction-operation-id* (getf fields :operation-id))
         (*application-client-submit-ledger*     (and (eq method ':submit) ledger))
         (*application-client-submit-handle*     (and (eq method ':submit) handle)))
    (setf fields (loop for (key value) on fields by #'cddr
                       unless (member key '(:channel-id :subscription-id :operation-id))
                         append (list key value)))
    (case method
      (:submit
       (application-client-submit application fields upload-store))
      (:evaluate
       (application-client-evaluate application fields))
      (:cancel
       (application-client-cancel application fields :ledger ledger))
      (:interrupt-turn
       (let ((token (getf fields :turn-token)))
         (unless (and (non-empty-string-p token) (<= (length token) 64))
           (world-mux-reject ':invalid-arguments "Supply the observed turn token."))
         (ecase (application-client-interrupt-turn application route token)
           ((:accepted :already-cancelling)
            (list :status ':cancelling))
           (:not-attached
            (world-mux-reject ':conflict "The subscription is no longer admitted."))
           (:stale
            (world-mux-reject ':conflict "The observed turn is no longer active.")))))
      (:recall-input
       (application-client-recall application fields upload-store :request-id request-id))
      (:pending-input
       (application-client-pending-page application fields :request-id request-id))
      (:payload-read
       (unless route (world-mux-reject ':permission-denied "Attach the exact payload subscription first."))
       (application-client--check-fields fields '(:payload-id :offset :release-p))
       (world-mux-payload-read route fields))
      (:input-history
       (application-client--check-fields fields '(:start :before :limit))
       (unless (and (typep (getf fields :start 0) '(unsigned-byte 64))
                    (typep (getf fields :before 0) '(unsigned-byte 64))
                    (not (and (getf fields :start) (getf fields :before)))
                    (typep (getf fields :limit 100) '(integer 1 100)))
         (world-mux-reject ':invalid-arguments
                          "Supply at most one nonnegative start or before, and a limit from 1 to 100."))
       (handler-case
           (apply #'application-input-history-page application :request-id request-id fields)
         (world-frame-error (condition)
           (world-mux-reject ':frame-limit "An input history entry exceeds the physical frame limits."
                            (list :reason (world-frame-error-reason condition))))))
      ((:onboarding-state :onboarding-record)
       (application-client-onboarding *configuration* method fields))
      (:state
       (when fields
         (world-mux-reject ':invalid-arguments "The state request takes no fields."))
       (let* ((pending-input (application-client-pending-input application :recall-route route))
              (hub           (application-client-hub application))
              (state         (with-recursive-lock-held ((conversation-append-lock (application-conversation application)))
                               (with-lock-held ((client-hub-lock hub))
                                 (application-client--route-state-locked application route pending-input)))))
          (let ((captured-p nil)
                (finished-p nil))
            (unwind-protect
                 (progn
                   (handler-case
                       (handler-case
                           (world-frame-size (list :reply :id (or request-id #xffffffffffffffff) :result state))
                         (world-frame-error (condition)
                           (unless (member (world-frame-error-reason condition) '(:size :structure))
                             (error condition))
                           (setf (getf state :pending-input)
                                 (with-lock-held ((client-hub-lock hub))
                                   (unless (and (getf pending-input :entries) (client-hub-pending-input-publication hub))
                                     (error condition))
                                   (application-client--compact-pending-locked application route)))
                           (world-frame-size (list :reply :id (or request-id #xffffffffffffffff) :result state))))
                     (world-frame-error (condition)
                       (unless (and route (getf state :interactions)
                                    (member ':payload-hydration
                                            (world-mux-connection-capabilities (world-mux-route-connection route)))
                                    (member (world-frame-error-reason condition) '(:size :structure)))
                         (error condition))
                       (setf (getf state :payload-reference)
                             (world-mux-payload-capture route (list :interactions (getf state :interactions)))
                             captured-p t
                             (getf state :interactions) nil)
                       (world-frame-size (list :reply :id (or request-id #xffffffffffffffff) :result state))))
                   (setf finished-p t)
                   state)
              (when (and captured-p (not finished-p))
                (world-mux-payload-discard route :identifier (getf (getf state :payload-reference) :payload-id)))))))
      (:answer-interaction
       (application-client--check-fields fields '(:interaction-id :revision :action :value :operation-id))
       (unless (and (non-empty-string-p (getf fields :interaction-id))
                    (typep (getf fields :revision) '(integer 1))
                    (keywordp (getf fields :action)))
         (world-mux-reject ':invalid-arguments "An answer needs an interaction identity, revision and action."))
       (application-interaction-answer application *application-interaction-owner*
                                       :interaction-id (getf fields :interaction-id)
                                       :revision       (getf fields :revision)
                                       :action         (getf fields :action)
                                       :value          (getf fields :value)))
      (:evaluated
       (unless (client-evaluation-reply-p (cons :evaluated fields))
         (world-mux-reject ':invalid-arguments "Malformed evaluator answer."))
       (unless (application-answer-evaluation application (getf fields :evaluation)
                                              :route       route
                                              :succeeded-p (getf fields :succeeded-p)
                                              :text        (getf fields :text)
                                              :sections    (getf fields :sections))
         (world-mux-reject ':conflict "No pending evaluation accepts this answer."))
       (list :accepted-p t))
      (otherwise
       (application-client-dispatch
        application method fields :channel-id     (when route (world-mux-route-channel-id route))
                                  :upload-store   upload-store
                                  :request-id     request-id
                                  :admit-function (lambda (operation decoded &key queue-p)
                                                    (application-client-invoke-work
                                                     application operation decoded :queue-p queue-p)))))))
