(in-package #:autolith)

;;;; -- Native Channel Service --

(defparameter *world-channel-wire-keywords*
  (append *application-interaction-wire-keywords*
          '(:submit :text :uploads :steer-p :admitted :queued :steering :submission-id :pending-delivery
            :cancel :target-operation-id :cancelled :cancelling :recall-input :input-id :recalled
            :evaluate :source :evaluated :evaluation :evaluation-cancelled :forms :restart :restart-value
            :succeeded-p :sections :output :values :accepted-p :answer-interaction :interaction-id :revision :action :value
            :state :history :streams :transcript :work-started :work-finished :navigate :detach :prefill
            :pending-input :applying
            :interaction-opened :interaction-updated :interaction-settled :operation-id :outcome :idle-p
            :submission :message :lisp :native-lisp :client-operation :client-work :done :failed :kind :topic :data :cursor
            :prompt :queue :fresh :resumed :reset-required :record-sequence :snapshot :epoch
            :approves-p :evaluates-p :watches-p :protected-interactions :interactions :approvals :form
            :start-onboarding :started :unavailable :onboarding :title :content :page-id :page-version :index :count :introduction
            :stage :input :result :failed :cancelled :body :spans :style :text :url
            :plain :strong :brand :dim :user :lisp-prompt :code :success
            :lambda-logo-1 :lambda-logo-2 :lambda-logo-3 :lambda-logo-4 :lambda-logo-5 :lambda-logo-6
            :hint :exercise :kind :action :alternate :skip :actions :id :label :answer-schema
            :schema :type :string :max-length :null :false :help :next :demo :settings :authenticate
            :skip-authentication :skip-page :back :refuse :cancel))
  "Wire vocabulary for channel subscriptions and submission controls.")

(-> world-mux--check-channel-subscription (t list) null)
(defun world-mux--check-channel-subscription (route fields)
  "Require negotiated dialog and evaluator capabilities for the requested grants."
  (let* ((topics       (world-mux-route-topics route))
         (capabilities (world-mux-connection-capabilities (world-mux-route-connection route)))
         (interactions (intersection topics *application-interaction-topics*)))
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
  (unless (member method '(:state :settings :models :operations :complete :input-complete-type
                           :jobs :job :job-transcript :resource))
    (unless route
      (world-mux-reject ':permission-denied "Attach an input-capable subscription first."))
    (when (world-mux-route-watches-p route)
      (world-mux-reject ':permission-denied "Watch subscriptions cannot modify a channel.")))
  nil)

(-> world-mux-dispatch-channel
    (t t keyword &key (:fields list) (:upload-store t) (:ledger (option world-operation-ledger))
                     (:handle (option world-operation-handle))) t)
(defun world-mux-dispatch-channel (target route method &key fields upload-store ledger handle)
  "Run a channel method in the interaction scope of the authenticated route."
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
       (application-client-recall application fields upload-store))
      (:input-history
       (application-client--check-fields fields '(:start :limit))
       (unless (and (typep (getf fields :start 0) '(unsigned-byte 64))
                    (typep (getf fields :limit 100) '(integer 1 100)))
         (world-mux-reject ':invalid-arguments "Input history requires a nonnegative start and a limit from 1 to 100."))
       (apply #'application-input-history-page application fields))
      (:start-onboarding
       (application-client--check-fields fields nil)
       (application-client-start-onboarding application route))
      (:state
       (when fields
         (world-mux-reject ':invalid-arguments "The state request takes no fields."))
       (let ((pending-input (application-client-pending-input application :recall-route route)))
         (with-recursive-lock-held ((conversation-append-lock (application-conversation application)))
           (with-lock-held ((client-hub-lock (application-client-hub application)))
             (application-client--route-state-locked application route pending-input)))))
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
        application method fields :channel-id      (when route (world-mux-route-channel-id route))
                                  :upload-store    upload-store
                                   :admit-function (lambda (operation decoded &key queue-p)
                                                     (application-client-invoke-work
                                                      application operation decoded :queue-p queue-p)))))))
