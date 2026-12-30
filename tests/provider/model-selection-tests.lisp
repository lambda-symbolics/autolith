(in-package #:autolith)

;;;; -- Provider-qualified Model Selection --

(-> provider-selection-tests--factory
    (configuration &key (:reasoning-summaries-p boolean)) model-provider)
(defun provider-selection-tests--factory (configuration &key reasoning-summaries-p)
  "Construct an offline provider using the standard subscription lifecycle."
  (provider-family-create ':codex configuration :reasoning-summaries-p reasoning-summaries-p))

(-> provider-selection-tests--with-providers (function) null)
(defun provider-selection-tests--with-providers (function)
  "Run FUNCTION with colliding, slash-containing offline provider catalogs."
  (let ((snapshot (provider--registry-snapshot)))
    (unwind-protect
         (progn
           (dolist (spec '(("selection-a" 11000 "low" "high")
                           ("selection-b" 22000 "high")))
             (destructuring-bind (name window &rest efforts) spec
               (register-provider
                name :family ':codex
                :endpoint    (format nil "https://~A.invalid/completions" name)
                :models      (loop for model in '("shared" "hf:zai-org/GLM-5.3-Flash"
                                                   "deepseek/deepseek-v4.1-flash-1017"
                                                   "deepseek/v4")
                                   collect (list :name model :context-window window
                                                 :reasoning-efforts efforts))
                :factory     #'provider-selection-tests--factory)))
           (register-provider "deepseek" :family ':codex :models '("v4")
                              :factory #'provider-selection-tests--factory)
           (funcall function))
      (provider--registry-restore snapshot)))
  nil)

(-> test-provider-qualified-model-resolution () null)
(defun test-provider-qualified-model-resolution ()
  "Resolve duplicate and slash IDs without changing the factory's model ID."
  (provider-selection-tests--with-providers
   (lambda ()
     (dolist (case '(("shared" nil "shared" "selection-b")
                     ("selection-a/shared" nil "shared" "selection-a")
                     ("shared" "selection-a" "shared" "selection-a")
                     ("selection-a/shared" "selection-a" "shared" "selection-a")
                     ("hf:zai-org/GLM-5.3-Flash" nil "hf:zai-org/GLM-5.3-Flash" "selection-b")
                     ("selection-a/deepseek/deepseek-v4.1-flash-1017" nil
                      "deepseek/deepseek-v4.1-flash-1017" "selection-a")
                     ("deepseek/v4" "selection-b" "deepseek/v4" "selection-b")))
       (destructuring-bind (selection provider expected-model expected-provider) case
         (multiple-value-bind (model registration)
             (provider-resolve-model selection :provider provider)
           (test-assert (and (equal model expected-model)
                             (equal (provider-registration-name registration) expected-provider))
                        "model resolution retains the exact ID and requested provider"))))
     (dolist (case '(("shared" "absent" :unknown-provider)
                     ("selection-a/shared" "selection-b" :provider-mismatch)
                     ("missing" "selection-a" :unsupported-model)
                     ("selection-a/missing" nil :unsupported-model)
                     ("deepseek/v4" nil :ambiguous-model)))
       (destructuring-bind (selection provider reason) case
         (test-assert
          (handler-case (progn (provider-resolve-model selection :provider provider) nil)
            (model-selection-error (condition)
              (and (eq (model-selection-error-reason condition) reason)
                   (equal (model-selection-error-model condition) selection))))
          "invalid selections have structured failure reasons")))
     (let* ((base (test-configuration))
            (root (test-configuration-root base)))
       (unwind-protect
             (progn
               (dolist (name '("selection-a" "selection-b"))
                 (let* ((configuration (configuration-copy base :model "shared" :model-provider name))
                        (provider      (provider-create configuration))
                        (login         (provider-authentication-provider configuration name)))
                   (test-assert (equal (provider-registration-name
                                        (model-provider-registration provider)) name)
                                "factory selection uses the explicit registration")
                   (test-assert (equal (config :model (provider-configuration provider)) "shared")
                                "factories receive the exact wire/catalog ID")
                   (test-assert (equal (config :model-provider (provider-configuration login)) name)
                                "authentication construction retains the selected provider")
                   (test-assert (= (config :context-window configuration)
                                   (if (equal name "selection-a") 11000 22000))
                                "context metadata comes from the selected provider")
                   (test-assert (equal (config :provider-endpoint configuration)
                                      (format nil "https://~A.invalid/completions" name))
                                "endpoint metadata comes from the selected provider")
                   (let ((deferred (configuration-copy configuration :reasoning-effort     "unknown"
                                                                    :provider-validation-p nil)))
                     (configuration-validate-deferred deferred)
                     (test-assert (equal (config :reasoning-effort deferred) "high")
                                  "Deferred effort validation resolves an unavailable value."))
                   (let* ((*default-reasoning-effort* "max")
                          (fallback                   (configuration-copy configuration :reasoning-effort "unknown")))
                     (test-assert
                      (equal (config :reasoning-effort fallback)
                             (first (configuration--reasoning-efforts-for "shared" name)))
                      "The first model effort is used if the default is unavailable."))
                   (let ((same  (configuration-copy configuration :model "shared"))
                         (other (configuration-copy configuration :model (config :model base)))
                         (full  (configuration-copy configuration :model "selection-b/shared")))
                     (test-assert (equal (config :model-provider same) name)
                                  "copying the same bare model retains its provider")
                     (test-assert (equal (config :model-provider other) "chatgpt")
                                  "a different model does not inherit an incompatible provider")
                     (test-assert (and (equal (config :model full) "shared")
                                      (equal (config :model-provider full) "selection-b"))
                                  "configuration overrides normalize qualified model IDs"))))
               (dolist (name '("selection-a" "selection-later"))
                 (let* ((model (format nil "~A/unlisted/model" name))
                        (configuration
                          (configuration-copy base :model model :model-provider name
                                                   :provider-validation-p nil)))
                   (test-assert (and (equal (config :model configuration) model)
                                     (equal (config :model-provider configuration) name))
                                "deferred configuration retains an undiscovered model/provider pair")
                   (test-assert (= (config :context-window configuration) *default-context-window*)
                                "undiscovered models use the default context window")
                   (test-assert (equal (configuration--reasoning-efforts-for model name)
                                       *supported-reasoning-efforts*)
                                "undiscovered models use default reasoning options")
                   (test-assert (equal (provider-model-endpoint model :provider name)
                                       (and (equal name "selection-a")
                                            "https://selection-a.invalid/completions"))
                                "registered provider metadata is available before model discovery")
                   (test-assert
                    (handler-case (progn (provider-create configuration) nil)
                      (model-selection-error () t))
                    "request provider construction still validates deferred selections"))))
         (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))))
  nil)

(-> test-provider-qualified-model-application () null)
(defun test-provider-qualified-model-application ()
  "Test that the channel and the default can use the same model ID from different providers."
  (provider-selection-tests--with-providers
   (lambda ()
     (let* ((configuration (test-configuration))
            (root          (test-configuration-root configuration))
            (conversation  (conversation-create configuration :identifier "qualified-model"))
            (registry      (make-default-tool-registry))
            (worker        (lisp-worker-create configuration))
            (server        (test-world-server configuration))
            (application   (make-instance 'application :configuration configuration
                                                       :conversation  conversation
                                                       :provider      (provider-create configuration)
                                                       :tool-registry registry
                                                       :worker        worker
                                                       :world-server  server)))
       (unwind-protect
            (progn
              (application-operation-call application "model" "shared" :provider "selection-a")
              (test-assert (equal (config :model-provider (application-configuration application)) "selection-a")
                           "the callable keyword form selects its provider")
              (application-operation-call application "settings" :model "selection-b/shared")
              (test-assert (and (equal (application-operation-call application "settings" :model) "selection-b/shared")
                                (equal (configuration-model-selection-id (application-configuration application))
                                       "selection-a/shared"))
                           "The default and the current channel have different providers.")
              (application-operation-call application "model" "selection-b/shared")
              (test-assert (and (equal (config :model (application-configuration application)) "shared")
                                (equal (config :model-provider (application-configuration application)) "selection-b"))
                           "a full ID produces canonical runtime settings")
              (let ((before (application-configuration application)))
                (test-assert (handler-case (progn (application-set-model application "shared" :provider "absent") nil)
                               (model-selection-error () t))
                             "invalid model changes signal a typed failure")
                (test-assert (eq before (application-configuration application))
                             "invalid selections do not replace the runtime"))
              (let ((items (append (application--model-items application :provider "selection-a")
                                   (application--model-items application :provider "selection-b"))))
                (test-assert (= (count "shared" items :key (lambda (item) (getf item :model)) :test #'equal) 2)
                             "both providers' duplicate IDs are offered")
                (test-assert (every (lambda (item) (equal (getf item :provider) "selection-a"))
                                    (application--model-items application :provider "selection-a"))
                             "the model picker filters by provider"))
              (let ((start (length (test-client-notices application))))
                (application-operation-call application "models" :provider "selection-a")
                (let ((listing (format nil "~{~A~%~}" (nthcdr start (test-client-notices application)))))
                  (test-assert (and (search "selection-a/shared" listing)
                                    (not (search "selection-b/shared" listing)))
                               "the callable models command filters by provider")))
              (application-set-model application "hf:zai-org/GLM-5.3-Flash" :provider "selection-a")
              (let* ((saved    (preferences-load-values configuration))
                     (loaded   (apply #'make-configuration saved))
                     (restored (application--configuration-for-conversation
                                (world-server-configuration server) conversation)))
                (test-assert (equal (configuration-model-selection-id loaded) "selection-b/shared")
                             "The default model and provider can be reloaded from the preferences.")
                (test-assert (equal (configuration-model-selection-id restored) "selection-a/hf:zai-org/GLM-5.3-Flash")
                             "The recorded model and provider take precedence over the new default."))
              (conversation-append-user-message conversation "hello")
              (let* ((loaded   (conversation-load (conversation-pathname conversation)))
                     (restored (application--configuration-for-conversation configuration loaded)))
                (test-assert (and (equal (conversation-model loaded) "hf:zai-org/GLM-5.3-Flash")
                                  (equal (conversation-model-provider loaded) "selection-a")
                                  (equal (config :model-provider restored) "selection-a"))
                             "the conversation header reloads the selected provider"))
              (dolist (provider '("selection-a" "selection-b"))
                (let* ((parent (configuration-copy configuration
                                                   :model          "shared"
                                                   :model-provider provider))
                       (child  (conversation-create parent
                                                    :parent-identifier "qualified-model"
                                                    :identifier        (format nil "effort-~A" provider))))
                  (conversation-append-user-message child "Resume this child.")
                  (dolist (effort '("medium" "unknown" "low" "high"))
                    (conversation-append-record child
                                                (list :configuration :model "shared" :model-provider provider :reasoning-effort effort))
                    (let ((restored (application--configuration-for-conversation
                                     parent (conversation-load (conversation-pathname child)))))
                      (test-assert
                       (and (equal (config :model restored) "shared")
                            (equal (config :model-provider restored) provider)
                            (equal (config :reasoning-effort restored)
                                   (if (member effort (configuration--reasoning-efforts-for
                                                       "shared" provider) :test #'string=)
                                       effort
                                       "high")))
                       "A child restores its model with a supported recorded or fallback effort.")))))
              (application-set-model application "deepseek/v4" :provider "selection-b")
              (let* ((loaded   (conversation-load (conversation-pathname conversation)))
                     (restored (application--configuration-for-conversation configuration loaded)))
                (test-assert (and (equal (config :model restored) "deepseek/v4")
                                  (equal (config :model-provider restored) "selection-b"))
                             "configuration records retain explicit slash-ID collisions"))
              (let* ((settings (application-client-dispatch application ':settings nil))
                     (item     (find "model" (getf settings :items)
                                     :key (lambda (item) (getf item :name)) :test #'equal))
                     (choice   "selection-a/shared"))
                (test-assert (and (equal (getf item :value) "selection-b/shared")
                                  (equal (getf item :source) "durable")
                                  (member choice (getf item :options) :test #'equal))
                             "Both providers of the saved model are available in Settings.")
                (let* ((fields  (list :name "model" :value choice :revision (getf item :revision)))
                       (updated (application-client-dispatch application ':set-setting fields)))
                  (test-assert (and (equal (getf updated :value) choice)
                                    (equal (configuration-model-selection-id (world-server-configuration server)) choice)
                                    (equal (conversation-model-provider conversation) "selection-b"))
                               "A change in Settings applies to new channels.")))
              (application-set-reasoning-effort application "high")
              (let ((saved (preferences-load-values configuration)))
                (test-assert (and (equal (getf saved :model) "shared")
                                  (equal (getf saved :model-provider) "selection-a"))
                             "The saved model and provider are independent of the effort in the channel.")))
         (ignore-errors (tool-registry-close-runtime-state registry))
         (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))))
  nil)
