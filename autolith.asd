;;;; -- Autolith Systems --

(defclass autolith-source-file (asdf:cl-source-file)
  ()
  (:documentation "An Autolith source file, loaded without SBCL's self-redeclaration reports."))

; Workaround for 'no lode owns this load'
(defmethod asdf:perform :around ((operation asdf:load-op) (component autolith-source-file))
  "Load COMPONENT, muffling the report that its -> declarations differ from themselves."
  (handler-bind (#+sbcl
                 (sb-kernel::ftype-proclamation-mismatch-warning #'muffle-warning))
    (call-next-method)))

#+(and sbcl win32)
(defmethod asdf:perform :before ((operation asdf:compile-op) (component asdf:cl-source-file))
  "Keep Windows mmap's size dispatch out of PNGLOAD's callers."
  ;; SBCL 2.6.10 infers a NIL size when inlining this call. Remove this
  ;; workaround when the locked mmap or the minimum SBCL no longer needs it.
  (when (string-equal (asdf:component-name (asdf:component-system component)) "pngload")
    (proclaim (list 'notinline (find-symbol "%MMAP" "MMAP")))))

(asdf:defsystem #:autolith
  :description             "A live, self-modifying Common Lisp agent."
  :author                  "Lukáš Hozda"
  :license                 "ISC"
  :version                 (:read-file-line "VERSION")
  :default-component-class autolith-source-file
  :serial                  t
    :depends-on              (#:argo
                              #:autolith-asdf
                              #:autolith-manager
                              #:autolith-protocol
                            #:cl-base64
                            #:cl+ssl
                            #:cl-colorist
                            #:cl-exec-sandbox
                            #:cl-hashline
                            #:cl-jobpond
                            #:cl-jobpond/schedules
                            #:cl-jobpond/mailboxes
                            #:cl-jobpond/completions
                            #:cl-lsp
                            #:cl-resources
                            #:cl-rfc8252
                            #:cl-rfc8628
                            #:cl-worktree
                            #:clinker-transcript
                            #:cl-llm-provider-api
                            #:cl-llm-provider-api/dexador
                            #:cl-llm-provider-api/context
                            #:cl-llm-provider-api/registry
                            #:cl-llm-provider-api/contracts
                            #:cl-skills
                            #:cl-skills/executable
                            #:cl-termdown
                            #:clifff
                            #:clinedi
                            #:clinedi/lisp-layout
                            #:ls-compat/files
                            #:ls-compat/posix
                            #:clingon
                            #:colorlisp
                            #:clockfree
                            #:colordiff
                            #:closer-mop
                            #:datalisp
                            #:dexador
                            #:defingerprinter
                            #:fetch-gist
                            #:flexi-streams
                            #:idsmall
                            #:image-daemon/runtime
                            #:image-daemon/eval
                            #:image-daemon/messages
                            #:ironclad/mac/siphash
                            #:komissar
                            #:lambda-debugger
                            #:lisp-em
                            #:lisp-layout
                            #:ls-flock
                            #:bordeaux-threads
                            #:mcparen/managed
                            #:org-templater
                            #:parenchek
                            #:prezdivka
                            #:quri
                            #:serapeum
                            #:setinka
                            #:sito
                            #:alexandria
                            #:split-sequence
                            #:sb-posix
                            #:sb-bsd-sockets
                            #:sbcl-generations
                            #:sbcl-workers
                            #:sbcl-workers/host-callbacks
                            #:surgeon
                            #:yolokuva
                            #:yolokuva/opticl
                            #:sexp-config
                            #:sexp-store
                            #:structlisp
                            #:trivial-gray-streams
                            #:usocket)
  :components              ((:static-file "VERSION")
                            (:static-file "docs/annealing-prompt.org")
                            (:static-file "docs/onboarding-sources.org")
                            (:module     "src"
                             :serial     t
                             :components ((:file "core/package")
                                          (:file "core/types")
                                          (:file "core/conditions")
                                          (:file "core/lists")
                                          (:file "core/registration-source")
                                          (:file "core/portable-values")
                                          (:file "core/version")
                                          (:file "core/bounded-text")
                                          (:file "core/platform")
                                          (:file "core/platform-posix" :if-feature (:not :win32))
                                          (:file "core/platform-win32" :if-feature :win32)
                                          (:file "core/redaction")
                                          (:file "core/supervised-process")
                                          (:file "core/source-files")
                                          (:file "core/streams")
                                          (:file "core/text-buffer")
                                          (:file "configuration/settings")
                                          (:file "configuration/configuration")
                                          (:file "telemetry/configuration")
                                          (:file "provider/registry")
                                          (:file "configuration/workspace")
                                          (:file "conversation/image-input")
                                          (:file "state/records")
                                          (:file "state/updates")
                                          (:file "configuration/preferences")
                                          (:file "configuration/permissions")
                                          (:file "provider/authentication")
                                          (:file "provider/chatgpt/authentication")
                                          (:file "provider/grok/authentication")
                                          (:file "provider/api-key")
                                          (:file "provider/api-key-providers")
                                          (:file "provider/static-api-key-providers")
                                          (:file "workers/images")
                                          (:file "provider/device-authentication")
                                          (:file "provider/grok/device-authentication")
                                          (:file "provider/nous/authentication")
                                          (:file "provider/nous/device-authentication")
                                          (:file "provider/kimi/authentication")
                                          (:file "provider/kimi/device-authentication")
                                          (:file "provider/copilot/authentication")
                                          (:file "models/catalog")
                                          (:file "models/provider-catalog")
                                          (:file "telemetry/runtime")
                                          (:file "telemetry/exporter")
                                          (:file "telemetry/uploads")
                                          (:file "telemetry/hook-protocol")
                                          (:file "conversation/identifiers")
                                          (:file "conversation/store")
                                          (:file "conversation/input-history")
                                          (:file "conversation/input-history-index")
                                          (:file "conversation/continuation")
                                          (:file "conversation/compaction")
                                          (:file "conversation/compaction-tail")
                                          (:file "conversation/compaction-recovery")
                                          (:file "conversation/context-adoption")
                                          (:file "conversation/precompaction")
                                          (:file "conversation/async-lisp")
                                          (:file "knowledge/fact")
                                          (:file "state/fact-sources")
                                          (:file "state/facts")
                                          (:file "knowledge/terms")
                                          (:file "knowledge/schemas")
                                          (:file "knowledge/store")
                                          (:file "knowledge/applicability")
                                          (:file "knowledge/rules")
                                          (:file "knowledge/evaluation")
                                          (:file "knowledge/explanation")
                                          (:file "knowledge/viewers")
                                          (:file "knowledge/contracts")
                                          (:file "knowledge/diagnosis")
                                          (:file "state/fact-status")
                                          (:file "state/papercuts")
                                          (:file "state/agendas")
                                          (:file "state/plan")
                                          (:file "world/changes")
                                          (:file "world/store")
                                          (:file "world/repository-groups")
                                          (:file "world/catalogue")
                                          (:file "world/catalogue-service")
                                          (:file "world/messages")
                                          (:file "agent/prompt")
                                          (:file "agent/context")
                                          (:file "mcp/configuration")
                                          (:file "configuration/directory")
                                          (:file "skills/runtime")
                                          (:file "application/command")
                                          (:file "configuration/project-adaptations")
                                          (:file "agent/fact-context")
                                          (:file "agent/knowledge-usage")
                                          (:file "agent/plan-context")
                                          (:file "knowledge/procedures")
                                          (:file "knowledge/experience")
                                          (:file "knowledge/annealing")
                                          (:file "knowledge/annealing-progress")
                                          (:file "agent/procedure-context")
                                          (:file "agent/interpreter-discipline")
                                          (:file "agent/resume-context")
                                          (:file "self/review")
                                          (:file "provider/client")
                                          (:file "provider/cost")
                                          (:file "provider/usage-export")
                                          (:file "provider/wire-protocol")
                                          (:file "provider/grok/client")
                                          (:file "provider/openai-compatible")
                                          (:file "provider/openai-api")
                                          (:file "provider/gemini/client")
                                          (:file "provider/anthropic/client")
                                          (:file "provider/vertex")
                                          (:file "provider/nous/client")
                                          (:file "provider/kimi/client")
                                          (:file "provider/opencode/client")
                                          (:file "provider/openrouter/client")
                                          (:file "provider/mistral/client")
                                          (:file "provider/copilot/client")
                                          (:file "provider/copilot/auto")
                                          (:file "provider/builtins")
                                          (:file "provider/context-admission")
                                          (:file "resource/protocol")
                                          (:file "resource/item-identity")
                                          (:file "inference/object")
                                          (:file "tools/registry")
                                          (:file "tools/action-contracts")
                                          (:file "mcp/tools")
                                          (:file "mcp/connection-pool")
                                          (:file "tools/papercut")
                                          (:file "tools/agenda")
                                          (:file "tools/plan")
                                          (:file "tools/procedure")
                                          (:file "tools/diagnosis")
                                          (:file "tools/path-blacklist")
                                          (:file "tools/workspace")
                                          (:file "tools/lisp-paren-check")
                                          (:file "resource/text")
                                          (:file "resource/workspace-file")
                                          (:file "skills/resource")
                                          (:file "skills/tools")
                                          (:file "resource/workspace-changes")
                                          (:file "resource/edit-proposals")
                                          (:file "lsp/configuration")
                                          (:file "lsp/tools")
                                          (:file "lsp/semantic-proposals")
                                          (:file "lsp/semantic-tools")
                                          (:file "emacs/server")
                                          (:file "emacs/resource")
                                          (:file "emacs/tools")
                                          (:file "resource/agenda")
                                          (:file "resource/fact")
                                          (:file "resource/fact-knowledge")
                                          (:file "resource/papercut")
                                          (:file "tools/search")
                                          (:file "workers/search")
                                          (:file "workers/lisp")
                                          (:file "workers/host-calls")
                                          (:file "workers/scratchpad")
                                          (:file "skills/executable")
                                          (:file "self/tools")
                                          (:file "self/apropos")
                                          (:file "state/mutation-journal")
                                          (:file "state/durable-mutations")
                                          (:file "state/image-commits")
                                          (:file "startup/user-init")
                                           (:module     "lodes"
                                            :serial     t
                                            :components ((:file "identity")
                                                         (:file "source")
                                                         (:file "store")
                                                         (:file "fetchers")
                                                         (:file "declaration")
                                                         (:file "status")
                                                         (:file "lock")
                                                         (:file "resolve")
                                                         (:file "layers")
                                                         (:file "git")
                                                         (:file "preflight")
                                                         (:file "permissions")
                                                         (:file "verify")
                                                         (:file "tools")
                                                         (:file "installation")
                                                         (:file "runtime")
                                                         (:file "boot")))
                                          (:file "self/status")
                                          (:file "self/discard")
                                          (:file "self/exercise")
                                          (:file "tools/web")
                                          (:file "tools/web-gist")
                                          (:file "tools/defaults")
                                          (:file "agent/compaction-reports")
                                          (:file "agent/runtime")
                                          (:file "task/contracts")
                                          (:file "inference/tools")
                                          (:file "inference/frame")
                                          (:file "inference/map")
                                          (:file "inference/frame-set")
                                          (:file "inference/policy")
                                          (:file "inference/resource")
                                          (:file "inference/permission")
                                          (:file "inference/endpoint")
                                          (:file "inference/environment")
                                          (:file "agent/annealing")
                                          (:file "task/state")
                                          (:file "task/runtime")
                                          (:file "task/child")
                                          (:file "task/scheduler")
                                          (:file "task/tools")
                                          (:file "world/tools")
                                          (:file "task/continuity")
                                          (:file "task/shell-logs")
                                          (:file "task/shell-log-evidence")
                                          (:file "task/shell-log-publication")
                                          (:file "task/shell-log-accounting")
                                          (:file "task/shell-log-maintenance")
                                          (:file "tools/shell-output")
                                          (:file "tools/shell-sessions")
                                          (:file "resource/shell-log")
                                          (:file "task/completions")
                                          (:file "task/unfinished-work")
                                          (:file "task/continuity-tools")
                                          (:file "task/worktrees")
                                          (:file "task/storage")
                                          (:file "world/removal")
                                          (:file "task/children")
                                          (:file "world/children")
                                          (:file "application/client-defaults")
                                          (:file "application/documents")
                                          (:file "application/styled-text")
                                          (:file "application/markdown")
                                          (:file "agent/annealing-events")
                                          (:file "application/channel-loading")
                                          (:file "application/input-work")
                                          (:file "state/onboarding")
                                          (:file "application/onboarding-source")
                                          (:file "application/prompt-cache")
                                          (:file "application/clients")
                                          (:file "application/runtime")
                                          (:file "application/conversation-maintenance")
                                          (:file "world/application")
                                          (:file "application/mission")
                                          (:file "application/mission-inference")
                                          (:file "application/mission-gates")
                                          (:file "agent/continuation-context")
                                          (:file "application/mission-knowledge")
                                          (:file "application/mission-tools")
                                          (:file "application/mission-review")
                                          (:file "application/mission-review-tools")
                                          (:file "application/compaction-reports")
                                          (:file "conversation/replay")
                                          (:file "conversation/search")
                                          (:file "resource/conversation")
                                          (:file "world/resource")
                                          (:file "management/repl")
                                          (:file "slynk/endpoint")
                                          (:file "application/lisp-tokens")
                                          (:file "application/recovery")
                                          (:file "application/context-presentation")
                                          (:file "application/retention")
                                           (:file "application/spans")
                                           (:file "application/interactions")
                                           (:file "lodes/commands")
                                          (:file "application/commands")
                                          (:file "application/channel-deletion")
                                          (:file "application/fact-commands")
                                          (:file "application/rule-commands")
                                          (:file "application/fact-manager-model")
                                          (:file "application/procedure-commands")
                                          (:file "application/diagnosis-commands")
                                          (:file "application/operation")
                                          (:file "application/client-history")
                                          (:file "application/transcript-sources")
                                          (:file "application/interaction-data")
                                          (:file "application/mission-schedules")
                                          (:file "application/mission-schedule-tools")
                                          (:file "application/help")
                                          (:file "application/user-operation-context")
                                          (:file "application/side-status")
                                          (:file "application/debugger")
                                          (:file "application/lisp-values")
                                          (:file "application/lisp-machine")
                                          (:file "application/async-lisp-output")
                                          (:file "application/async-lisp")
                                          (:file "application/input-controller")
                                          (:file "application/client-operations")
                                          (:file "application/client-state")
                                          (:file "application/client-uploads")
                                          (:file "application/client-input")
                                          (:file "application/client-protocol")
                                          (:file "application/client-catalogs")
                                          (:file "application/client-settings")
                                          (:file "application/client-facts")
                                          (:file "application/client-jobs")
                                          (:file "application/client-resources")
                                          (:file "application/approvals")
                                          (:file "application/client-evaluation")
                                          (:file "application/idle-compaction")
                                          (:file "application/job-completions")
                                          (:file "application/recovery-input-vault")
                                          (:file "application/vault-edit")
                                          (:file "world/transport/runtime")
                                          (:file "world/transport/clients")
                                          (:file "world/transport/startup")
                                          (:file "world/transport/changes")
                                          (:file "state/usage")
                                          (:file "world/transport/approvals")
                                          (:file "application/onboarding")
                                          (:file "mcp/session")
                                          (:file "telemetry/hooks")
                                          (:file "startup/session-cli")
                                          (:file "startup/main")
                                          (:file "world/server")
                                          (:file "world/client")
                                          (:file "startup/active-image"))))
  :in-order-to             ((asdf:test-op (asdf:test-op #:autolith/tests))))

(asdf:defsystem #:autolith/client
  :description             "The Autolith client model, command line and output formatting."
  :depends-on              (#:autolith
                            (:feature (:not :win32) #:clinedi/posix)
                            (:feature :win32 #:clinedi/win32))
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:module     "client/shared"
                             :serial     t
                             :components ((:file "panel-protocol")
                                          (:file "sidebar")
                                          (:file "style")
                                          (:file "output")
                                          (:file "usage")
                                          (:file "usage-command")
                                          (:file "world-commands")))))

(asdf:defsystem #:autolith/tui
  :description             "The Autolith terminal client."
  :depends-on              (#:autolith/client
                            #:sophisticated-clipboard)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:module     "client/tui"
                             :serial     t
                             :components ((:file "syntax-highlighting")
                                          (:file "command-labels")
                                          (:file "tool-outcome")
                                          (:file "marked-lines")
                                          (:file "transcript-lines")
                                          (:file "transcript-entries")
                                          (:file "change-viewer")
                                          (:file "tool-presentation")
                                          (:file "tool-outcomes")
                                          (:file "change-presentation")
                                          (:file "keybinds")
                                          (:file "settings")
                                          (:file "protocol")
                                          (:file "input")
                                          (:file "style")
                                          (:file "prompt")
                                          (:file "stream")
                                          (:file "api-key")
                                          (:file "screen")
                                          (:file "path-completion")
                                          (:file "ui")
                                          (:file "clipboard")
                                          (:file "fullscreen")
                                          (:file "fullscreen-tool-outcomes")
                                          (:file "boot-screen")
                                          (:file "onboarding")
                                          (:file "application-clipboard")
                                          (:file "input-dispatch")
                                          (:file "external-editor")
                                          (:file "client")
                                          (:file "documents")
                                          (:file "lisp-records")
                                          (:file "channel-records")
                                          (:file "view-fact-details")
                                          (:file "view-facts")
                                          (:file "view-interactions")
                                          (:file "view")
                                          (:file "view-history")
                                          (:file "view-auth")
                                          (:file "tour")
                                          (:file "welcome")
                                          (:file "sidebar-panel")
                                          (:file "sidebar-subscription")
                                          (:file "script")
                                          (:file "cli")
                                          (:file "client-init")
                                          (:file "session")))))

(asdf:defsystem #:autolith/acp
  :description             "The Autolith client for the Agent Client Protocol."
  :depends-on              (#:autolith #:agentcomms)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:module     "client/acp"
                             :serial     t
                             :components ((:file "session")
                                          (:file "observer")
                                          (:file "remote")
                                          (:file "extensions")
                                          (:file "runtime")
                                          (:file "input")
                                          (:file "extension-jobs")
                                          (:file "command")))))

#-win32
(asdf:defsystem #:autolith/release-archive
  :description             "The builder of Autolith release archives."
  :depends-on              (#:autolith)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:module     "release"
                             :serial     t
                             :components ((:file "release-aui")
                                          (:file "release-archive")
                                          (:file "release-main")))))

;; Load the shared dependencies of both clients in one ASDF plan.
(asdf:defsystem #:autolith/clients
  :depends-on (#:autolith/tui #:autolith/acp))

(asdf:defsystem #:autolith/tests
  :description             "Tests for Autolith."
  :depends-on              (#:autolith/clients
                            (:feature (:not :win32) #:autolith/release-archive)
                            #:fiveam)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:module     "tests"
                             :serial     t
                             :components ((:file "test-support")
                                          (:file "posix-fixtures" :if-feature (:not :win32))
                                          (:file "win32-fixtures" :if-feature :win32)
                                          (:file "authentication/device-support")
                                          (:file "stream/tests")
                                          (:file "version/tests")
                                          (:file "fact/tests")
                                          (:file "fact/source-tests")
                                          (:file "knowledge/tests")
                                          (:file "knowledge/replacement-tests")
                                          (:file "contracts/binding-tests")
                                          (:file "fact/manager/model-tests")
                                          (:file "contracts/tests")
                                          (:file "contracts/recovery-tests")
                                          (:file "knowledge/fixture-tests")
                                          (:file "procedure/tests")
                                          (:file "annealing/experience-tests")
                                          (:file "annealing/review-tests")
                                          (:file "terminal/annealing-tests")
                                          (:file "diagnosis/tests")
                                          (:file "symbolic/presentation-tests")
                                          (:file "papercut/tests")
                                          (:file "update/tests")
                                          (:file "agenda/tests")
                                          (:file "platform/usage-tests")
                                          (:file "usage/tests")
                                          (:file "usage/display-tests")
                                          (:file "world/tests")
                                          (:file "world/server-tests")
                                          (:file "world/health-tests")
                                          (:file "client/protocol-tests")
                                          (:file "client/ledger-tests")
                                          (:file "client/independent-tests")
                                          (:file "client/interaction-tests")
                                          (:file "client/channel-record-tests")
                                          (:file "client/view-interaction-tests")
                                          (:file "client/evaluation-tests")
                                          (:file "client/operation-tests")
                                          (:file "portable/values-tests")
                                          (:file "client/subscription-tests")
                                          (:file "world/sidebar-tests")
                                          (:file "sidebar/freshness-tests")
                                          (:file "world/repository-groups-tests")
                                          (:file "preferences/tests")
                                          (:file "prompt/cache-tests")
                                          (:file "idle-autocompaction/compaction-tests")
                                          (:file "permissions/tests")
                                          (:file "context/tests")
                                           (:file "registration-source-tests")
                                           (:file "lode-tests")
                                           (:file "lode-distribution-tests")
                                           (:file "lode-verification-tests")
                                           (:file "lode-boot-tests")
                                           (:file "lode-declaration-tests")
                                           (:file "lode-status-tests")
                                           (:file "lode-git-tests")
                                           (:file "lode-preflight-tests")
                                           (:file "lode-activation-tests")
                                           (:file "lode-tool-tests")
                                          (:file "interpreter/discipline-tests")
                                          (:file "resume/context-tests")
                                          (:file "self/review-tests")
                                          (:file "skills/tests")
                                          (:file "skills/tool-tests")
                                          (:file "executable/skill-tests")
                                          (:file "mcp/configuration-tests")
                                          (:file "directory/configuration-tests")
                                          (:file "mcp/tool-tests")
                                          (:file "lsp/configuration-tests")
                                          (:file "lsp/integration-tests")
                                          (:file "lsp/semantic-tests")
                                          (:file "application/command-tests")
                                          (:file "channel/deletion-tests")
                                          (:file "project/adaptation-tests")
                                          (:file "conversation/identifier-tests")
                                          (:file "user/identifier-tests")
                                          (:file "conversation/tests")
                                          (:file "precompaction/tests")
                                          (:file "compaction/tail-tests")
                                          (:file "conversation/input-history-tests")
                                          (:file "conversation/replay-tests")
                                          (:file "conversation/resource-tests")
                                          (:file "plan/tests")
                                          (:file "plan/context-tests")
                                          (:file "authentication/tests")
                                          (:file "authentication/chatgpt-tests")
                                          (:file "authentication/grok-tests")
                                          (:file "authentication/nous-tests")
                                          (:file "provider/tests")
                                          (:file "native/compaction-window-tests")
                                          (:file "provider/usage-export-tests")
                                          (:file "provider/grok-tests")
                                          (:file "provider/openai-compatible-tests")
                                          (:file "provider/anthropic-tests")
                                          (:file "provider/vertex-tests")
                                          (:file "provider/nous-tests")
                                          (:file "provider/kimi-tests")
                                          (:file "provider/opencode-tests")
                                          (:file "provider/openrouter-tests")
                                          (:file "provider/mistral-tests")
                                          (:file "provider/copilot-tests")
                                          (:file "resource/tests")
                                          (:file "workspace/resource-tests")
                                          (:file "workspace/change-tests")
                                          (:file "path/blacklist-tests")
                                          (:file "agenda/resource-tests")
                                          (:file "fact/resource-tests")
                                          (:file "papercut/resource-tests")
                                          (:file "tools/tests")
                                          (:file "search/tool-tests")
                                          (:file "management/repl-tests")
                                          (:file "slynk/tests")
                                          (:file "emacs/tests")
                                          (:file "active/image-tests")
                                          (:file "recovery/tests")
                                          (:file "lisp/worker-tests")
                                          (:file "worker/host-call-tests")
                                          (:file "self/tool-tests")
                                          (:file "authentication/device-tests")
                                          (:file "authentication/nous-device-tests")
                                          (:file "authentication/kimi-device-tests")
                                          (:file "agent/tests")
                                          (:file "context/admission-tests")
                                          (:file "compaction/acceptance-tests")
                                          (:file "continuation/tests")
                                          (:file "compaction/recovery-tests")
                                          (:file "compaction/report-tests")
                                          (:file "cache/review-tests")
                                          (:file "inference/tests")
                                          (:file "task/support")
                                          (:file "jobs/completion/delivery-tests")
                                          (:file "task/continuity-tests")
                                          (:file "mission/review-tests")
                                          (:file "mission/schedule-tests")
                                          (:file "task/worktree-tests")
                                          (:file "task/agent-tests")
                                          (:file "task/execution-tests")
                                          (:file "task/scheduler-tests")
                                          (:file "shell/output-tests")
                                          (:file "shell/session-tests")
                                          (:file "shell/logs/resource-tests")
                                          (:file "shell/logs/allocation-tests")
                                          (:file "shell/logs/evidence-tests")
                                          (:file "shell/logs/job-tests")
                                          (:file "shell/logs/publication-tests")
                                          (:file "windows/sandbox-tests":if-feature :win32)
                                          (:file "terminal/tests")
                                          (:file "terminal/external-editor-tests")
                                          (:file "client/recovery-tests")
                                          (:file "fact/manager/tests")
                                          (:file "hyperlink/tests")
                                          (:file "terminal/fullscreen/tests")
                                          (:file "tools/outcome-tests")
                                          (:file "terminal/fullscreen/boot-tests")
                                          (:file "onboarding/state-tests")
                                          (:file "world/terminal-tests")
                                          (:file "world/startup/tests")
                                          (:file "world/startup/boundary-tests")
                                          (:file "session/cli-tests")
                                          (:file "session/client-site-init-tests")

                                          (:file "release/script-tests":if-feature (:not :win32))
                                          (:file "release/aui-tests" :if-feature (:not :win32))
                                          (:file "installer/checksum-tests":if-feature (:not :win32))
                                          (:file "application/tests")
                                          (:file "application/tool-outcomes/tests")
                                          (:file "presentation/transcript-tests")
                                          (:file "input/work-tests")
                                          (:file "pending/native-work-tests")
                                          (:file "provider/model-selection-tests")
                                          (:file "onboarding/source-tests")
                                          (:file "onboarding/tests")
                                          (:file "mission/tests")
                                          (:file "mission/inference-tests")
                                          (:file "lisp/values-tests")
                                          (:file "lisp/machine-tests")
                                          (:file "lisp/async/output-tests")
                                          (:file "lisp/async/tests")
                                          (:file "lisp/async/session-tests")
                                          (:file "jobs/completion/controller-tests")
                                          (:file "compaction/job-state-tests")
                                          (:file "compaction/unfinished-work-tests")
                                          (:file "user/operation-context-tests")
                                          (:file "application/operation-tests")
                                          (:file "help/tests")
                                          (:file "recovery/input-vault-tests")
                                          (:file "vault/edit-tests")
                                          (:file "user/init-tests")
                                          (:file "prompt/tests")
                                          (:file "acp/observer-tests")
                                          (:file "acp/session-tests")
                                          (:file "acp/transcript-source-tests")
                                          (:file "acp/reconnect-tests")
                                          (:file "acp/extensions/tests")
                                          (:file "acp/extensions/settings-tests")
                                          (:file "acp/extensions/catalogs-tests")
                                          (:file "acp/extensions/conversations-tests")
                                          (:file "acp/extensions/jobs-tests")
                                          (:file "acp/extensions/resources-tests")
                                          (:file "acp/mcp-tests")
                                          (:file "acp/launcher-tests")
                                          (:file "acp/remote-tests")
                                          (:file "tests")
                                          (:file "test-runner")
                                          (:file "fixture-tests")
                                          (:file "test-runner-tests")
                                          (:file "telemetry/tests")
                                          (:file "telemetry/upload-tests")
                                          (:file "telemetry/process-tests")
                                          (:file "model/catalog-tests")
                                          (:file "provider/catalog-tests")
                                          (:file "telemetry/catalog-tests")
                                          (:file "telemetry/hooks/support-tests")
                                          (:file "telemetry/hooks/model-tests")
                                          (:file "provider/telemetry-hook-tests")
                                          (:file "telemetry/hooks/run-tests")
                                          (:file "telemetry/hooks/report-tests")
                                          (:file "telemetry/hooks/repair-tests")
                                          (:file "redaction/tests")
                                          (:file "telemetry/diagnostic-tests")
                                          (:file "telemetry/hooks/tool-outcome-tests")
                                          (:file "telemetry/hooks/tool-denial-tests")
                                          (:file "telemetry/hooks/authority-tests")
                                          (:file "telemetry/hooks/os-permission-tests")
                                          (:file "test-suites"))))
  :perform                 (asdf:test-op (operation component)
                             (declare (ignore operation component))
                             (uiop:symbol-call '#:autolith '#:run-tests)))

(asdf:defsystem #:autolith/structural
  :description             "Optional structural code queries and revision-aware rewrites."
  :depends-on              (#:autolith #:clasted/ast-grep)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:file "src/structural/workspace")
                            (:file "src/structural/tools")))

(asdf:defsystem #:autolith/structural/tests
  :description             "Autolith structural tool boundary checks."
  :depends-on              (#:autolith/structural #:autolith/tests)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:file "tests/structural/tests"))
  :perform                 (asdf:test-op (operation component)
                             (declare (ignore operation component))
                             (uiop:symbol-call '#:autolith '#:run-tests :suites '("structural"))))

(asdf:defsystem #:autolith/debug
  :description             "Optional semantic Debug Adapter Protocol sessions."
  :depends-on              (#:autolith #:daphne)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:file "src/debug/sessions")
                            (:file "src/debug/tools")))

(asdf:defsystem #:autolith/debug/tests
  :description             "Autolith debug tool boundary checks."
  :depends-on              (#:autolith/debug #:autolith/tests #:daphne/test-support)
  :default-component-class autolith-source-file
  :serial                  t
  :components              ((:file "tests/debug/tests"))
  :perform                 (asdf:test-op (operation component)
                             (declare (ignore operation component))
                             (uiop:symbol-call '#:autolith '#:run-tests :suites '("debug"))))
