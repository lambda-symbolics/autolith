(in-package #:autolith)

;;;; -- Language Server Lode Test Suites --

(define-test-suite lsp
  test-lsp-configuration
  test-lsp-result-bounds
  test-lsp-tool-position-and-query
  test-lsp-edit-diagnostics-completion
  test-lsp-tool-conditional-registration
  test-lsp-lode-lifecycle
  test-lsp-retired-admission
  test-lsp-retire-stdio
  test-lsp-session-context
  test-lsp-result-visibility)

(define-test-suite lsp-semantic
  test-lsp-semantic-ordered-resources
  test-lsp-semantic-preconditions
  test-lsp-semantic-stale-and-approval
  test-lsp-semantic-conversation-bounds
  test-lsp-semantic-proposal-ownership
  test-lsp-semantic-tool-workflow
  test-lsp-semantic-authority-and-validation
  test-lsp-semantic-owned-snapshots
  test-lsp-semantic-snapshot-budgets)
