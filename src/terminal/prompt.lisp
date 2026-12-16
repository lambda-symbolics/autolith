(in-package #:autolith)

;;;; -- Presentation Defaults --

(defparameter *terminal-prompt* "❯ "
  "The styled input prompt shown on the live editor row.")

(defparameter *terminal-message-header-prefixes*
  '("● " "◆ status")
  "The transcript prefixes used to navigate between messages and status.")

(defparameter *terminal-placeholder*
  "Ask Autolith anything. Type (help) for operations."
  "The dim hint shown on the prompt row while input is empty.")

(defparameter *terminal-inbox-placeholder*
  "You receive messages here. No agent reads your inbox. Use (tell) to send a message to a channel."
  "The dim hint shown on the prompt row in the inbox while input is empty.")
