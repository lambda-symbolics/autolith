(in-package #:autolith)

(-> main--acp-endpoint (clingon:command) (or null acp-endpoint))
(defun main--acp-endpoint (command)
  "Return the remote endpoint the acp COMMAND selects, or NIL for standard I/O."
  (let ((http-p      (getopt* command ':http))
        (websocket-p (getopt* command ':websocket))
        (token       (getopt* command ':token))
        (arguments   (command-arguments command)))
    (cond
      ((and http-p websocket-p)
       (error 'configuration-error :message "Choose --http or --websocket, not both."))
      ((or http-p websocket-p)
       (when (rest arguments)
         (error 'configuration-error :message "ACP takes at most one [HOST:]PORT."))
       (acp-endpoint-parse (if http-p ':http ':websocket) (first arguments) :token token))
      (arguments
       (error 'configuration-error :message "A [HOST:]PORT needs --http or --websocket."))
      (token
       (error 'configuration-error :message "--token needs --http or --websocket."))
      (t
       nil))))

(-> main--acp-command () clingon:command)
(defun main--acp-command ()
  "Return the Agent Client Protocol server sub-command definition."
  (make-command
   :name        "acp"
   :description "serve the Agent Client Protocol on standard I/O, HTTP, or WebSocket"
   :usage       "[--http | --websocket [HOST:]PORT [--token TOKEN]]"
   :long-description
   "Without options, ACP runs on standard input and output for the editor that
started it. --http serves remote clients over Streamable HTTP and WebSocket on
one endpoint, /acp; --websocket serves WebSocket alone. Both listen on
127.0.0.1:8737 unless HOST:PORT or PORT says otherwise. With --token, clients
must send the token as an Authorization: Bearer header or a token query
parameter. Anything but loopback is reachable from other machines and is not
secure: traffic is unencrypted, so put a TLS proxy in front."
   :options
   (list (make-option ':flag
                      :long-name   "http"
                      :key         ':http
                      :description "serve Streamable HTTP and WebSocket clients")
         (make-option ':flag
                      :long-name   "websocket"
                      :key         ':websocket
                      :description "serve WebSocket clients")
         (make-option ':string
                      :long-name   "token"
                      :key         ':token
                      :parameter   "TOKEN"
                      :description "the bearer token remote clients must present"))
   :handler
   (lambda (command)
     (when (getopt* command ':pristine)
       (error 'configuration-error
              :message (format nil "ACP opens channels in the world server. The world server does not run pristine. Start a pristine rescue session with ~A resume --pristine."
                               (product-command-name))))
     (let* ((remote-endpoint (main--acp-endpoint command))
            (configuration   (main--world-configuration))
            (permission-mode (or (getopt* command ':permissions) ':ask)))
       (acp-run (world-startup-ensure-locator configuration :permission-mode permission-mode)
                :permission-mode permission-mode
                :remote-endpoint remote-endpoint)))))

(pushnew "client/acp/" *runtime-source-directories* :test #'equal)
(pushnew 'main--acp-command *main-client-command-functions*)
