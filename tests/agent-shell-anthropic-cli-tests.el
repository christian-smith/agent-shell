;;; agent-shell-anthropic-cli-tests.el --- Claude Code stream-json transport tests -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Behavioral tests with a fake process: lines written to Claude Code are
;; captured after JSON serialization, and its replies are fed through the
;; real output filter.  No Claude Code process or model call is involved.

;;; Code:

(require 'ert)
(require 'acp)
(require 'agent-shell-anthropic-cli)

(defvar agent-shell-anthropic-cli-tests--written nil
  "Decoded messages written to the fake Claude Code process, oldest first.")

(defvar agent-shell-anthropic-cli-tests--start-args nil
  "Session arguments the fake process was last started with.")

(defvar agent-shell-anthropic-cli-tests--starts 0
  "How many times the fake process was started.")

(defmacro agent-shell-anthropic-cli-tests--with-client (&rest body)
  "Run BODY with `client' bound to a Claude Code client on a fake process."
  (declare (indent 0) (debug t))
  `(let ((agent-shell-anthropic-cli-tests--written nil)
         (agent-shell-anthropic-cli-tests--start-args nil)
         (agent-shell-anthropic-cli-tests--starts 0)
         (client (agent-shell-anthropic-cli-make-client
                  :command "sh"
                  ;; Keep the user's real transcripts out of every test.
                  :environment-variables (list (concat "CLAUDE_CONFIG_DIR="
                                                       (expand-file-name "agent-shell-no-claude-config"
                                                                         temporary-file-directory))))))
     (cl-letf (((symbol-function 'agent-shell-anthropic-cli--start)
                (lambda (client _cwd args)
                  (setq agent-shell-anthropic-cli-tests--start-args args)
                  (cl-incf agent-shell-anthropic-cli-tests--starts)
                  (map-put! client :process 'fake)))
               ((symbol-function 'agent-shell-anthropic-cli--started-p)
                (lambda (client) (eq (map-elt client :process) 'fake)))
               ((symbol-function 'agent-shell--agent-exited) #'ignore)
               ((symbol-function 'process-send-string)
                (lambda (_process string)
                  (dolist (line (split-string string "\n" t))
                    (setq agent-shell-anthropic-cli-tests--written
                          (append agent-shell-anthropic-cli-tests--written
                                  (list (json-parse-string line :object-type 'alist
                                                           :array-type 'list
                                                           :null-object nil
                                                           :false-object nil))))))))
       ,@body)))

(defun agent-shell-anthropic-cli-tests--feed (client &rest messages)
  "Feed MESSAGES to CLIENT as Claude Code output lines."
  (agent-shell-anthropic-cli--filter
   client
   (mapconcat (lambda (message)
                (concat (json-serialize message :null-object :null :false-object :json-false) "\n"))
              messages "")))

(defun agent-shell-anthropic-cli-tests--last-written (&optional type)
  "Return the last message written to Claude Code, of TYPE when given."
  (car (last (if type
                 (seq-filter (lambda (message) (equal (map-elt message 'type) type))
                             agent-shell-anthropic-cli-tests--written)
               agent-shell-anthropic-cli-tests--written))))

(defun agent-shell-anthropic-cli-tests--reply (client &optional response)
  "Answer CLIENT's last control request successfully with RESPONSE."
  (agent-shell-anthropic-cli-tests--feed
   client
   `((type . "control_response")
     (response . ((subtype . "success")
                  (request_id . ,(map-elt (agent-shell-anthropic-cli-tests--last-written "control_request")
                                          'request_id))
                  (response . ,(or response '())))))))

(defun agent-shell-anthropic-cli-tests--open (client &optional initialize-response method params)
  "Open a session on CLIENT, answering initialize with INITIALIZE-RESPONSE.
METHOD and PARAMS default to a new session in /tmp.  Return the ACP
session response."
  (let (session)
    (agent-shell-anthropic-cli-send-request
     :client client
     :request `((:method . ,(or method "session/new")) (:params . ,(or params '((cwd . "/tmp")))))
     :on-success (lambda (response) (setq session response)))
    (agent-shell-anthropic-cli-tests--reply
     client (or initialize-response
                '((claude_code_version . "2.1.332")
                  (current_permission_mode . "default")
                  (models . [((value . "default") (displayName . "Default")
                              (supportedEffortLevels . ["low" "high"]))
                             ((value . "opus") (displayName . "Opus"))])
                  (commands . [((name . "review") (description . "Review code")
                                (argumentHint . "[path]"))]))))
    session))

(defun agent-shell-anthropic-cli-tests--prompt (client &optional text)
  "Send TEXT on CLIENT; return a cons of the user message and a result cell."
  (let ((cell (list nil)))
    (agent-shell-anthropic-cli-send-request
     :client client
     :request `((:method . "session/prompt")
                (:params . ((prompt . (((type . "text") (text . ,(or text "Hello"))))))))
     :on-success (lambda (response) (setcar cell (cons :success response)))
     :on-failure (lambda (error _raw) (setcar cell (cons :failure error))))
    (cons (agent-shell-anthropic-cli-tests--last-written "user") cell)))

(defmacro agent-shell-anthropic-cli-tests--await (place)
  "Run timers until PLACE is non-nil, for up to a second."
  `(with-timeout (1 (error "Timed out waiting for %S" ',place))
     (while (not ,place)
       (accept-process-output nil 0.01))))

(defun agent-shell-anthropic-cli-tests--updates (client)
  "Collect CLIENT's session updates into a list returned by the next call."
  (let ((updates (list nil)))
    (agent-shell-anthropic-cli-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (setcar updates (append (car updates)
                                                (list (map-nested-elt notification '(params update)))))))
    updates))

(ert-deftest agent-shell-anthropic-cli-new-session-handshake ()
  "A new session starts Claude Code with its own ID and reports models, modes and commands."
  (agent-shell-anthropic-cli-tests--with-client
    (let* ((updates (agent-shell-anthropic-cli-tests--updates client))
           (session (agent-shell-anthropic-cli-tests--open client))
           (initialize (car agent-shell-anthropic-cli-tests--written)))
      (should (equal (map-nested-elt initialize '(request subtype)) "initialize"))
      (should-not (map-contains-key (map-elt initialize 'request) 'systemPromptSnapshot))
      (should (equal (car agent-shell-anthropic-cli-tests--start-args) "--session-id"))
      (should (equal (map-elt session 'sessionId) (cadr agent-shell-anthropic-cli-tests--start-args)))
      (should (equal (mapcar (lambda (model) (map-elt model 'modelId))
                             (map-nested-elt session '(models availableModels)))
                     '("default" "opus")))
      (should (equal (map-nested-elt session '(modes currentModeId)) "default"))
      (should (equal (map-elt (car (car updates)) 'sessionUpdate) "available_commands_update"))
      (should (equal (map-nested-elt (car (map-elt (car (car updates)) 'availableCommands)) '(input hint))
                     "[path]")))))

(ert-deftest agent-shell-anthropic-cli-resume-and-version-warning ()
  "Resuming passes the session ID, and an older Claude Code is reported."
  (agent-shell-anthropic-cli-tests--with-client
    (let (session errors)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (error) (push (map-elt error 'message) errors)))
      (agent-shell-anthropic-cli-send-request
       :client client
       :request '((:method . "session/resume") (:params . ((sessionId . "s-1") (cwd . "/tmp"))))
       :on-success (lambda (response) (setq session response)))
      (should (equal agent-shell-anthropic-cli-tests--start-args '("--resume" "s-1")))
      (agent-shell-anthropic-cli-tests--feed
       client
       `((type . "control_response")
         (response . ((subtype . "success")
                      (request_id . ,(map-elt (car agent-shell-anthropic-cli-tests--written) 'request_id))
                      (response . ((claude_code_version . "1.9.0") (models . []) (commands . [])))))))
      (should (equal (map-elt session 'sessionId) "s-1"))
      (should (string-match-p "older than the supported 2\\.0\\.0" (car errors))))))

(ert-deftest agent-shell-anthropic-cli-subscriptions-use-client-buffer ()
  "Process output reaches subscribers in the shell buffer by default."
  (agent-shell-anthropic-cli-tests--with-client
    (with-temp-buffer
      (let ((shell (current-buffer))
            error-buffer notification-buffer request-buffer)
        (map-put! client :context-buffer shell)
        (acp-subscribe-to-errors
         :client client :on-error (lambda (_) (setq error-buffer (current-buffer))))
        (acp-subscribe-to-notifications
         :client client :on-notification (lambda (_) (setq notification-buffer (current-buffer))))
        (acp-subscribe-to-requests
         :client client :on-request (lambda (_) (setq request-buffer (current-buffer))))
        (with-temp-buffer
          (agent-shell-anthropic-cli-tests--feed
           client
           '((type . "system") (subtype . "api_retry") (attempt . 1))
           '((type . "system") (subtype . "status") (permissionMode . "plan"))
           '((type . "control_request") (request_id . "perm-1")
             (request . ((subtype . "can_use_tool") (tool_name . "Bash")
                         (tool_use_id . "t1") (input . ((command . "pwd"))))))))
        (should (eq error-buffer shell))
        (should (eq notification-buffer shell))
        (should (eq request-buffer shell))))))

(ert-deftest agent-shell-anthropic-cli-tracks-background-work ()
  "Background tasks keep the shell waiting until Claude answers their end."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--feed
     client
     '((type . "system") (subtype . "task_started") (task_id . "a1") (is_backgrounded . t)
       (subagent_type . "general-purpose") (description . "Review"))
     '((type . "system") (subtype . "task_started") (task_id . "b1") (is_backgrounded . t)
       (task_type . "local_bash") (description . "Poll migration check")))
    (should (equal (agent-shell-anthropic-cli-background-work client)
                   '("Poll migration check" "Review")))
    (agent-shell-anthropic-cli-tests--feed
     client
     '((type . "system") (subtype . "task_notification") (task_id . "a1") (status . "completed"))
     '((type . "system") (subtype . "task_updated") (task_id . "b1") (patch . ((status . "killed")))))
    (should-not (agent-shell-anthropic-cli-background-work client))
    ;; Claude Code answers a finished task on its own until it is idle.
    (agent-shell-anthropic-cli-tests--feed
     client '((type . "system") (subtype . "session_state_changed") (state . "running")))
    (should (equal (agent-shell-anthropic-cli-background-work client)
                   '("Answering a finished background task")))
    (agent-shell-anthropic-cli-tests--feed
     client '((type . "system") (subtype . "session_state_changed") (state . "idle")))
    (should-not (agent-shell-anthropic-cli-background-work client))))

(ert-deftest agent-shell-anthropic-cli-foreground-tasks-are-turn-work ()
  "A foreground task is the turn's own work until it moves to the background,
and it does not outlive its turn."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((sent (agent-shell-anthropic-cli-tests--prompt client)))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "system") (subtype . "task_started") (task_id . "w1")
                (is_backgrounded . :json-false) (task_type . "local_bash") (description . "Wait")))
      (should-not (agent-shell-anthropic-cli-background-work client))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "result") (subtype . "success") (is_error . :json-false)))
      (should (car (cdr sent)))
      (should-not (agent-shell-anthropic-cli-background-work client)))
    ;; Moved to the background, it is background work.
    (agent-shell-anthropic-cli-tests--prompt client)
    (agent-shell-anthropic-cli-tests--feed
     client
     '((type . "system") (subtype . "task_started") (task_id . "w2")
       (is_backgrounded . :json-false) (description . "Build"))
     '((type . "system") (subtype . "task_updated") (task_id . "w2") (patch . ((is_backgrounded . t)))))
    (should (equal (agent-shell-anthropic-cli-background-work client) '("Build")))))

(ert-deftest agent-shell-anthropic-cli-background-task-level ()
  "Claude Code's full task set replaces the tracked one, without ambient tasks,
and task events no longer change it."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--feed
     client
     '((type . "system") (subtype . "task_started") (task_id . "old") (is_backgrounded . t)
       (description . "Stale"))
     '((type . "system") (subtype . "background_tasks_changed")
       (tasks . [((task_id . "t1") (task_type . "local_bash") (description . "Watch r32"))
                 ((task_id . "t2") (task_type . "monitor") (description . "Watcher") (ambient . t))])))
    (should (equal (agent-shell-anthropic-cli-background-work client) '("Watch r32")))
    (agent-shell-anthropic-cli-tests--feed
     client '((type . "system") (subtype . "task_started") (task_id . "t3") (is_backgrounded . t)
              (description . "Not yet in the level")))
    (should (equal (agent-shell-anthropic-cli-background-work client) '("Watch r32")))
    (agent-shell-anthropic-cli-tests--feed
     client '((type . "system") (subtype . "background_tasks_changed") (tasks . [])))
    (should-not (agent-shell-anthropic-cli-background-work client))))

(ert-deftest agent-shell-anthropic-cli-accepts-clients-without-new-slots ()
  "A client made before a reload of this file gains newer slots on use."
  (let ((client (list (cons :backend 'anthropic-cli) (cons :context-buffer nil)
                      (cons :partial-output "")))
        seen)
    (cl-letf (((symbol-function 'agent-shell-anthropic-cli--handle-message)
               (lambda (_client message) (push message seen))))
      (agent-shell-anthropic-cli--filter client "{\"type\":")
      (agent-shell-anthropic-cli--filter client "\"x\"}\n"))
    (should (equal (map-elt (car seen) 'type) "x"))
    (agent-shell-anthropic-cli--handle-system
     client '((subtype . "task_started") (task_id . "a1") (is_backgrounded . t) (subagent_type . "g")))
    (should (equal (agent-shell-anthropic-cli-background-work client) '("g")))))

(ert-deftest agent-shell-anthropic-cli-streams-and-settles-turn ()
  "Streamed text keeps its message ID, and the naming result settles the turn."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let* ((updates (agent-shell-anthropic-cli-tests--updates client))
           (sent (agent-shell-anthropic-cli-tests--prompt client))
           (uuid (map-elt (car sent) 'uuid)))
      (should (equal (map-nested-elt (car sent) '(message content)) '(((type . "text") (text . "Hello")))))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "stream_event") (event . ((type . "message_start") (message . ((id . "msg_1"))))))
       '((type . "stream_event") (event . ((type . "content_block_delta")
                                           (delta . ((type . "thinking_delta") (thinking . "Hmm"))))))
       '((type . "stream_event") (event . ((type . "content_block_delta")
                                           (delta . ((type . "text_delta") (text . "Hel"))))))
       '((type . "stream_event") (event . ((type . "content_block_delta")
                                           (delta . ((type . "text_delta") (text . "lo")))))))
      (should-not (car (cdr sent)))
      (agent-shell-anthropic-cli-tests--feed
       client `((type . "result") (subtype . "success") (is_error . :json-false)
                (user_message_uuid . ,uuid)
                (usage . ((input_tokens . 10) (output_tokens . 5)))))
      (should (equal (mapcar (lambda (update) (map-elt update 'sessionUpdate)) (car updates))
                     '("agent_thought_chunk" "agent_message_chunk" "agent_message_chunk")))
      (should (equal (mapcar (lambda (update) (map-elt update 'messageId)) (cdr (car updates)))
                     '("msg_1" "msg_1")))
      (should (eq (car (car (cdr sent))) :success))
      (should (equal (map-elt (cdr (car (cdr sent))) 'stopReason) "end_turn"))
      (should (equal (map-nested-elt (cdr (car (cdr sent))) '(usage totalTokens)) 15)))))

(ert-deftest agent-shell-anthropic-cli-renders-tool-calls ()
  "Tool uses become tool calls with edit diffs, and their results update them."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (agent-shell-anthropic-cli-tests--prompt client)
    (agent-shell-anthropic-cli-tests--feed
     client
     '((type . "stream_event") (event . ((type . "message_start") (message . ((id . "m1"))))))
     '((type . "stream_event")
       (event . ((type . "content_block_delta") (delta . ((type . "text_delta") (text . "Already streamed")))))))
    (let ((updates (agent-shell-anthropic-cli-tests--updates client)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "assistant")
         (message . ((id . "m1") (content . [((type . "text") (text . "Already streamed"))
                                 ((type . "tool_use") (id . "t1") (name . "Bash")
                                  (input . ((command . "ls") (description . "List files"))))
                                 ((type . "tool_use") (id . "t2") (name . "Edit")
                                  (input . ((file_path . "/tmp/a") (old_string . "x") (new_string . "y"))))]))))
       '((type . "user")
         (message . ((content . [((type . "tool_result") (tool_use_id . "t1") (content . "a\nb"))
                                 ((type . "tool_result") (tool_use_id . "t2") (is_error . t)
                                  (content . [((type . "text") (text . "denied"))]))])))))
      (let ((calls (car updates)))
        (should (= (length calls) 4))
        (should (equal (map-elt (nth 0 calls) 'title) "Bash List files"))
        (should (equal (map-elt (nth 0 calls) 'kind) "execute"))
        (should (equal (map-nested-elt (nth 0 calls) '(rawInput command)) "ls"))
        (should (equal (map-elt (car (map-elt (nth 1 calls) 'content)) 'type) "diff"))
        (should (equal (map-elt (nth 2 calls) 'status) "completed"))
        (should (equal (map-nested-elt (car (map-elt (nth 2 calls) 'content)) '(content text)) "a\nb"))
        (should (equal (map-elt (nth 3 calls) 'status) "failed"))))))

(ert-deftest agent-shell-anthropic-cli-permission-round-trip ()
  "Tool permission requests reach the shell and its decisions return to Claude Code."
  (dolist (case '(("allow_always" nil "allow" t)
                  ("deny" nil "deny" nil)
                  (nil t "deny" nil)))
    (agent-shell-anthropic-cli-tests--with-client
      (agent-shell-anthropic-cli-tests--open client)
      (let (request)
        (agent-shell-anthropic-cli-subscribe-to-requests
         :client client :on-request (lambda (value) (setq request value)))
        (agent-shell-anthropic-cli-tests--feed
         client
         '((type . "control_request") (request_id . "perm-1")
           (request . ((subtype . "can_use_tool") (tool_name . "Bash") (tool_use_id . "t1")
                       (input . ((command . "rm x") (args . ["-f"]) (sandbox . :json-false)))
                       (permission_suggestions . [((type . "addRules") (destination . "session"))])))))
        (should (equal (map-elt request 'method) "session/request_permission"))
        (should (equal (map-nested-elt request '(params toolCall toolCallId)) "t1"))
        (should (member "allow_always" (mapcar (lambda (option) (map-elt option 'optionId))
                                                (map-nested-elt request '(params options)))))
        (agent-shell-anthropic-cli-send-response
         :client client
         :response `((:request-id . "perm-1")
                     (:result . ((outcome . ((outcome . ,(if (nth 1 case) "cancelled" "selected"))
                                             (optionId . ,(car case))))))))
        (let ((reply (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                     '(response))))
          (should (equal (map-elt reply 'request_id) "perm-1"))
          (should (equal (map-nested-elt reply '(response behavior)) (nth 2 case)))
          (should (eq (and (map-nested-elt reply '(response updatedPermissions)) t) (nth 3 case)))
          (when (equal (nth 2 case) "allow")
            (should (equal (map-nested-elt reply '(response updatedInput command)) "rm x"))
            (should (equal (map-nested-elt reply '(response updatedInput args)) '("-f"))))
          (when (nth 1 case)
            (should (eq (map-nested-elt reply '(response interrupt)) t))))))))

(ert-deftest agent-shell-anthropic-cli-permission-withholds-broad-rules ()
  "No lasting rule is offered or sent when Claude Code or an ask rule forbids it."
  (dolist (guard '((suppress_always_allow_rule . t)
                   (matched_ask_rule . ((source . "userSettings") (tool_name . "Bash")))))
    (agent-shell-anthropic-cli-tests--with-client
      (agent-shell-anthropic-cli-tests--open client)
      (let (request)
        (agent-shell-anthropic-cli-subscribe-to-requests
         :client client :on-request (lambda (value) (setq request value)))
        (agent-shell-anthropic-cli-tests--feed
         client
         `((type . "control_request") (request_id . "perm-1")
           (request . ((subtype . "can_use_tool") (tool_name . "Bash") (tool_use_id . "t1")
                       (input . ((command . "rm -rf build")))
                       (permission_suggestions . [((type . "addRules") (destination . "localSettings"))])
                       ,guard))))
        (should-not (member "allow_always" (mapcar (lambda (option) (map-elt option 'optionId))
                                                    (map-nested-elt request '(params options)))))
        (agent-shell-anthropic-cli-send-response
         :client client
         :response '((:request-id . "perm-1")
                     (:result . ((outcome . ((outcome . "selected") (optionId . "allow_always")))))))
        (should-not (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                    '(response response updatedPermissions)))))))

(ert-deftest agent-shell-anthropic-cli-turn-ends-without-result ()
  "An idle no result owes fails the prompt; an idle owed to a result does not."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((first (agent-shell-anthropic-cli-tests--prompt client)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "session_state_changed") (state . "running"))
       `((type . "result") (subtype . "success") (is_error . :json-false)
         (user_message_uuids . [,(map-elt (car first) 'uuid)])))
      (should (eq (car (cadr first)) :success)))
    (let ((second (agent-shell-anthropic-cli-tests--prompt client)))
      ;; The first result's trailing idle arrives after the next prompt.
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "system") (subtype . "session_state_changed") (state . "idle")))
      (should-not (car (cdr second)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "session_state_changed") (state . "running"))
       '((type . "system") (subtype . "session_state_changed") (state . "idle")))
      (should (eq (car (cadr second)) :failure)))))

(ert-deftest agent-shell-anthropic-cli-unnamed-error-waits-for-steer ()
  "An unnamed error result while a steer awaits its echo does not end the turn."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((sent (agent-shell-anthropic-cli-tests--prompt client)))
      (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
                 (lambda (text) `(((type . "text") (text . ,text)))))
                ((symbol-function 'agent-shell--active-input-accepted) #'ignore))
        (agent-shell-anthropic-cli-handle-busy-prompt
         `((:state . ((:client . ,client))) (:prompt . "Steer") (:fallback . ignore))))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "result") (subtype . "error_during_execution") (is_error . t)))
      (should-not (car (cdr sent))))))

(ert-deftest agent-shell-anthropic-cli-steer-registered-before-write ()
  "Output handled while a steer is written cannot end the turn the steer joins."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let* ((sent (agent-shell-anthropic-cli-tests--prompt client))
           (first-uuid (map-elt (car sent) 'uuid))
           (write (symbol-function 'process-send-string)))
      (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
                 (lambda (text) `(((type . "text") (text . ,text)))))
                ((symbol-function 'process-send-string)
                 (lambda (process string)
                   ;; The old cycle's result arrives during the write.
                   (agent-shell-anthropic-cli-tests--feed
                    client `((type . "result") (subtype . "success") (is_error . :json-false)
                             (user_message_uuids . [,first-uuid])))
                   (funcall write process string))))
        (should (agent-shell-anthropic-cli-handle-busy-prompt
                 `((:state . ((:client . ,client))) (:prompt . "Steer") (:fallback . ignore))))
        (should-not (car (cdr sent)))))))

(ert-deftest agent-shell-anthropic-cli-renders-unstreamed-replies ()
  "A reply that never streamed is shown from its message, or else its result."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (sent (agent-shell-anthropic-cli-tests--prompt client)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "assistant") (message . ((id . "m1") (content . [((type . "text") (text . "Cached"))]))))
       `((type . "result") (subtype . "success") (is_error . :json-false) (result . "Cached")
         (user_message_uuids . [,(map-elt (car sent) 'uuid)])))
      (should (equal (mapcar (lambda (update) (map-nested-elt update '(content text))) (car updates))
                     '("Cached"))))
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (sent (agent-shell-anthropic-cli-tests--prompt client)))
      (agent-shell-anthropic-cli-tests--feed
       client `((type . "result") (subtype . "success") (is_error . :json-false) (result . "Only result")
                (user_message_uuids . [,(map-elt (car sent) 'uuid)])))
      (should (member "Only result" (mapcar (lambda (update) (map-nested-elt update '(content text)))
                                            (car updates)))))))

(ert-deftest agent-shell-anthropic-cli-renders-every-unstreamed-block ()
  "Claude Code sends each block as its own message sharing the reply's ID."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (first '((type . "assistant") (message . ((id . "m1") (content . [((type . "text") (text . "One"))])))))
          (second '((type . "assistant") (message . ((id . "m1") (content . [((type . "text") (text . "Two"))]))))))
      (agent-shell-anthropic-cli-tests--prompt client)
      (agent-shell-anthropic-cli-tests--feed client first second second)
      (should (equal (mapcar (lambda (update) (map-nested-elt update '(content text))) (car updates))
                     '("One" "Two"))))))

(ert-deftest agent-shell-anthropic-cli-maps-result-ends ()
  "Results end turns as the Claude ACP adapter's resultEnd does."
  (dolist (case '((((subtype . "success") (stop_reason . "refusal")) stop "refusal")
                  (((subtype . "error_max_turns") (is_error . t) (errors . ("cap"))) error "cap")
                  (((subtype . "error_max_budget_usd")) stop "max_turn_requests")
                  (((subtype . "success") (stop_reason . "max_tokens")) stop "max_tokens")
                  (((subtype . "success") (terminal_reason . "aborted_streaming")) stop "cancelled")
                  (((subtype . "success") (terminal_reason . "aborted_tools")) stop "cancelled")
                  (((subtype . "success") (is_error . t) (result . "boom")) error "boom")))
    (should (equal (agent-shell-anthropic-cli--result-end (car case)) (cdr case)))))

(ert-deftest agent-shell-anthropic-cli-renders-unstreamed-thinking-once ()
  "Thinking blocks are visible without partial events and never duplicated."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (message '((type . "assistant")
                     (message . ((id . "cached")
                                 (content . [((type . "thinking") (thinking . "Consider this"))
                                             ((type . "text") (text . "Answer"))]))))))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "stream_event") (event . ((type . "message_start") (message . ((id . "cached"))))))
       '((type . "stream_event")
         (event . ((type . "content_block_delta") (delta . ((type . "text_delta") (text . ""))))))
       '((type . "stream_event")
         (event . ((type . "content_block_delta") (delta . ((type . "thinking_delta") (thinking . "")))))))
      (agent-shell-anthropic-cli-tests--feed client message message)
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "stream_event") (event . ((type . "message_start") (message . ((id . "live"))))))
       '((type . "stream_event")
         (event . ((type . "content_block_delta")
                   (delta . ((type . "thinking_delta") (thinking . "Streamed thought"))))))
       '((type . "assistant")
         (message . ((id . "live")
                     (content . [((type . "thinking") (thinking . "Streamed thought"))])))))
      (should (equal (mapcar (lambda (update) (map-nested-elt update '(content text)))
                            (car updates))
                     '("Consider this" "Answer" "Streamed thought")))
      (should (equal (mapcar (lambda (update) (map-elt update 'sessionUpdate)) (car updates))
                     '("agent_thought_chunk" "agent_message_chunk" "agent_thought_chunk"))))))

(ert-deftest agent-shell-anthropic-cli-ignores-unrelated-session-output ()
  "Stale and subagent frames cannot alter or complete the current turn."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (map-put! client :current-mode-id "plan")
    (map-put! client :context-used 42)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (prompt (agent-shell-anthropic-cli-tests--prompt client)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "status") (session_id . "stale") (permissionMode . "manual"))
       '((type . "system") (subtype . "status") (parent_tool_use_id . "child") (permissionMode . "manual"))
       '((type . "assistant") (session_id . "stale")
         (message . ((content . [((type . "text") (text . "Old answer"))])
                     (usage . ((input_tokens . 999))))))
       '((type . "result") (session_id . "stale") (subtype . "success") (total_cost_usd . 99))
       '((type . "result") (parent_tool_use_id . "child") (subtype . "success")))
      (should-not (cadr prompt))
      (should-not (car updates))
      (should (= (map-elt client :context-used) 42))
      (should (equal (map-elt client :current-mode-id) "plan"))
      (agent-shell-anthropic-cli-tests--feed client '((type . "result") (subtype . "success")))
      (should (eq (car (cadr prompt)) :success)))))

(ert-deftest agent-shell-anthropic-cli-permission-mode-acknowledgement ()
  "The accepted permission mode is authoritative, including manual's alias."
  (agent-shell-anthropic-cli-tests--with-client
    (let ((session (agent-shell-anthropic-cli-tests--open
                    client '((current_permission_mode . "manual")))))
      (should (equal (map-nested-elt session '(modes currentModeId)) "default"))
      (should (seq-find (lambda (mode) (equal (map-elt mode 'id) "auto"))
                        (map-nested-elt session '(modes availableModes)))))
    (let (success failure)
      (agent-shell-anthropic-cli-send-request
       :client client
       :request '((:method . "session/set_mode") (:params . ((modeId . "auto"))))
       :on-success (lambda (_) (setq success t))
       :on-failure (lambda (error _raw) (setq failure error)))
      (agent-shell-anthropic-cli-tests--reply client '((mode . "manual")))
      (should-not success)
      (should (string-match-p "kept permission mode default" (map-elt failure 'message)))
      (should (equal (map-elt client :current-mode-id) "default")))
    (let (success)
      (agent-shell-anthropic-cli-send-request
       :client client
       :request '((:method . "session/set_mode") (:params . ((modeId . "default"))))
       :on-success (lambda (_) (setq success t)))
      (agent-shell-anthropic-cli-tests--reply client '((mode . "manual")))
      (should success))))

(ert-deftest agent-shell-anthropic-cli-steering-waits-for-its-result ()
  "A steer is acknowledged on replay and the turn settles only on its own result."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let* ((sent (agent-shell-anthropic-cli-tests--prompt client))
           (accepted nil)
           (fallback nil))
      (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
                 (lambda (text) `(((type . "text") (text . ,text)))))
                ((symbol-function 'agent-shell--active-input-accepted) #'ignore))
        (should (agent-shell-anthropic-cli-handle-busy-prompt
                 `((:state . ((:client . ,client))) (:prompt . "Also test")
                   (:on-success . ,(lambda () (setq accepted t)))
                   (:fallback . ,(lambda () (setq fallback t))))))
      (let ((steer (agent-shell-anthropic-cli-tests--last-written "user")))
        (should (equal (map-elt steer 'priority) "now"))
        ;; The interrupted cycle's result names only the original message.
        (agent-shell-anthropic-cli-tests--feed
         client `((type . "result") (subtype . "error_during_execution") (is_error . t)
                  (user_message_uuid . ,(map-elt (car sent) 'uuid))))
        (should-not (car (cdr sent)))
        (agent-shell-anthropic-cli-tests--feed
         client `((type . "user") (isReplay . t) (uuid . ,(map-elt steer 'uuid))
                  (message . ((content . "Also test")))))
        (should accepted)
        (agent-shell-anthropic-cli-tests--feed
         client `((type . "result") (subtype . "success") (is_error . :json-false)
                  (user_message_uuids . [,(map-elt steer 'uuid)])))
        (should (eq (car (car (cdr sent))) :success))
        (should-not fallback))))))

(ert-deftest agent-shell-anthropic-cli-steering-waits-behind-open-permission ()
  "A steer while a permission is open is queued rather than interrupting it."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (agent-shell-anthropic-cli-tests--prompt client)
    (agent-shell-anthropic-cli-tests--feed
     client '((type . "control_request") (request_id . "perm-1")
              (request . ((subtype . "can_use_tool") (tool_name . "Bash") (input . ((command . "ls")))))))
    (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
               (lambda (text) `(((type . "text") (text . ,text))))))
      (agent-shell-anthropic-cli-handle-busy-prompt
       `((:state . ((:client . ,client))) (:prompt . "Wait") (:fallback . ignore))))
    (should (equal (map-elt (agent-shell-anthropic-cli-tests--last-written "user") 'priority) "later"))))

(ert-deftest agent-shell-anthropic-cli-cancel-drops-late-output ()
  "Cancelling resolves the prompt, interrupts Claude Code and hides the cycle's tail."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let* ((updates (agent-shell-anthropic-cli-tests--updates client))
           (sent (agent-shell-anthropic-cli-tests--prompt client))
           (text-delta '((type . "stream_event")
                         (event . ((type . "content_block_delta")
                                   (delta . ((type . "text_delta") (text . "late"))))))))
      (agent-shell-anthropic-cli-send-notification
       :client client :notification '((:method . "session/cancel")))
      (should (equal (map-elt (cdr (car (cdr sent))) 'stopReason) "cancelled"))
      (should (equal (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_request")
                                     '(request subtype))
                     "interrupt"))
      (agent-shell-anthropic-cli-tests--feed client text-delta)
      (should-not (car updates))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "result") (subtype . "error_during_execution") (is_error . t)))
      (agent-shell-anthropic-cli-tests--feed client text-delta)
      (should (= (length (car updates)) 1)))))

(defun agent-shell-anthropic-cli-tests--ask (client questions)
  "Feed CLIENT an AskUserQuestion permission request for QUESTIONS."
  (agent-shell-anthropic-cli-tests--feed
   client
   `((type . "control_request") (request_id . "q-1")
     (request . ((subtype . "can_use_tool") (tool_name . "AskUserQuestion") (tool_use_id . "t-q")
                 (input . ((questions . ,questions) (metadata . ((source . "x"))))))))))

(defconst agent-shell-anthropic-cli-tests--questions
  [((question . "Which language?") (header . "Lang") (multiSelect . :json-false)
    (options . [((label . "Rust") (description . "Fast")) ((label . "Go"))]))
   ((question . "Which features?") (header . "Features") (multiSelect . t)
    (options . [((label . "A")) ((label . "B, C"))]))]
  "Two questions: a single choice and a multiple choice.")

(defmacro agent-shell-anthropic-cli-tests--with-question-ui (answers &rest body)
  "Run BODY with timers immediate and the minibuffer answering from ANSWERS.
ANSWERS is a list consumed in order; the symbol `quit' signals a quit."
  (declare (indent 1) (debug t))
  `(let ((queue ,answers))
     (cl-letf (((symbol-function 'run-at-time)
                (lambda (_time _repeat function &rest args) (apply function args)))
               ((symbol-function 'display-buffer) #'ignore)
               ((symbol-function 'completing-read)
                (lambda (&rest _)
                  (let ((answer (pop queue)))
                    (if (eq answer 'quit) (signal 'quit nil) answer))))
               ((symbol-function 'completing-read-multiple) (lambda (&rest _) (pop queue)))
               ((symbol-function 'read-string) (lambda (&rest _) (pop queue))))
       ,@body)))

(ert-deftest agent-shell-anthropic-cli-questions-pop-up-and-answer ()
  "Questions pop up a buffer and a prompt; answers keep the rest of the input."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let (shown prompt)
      (let ((agent-shell-anthropic-cli-question-hook
             (list (lambda (context)
                     (setq shown (with-current-buffer (map-elt context :buffer) (buffer-string)))))))
        (agent-shell-anthropic-cli-tests--with-question-ui
            (list "Zig" '("A" "B, C"))
          (with-temp-buffer
            (rename-buffer "Claude Agent @ service / tests" t)
            (map-put! client :context-buffer (current-buffer))
            (with-temp-buffer
              (cl-letf* ((read (symbol-function 'completing-read))
                         ((symbol-function 'completing-read)
                          (lambda (label &rest args)
                            (setq prompt label)
                            (apply read label args))))
                (agent-shell-anthropic-cli-tests--ask client agent-shell-anthropic-cli-tests--questions)))
            (should (string-prefix-p (concat (buffer-name) "\n\nLang") shown))
            (should (string-prefix-p (format "[%s] Lang: " (buffer-name)) prompt)))))
      (should (string-match-p "Rust: Fast" shown))
      (should (string-match-p "(Select one or more)" shown))
      (let ((reply (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                   '(response response))))
        (should (equal (map-elt reply 'behavior) "allow"))
        (should (equal (map-nested-elt reply '(updatedInput answers Which\ language\?)) "Zig"))
        (should (equal (map-nested-elt reply '(updatedInput answers Which\ features\?)) "A, \"B, C\""))
        (should (equal (map-nested-elt reply '(updatedInput metadata source)) "x"))
        (should (= (length (map-nested-elt reply '(updatedInput questions))) 2)))
      (should (= (hash-table-count (map-elt client :async-questions)) 0)))))

(ert-deftest agent-shell-anthropic-cli-questions-take-typed-answers ()
  "A single-choice answer can be an option with the user's own words added."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let (require-match)
      (agent-shell-anthropic-cli-tests--with-question-ui
          (list "Rust, but only stable features" '("A"))
        (cl-letf* ((read (symbol-function 'completing-read))
                   ((symbol-function 'completing-read)
                    (lambda (prompt collection predicate match &rest rest)
                      (setq require-match match)
                      (apply read prompt collection predicate match rest))))
          (agent-shell-anthropic-cli-tests--ask client agent-shell-anthropic-cli-tests--questions)))
      (should-not require-match)
      (should (equal (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                     '(response response updatedInput answers Which\ language\?))
                     "Rust, but only stable features")))))

(ert-deftest agent-shell-anthropic-cli-questions-survive-quit ()
  "Quitting the prompt keeps the questions open; dismissing sends no answers."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (agent-shell-anthropic-cli-tests--with-question-ui (list 'quit)
      (agent-shell-anthropic-cli-tests--ask client agent-shell-anthropic-cli-tests--questions))
    (should-not (agent-shell-anthropic-cli-tests--last-written "control_response"))
    (let ((context (gethash "q-1" (map-elt client :async-questions))))
      (should (eq (map-elt context :status) 'pending))
      (should (buffer-live-p (map-elt context :buffer)))
      ;; An open question holds steers back so they do not cancel it.
      (should (agent-shell-anthropic-cli--awaiting-user-p client))
      (with-current-buffer (map-elt context :buffer)
        (agent-shell-anthropic-cli-question-dismiss))
      (should-not (buffer-live-p (map-elt context :buffer)))
      (let ((reply (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                   '(response response))))
        (should (equal (map-elt reply 'behavior) "allow"))
        (should-not (map-nested-elt reply '(updatedInput answers)))))))

(ert-deftest agent-shell-anthropic-cli-questions-close-when-withdrawn ()
  "A cancelled request closes its questions; killing the buffer dismisses them."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (agent-shell-anthropic-cli-tests--with-question-ui (list 'quit)
      (agent-shell-anthropic-cli-tests--ask client agent-shell-anthropic-cli-tests--questions))
    (let ((buffer (map-elt (gethash "q-1" (map-elt client :async-questions)) :buffer)))
      (agent-shell-anthropic-cli-tests--feed client '((type . "control_cancel_request") (request_id . "q-1")))
      (should-not (buffer-live-p buffer))
      (should-not (agent-shell-anthropic-cli-tests--last-written "control_response")))
    (agent-shell-anthropic-cli-tests--with-question-ui (list 'quit)
      (agent-shell-anthropic-cli-tests--ask client agent-shell-anthropic-cli-tests--questions))
    (kill-buffer (map-elt (gethash "q-1" (map-elt client :async-questions)) :buffer))
    (should (equal (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                   '(response response behavior))
                   "allow"))))

(ert-deftest agent-shell-anthropic-cli-plan-approval-switches-mode ()
  "Leaving plan mode offers the plan choices and applies the chosen mode."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          request)
      (agent-shell-anthropic-cli-subscribe-to-requests
       :client client :on-request (lambda (value) (setq request value)))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "control_request") (request_id . "p-1")
                (request . ((subtype . "can_use_tool") (tool_name . "ExitPlanMode")
                            (input . ((plan . "1. Do it")))))))
      (should (equal (mapcar (lambda (option) (map-elt option 'optionId))
                             (map-nested-elt request '(params options)))
                     '("plan_accept_edits" "plan_default" "deny")))
      (should (equal (map-nested-elt (car (map-nested-elt request '(params toolCall content)))
                                     '(content text))
                     "1. Do it"))
      (agent-shell-anthropic-cli-send-response
       :client client
       :response '((:request-id . "p-1")
                   (:result . ((outcome . ((outcome . "selected") (optionId . "plan_accept_edits")))))))
      (let ((reply (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                   '(response response))))
        (should (equal (map-elt reply 'behavior) "allow"))
        (should (equal (map-elt (car (map-elt reply 'updatedPermissions)) 'mode) "acceptEdits")))
      (should (equal (car updates) '(((sessionUpdate . "current_mode_update")
                                      (currentModeId . "acceptEdits"))))))))

(ert-deftest agent-shell-anthropic-cli-reports-mode-plan-and-usage ()
  "Mode changes, TodoWrite plans and context use reach the shell."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (sent (agent-shell-anthropic-cli-tests--prompt client)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "status") (status . :null) (permissionMode . "plan"))
       '((type . "assistant")
         (message . ((usage . ((input_tokens . 100) (cache_read_input_tokens . 900) (output_tokens . 20)))
                     (content . [((type . "tool_use") (id . "td") (name . "TodoWrite")
                                  (input . ((todos . [((content . "Write tests") (status . "in_progress"))]))))]))))
       '((type . "user") (message . ((content . [((type . "tool_result") (tool_use_id . "td")
                                                  (content . "ok"))]))))
       `((type . "result") (subtype . "success") (is_error . :json-false)
         (user_message_uuid . ,(map-elt (car sent) 'uuid))
         (modelUsage . ((claude-opus . ((contextWindow . 200000)))))))
      (should (equal (mapcar (lambda (update) (map-elt update 'sessionUpdate)) (car updates))
                     '("current_mode_update" "plan" "usage_update")))
      (should (equal (map-elt (car (map-elt (nth 1 (car updates)) 'entries)) 'content) "Write tests"))
      (should (equal (map-elt (nth 2 (car updates)) 'used) 1020))
      (should (equal (map-elt (nth 2 (car updates)) 'size) 200000)))))

(ert-deftest agent-shell-anthropic-cli-effort-config-option ()
  "Effort levels are offered as a config option and applied as flag settings."
  (agent-shell-anthropic-cli-tests--with-client
    (let* ((session (agent-shell-anthropic-cli-tests--open client))
           (option (aref (map-elt session 'configOptions) 0))
           response)
      (should (equal (map-elt option 'category) "thought_level"))
      (should (equal (mapcar (lambda (entry) (map-elt entry 'value)) (map-elt option 'options))
                     '("default" "low" "high")))
      (agent-shell-anthropic-cli-send-request
       :client client
       :request '((:method . "session/set_config_option") (:params . ((configId . "effort") (value . "high"))))
       :on-success (lambda (value) (setq response value)))
      (should (equal (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_request")
                                     '(request settings effortLevel))
                     "high"))
      (agent-shell-anthropic-cli-tests--reply client)
      (should (equal (map-elt (aref (map-elt response 'configOptions) 0) 'currentValue) "high")))))

(ert-deftest agent-shell-anthropic-cli-effort-follows-resolved-model ()
  "Advertise only the selected model's effort levels after init and switches."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open
     client '((models . [((value . "default") (supportedEffortLevels . ["low"]))
                          ((value . "opus") (resolvedModel . "claude-opus")
                           (supportedEffortLevels . ["high" "max"]))
                          ((value . "small"))])))
    (let ((updates (agent-shell-anthropic-cli-tests--updates client)))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "system") (subtype . "init") (model . "claude-opus")))
      (let ((update (caar updates)))
        (should (equal (map-elt update 'sessionUpdate) "config_option_update"))
        (should (equal (mapcar (lambda (entry) (map-elt entry 'value))
                               (map-elt (aref (map-elt update 'configOptions) 0) 'options))
                       '("default" "high" "max"))))
      (agent-shell-anthropic-cli-send-request
       :client client :request '((:method . "session/set_model") (:params (modelId . "small")))
       :on-success #'ignore)
      (agent-shell-anthropic-cli-tests--reply client)
      (should (equal (map-elt (cadar updates) 'configOptions) [])))))

(ert-deftest agent-shell-anthropic-cli-notices-respect-session-identity ()
  "Only the shell's own title changes it.  Persistence warnings leave the turn open."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((id (map-elt client :session-id))
          (sent (agent-shell-anthropic-cli-tests--prompt client))
          titles errors)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (err) (push (map-elt err 'message) errors)))
      (cl-letf (((symbol-function 'agent-shell-anthropic-cli--apply-session-name)
                 (lambda (_client session name) (push (list session name) titles))))
        (agent-shell-anthropic-cli-tests--feed
         client
         '((type . "system") (subtype . "init") (session_id . "child") (parent_tool_use_id . "sub"))
         '((type . "system") (subtype . "session_title_changed") (title . "Late") (session_id . "old"))
         `((type . "system") (subtype . "session_title_changed") (title . "Build") (session_id . ,id))
         '((type . "system") (subtype . "session_writes_lost") (error_code . "ENOSPC"))
         '((type . "system") (subtype . "mirror_error") (error . "private details"))))
      (should (equal titles (list (list id "Build"))))
      (should (= (length errors) 2))
      (should (seq-every-p (lambda (message) (and (string-search "save" message)
                                                 (not (string-search "private" message)))) errors))
      (should-not (cadr sent)))))

(ert-deftest agent-shell-anthropic-cli-reset-keeps-session-and-pending-prompt ()
  "A conversation reset clears the old tasks and usage without losing /clear."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let* ((id (map-elt client :session-id))
           (sent (agent-shell-anthropic-cli-tests--prompt client "/clear"))
           (updates (agent-shell-anthropic-cli-tests--updates client)))
      (map-put! client :pending-name "Old title")
      (map-put! client :context-used 700)
      (puthash "task" "Old work" (map-elt client :background-tasks))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "conversation_reset") (new_conversation_id . "other")))
      (should (equal (map-elt client :session-id) id))
      (should-not (map-elt client :pending-name))
      (should-not (map-elt client :context-used))
      (should (zerop (hash-table-count (map-elt client :background-tasks))))
      (should (equal (car updates) '(((sessionUpdate . "plan") (entries . []))
                                     ((sessionUpdate . "usage_update") (used . 0)))))
      (should-not (cadr sent))
      (agent-shell-anthropic-cli-tests--feed
       client `((type . "result") (subtype . "success") (user_message_uuid . ,(map-elt (car sent) 'uuid))))
      (should (eq (car (cadr sent)) :success)))))

(ert-deftest agent-shell-anthropic-cli-launch-flags ()
  "MCP servers, directories and the system prompt become launch flags."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open
     client nil "session/new"
     '((cwd . "/tmp")
       (additionalDirectories . ["/tmp/docs" "/tmp/source with spaces"])
       (mcpServers . [((name . "docs") (command . "docs-mcp") (args . ["--x"])
                       (env . [((name . "TOKEN") (value . "t"))]))
                      ((type . "http") (name . "web") (url . "https://example.test/mcp")
                       (headers . []))])
       (systemPrompt . ((mode . "append") (content . [((type . "text") (text . "Be brief."))])))))
    (let* ((args agent-shell-anthropic-cli-tests--start-args)
           (mcp (json-parse-string (cadr (member "--mcp-config" args)) :object-type 'alist)))
      (should (map-contains-key (map-elt (car agent-shell-anthropic-cli-tests--written) 'request)
                               'systemPromptSnapshot))
      (should-not (map-nested-elt (car agent-shell-anthropic-cli-tests--written)
                                '(request systemPromptSnapshot)))
      (should (equal (cadr (member "--append-system-prompt" args)) "Be brief."))
      (should (equal (seq-take (member "--add-dir" args) 4)
                     '("--add-dir" "/tmp/docs" "--add-dir" "/tmp/source with spaces")))
      (should (equal (map-nested-elt mcp '(mcpServers docs command)) "docs-mcp"))
      (should (equal (map-nested-elt mcp '(mcpServers docs env TOKEN)) "t"))
      (should (equal (map-nested-elt mcp '(mcpServers web type)) "http"))))
  (agent-shell-anthropic-cli-tests--with-client
    (let ((session (agent-shell-anthropic-cli-tests--open
                    client nil "session/fork" '((sessionId . "old") (cwd . "/tmp")))))
      (should (equal (seq-take agent-shell-anthropic-cli-tests--start-args 5)
                     `("--resume" "old" "--fork-session" "--session-id" ,(map-elt session 'sessionId))))
      (should-not (equal (map-elt session 'sessionId) "old")))))

(ert-deftest agent-shell-anthropic-cli-advertises-session-capabilities ()
  "Session lifecycle support uses ACP's nested object markers."
  (agent-shell-anthropic-cli-tests--with-client
    (let (response)
      (agent-shell-anthropic-cli-send-request
       :client client :request '((:method . "initialize"))
       :on-success (lambda (result) (setq response result)))
      (agent-shell-anthropic-cli-tests--await response)
      (let* ((wire (json-serialize response))
             (parsed (json-parse-string wire :object-type 'alist))
             (capabilities (map-nested-elt parsed '(agentCapabilities sessionCapabilities))))
        (dolist (key '(list resume fork systemPrompt additionalDirectories))
          (should (map-contains-key capabilities key))
          (should (null (map-elt capabilities key))))
        (should-not (map-contains-key parsed 'sessionCapabilities))
        (should (eq (map-nested-elt parsed '(agentCapabilities mcpCapabilities http)) t))
        (should (eq (map-nested-elt parsed '(agentCapabilities mcpCapabilities sse)) t))))))

(ert-deftest agent-shell-anthropic-cli-rejects-unsupported-system-prompts ()
  "Unsupported prompt modes and blocks fail before launching Claude Code."
  (dolist (prompt '(((mode . "override") (content . [((type . "text") (text . "Replace"))]))
                    ((mode . "unknown") (content . [((type . "text") (text . "Unknown"))]))
                    ((mode . "append") (content . [((type . "image") (data . "AAAA"))]))))
    (agent-shell-anthropic-cli-tests--with-client
      (let (failure)
        (agent-shell-anthropic-cli-send-request
         :client client
         :request `((:method . "session/new") (:params . ((cwd . "/tmp") (systemPrompt . ,prompt))))
         :on-failure (lambda (error _raw) (setq failure error)))
        (should failure)
        (should (zerop agent-shell-anthropic-cli-tests--starts))))))

(ert-deftest agent-shell-anthropic-cli-running-session-does-not-ignore-launch-options ()
  "Loading a running session rejects launch options it cannot apply."
  (agent-shell-anthropic-cli-tests--with-client
    (let ((session (agent-shell-anthropic-cli-tests--open client)) failure)
      (agent-shell-anthropic-cli-send-request
       :client client
       :request `((:method . "session/load")
                  (:params . ((sessionId . ,(map-elt session 'sessionId)) (cwd . "/tmp")
                              (additionalDirectories . ["/tmp/new"]))))
       :on-failure (lambda (error _raw) (setq failure error)))
      (should (string-match-p "Cannot change" (map-elt failure 'message)))
      (should (= agent-shell-anthropic-cli-tests--starts 1)))))

(ert-deftest agent-shell-anthropic-cli-retries-without-rejected-option ()
  "Claude Code that rejects an optional flag at startup is started without it."
  (agent-shell-anthropic-cli-tests--with-client
    (let (session errors)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (error) (push error errors)))
      (should (member "--thinking-display" (agent-shell-anthropic-cli--command client nil)))
      (agent-shell-anthropic-cli-send-request
       :client client :request '((:method . "session/new") (:params . ((cwd . "/tmp"))))
       :on-success (lambda (value) (setq session value)))
      (with-temp-buffer
        (insert "error: unknown option '--thinking-display'\n")
        (map-put! client :stderr-buffer (current-buffer))
        (map-put! client :process nil)
        (agent-shell-anthropic-cli--sentinel client "exited abnormally with code 1\n"))
      (should (= agent-shell-anthropic-cli-tests--starts 2))
      (should-not (member "--thinking-display" (agent-shell-anthropic-cli--command client nil)))
      (should-not errors)
      (agent-shell-anthropic-cli-tests--reply client '((claude_code_version . "2.0.5")))
      (should session))))

(ert-deftest agent-shell-anthropic-cli-restarts-for-next-prompt ()
  "A prompt after Claude Code exited restarts it with the user's choices.
A model changed while it was stopped applies too, and a session with no
transcript yet is started under its own ID rather than resumed."
  (agent-shell-anthropic-cli-tests--with-client
    (let ((session-id (map-elt (agent-shell-anthropic-cli-tests--open client) 'sessionId))
          changed)
      (agent-shell-anthropic-cli-send-request
       :client client :request '((:method . "session/set_mode") (:params . ((modeId . "plan")))))
      (agent-shell-anthropic-cli-tests--reply client)
      (map-put! client :process nil)
      (agent-shell-anthropic-cli--sentinel client "killed\n")
      (agent-shell-anthropic-cli-send-request
       :client client :request '((:method . "session/set_model") (:params . ((modelId . "opus"))))
       :on-success (lambda (_) (setq changed t)))
      (should changed)
      (agent-shell-anthropic-cli-tests--prompt client "Again")
      (should (equal agent-shell-anthropic-cli-tests--start-args (list "--session-id" session-id)))
      (should-not (agent-shell-anthropic-cli-tests--last-written "user"))
      (agent-shell-anthropic-cli-tests--reply
       client '((claude_code_version . "2.1.332") (current_permission_mode . "default")))
      ;; The prompt waits until the restored settings are confirmed.
      (should-not (agent-shell-anthropic-cli-tests--last-written "user"))
      (dolist (request-id (hash-table-keys (map-elt client :pending-controls)))
        (agent-shell-anthropic-cli-tests--feed
         client `((type . "control_response")
                  (response . ((subtype . "success") (request_id . ,request-id) (response . ()))))))
      (let ((requests (mapcar (lambda (message) (map-elt message 'request))
                              (seq-filter (lambda (message) (equal (map-elt message 'type) "control_request"))
                                          agent-shell-anthropic-cli-tests--written))))
        (should (member '((subtype . "set_model") (model . "opus")) requests))
        (should (member '((subtype . "set_permission_mode") (mode . "plan")) (last requests 2))))
      (should (equal (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "user")
                                     '(message content))
                     '(((type . "text") (text . "Again"))))))))

(ert-deftest agent-shell-anthropic-cli-reports-exit ()
  "An exit is reported last, with whether Claude Code was working."
  (dolist (ending '(turn own-work idle shutdown replaced))
    (agent-shell-anthropic-cli-tests--with-client
      (let (calls)
        (with-temp-buffer
          (map-put! client :context-buffer (current-buffer))
          (agent-shell-anthropic-cli-tests--open client)
          (agent-shell-anthropic-cli-subscribe-to-errors
           :client client :on-error (lambda (_) (push 'error calls)))
          (cl-letf (((symbol-function 'agent-shell--agent-exited)
                     (lambda (&rest args) (push args calls))))
            (pcase ending
              ('turn (agent-shell-anthropic-cli-send-request
                      :client client
                      :request '((:method . "session/prompt")
                                 (:params . ((prompt . (((type . "text") (text . "Hi")))))))
                      :on-failure (lambda (&rest _) (push 'turn-failed calls))))
              ('own-work (map-put! client :session-state "running"))
              ('shutdown (map-put! client :shutting-down t)))
            (if (eq ending 'replaced)
                (agent-shell-anthropic-cli--sentinel client "killed\n" 'older)
              (map-put! client :process nil)
              (agent-shell-anthropic-cli--sentinel client "killed\n")))
          (pcase ending
            ((or 'shutdown 'replaced) (should-not calls))
            (_ (should (eq (plist-get (car calls) :client) client))
               (should (string-prefix-p "Claude Code exited: killed" (plist-get (car calls) :reason)))
               (should (eq (and (plist-get (car calls) :turn-running) t) (not (eq ending 'idle))))
               (should (equal (cdr calls) (if (eq ending 'turn) '(error turn-failed) '(error)))))))))))

(ert-deftest agent-shell-anthropic-cli-cancel-keeps-only-surviving-steers ()
  "Cancelling asks Claude Code to drop queued steers; only cancelled ones return.
A steer neither cancelled nor queued may already run, so it is not resent."
  (dolist (case '((cancelled t) (queued nil) (unknown nil)))
    (agent-shell-anthropic-cli-tests--with-client
      (agent-shell-anthropic-cli-tests--open client)
      (agent-shell-anthropic-cli-tests--prompt client)
      (let (fallback)
        (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
                   (lambda (text) `(((type . "text") (text . ,text))))))
          (agent-shell-anthropic-cli-handle-busy-prompt
           `((:state . ((:client . ,client))) (:prompt . "Steer")
             (:fallback . ,(lambda () (setq fallback t))))))
        (let ((steer (map-elt (agent-shell-anthropic-cli-tests--last-written "user") 'uuid)))
          (agent-shell-anthropic-cli-send-notification
           :client client :notification '((:method . "session/cancel")))
          (should (eq (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_request")
                                      '(request cancel_queued))
                      t))
          (should-not fallback)
          (agent-shell-anthropic-cli-tests--reply
           client (pcase (car case)
                    ('cancelled `((still_queued . []) (cancelled . [,steer])))
                    ('queued `((still_queued . [,steer])))
                    ('unknown '())))
          (should (eq fallback (cadr case))))))))

(ert-deftest agent-shell-anthropic-cli-cancel-interrupts-before-settling ()
  "The interrupt is written before the turn settles, so a prompt sent from
the settled callback is not cancelled with the queue."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let (written-at-settle)
      (agent-shell-anthropic-cli-send-request
       :client client
       :request '((:method . "session/prompt") (:params . ((prompt . (((type . "text") (text . "Hi")))))))
       :on-success (lambda (_)
                     (setq written-at-settle
                           (map-elt (agent-shell-anthropic-cli-tests--last-written) 'type))))
      (agent-shell-anthropic-cli-send-notification
       :client client :notification '((:method . "session/cancel")))
      (should (equal written-at-settle "control_request")))))

(ert-deftest agent-shell-anthropic-cli-cancel-result-during-interrupt-write ()
  "The cancelled prompt's result arriving while the interrupt is written
settles nothing, and the prompt its completion sends stays running."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((write (symbol-function 'process-send-string))
          old-reply next)
      (agent-shell-anthropic-cli-send-request
       :client client
       :request '((:method . "session/prompt")
                  (:params . ((prompt . (((type . "text") (text . "Old")))))))
       :on-success (lambda (response)
                     (setq old-reply (map-elt response 'stopReason))
                     ;; Like the shell, send the next queued prompt at once.
                     (setq next (agent-shell-anthropic-cli-tests--prompt client "Next"))))
      (let ((old-uuid (map-elt (agent-shell-anthropic-cli-tests--last-written "user") 'uuid)))
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (process string)
                     (funcall write process string)
                     (when (string-search "\"interrupt\"" string)
                       (agent-shell-anthropic-cli-tests--feed
                        client `((type . "result") (subtype . "success") (is_error . :json-false)
                                 (user_message_uuids . [,old-uuid])))))))
          (agent-shell-anthropic-cli-send-notification
           :client client :notification '((:method . "session/cancel")))))
      (should (equal old-reply "cancelled"))
      (should-not (car (cdr next)))
      (should (map-elt client :pending-prompt)))))

(ert-deftest agent-shell-anthropic-cli-cancel-drains-late-bare-result ()
  "A bare late result of a cancelled turn does not settle the next prompt."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (agent-shell-anthropic-cli-tests--prompt client "Old")
    (agent-shell-anthropic-cli-send-notification
     :client client :notification '((:method . "session/cancel")))
    (let ((next (agent-shell-anthropic-cli-tests--prompt client "Next")))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "result") (subtype . "error_during_execution") (is_error . t)))
      (should-not (car (cdr next)))
      (agent-shell-anthropic-cli-tests--feed
       client `((type . "result") (subtype . "success") (is_error . :json-false)
                (user_message_uuids . [,(map-elt (car next) 'uuid)])))
      (should (eq (car (cadr next)) :success)))))

(ert-deftest agent-shell-anthropic-cli-autonomous-results-answer-no-prompt ()
  "Claude's own cycles leave the user's turn running."
  (dolist (origin '("task-notification" "peer" "coordinator" "observer" "observer-activity"))
    (agent-shell-anthropic-cli-tests--with-client
      (agent-shell-anthropic-cli-tests--open client)
      (let ((sent (agent-shell-anthropic-cli-tests--prompt client)))
        (agent-shell-anthropic-cli-tests--feed
         client `((type . "result") (subtype . "success") (is_error . :json-false)
                  (origin . ((kind . ,origin)))))
        (should-not (car (cdr sent)))
        (agent-shell-anthropic-cli-tests--feed
         client '((type . "result") (subtype . "success") (is_error . :json-false)
                  (origin . ((kind . "human")))))
        (should (eq (car (car (cdr sent))) :success))))))

(ert-deftest agent-shell-anthropic-cli-other-origins-end-the-turn ()
  "An unnamed result of any other origin is the user's, as a continued turn's is.
Waiting on it would leave the prompt running forever, since the idle
that follows a result is expected."
  (dolist (origin '("human" "channel" "auto-continuation" "unclassified" "future-origin"))
    (agent-shell-anthropic-cli-tests--with-client
      (agent-shell-anthropic-cli-tests--open client)
      (let ((sent (agent-shell-anthropic-cli-tests--prompt client)))
        (agent-shell-anthropic-cli-tests--feed
         client
         `((type . "result") (subtype . "success") (is_error . :json-false)
           (origin . ((kind . ,origin))))
         '((type . "system") (subtype . "session_state_changed") (state . "idle")))
        (should (eq (car (cadr sent)) :success))))))

(ert-deftest agent-shell-anthropic-cli-renders-local-command-output-once ()
  "Slash command output is shown once whichever way Claude Code reports it."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client)))
      (agent-shell-anthropic-cli-tests--prompt client "/cost")
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "local_command_output") (content . "Total cost: $0.01"))
       '((type . "assistant") (message . ((model . "<synthetic>")
                                          (content . [((type . "text") (text . "Total cost: $0.01"))]))))
       '((type . "user") (isReplay . t) (uuid . "other")
         (message . ((content . "<local-command-stdout>Total cost: $0.01</local-command-stdout>")))))
      (should (equal (mapcar (lambda (update) (map-nested-elt update '(content text))) (car updates))
                     '("Total cost: $0.01"))))))

(ert-deftest agent-shell-anthropic-cli-setting-confirmation-stays-out-of-shell ()
  "A model change confirmed outside a prompt goes to the echo area, once,
rather than after the shell's input prompt."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (put 'agent-shell-anthropic-cli--render-local-output 'last nil)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format format args) messages))))
        (agent-shell-anthropic-cli-tests--feed
         client
         '((type . "system") (subtype . "local_command_output")
           (content . "Set model to opus (claude-opus-5-5)"))
         '((type . "assistant") (message . ((model . "<synthetic>")
                                            (content . [((type . "text")
                                                         (text . "Set model to opus (claude-opus-5-5)"))]))))))
      (should-not (car updates))
      (should (equal messages '("Set model to opus (claude-opus-5-5)"))))))

(ert-deftest agent-shell-anthropic-cli-filter-is-reentrant ()
  "Output arriving while a message is handled keeps its place in line."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((texts nil)
          (line (lambda (text)
                  (concat (json-serialize
                           `((type . "stream_event")
                             (event . ((type . "content_block_delta")
                                       (delta . ((type . "text_delta") (text . ,text)))))))
                          "\n"))))
      (agent-shell-anthropic-cli-subscribe-to-notifications
       :client client
       :on-notification (lambda (notification)
                          (let ((text (map-nested-elt notification '(params update content text))))
                            (push text texts)
                            (when (equal text "1")
                              (agent-shell-anthropic-cli--filter client (funcall line "3"))))))
      (agent-shell-anthropic-cli--filter client (concat (funcall line "1") (funcall line "2")))
      (should (equal (nreverse texts) '("1" "2" "3"))))))

(ert-deftest agent-shell-anthropic-cli-mcp-elicitation-form ()
  "An MCP form is read field by field and accepted; quitting declines it."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((request '((type . "control_request") (request_id . "e-1")
                     (request . ((subtype . "elicitation") (mcp_server_name . "docs") (message . "Need info")
                                 (requested_schema
                                  . ((type . "object")
                                     (properties . ((name . ((type . "string")))
                                                    (count . ((type . "integer")))
                                                    (note . ((type . "string")))))
                                     (required . ["name" "count"])))
                                 (property_order . ["name" "count" "note"]))))))
      (agent-shell-anthropic-cli-tests--with-question-ui (list "Ada" "3" "")
        (agent-shell-anthropic-cli-tests--feed client request))
      (let ((reply (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                   '(response response))))
        (should (equal (map-elt reply 'action) "accept"))
        (should (equal (map-elt reply 'content) '((name . "Ada") (count . 3))))))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_time _repeat function &rest args) (apply function args)))
              ((symbol-function 'read-string) (lambda (&rest _) (signal 'quit nil))))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "control_request") (request_id . "e-2")
                (request . ((subtype . "elicitation") (mcp_server_name . "docs")
                            (requested_schema . ((properties . ((name . ((type . "string")))))))))))
      (should (equal (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_response")
                                     '(response response action))
                     "decline"))
      (should (= (hash-table-count (map-elt client :pending-forms)) 0)))))

(ert-deftest agent-shell-anthropic-cli-withdrawn-form-is-not-answered ()
  "An MCP form Claude Code withdraws before it opens is neither shown nor answered."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let (timer-calls asked)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest args) (push (cons function args) timer-calls)))
                ((symbol-function 'read-string) (lambda (&rest _) (setq asked t) "x")))
        (agent-shell-anthropic-cli-tests--feed
         client
         '((type . "control_request") (request_id . "e-1")
           (request . ((subtype . "elicitation") (mcp_server_name . "docs")
                       (requested_schema . ((properties . ((name . ((type . "string"))))))))))
         '((type . "control_cancel_request") (request_id . "e-1")))
        (dolist (call timer-calls) (apply (car call) (cdr call))))
      (should-not asked)
      (should-not (agent-shell-anthropic-cli-tests--last-written "control_response")))))

(ert-deftest agent-shell-anthropic-cli-joins-chunked-output ()
  "A message split across output chunks is handled once it is complete."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (line (json-serialize '((type . "system") (subtype . "status") (permissionMode . "plan")))))
      (agent-shell-anthropic-cli--filter client (substring line 0 10))
      (agent-shell-anthropic-cli--filter client (substring line 10))
      (should-not (car updates))
      (agent-shell-anthropic-cli--filter client "\n")
      (should (= (length (car updates)) 1)))))

;;; Saved sessions

(defmacro agent-shell-anthropic-cli-tests--with-transcripts (&rest body)
  "Run BODY with `client' configured for a temporary Claude Code directory.
`project' is a temporary working directory and `dir' its transcript directory."
  (declare (indent 0) (debug t))
  `(let* ((config (make-temp-file "agent-shell-claude-config" t))
          (project (file-truename (make-temp-file "agent-shell-claude-project" t)))
          (dir (expand-file-name (agent-shell-anthropic-cli--sanitize-path (directory-file-name project))
                                 (expand-file-name "projects" config))))
     (unwind-protect
         (agent-shell-anthropic-cli-tests--with-client
           (map-put! client :environment-variables (list (concat "CLAUDE_CONFIG_DIR=" config)))
           (make-directory dir t)
           ,@body)
       (delete-directory config t)
       (delete-directory project t))))

(defun agent-shell-anthropic-cli-tests--write-transcript (file &rest entries)
  "Write transcript ENTRIES to FILE as JSON lines."
  (with-temp-file file
    (dolist (entry entries)
      (insert (json-serialize entry :null-object :null :false-object :json-false) "\n"))))

(ert-deftest agent-shell-anthropic-cli-clear-moves-to-the-new-session ()
  "After /clear, the shell and a restart follow Claude Code's new session.
The frames are those of Claude Code 2.1.351: `init' names the session,
which is not the reset's `new_conversation_id'."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (with-temp-buffer
      (agent-shell-anthropic-cli-tests--open client nil "session/new" `((cwd . ,project)))
      (let ((old (map-elt client :session-id))
            (new "ee17b85d-2b5f-432a-aac2-b6339a73e846"))
        (map-put! client :context-buffer (current-buffer))
        (map-put! client :fork-source "source-session")
        (setq-local agent-shell--state (list (cons :client client)
                                             (cons :session (list (cons :id old)))))
        (agent-shell-anthropic-cli-tests--write-transcript
         (expand-file-name (concat old ".jsonl") dir) '((type . "user") (uuid . "u1")))
        (let ((sent (agent-shell-anthropic-cli-tests--prompt client "/clear")))
          (agent-shell-anthropic-cli-tests--feed
           client
           `((type . "conversation_reset") (session_id . ,old) (trigger . "clear")
             (new_conversation_id . "8004cba3-2432-4523-b2e5-465222761e2f"))
           `((type . "system") (subtype . "init") (session_id . ,new))
           `((type . "result") (subtype . "success") (session_id . ,new)
             (user_message_uuid . ,(map-elt (car sent) 'uuid))))
          (should (eq (car (cadr sent)) :success)))
        (should (equal (map-nested-elt agent-shell--state '(:session :id)) new))
        (agent-shell-anthropic-cli-tests--write-transcript
         (expand-file-name (concat new ".jsonl") dir) '((type . "user") (uuid . "u2")))
        (map-put! client :process nil)
        (agent-shell-anthropic-cli-tests--prompt client "Again")
        (should (equal agent-shell-anthropic-cli-tests--start-args (list "--resume" new)))))))

(ert-deftest agent-shell-anthropic-cli-reset-adopts-session-from-result ()
  "After a reset, a result alone names the new session and ends the prompt.
Late output of the old session does not, and a stale result after the
switch is ignored."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((old (map-elt client :session-id))
          (sent (agent-shell-anthropic-cli-tests--prompt client "/clear")))
      (agent-shell-anthropic-cli-tests--feed
       client
       `((type . "conversation_reset") (session_id . ,old))
       `((type . "system") (subtype . "status") (session_id . ,old)))
      (should (equal (map-elt client :session-id) old))
      (agent-shell-anthropic-cli-tests--feed
       client `((type . "result") (subtype . "success") (session_id . "new")
                (user_message_uuid . ,(map-elt (car sent) 'uuid))))
      (should (eq (car (cadr sent)) :success))
      (should (equal (map-elt client :session-id) "new"))
      (let ((next (agent-shell-anthropic-cli-tests--prompt client)))
        (agent-shell-anthropic-cli-tests--feed
         client `((type . "result") (subtype . "success") (session_id . ,old)))
        (should-not (cadr next))
        (should (equal (map-elt client :session-id) "new"))))))

(defconst agent-shell-anthropic-cli-tests--session "11111111-2222-4333-8444-555555555555"
  "Session ID of the test transcript.")

(defun agent-shell-anthropic-cli-tests--conversation (dir)
  "Write a conversation with parallel tool calls and a branch under DIR."
  (agent-shell-anthropic-cli-tests--write-transcript
   (expand-file-name (concat agent-shell-anthropic-cli-tests--session ".jsonl") dir)
   '((type . "user") (uuid . "u1") (parentUuid . :null) (cwd . "/w") (timestamp . "2026-01-01T00:00:00Z")
     (message . ((role . "user") (content . "List files"))))
   '((type . "assistant") (uuid . "a1") (parentUuid . "u1")
     (message . ((id . "m1") (content . [((type . "text") (text . "Looking."))]))))
   '((type . "assistant") (uuid . "a2") (parentUuid . "a1")
     (message . ((id . "m1") (content . [((type . "tool_use") (id . "t1") (name . "Bash")
                                          (input . ((command . "ls"))))]))))
   '((type . "assistant") (uuid . "a3") (parentUuid . "a2")
     (message . ((id . "m1") (content . [((type . "tool_use") (id . "t2") (name . "Read")
                                          (input . ((file_path . "/w/a"))))]))))
   '((type . "user") (uuid . "r1") (parentUuid . "a2")
     (message . ((content . [((type . "tool_result") (tool_use_id . "t1") (content . "a"))]))))
   '((type . "user") (uuid . "r2") (parentUuid . "a3")
     (message . ((content . [((type . "tool_result") (tool_use_id . "t2") (content . "text"))]))))
   '((type . "user") (uuid . "abandoned") (parentUuid . "a1")
     (message . ((content . "Old branch"))))
   '((type . "user") (uuid . "meta") (parentUuid . "r1") (isMeta . t)
     (message . ((content . "<system-reminder>x</system-reminder>"))))
   '((type . "assistant") (uuid . "a4") (parentUuid . "meta")
     (message . ((id . "m2") (content . [((type . "text") (text . "Done."))]))))
   '((type . "user") (uuid . "u2") (parentUuid . "a4")
     (message . ((content . "<command-name>/review</command-name><command-args>src</command-args>"))))
   '((type . "custom-title") (customTitle . "Listing") (sessionId . "11111111-2222-4333-8444-555555555555"))))

(ert-deftest agent-shell-anthropic-cli-lists-saved-sessions ()
  "Saved sessions are listed from the transcripts of the working directory."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (agent-shell-anthropic-cli-tests--conversation dir)
    (agent-shell-anthropic-cli-tests--write-transcript
     (expand-file-name "22222222-2222-4333-8444-555555555555.jsonl" dir)
     '((type . "user") (uuid . "x") (isSidechain . t) (message . ((content . "Subagent")))))
    (agent-shell-anthropic-cli-tests--write-transcript
     (expand-file-name "33333333-2222-4333-8444-555555555555.jsonl" dir)
     '((type . "user") (uuid . "y") (message . ((content . "<local-command-stdout>x</local-command-stdout>"))))
     '((type . "user") (uuid . "z") (message . ((content . [((type . "text") (text . "Fix the bug"))])))))
    (let (response)
      (agent-shell-anthropic-cli-send-request
       :client client :request `((:method . "session/list") (:params . ((cwd . ,project))))
       :on-success (lambda (value) (setq response value)))
      (agent-shell-anthropic-cli-tests--await response)
      (should (equal (sort (mapcar (lambda (session) (map-elt session 'title)) (map-elt response 'sessions))
                           #'string<)
                     '("Fix the bug" "Listing")))
      (should (equal (map-elt (seq-find (lambda (session) (equal (map-elt session 'title) "Listing"))
                                        (map-elt response 'sessions))
                              'cwd)
                     "/w")))))

(ert-deftest agent-shell-anthropic-cli-load-bounds-history ()
  "Loading a transcript larger than the limit replays only its end."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (agent-shell-anthropic-cli-tests--conversation dir)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (agent-shell-anthropic-cli-history-max-bytes 300))
      (agent-shell-anthropic-cli-tests--open
       client nil "session/load" `((sessionId . ,agent-shell-anthropic-cli-tests--session) (cwd . ,project)))
      (should (string-prefix-p "Earlier history is not shown"
                               (map-nested-elt (car (car updates)) '(content text))))
      (should (< (length (car updates)) 4)))))

(ert-deftest agent-shell-anthropic-cli-load-replays-history ()
  "Loading resumes the session and replays its main conversation in order."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (agent-shell-anthropic-cli-tests--conversation dir)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client)))
      (agent-shell-anthropic-cli-tests--open
       client nil "session/load" `((sessionId . ,agent-shell-anthropic-cli-tests--session) (cwd . ,project)))
      (should (equal agent-shell-anthropic-cli-tests--start-args
                     (list "--resume" agent-shell-anthropic-cli-tests--session)))
      (should (equal (mapcar (lambda (update)
                               (list (map-elt update 'sessionUpdate)
                                     (or (map-nested-elt update '(content text))
                                         (map-elt update 'toolCallId)
                                         (map-elt update 'title))))
                             (seq-remove (lambda (update) (equal (map-elt update 'sessionUpdate)
                                                                 "available_commands_update"))
                                         (car updates)))
                     '(("user_message_chunk" "List files")
                       ("agent_message_chunk" "Looking.")
                       ("tool_call" "t1")
                       ("tool_call_update" "t1")
                       ("tool_call" "t2")
                       ("tool_call_update" "t2")
                       ("agent_message_chunk" "Done.")
                       ("user_message_chunk" "/review src")))))))

(ert-deftest agent-shell-anthropic-cli-resume-restores-session-name ()
  "Resuming a named session labels the shell with its name, like Codex."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (agent-shell-anthropic-cli-tests--conversation dir)
    (let (applied)
      (cl-letf (((symbol-function 'agent-shell-anthropic-cli--apply-session-name)
                 (lambda (_client session-id name) (setq applied (list session-id name)))))
        (agent-shell-anthropic-cli-tests--open
         client nil "session/resume" `((sessionId . ,agent-shell-anthropic-cli-tests--session) (cwd . ,project))))
      (should (equal applied (list agent-shell-anthropic-cli-tests--session "Listing"))))))

(ert-deftest agent-shell-anthropic-cli-persists-name-given-before-first-turn ()
  "A live rename before the transcript exists is written once it does."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (let* ((session-id (map-elt (agent-shell-anthropic-cli-tests--open
                                 client nil "session/new" `((cwd . ,project)))
                                'sessionId))
           (file (expand-file-name (concat session-id ".jsonl") dir)))
      (agent-shell-anthropic-cli-set-session-name
       `((:state . ((:client . ,client))) (:session-id . ,session-id) (:name . "Early")
         (:on-success . ignore) (:on-failure . ignore)))
      (agent-shell-anthropic-cli-tests--reply client)
      (let ((sent (agent-shell-anthropic-cli-tests--prompt client)))
        (agent-shell-anthropic-cli-tests--write-transcript
         file `((type . "user") (uuid . "u") (message . ((content . "Hi")))))
        (agent-shell-anthropic-cli-tests--feed
         client `((type . "result") (subtype . "success") (is_error . :json-false)
                  (user_message_uuid . ,(map-elt (car sent) 'uuid)))))
      (should (equal (agent-shell-anthropic-cli--custom-title file) "Early")))))

(ert-deftest agent-shell-anthropic-cli-load-after-fork-replays-source ()
  "Loading a running fork shows its source's history without a second process."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (agent-shell-anthropic-cli-tests--conversation dir)
    (let* ((session (agent-shell-anthropic-cli-tests--open
                     client nil "session/fork"
                     `((sessionId . ,agent-shell-anthropic-cli-tests--session) (cwd . ,project))))
           (updates (agent-shell-anthropic-cli-tests--updates client))
           loaded)
      (agent-shell-anthropic-cli-send-request
       :client client
       :request `((:method . "session/load")
                  (:params . ((sessionId . ,(map-elt session 'sessionId)) (cwd . ,project))))
       :on-success (lambda (value) (setq loaded value)))
      (should (= agent-shell-anthropic-cli-tests--starts 1))
      (should (equal (map-elt loaded 'sessionId) (map-elt session 'sessionId)))
      (should (equal (map-nested-elt (car (car updates)) '(content text)) "List files")))))

(ert-deftest agent-shell-anthropic-cli-renames-sessions ()
  "A running session is renamed through Claude Code, a saved one in its transcript."
  (agent-shell-anthropic-cli-tests--with-transcripts
    (agent-shell-anthropic-cli-tests--conversation dir)
    (let (done failure)
      (agent-shell-anthropic-cli-set-session-name
       `((:state . ((:client . ,client) (:buffer . nil)))
         (:session-id . ,agent-shell-anthropic-cli-tests--session) (:name . "Renamed")
         (:on-success . ,(lambda () (setq done t)))
         (:on-failure . ,(lambda (reason) (setq failure reason)))))
      (should done)
      (should-not failure)
      (let ((response nil))
        (map-put! client :launch nil)
        (agent-shell-anthropic-cli-send-request
         :client client :request `((:method . "session/list") (:params . ((cwd . ,project))))
         :on-success (lambda (value) (setq response value)))
        (agent-shell-anthropic-cli-tests--await response)
        (should (equal (map-elt (car (map-elt response 'sessions)) 'title) "Renamed"))))
    (let ((session-id (map-elt (agent-shell-anthropic-cli-tests--open client) 'sessionId))
          done)
      (agent-shell-anthropic-cli-set-session-name
       `((:state . ((:client . ,client))) (:session-id . ,session-id) (:name . "Live")
         (:on-success . ,(lambda () (setq done t))) (:on-failure . ignore)))
      (should (equal (map-nested-elt (agent-shell-anthropic-cli-tests--last-written "control_request")
                                     '(request title))
                     "Live"))
      (agent-shell-anthropic-cli-tests--reply client)
      (should done))))

(ert-deftest agent-shell-anthropic-cli-older-result-and-exit ()
  "A result without message names settles the turn, and an exit fails the next one."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((sent (agent-shell-anthropic-cli-tests--prompt client)))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "result") (subtype . "success") (is_error . :json-false)))
      (should (eq (car (car (cdr sent))) :success)))
    (let ((sent (agent-shell-anthropic-cli-tests--prompt client)))
      (map-put! client :process nil)
      (agent-shell-anthropic-cli--sentinel client "finished\n")
      (should (eq (car (car (cdr sent))) :failure))
      (should (string-match-p "exited: finished" (map-elt (cdr (car (cdr sent))) 'message))))))

(ert-deftest agent-shell-anthropic-cli-routes-acp-calls ()
  "ACP entry points reach this transport, which answers asynchronously."
  (agent-shell-anthropic-cli-tests--with-client
    (let (response)
      (acp-send-request :client client :request '((:method . "initialize"))
                        :on-success (lambda (value) (setq response value)))
      ;; Answered from the event loop, after the caller's subscriptions.
      (should-not response)
      (agent-shell-anthropic-cli-tests--await response)
      (should (eq (map-nested-elt response '(agentCapabilities promptCapabilities image)) t))
      (should (assq 'resume (map-nested-elt response '(agentCapabilities sessionCapabilities)))))))

(ert-deftest agent-shell-anthropic-cli-refreshes-commands ()
  "Command pushes replace completion entries, including removing all commands."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client)))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "system") (subtype . "commands_changed")
                (commands . [((name . "docs:search") (description . "Search docs")
                              (argumentHint . "query"))])))
      (should (equal (map-elt (seq-first (map-elt client :commands)) 'name) "docs:search"))
      (should (equal (map-nested-elt (seq-first (map-elt (seq-first (car updates)) 'availableCommands))
                                     '(input hint))
                     "query"))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "system") (subtype . "commands_changed") (commands . [])))
      (should-not (map-elt client :commands))
      (should (= (length (car updates)) 2))
      (should-not (map-elt (cadr (car updates)) 'availableCommands)))))

(ert-deftest agent-shell-anthropic-cli-unstreamed-multiple-text-blocks ()
  "Every text block of an unstreamed reply is rendered exactly once."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (reply '((type . "assistant")
                   (message . ((id . "cached")
                               (content . [((type . "text") (text . "First"))
                                           ((type . "text") (text . "Second"))]))))))
      (agent-shell-anthropic-cli-tests--prompt client)
      (agent-shell-anthropic-cli-tests--feed client reply reply)
      (should (equal (mapcar (lambda (update) (map-nested-elt update '(content text))) (car updates))
                     '("First" "Second"))))))

(ert-deftest agent-shell-anthropic-cli-cache-tokens-and-cumulative-cost ()
  "Cache reads and writes count toward totals; cost replaces the prior total."
  (agent-shell-anthropic-cli-tests--with-client
    (agent-shell-anthropic-cli-tests--open client)
    (let ((updates (agent-shell-anthropic-cli-tests--updates client))
          (sent (agent-shell-anthropic-cli-tests--prompt client)))
      (should (equal (map-nested-elt (car sent) '(origin kind)) "human"))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "result") (subtype . "success") (is_error . :json-false)
                (usage . ((input_tokens . 10) (output_tokens . 5)
                          (output_tokens_details . ((thinking_tokens . 3)))
                          (cache_read_input_tokens . 100) (cache_creation_input_tokens . 20)))
                (total_cost_usd . 0.25)))
      (should (= (map-nested-elt (cdr (cadr sent)) '(usage totalTokens)) 135))
      (should (= (map-nested-elt (cdr (cadr sent)) '(usage inputTokens)) 130))
      (should (= (map-nested-elt (cdr (cadr sent)) '(usage thoughtTokens)) 3))
      (agent-shell-anthropic-cli-tests--prompt client)
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "result") (subtype . "success") (is_error . :json-false)
                (total_cost_usd . 0.4)))
      (should (equal (mapcar (lambda (update) (map-nested-elt update '(cost amount))) (car updates))
                     '(0.25 0.4)))
      (should (equal (map-nested-elt (seq-first (car updates)) '(cost currency)) "USD")))))

(ert-deftest agent-shell-anthropic-cli-retains-error-diagnostics ()
  "Empty result text does not hide errors or the API status."
  (dolist (case '((((subtype . "error_during_execution") (is_error . t)
                    (result . "") (errors . ("quota exhausted"))) "quota exhausted")
                  (((subtype . "success") (is_error . t)
                    (result . " ") (api_error_status . 503)) "Claude API error (HTTP 503)")))
    (should (equal (agent-shell-anthropic-cli--result-end (car case))
                   (list 'error (cadr case))))))

(ert-deftest agent-shell-anthropic-cli-refusal-fallback-scope ()
  "Only session retry/sticky fallbacks change the model and restart choice."
  (dolist (case '(("retry" nil t) ("sticky" "session" t)
                  ("retry" "local" nil) ("revert" "session" nil)))
    (agent-shell-anthropic-cli-tests--with-client
      (with-temp-buffer
        (let ((session (list (cons :id "s") (cons :model-id "opus")))
              (updates (agent-shell-anthropic-cli-tests--updates client))
              errors)
          (setq-local agent-shell--state `((:client . ,client) (:session . ,session)))
          (map-put! client :context-buffer (current-buffer))
          (map-put! client :session-id "s")
          (map-put! client :current-model-id "opus")
          (map-put! client :chosen-model-id "opus")
          (agent-shell-anthropic-cli-subscribe-to-errors
           :client client :on-error (lambda (error) (push (map-elt error 'message) errors)))
          (agent-shell-anthropic-cli-tests--feed
           client `((type . "system") (subtype . "model_refusal_fallback")
                     (session_id . "s") (direction . ,(car case))
                     ,@(when (cadr case) `((scope . ,(cadr case))))
                     (original_model . "opus") (fallback_model . "sonnet")
                     (api_refusal_category . "category")
                     (api_refusal_explanation . "Provider explanation")))
          (should (equal (map-elt session :model-id) (if (nth 2 case) "sonnet" "opus")))
          (should (equal (map-elt client :current-model-id) (map-elt session :model-id)))
          (should (equal (map-elt client :chosen-model-id) (map-elt session :model-id)))
          (should (= (length (car updates)) (if (nth 2 case) 1 0)))
          (should (string-match-p "Provider explanation" (car errors)))
          (should (string-match-p "category" (car errors))))))))

(ert-deftest agent-shell-anthropic-cli-fallback-ignores-other-sessions-and-subagent-init ()
  "Other sessions and subagent init frames cannot replace session settings."
  (agent-shell-anthropic-cli-tests--with-client
    (map-put! client :session-id "s")
    (map-put! client :current-model-id "opus")
    (map-put! client :current-mode-id "plan")
    (let (errors)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (error) (push error errors)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "model_refusal_fallback") (session_id . "old")
         (direction . "retry") (original_model . "opus") (fallback_model . "sonnet"))
       '((type . "system") (subtype . "init") (parent_tool_use_id . "subagent")
         (session_id . "child") (model . "haiku") (permissionMode . "default")))
      (should-not errors)
      (should (equal (map-elt client :current-model-id) "opus"))
      (should (equal (map-elt client :current-mode-id) "plan"))
      (should (equal (map-elt client :session-id) "s")))))

(ert-deftest agent-shell-anthropic-cli-fallback-does-not-mutate-replaced-shell ()
  "A stale client must not change another client's shell session model."
  (agent-shell-anthropic-cli-tests--with-client
    (with-temp-buffer
      (let ((session (list (cons :id "s") (cons :model-id "haiku")))
            errors)
        (setq-local agent-shell--state `((:client . other-client) (:session . ,session)))
        (map-put! client :context-buffer (current-buffer))
        (map-put! client :session-id "s")
        (agent-shell-anthropic-cli-subscribe-to-errors
         :client client :on-error (lambda (error) (push error errors)))
        (agent-shell-anthropic-cli-tests--feed
         client '((type . "system") (subtype . "model_refusal_fallback") (session_id . "s")
                   (direction . "retry") (original_model . "opus") (fallback_model . "sonnet")))
        (should (equal (map-elt session :model-id) "haiku"))
        (should-not errors)))))

(ert-deftest agent-shell-anthropic-cli-rate-limits-report-changes ()
  "Limits show quota and reset details, suppress repeats, and report recovery."
  (agent-shell-anthropic-cli-tests--with-client
    (map-put! client :session-id "s")
    (let ((event '((type . "rate_limit_event") (session_id . "s")
                   (rate_limit_info . ((status . "allowed_warning") (rateLimitType . "five_hour")
                                       (utilization . 0.85) (resetsAt . 1893456000)))))
          errors)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (error) (push error errors)))
      (agent-shell-anthropic-cli-tests--feed client event event)
      (map-put! (map-elt event 'rate_limit_info) 'utilization 0.9)
      (agent-shell-anthropic-cli-tests--feed client event)
      (should (= (length errors) 1))
      (should (string-match-p "85% used, resets 2030-01-01 00:00 UTC" (map-elt (car errors) 'message)))
      (should (equal (map-nested-elt (car errors) '(data rateLimitType)) "five_hour"))
      (map-put! (map-elt event 'rate_limit_info) 'status "rejected")
      (agent-shell-anthropic-cli-tests--feed client event)
      (should (= (length errors) 2))
      (should (string-match-p "blocked" (map-elt (car errors) 'message)))
      (map-put! (map-elt event 'rate_limit_info) 'status "allowed")
      (agent-shell-anthropic-cli-tests--feed client event event)
      (should (= (length errors) 3))
      (should (string-match-p "allowed again" (map-elt (car errors) 'message)))
      (map-put! (map-elt event 'rate_limit_info) 'status "allowed_warning")
      (agent-shell-anthropic-cli-tests--feed client event)
      (should (= (length errors) 4))
      (map-put! event 'session_id "stale")
      (map-put! (map-elt event 'rate_limit_info) 'status "rejected")
      (agent-shell-anthropic-cli-tests--feed client event)
      (should (= (length errors) 4))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "system") (subtype . "api_retry") (error_status . 429)
                 (attempt . 2) (max_retries . 5) (retry_delay_ms . 1500)))
      (should (string-match-p "429. Retrying in 1.5 seconds (attempt 2 of 5)"
                              (map-elt (car errors) 'message))))))

(ert-deftest agent-shell-anthropic-cli-usage-limit-has-its-reset-time ()
  "A blocked window tells when to go on, but a short rate limit is no usage limit."
  (agent-shell-anthropic-cli-tests--with-client
    (map-put! client :session-id "s")
    (let ((result '((is_error . t) (api_error_status . 429) (result . "Try again")))
          (reset (floor (+ (float-time) 3600))))
      (should-not (agent-shell-anthropic-cli--usage-limit client result))
      (should (equal (agent-shell-anthropic-cli--usage-limit
                      client '((is_error . t)
                               (result . "Error during compaction: You've hit your weekly limit")))
                     '(nil)))
      (agent-shell-anthropic-cli-tests--feed
       client `((type . "rate_limit_event") (session_id . "s")
                (rate_limit_info . ((status . "rejected") (rateLimitType . "seven_day")
                                    (resetsAt . ,reset)))))
      (should (equal (agent-shell-anthropic-cli--usage-limit client result) (list reset)))
      (should-not (agent-shell-anthropic-cli--usage-limit client '((result . "Done"))))
      ;; A block that is over does not explain a later refusal.
      (setcar (cdr (car (hash-table-values (map-elt client :rate-limits)))) (- (float-time) 1))
      (should-not (agent-shell-anthropic-cli--usage-limit client result)))))

(ert-deftest agent-shell-anthropic-cli-an-answer-ends-a-block-without-a-reset ()
  "Too many requests at once is no usage limit after a turn that worked."
  (agent-shell-anthropic-cli-tests--with-client
    (map-put! client :session-id "s")
    (let ((result '((is_error . t) (api_error_status . 429) (result . "Too many concurrent requests"))))
      (agent-shell-anthropic-cli-tests--feed
       client '((type . "rate_limit_event") (session_id . "s")
                (rate_limit_info . ((status . "rejected") (rateLimitType . "seven_day")))))
      (should (equal (agent-shell-anthropic-cli--usage-limit client result) '(nil)))
      (agent-shell-anthropic-cli--answer-result client '((subtype . "success") (result . "Done")) nil)
      (should-not (agent-shell-anthropic-cli--usage-limit client result)))))

(ert-deftest agent-shell-anthropic-cli-rate-limits-upgrade-and-clear ()
  "Old clients accept rate events, extra usage details, and conversation resets."
  (agent-shell-anthropic-cli-tests--with-client
    (setq client (assq-delete-all :rate-limits client))
    (let ((event '((type . "rate_limit_event")
                   (rate_limit_info . ((status . "rejected") (rateLimitType . "seven_day")
                                       (overageStatus . "rejected") (overageResetsAt . 1893456000)
                                       (overageDisabledReason . "out_of_credits") (limitScope . "group_pool")))))
          errors)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (error) (push (map-elt error 'message) errors)))
      (agent-shell-anthropic-cli-tests--feed client event)
      (should (string-match-p "out_of_credits" (car errors)))
      (should (string-match-p "group_pool" (car errors)))
      (should (string-match-p "extra usage resets 2030" (car errors)))
      (agent-shell-anthropic-cli-tests--feed client '((type . "conversation_reset")) event)
      (should (= (length errors) 2)))))

(ert-deftest agent-shell-anthropic-cli-permission-denial-notices ()
  "Advisory denials and authoritative result denials report each call once."
  (agent-shell-anthropic-cli-tests--with-client
    (let (errors)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (error) (push (map-elt error 'message) errors)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "permission_denied") (tool_use_id . "t1")
         (tool_name . "Bash") (decision_reason . "Denied by rule"))
       '((type . "result") (subtype . "success")
         (permission_denials . [((tool_use_id . "t1") (tool_name . "Bash"))
                                ((tool_use_id . "t2") (tool_name . "Write")
                                 (auto_mode_unchecked . "no_verdict"))])))
      (should (= (length errors) 2))
      (should (string-match-p "Write, the safety check gave no verdict" (car errors)))
      (should (string-match-p "Bash: Denied by rule" (cadr errors))))))

(ert-deftest agent-shell-anthropic-cli-retracted-and-denied-tools-settle-once ()
  "A replacement can retain a call, and a denial can precede a late result."
  (agent-shell-anthropic-cli-tests--with-client
    (let ((updates (agent-shell-anthropic-cli-tests--updates client)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "assistant") (uuid . "a")
         (message (content . [((type . "tool_use") (id . "keep") (name . "Read"))
                              ((type . "tool_use") (id . "lost") (name . "Read"))])))
       '((type . "assistant") (uuid . "b") (supersedes . ["a"])
         (message (content . [((type . "tool_use") (id . "keep") (name . "Read"))])))
       '((type . "assistant") (uuid . "c")
         (message (content . [((type . "tool_use") (id . "deny") (name . "Bash"))])))
       '((type . "system") (subtype . "permission_denied") (tool_use_id . "deny")
         (tool_name . "Bash") (decision_reason . "Denied by rule"))
       '((type . "user") (message (content . [((type . "tool_result") (tool_use_id . "deny")
                                               (is_error . t) (content . "Denied"))])))
       '((type . "system") (subtype . "model_refusal_fallback")
         (original_model . "opus") (fallback_model . "sonnet") (retracted_message_uuids . ["b"])))
      (should (equal (mapcar (lambda (entry) (map-elt entry 'toolCallId))
                             (seq-filter (lambda (entry) (equal "failed" (map-elt entry 'status)))
                                         (car updates)))
                     '("lost" "deny" "keep")))
      (should (zerop (hash-table-count (map-elt client :tool-uses)))))))

(ert-deftest agent-shell-anthropic-cli-no-fallback-explanation ()
  "Only user-directed refusal notices are shown."
  (agent-shell-anthropic-cli-tests--with-client
    (let (notices)
      (agent-shell-anthropic-cli-subscribe-to-errors
       :client client :on-error (lambda (err) (push (map-elt err 'message) notices)))
      (agent-shell-anthropic-cli-tests--feed
       client
       '((type . "system") (subtype . "model_refusal_no_fallback")
         (refused_user_message_uuid . :null) (content . "Background"))
       '((type . "system") (subtype . "model_refusal_no_fallback")
         (refused_user_message_uuid . "user") (api_refusal_explanation . "Reason")))
      (should (equal notices '("Reason"))))))

(provide 'agent-shell-anthropic-cli-tests)

;;; agent-shell-anthropic-cli-tests.el ends here
