;;; agent-shell-anthropic-cli.el --- Claude Code stream-json transport -*- lexical-binding: t; -*-

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Drives the installed `claude' command directly over its stream-json
;; stdio protocol, translating to and from the ACP shapes Agent Shell
;; already renders.  No Node.js helper or bundled binary is involved:
;; whichever Claude Code version is installed is used.
;;
;; The control protocol (`control_request' / `control_response') is the
;; one Anthropic's Agent SDKs speak to the same binary.  It is not
;; documented separately, so this module follows the reference
;; implementations: the Python SDK
;; (github.com/anthropics/claude-agent-sdk-python, `_internal/query.py',
;; `_internal/transport/subprocess_cli.py' and `_internal/sessions.py')
;; and the TypeScript SDK types.  Those SDKs accept any installed Claude
;; Code from version 2.0.0, reading the running version from the
;; initialize response; this module does the same.
;;
;; Saved sessions are read from Claude Code's own transcripts under
;; `~/.claude/projects' (or `CLAUDE_CONFIG_DIR'), the same files the SDKs'
;; `listSessions' and `getSessionMessages' read.

;;; Code:

(require 'agent-shell-ui)
(require 'cl-lib)
(require 'crm)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(declare-function acp-send-request "acp")
(declare-function acp-send-notification "acp")
(declare-function acp-send-response "acp")
(declare-function acp-subscribe-to-errors "acp")
(declare-function acp-subscribe-to-notifications "acp")
(declare-function acp-subscribe-to-requests "acp")
(declare-function acp-shutdown "acp")
(declare-function agent-shell--active-input-accepted "agent-shell")
(declare-function agent-shell--agent-exited "agent-shell")
(declare-function agent-shell--emit-event "agent-shell")
(declare-function agent-shell--build-content-blocks "agent-shell")
(declare-function agent-shell-session-name--apply "agent-shell-session-name")

(defvar agent-shell--state)

(defvar agent-shell-anthropic-cli-question-hook nil
  "Hook run once when Claude's questions are displayed.
Each function receives a context alist with :client, :buffer,
:questions and :status.  :buffer is the question buffer, and
:questions holds Claude's questions with their options.")

(defconst agent-shell-anthropic-cli--minimum-version "2.0.0"
  "Oldest Claude Code version the stream-json control protocol supports.
Matches the Agent SDK's `MINIMUM_CLAUDE_CODE_VERSION'.")

(defconst agent-shell-anthropic-cli--permission-modes
  '(("default" . "Ask before using tools that need permission")
    ("acceptEdits" . "Accept file edits without asking")
    ("auto" . "Let Claude classify tool permissions automatically")
    ("plan" . "Plan without making changes")
    ("dontAsk" . "Deny anything that would ask for permission")
    ("bypassPermissions" . "Run tools without asking"))
  "Permission modes offered as session modes, with descriptions.")

(defconst agent-shell-anthropic-cli--plan-options
  '(("plan_accept_edits" "allow_always" "Yes, and auto-accept edits" "acceptEdits")
    ("plan_default" "allow_once" "Yes, and manually approve edits" "default")
    ("deny" "reject_once" "No, keep planning" nil))
  "Choices for leaving plan mode: option id, ACP kind, name and new mode.")

(defconst agent-shell-anthropic-cli--optional-flags
  '(;; Recent models otherwise stream thinking without its text.
    ("--thinking-display" "--thinking-display" "summarized")
    ;; Lets the user choose the offered bypassPermissions mode; it does
    ;; not change the starting mode.
    ("--allow-dangerously-skip-permissions" "--allow-dangerously-skip-permissions"))
  "Flags newer Claude Code accepts, keyed by option name.
A Claude Code that rejects one at startup is restarted without it.")

(defcustom agent-shell-anthropic-cli-history-max-bytes (* 32 1024 1024)
  "Largest tail of a saved transcript, in bytes, that loading replays.
Earlier history of a longer transcript is left out of the shell, though
Claude Code still resumes the whole conversation."
  :type 'integer
  :group 'agent-shell)

(defcustom agent-shell-anthropic-cli-control-timeout 120
  "Seconds to wait for Claude Code to answer a control request."
  :type 'number
  :group 'agent-shell)

(defconst agent-shell-anthropic-cli--autonomous-origins
  '("task-notification" "peer" "coordinator" "observer" "observer-activity")
  "Result origins of cycles Claude Code starts on its own.
Matches the Claude ACP adapter's `AUTONOMOUS_RESULT_ORIGINS'.  Any other
origin ends the user's turn: `auto-continuation' continues it, and
waiting on an unknown kind would leave the prompt running forever.")

(defvar agent-shell-anthropic-cli--instance-count 0
  "Counter used to name Claude Code processes.")

(cl-defun agent-shell-anthropic-cli-make-client (&key command
                                                      command-params
                                                      environment-variables
                                                      context-buffer)
  "Create a Claude Code stream-json client.

COMMAND is the `claude' executable and COMMAND-PARAMS are extra
arguments.  ENVIRONMENT-VARIABLES are NAME=VALUE strings added to the
process environment.  CONTEXT-BUFFER is the shell buffer callbacks run
in.  The process starts when a session is created or resumed."
  (unless command
    (error ":command is required"))
  (unless (executable-find command)
    (error "\"%s\" command line utility not found. Please install Claude Code" command))
  (list (cons :backend 'anthropic-cli)
        (cons :instance-count (cl-incf agent-shell-anthropic-cli--instance-count))
        (cons :command command)
        (cons :command-params command-params)
        (cons :environment-variables environment-variables)
        (cons :context-buffer context-buffer)
        (cons :process nil)
        (cons :stderr-buffer nil)
        (cons :partial-output "")
        (cons :partial-chunks nil)
        (cons :request-count 0)
        (cons :pending-controls (make-hash-table :test #'equal))
        (cons :pending-permissions (make-hash-table :test #'equal))
        (cons :async-questions (make-hash-table :test #'equal))
        (cons :pending-forms (make-hash-table :test #'equal))
        (cons :notification-handlers nil)
        (cons :request-handlers nil)
        (cons :error-handlers nil)
        (cons :session-id nil)
        (cons :launch nil)
        (cons :claude-version nil)
        (cons :models nil)
        (cons :current-model-id nil)
        (cons :chosen-model-id nil)
        (cons :effort nil)
        (cons :unsupported-flags nil)
        (cons :fork-source nil)
        (cons :local-output nil)
        (cons :pending-name nil)
        (cons :current-mode-id nil)
        (cons :commands nil)
        (cons :message-id nil)
        (cons :tool-uses (make-hash-table :test #'equal))
        (cons :hidden-tool-uses (make-hash-table :test #'equal))
        (cons :context-used nil)
        (cons :pending-prompt nil)
        (cons :steers (make-hash-table :test #'equal))
        (cons :background-tasks (make-hash-table :test #'equal))
        (cons :foreground-tasks (make-hash-table :test #'equal))
        (cons :task-level nil)
        (cons :session-state nil)
        (cons :owed-idles 0)
        (cons :streamed-messages nil)
        (cons :session-reset nil)
        (cons :turn-text nil)
        (cons :rate-limits (make-hash-table :test #'equal))
        (cons :blocked-limits (make-hash-table :test #'equal))
        (cons :permission-denials (make-hash-table :test #'equal))
        (cons :draining-cancelled nil)
        (cons :shutting-down nil)))

;;;###autoload
(defun agent-shell-anthropic-cli-client-p (client)
  "Return non-nil if CLIENT is a Claude Code stream-json client."
  (eq (map-elt client :backend) 'anthropic-cli))

(defun agent-shell-anthropic-cli--started-p (client)
  "Return non-nil when CLIENT has a live process."
  (and (map-elt client :process)
       (process-live-p (map-elt client :process))))

(defun agent-shell-anthropic-cli--make-error (message &optional data)
  "Return an ACP-like error object with MESSAGE and optional DATA."
  (append (list (cons 'message message))
          (when data (list (cons 'data data)))))

(defun agent-shell-anthropic-cli--uuid ()
  "Return a random version 4 UUID string."
  (format "%08x-%04x-4%03x-%04x-%012x"
          (random (expt 16 8)) (random (expt 16 4)) (random (expt 16 3))
          (logior #x8000 (random #x4000)) (random (expt 16 12))))

(defun agent-shell-anthropic-cli--version< (version minimum)
  "Return non-nil when VERSION string is older than MINIMUM.
For example, (agent-shell-anthropic-cli--version< \"1.9.0\" \"2.0.0\") is t."
  (and (stringp version)
       (string-match "\\`\\([0-9]+\\(?:\\.[0-9]+\\)*\\)" version)
       (version< (match-string 1 version) minimum)))

(defun agent-shell-anthropic-cli--call-with-buffer (client callback &rest args)
  "Invoke CALLBACK with ARGS in CLIENT's live context buffer.
Callbacks whose shell was killed or replaced are dropped: they depend
on the shell's buffer-local state."
  (let ((buffer (map-elt client :context-buffer)))
    (cond ((buffer-live-p buffer)
           (with-current-buffer buffer
             (unless (and (local-variable-p 'agent-shell--state)
                          (not (eq (map-elt agent-shell--state :client) client)))
               (apply callback args))))
          ((null buffer) (apply callback args)))))

(defun agent-shell-anthropic-cli--call-error-handlers (client message &optional data)
  "Report MESSAGE with optional DATA to CLIENT's error handlers."
  (dolist (handler (map-elt client :error-handlers))
    (agent-shell-anthropic-cli--call-with-buffer
     client handler (agent-shell-anthropic-cli--make-error message data))))

(defun agent-shell-anthropic-cli--dispatch-update (client update)
  "Send ACP session UPDATE to CLIENT's notification handlers."
  (let ((notification `((method . "session/update")
                        (params . ((sessionId . ,(map-elt client :session-id))
                                   (update . ,update))))))
    (dolist (handler (map-elt client :notification-handlers))
      (agent-shell-anthropic-cli--call-with-buffer client handler notification))))

(defun agent-shell-anthropic-cli--awaiting-user-p (client)
  "Return non-nil while CLIENT has a permission, question or form open."
  (or (> (hash-table-count (map-elt client :pending-permissions)) 0)
      (> (hash-table-count (agent-shell-anthropic-cli--pending-forms client)) 0)
      (seq-some (lambda (context) (memq (map-elt context :status) '(pending answering)))
                (hash-table-values (map-elt client :async-questions)))))

;;; Process and wire

(defun agent-shell-anthropic-cli--command (client args)
  "Return CLIENT's full command line with session ARGS."
  (append (list (map-elt client :command))
          '("-p" "--input-format" "stream-json" "--output-format" "stream-json"
            "--verbose" "--include-partial-messages" "--replay-user-messages"
            "--permission-prompt-tool" "stdio")
          (seq-mapcat #'cdr (seq-remove (lambda (flag) (member (car flag) (map-elt client :unsupported-flags)))
                                        agent-shell-anthropic-cli--optional-flags))
          args
          (map-elt client :command-params)))

(defun agent-shell-anthropic-cli--start (client cwd args)
  "Start CLIENT's process in CWD with session ARGS."
  (when (agent-shell-anthropic-cli--started-p client)
    (error "Claude Code process already running"))
  (let* ((default-directory (file-name-as-directory (expand-file-name (or cwd default-directory))))
         ;; `session_state_changed' says when Claude Code is idle, which
         ;; no result reports for background work.
         (process-environment (append (map-elt client :environment-variables)
                                      '("CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS=1")
                                      process-environment))
         (stderr (get-buffer-create (format " *agent-shell-claude-stderr-%s*"
                                            (map-elt client :instance-count))))
         (process (progn
                    (with-current-buffer stderr (erase-buffer))
                    (make-process
                     :name (format "agent-shell-claude-%s" (map-elt client :instance-count))
                     :command (agent-shell-anthropic-cli--command client args)
                     :connection-type 'pipe
                     :coding 'utf-8-unix
                     :noquery t
                     :stderr stderr
                     :filter (lambda (_process output)
                               (agent-shell-anthropic-cli--filter client output))
                     :sentinel (lambda (process event)
                                 (agent-shell-anthropic-cli--sentinel client event process))))))
    ;; Only the end of stderr is ever read; keep it from growing for the
    ;; life of the process.
    (when-let* ((stderr-process (get-buffer-process stderr)))
      (set-process-filter stderr-process #'agent-shell-anthropic-cli--stderr-filter))
    (map-put! client :stderr-buffer stderr)
    (map-put! client :partial-output "")
    (agent-shell-anthropic-cli--upgrade client)
    (map-put! client :partial-chunks nil)
    (map-put! client :session-state nil)
    (map-put! client :owed-idles 0)
    (map-put! client :process process)
    client))

(defun agent-shell-anthropic-cli--stderr-filter (process output)
  "Append PROCESS's stderr OUTPUT, keeping only its last 64 KiB."
  (when-let* ((buffer (process-buffer process))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (goto-char (point-max))
      (insert output)
      (when (> (buffer-size) 131072)
        (delete-region (point-min) (- (point-max) 65536))))))

(defun agent-shell-anthropic-cli--upgrade (client)
  "Add slots newer than CLIENT, which an earlier version of this file made."
  (dolist (key '(:pending-forms :background-tasks :foreground-tasks :rate-limits :blocked-limits
                 :permission-denials))
    (unless (assq key client)
      (nconc client (list (cons key (make-hash-table :test #'equal))))))
  (agent-shell-anthropic-cli--ensure-slot client :partial-chunks nil)
  (agent-shell-anthropic-cli--ensure-slot client :task-level nil)
  (agent-shell-anthropic-cli--ensure-slot client :session-state nil)
  (agent-shell-anthropic-cli--ensure-slot client :owed-idles 0)
  (agent-shell-anthropic-cli--ensure-slot client :streamed-messages nil)
  (agent-shell-anthropic-cli--ensure-slot client :session-reset nil)
  (agent-shell-anthropic-cli--ensure-slot client :turn-text nil)
  client)

(defun agent-shell-anthropic-cli--pending-forms (client)
  "Return CLIENT's open MCP forms, mapping request IDs to their process."
  (map-elt (agent-shell-anthropic-cli--upgrade client) :pending-forms))

(defun agent-shell-anthropic-cli--write (client message)
  "Write MESSAGE to CLIENT's stdin as one JSON line."
  (unless (agent-shell-anthropic-cli--started-p client)
    (error "Claude Code is not running"))
  (process-send-string (map-elt client :process)
                       (concat (json-serialize message :null-object :null :false-object :json-false)
                               "\n")))

(defun agent-shell-anthropic-cli--filter (client output)
  "Split CLIENT's OUTPUT into JSON lines and handle each message.
Each line leaves the buffer before it is handled, so a handler that
waits for more output, and so re-enters this filter, keeps the order."
  (agent-shell-anthropic-cli--upgrade client)
  ;; Large messages arrive in many chunks; only a newline completes one.
  ;; Join chunks once a newline arrives: appending each chunk to the
  ;; pending text copies it again, quadratic in the message size.
  (if (not (string-search "\n" output))
      (map-put! client :partial-chunks (cons output (map-elt client :partial-chunks)))
    (when-let* ((chunks (map-elt client :partial-chunks)))
      (map-put! client :partial-chunks nil)
      (map-put! client :partial-output
                (apply #'concat (map-elt client :partial-output) (nreverse chunks))))
    (map-put! client :partial-output (concat (map-elt client :partial-output) output))
    (while-let ((pending (map-elt client :partial-output))
                (end (string-search "\n" pending)))
      (let ((line (substring pending 0 end)))
        (map-put! client :partial-output (substring pending (1+ end)))
        (unless (string-blank-p line)
          ;; Non-JSON lines (for example warnings) are not protocol messages.
          (when-let* ((message (ignore-errors
                                 (json-parse-string line :object-type 'alist :array-type 'list
                                                    :null-object nil :false-object nil))))
            (condition-case err
                (if (equal (map-elt message 'type) "control_request")
                    ;; Values echoed back must keep their JSON shape, which
                    ;; the list-based parse does not preserve.
                    (agent-shell-anthropic-cli--handle-control-request
                     client message
                     (json-parse-string line :object-type 'alist :array-type 'array
                                        :null-object :null :false-object :json-false))
                  (agent-shell-anthropic-cli--handle-message client message))
              (error
               (agent-shell-anthropic-cli--call-error-handlers
                client (format "Failed to handle Claude Code message: %s"
                               (error-message-string err))
                line)))))))))

(defun agent-shell-anthropic-cli--stderr-tail (client)
  "Return the last lines Claude Code wrote to CLIENT's stderr, or nil."
  (when-let* ((buffer (map-elt client :stderr-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((text (string-trim (buffer-substring-no-properties
                                (max (point-min) (- (point-max) 600)) (point-max)))))
        (unless (string-empty-p text) text)))))

(defun agent-shell-anthropic-cli--rejected-optional-flag (client message)
  "Return the optional flag MESSAGE says CLIENT's Claude Code rejected, or nil."
  (when (and (stringp message)
             (string-match "unknown option '\\(--[a-z-]+\\)'" message))
    (let ((flag (match-string 1 message)))
      (and (assoc flag agent-shell-anthropic-cli--optional-flags)
           (not (member flag (map-elt client :unsupported-flags)))
           flag))))

(defun agent-shell-anthropic-cli--sentinel (client event &optional process)
  "Fail CLIENT's outstanding work once its PROCESS exits with EVENT.
An exit of a process CLIENT already replaced is ignored."
  (when (and (not (agent-shell-anthropic-cli--started-p client))
             (or (null process) (eq process (map-elt client :process))))
    (agent-shell-anthropic-cli--upgrade client)
    ;; Take the outstanding work before waiting for stderr: a callback run
    ;; meanwhile may start a new process whose work must survive.
    (let ((controls (hash-table-values (map-elt client :pending-controls)))
          (prompt (map-elt client :pending-prompt))
          (turn-running (or (map-elt client :pending-prompt)
                            (and (member (map-elt client :session-state) '("running" "requires_action"))
                                 (zerop (map-elt client :owed-idles))))))
      (clrhash (map-elt client :pending-controls))
      (clrhash (map-elt client :pending-permissions))
      (clrhash (agent-shell-anthropic-cli--pending-forms client))
      (map-put! client :pending-prompt nil)
      (map-put! client :draining-cancelled nil)
      (map-put! client :session-state nil)
      (map-put! client :owed-idles 0)
      (dolist (pending controls)
        (when-let* ((timer (map-elt pending :timer))) (cancel-timer timer)))
      (agent-shell-anthropic-cli--withdraw-questions client)
      (let ((steers (copy-hash-table (map-elt client :steers))))
        (clrhash (map-elt client :steers))
        ;; Background tasks end with their process.
        (clrhash (agent-shell-anthropic-cli--background-tasks client))
        (clrhash (map-elt client :foreground-tasks))
        ;; The task level is per process; a new one starts empty.
        (map-put! client :task-level nil)
        (agent-shell-anthropic-cli--background-changed client)
        ;; Stderr has its own pipe and may still hold the exit reason.
        (when-let* ((buffer (map-elt client :stderr-buffer))
                    (stderr-process (get-buffer-process buffer)))
          (let ((deadline (+ (float-time) 0.5)))
            (while (and (process-live-p stderr-process) (< (float-time) deadline))
              (accept-process-output stderr-process 0.05 nil t))))
        (let* ((stderr (and (not (string-prefix-p "finished" event))
                            (agent-shell-anthropic-cli--stderr-tail client)))
               (reason (concat (format "Claude Code exited: %s" (string-trim event))
                               (when stderr (concat "\n" stderr))))
               ;; Startup retries without a rejected optional flag; that is no news.
               (quiet (or (map-elt client :shutting-down)
                          (agent-shell-anthropic-cli--rejected-optional-flag client reason))))
          (agent-shell-anthropic-cli--fail-steers client steers)
          (dolist (pending (cons prompt controls))
            (when-let* ((on-failure (map-elt pending :on-failure)))
              (agent-shell-anthropic-cli--call-with-buffer
               client on-failure (agent-shell-anthropic-cli--make-error reason) nil)))
          (unless quiet
            (agent-shell-anthropic-cli--call-error-handlers client reason)
            (agent-shell-anthropic-cli--call-with-buffer
             client #'agent-shell--agent-exited
             :client client :reason reason :turn-running turn-running)))))))

(cl-defun agent-shell-anthropic-cli--control (client request &key on-success on-failure)
  "Send control REQUEST to CLIENT, calling ON-SUCCESS or ON-FAILURE on reply."
  (map-put! client :request-count (1+ (map-elt client :request-count)))
  (let ((request-id (format "req_%d_%s" (map-elt client :request-count)
                            (substring (agent-shell-anthropic-cli--uuid) 0 8))))
    (puthash request-id
             `((:on-success . ,on-success) (:on-failure . ,on-failure)
               (:timer . ,(run-at-time agent-shell-anthropic-cli-control-timeout nil
                                       #'agent-shell-anthropic-cli--control-timed-out
                                       client request-id (map-elt request 'subtype))))
             (map-elt client :pending-controls))
    (condition-case err
        (agent-shell-anthropic-cli--write
         client `((type . "control_request") (request_id . ,request-id) (request . ,request)))
      (error
       (cancel-timer (map-elt (gethash request-id (map-elt client :pending-controls)) :timer))
       (remhash request-id (map-elt client :pending-controls))
       (signal (car err) (cdr err))))
    request-id))

(defun agent-shell-anthropic-cli--control-timed-out (client request-id subtype)
  "Fail CLIENT's control REQUEST-ID of SUBTYPE that Claude Code never answered."
  (when-let* ((pending (gethash request-id (map-elt client :pending-controls))))
    (remhash request-id (map-elt client :pending-controls))
    (when-let* ((on-failure (map-elt pending :on-failure)))
      (agent-shell-anthropic-cli--call-with-buffer
       client on-failure
       (agent-shell-anthropic-cli--make-error
        (format "Claude Code did not answer %s within %s seconds"
                subtype agent-shell-anthropic-cli-control-timeout))
       nil))))

(defconst agent-shell-anthropic-cli--side-question-timeout 600
  "Seconds to wait for the answer to a side question.")

(defun agent-shell-anthropic-cli--side-question (client question on-answer on-failure)
  "Ask CLIENT QUESTION outside its conversation, also during a turn.
Call ON-ANSWER with the text of the answer or ON-FAILURE with a reason."
  (unless (agent-shell-anthropic-cli--started-p client)
    (user-error "Claude Code is not running, send it a prompt first"))
  (let ((agent-shell-anthropic-cli-control-timeout agent-shell-anthropic-cli--side-question-timeout))
    (agent-shell-anthropic-cli--control
     client `((subtype . "side_question") (question . ,question))
     :on-success (lambda (reply)
                   (let ((answer (map-elt reply 'response)))
                     (if (and (stringp answer) (not (string-blank-p answer)))
                         (funcall on-answer answer)
                       (funcall on-failure "Claude gave no answer"))))
     :on-failure (lambda (err &rest _)
                   (funcall on-failure (or (map-elt err 'message) "The question failed"))))))

(defun agent-shell-anthropic-cli--respond (client request-id response)
  "Answer CLIENT's control request REQUEST-ID with successful RESPONSE."
  (when (agent-shell-anthropic-cli--started-p client)
    (agent-shell-anthropic-cli--write
     client `((type . "control_response")
              (response . ((subtype . "success")
                           (request_id . ,request-id)
                           (response . ,response)))))))

(defun agent-shell-anthropic-cli--respond-error (client request-id message)
  "Answer CLIENT's control request REQUEST-ID with error MESSAGE."
  (when (agent-shell-anthropic-cli--started-p client)
    (agent-shell-anthropic-cli--write
     client `((type . "control_response")
              (response . ((subtype . "error")
                           (request_id . ,request-id)
                           (error . ,message)))))))

;;; Incoming messages

(defun agent-shell-anthropic-cli--handle-message (client message)
  "Handle one decoded stream-json MESSAGE from CLIENT's process."
  (pcase (map-elt message 'type)
    ("control_response" (agent-shell-anthropic-cli--handle-control-response client message))
    ("control_cancel_request"
     (let ((request-id (map-elt message 'request_id)))
       (remhash request-id (agent-shell-anthropic-cli--pending-forms client))
       (when-let* ((pending (gethash request-id (map-elt client :pending-permissions))))
         (remhash request-id (map-elt client :pending-permissions))
         (agent-shell-anthropic-cli--withdraw-permission client request-id pending))
       (when-let* ((context (gethash request-id (map-elt client :async-questions))))
         (agent-shell-anthropic-cli--close-question context 'withdrawn))))
    ("conversation_reset"
     (agent-shell-anthropic-cli--reset-conversation client))
    ("stream_event" (agent-shell-anthropic-cli--handle-stream-event client message))
    ("assistant" (agent-shell-anthropic-cli--handle-assistant client message))
    ("user" (agent-shell-anthropic-cli--handle-user client message))
    ("result" (agent-shell-anthropic-cli--handle-result client message))
    ("rate_limit_event" (agent-shell-anthropic-cli--handle-rate-limit client message))
    ("system" (agent-shell-anthropic-cli--handle-system client message))
    (_ nil)))

(defun agent-shell-anthropic-cli--reset-conversation (client)
  "Start a fresh conversation in CLIENT's running process.
Keep the prompt callbacks and previous scrollback intact.  Claude Code
names the new session in its next `init' or `result' message."
  (agent-shell-anthropic-cli--upgrade client)
  (map-put! client :session-reset t)
  (dolist (key '(:pending-name :context-used :message-id :streamed-messages :turn-text
                               ;; A restart must not fork the discarded conversation again.
                               :fork-source))
    (map-put! client key nil))
  (dolist (key '(:background-tasks :foreground-tasks :tool-uses :hidden-tool-uses :pending-forms
                                  :rate-limits :blocked-limits :permission-denials))
    (clrhash (map-elt client key)))
  (agent-shell-anthropic-cli--withdraw-questions client)
  (let ((permissions (map-elt client :pending-permissions)))
    (dolist (id (hash-table-keys permissions))
      (let ((pending (gethash id permissions)))
        (remhash id permissions)
        (agent-shell-anthropic-cli--withdraw-permission client id pending))))
  (agent-shell-anthropic-cli--background-changed client)
  (agent-shell-anthropic-cli--apply-session-name client (map-elt client :session-id) nil)
  (agent-shell-anthropic-cli--dispatch-update client '((sessionUpdate . "plan") (entries . [])))
  (agent-shell-anthropic-cli--dispatch-update client '((sessionUpdate . "usage_update") (used . 0))))

(defun agent-shell-anthropic-cli--adopt-session (client session-id)
  "Follow CLIENT's Claude Code process to SESSION-ID.
Commands such as /clear move the process to a new session.  Restarting
or forking with the old ID would bring back the old conversation."
  (let ((previous (map-elt client :session-id)))
    (when (and (stringp session-id) (not (string-empty-p session-id))
               (not (equal session-id previous)))
      (map-put! client :session-id session-id)
      (agent-shell-anthropic-cli--upgrade client)
      (map-put! client :session-reset nil)
      (clrhash (map-elt client :rate-limits))
      (clrhash (map-elt client :blocked-limits))
      (clrhash (map-elt client :permission-denials))
      (when-let* ((buffer (map-elt client :context-buffer))
                  ((buffer-live-p buffer))
                  ((local-variable-p 'agent-shell--state buffer))
                  (state (buffer-local-value 'agent-shell--state buffer))
                  ((eq (map-elt state :client) client))
                  (session (map-elt state :session))
                  ((equal (map-elt session :id) previous)))
        (map-put! session :id session-id)))))

(defun agent-shell-anthropic-cli--canonical-mode (mode)
  "Return SDK permission MODE, translating Claude Code's manual alias."
  (if (equal mode "manual") "default" mode))

(defun agent-shell-anthropic-cli--set-mode (client mode)
  "Record CLIENT's permission MODE and tell the shell when it changed."
  (setq mode (agent-shell-anthropic-cli--canonical-mode mode))
  (when (and (stringp mode) (not (equal mode (map-elt client :current-mode-id))))
    (map-put! client :current-mode-id mode)
    (agent-shell-anthropic-cli--dispatch-update
     client `((sessionUpdate . "current_mode_update") (currentModeId . ,mode)))))

(defun agent-shell-anthropic-cli--session-message-p (client message)
  "Return non-nil when MESSAGE belongs to CLIENT's current session.
Older messages without a session_id are accepted."
  (equal (map-elt message 'session_id (map-elt client :session-id))
         (map-elt client :session-id)))

(defun agent-shell-anthropic-cli--fail-open-tool (client id reason)
  "Close CLIENT's open tool ID with REASON even if no tool result follows."
  (when (gethash id (map-elt client :tool-uses))
    (remhash id (map-elt client :tool-uses))
    ;; Ignore a later result for the tool we just closed.
    (puthash id t (map-elt client :hidden-tool-uses))
    (agent-shell-anthropic-cli--dispatch-update
     client `((sessionUpdate . "tool_call_update") (toolCallId . ,id) (status . "failed")
              (content . (((type . "content") (content (type . "text") (text . ,reason)))))))))

(defun agent-shell-anthropic-cli--retract-tools (client uuids &optional replacement)
  "Close CLIENT's calls from UUIDS except those retained by REPLACEMENT."
  (when uuids
    (let (ids)
      (maphash
       (lambda (id tool)
         (when (and (member (map-elt tool :message-uuid) uuids)
                    (not (seq-some (lambda (block)
                                     (and (equal "tool_use" (map-elt block 'type))
                                          (equal id (map-elt block 'id))))
                                   replacement)))
           (push id ids)))
       (map-elt client :tool-uses))
      (dolist (id ids)
        (agent-shell-anthropic-cli--fail-open-tool client id "Claude withdrew this tool call")))))

(defun agent-shell-anthropic-cli--model-fallback (client message)
  "Report CLIENT's refusal fallback MESSAGE and preserve its scope.
A local retry or legacy revert does not change the session model."
  (when (agent-shell-anthropic-cli--session-message-p client message)
    (agent-shell-anthropic-cli--retract-tools client (map-elt message 'retracted_message_uuids))
    (let* ((original (map-elt message 'original_model))
           (fallback (map-elt message 'fallback_model))
           (local (or (equal (map-elt message 'scope) "local")
                      (map-elt message 'parent_tool_use_id)))
           (persistent (and (not local)
                            (member (map-elt message 'scope) '(nil "session"))
                            (member (map-elt message 'direction) '("retry" "sticky")))))
      (when (and persistent (stringp fallback) (not (string-empty-p fallback)))
        (map-put! client :chosen-model-id fallback)
        (agent-shell-anthropic-cli--model-changed client fallback))
      (agent-shell-anthropic-cli--call-error-handlers
       client
       (concat
        (format "%s declined the request%s. Claude retried with %s. %s"
                original
                (if-let* ((category (map-elt message 'api_refusal_category)))
                    (format " (%s)" category) "")
                fallback
                (cond (persistent (format "The session will continue on %s." fallback))
                      (local (format "Only this response uses %s." fallback))
                      (t (format "The session stays on %s." original))))
        (when-let* ((explanation (map-elt message 'api_refusal_explanation))
                    ((not (string-empty-p explanation))))
          (concat "\n\n" explanation)))
       message))))

(defun agent-shell-anthropic-cli--rate-reset (seconds)
  "Format rate limit reset SECONDS since the epoch, or return nil."
  (when (numberp seconds)
    (format-time-string "%Y-%m-%d %H:%M UTC" (seconds-to-time seconds) t)))

(defun agent-shell-anthropic-cli--handle-rate-limit (client message)
  "Report meaningful changes in CLIENT's rate limit MESSAGE.
Utilization changes alone do not repeat a warning.  An allowed event
clears the warning so a later limit can be reported again."
  (when-let* (((agent-shell-anthropic-cli--session-message-p client message))
              (info (map-elt message 'rate_limit_info))
              (status (map-elt info 'status))
              ((member status '("allowed" "allowed_warning" "rejected"))))
    (let* ((table (map-elt (agent-shell-anthropic-cli--upgrade client) :rate-limits))
           (kind (map-elt info 'rateLimitType "usage"))
           (previous (gethash kind table))
           (limited (or (not (equal status "allowed"))
                        (member (map-elt info 'overageStatus) '("allowed_warning" "rejected"))))
           (signature (mapcar (lambda (key) (map-elt info key))
                              '(status resetsAt overageStatus overageResetsAt
                                overageDisabledReason isUsingOverage overageInUse limitScope errorCode))))
      (if (equal status "rejected") (puthash kind t (map-elt client :blocked-limits))
        (remhash kind (map-elt client :blocked-limits)))
      (if (not limited)
          (when previous
            (remhash kind table)
            (agent-shell-anthropic-cli--call-error-handlers
             client (format "Claude rate limit (%s): requests allowed again" kind) info))
        (unless (equal previous signature)
          (puthash kind signature table)
          (agent-shell-anthropic-cli--call-error-handlers
           client
           (concat
            (format "Claude rate limit (%s): %s" kind
                    (pcase status
                      ("rejected" "requests blocked")
                      ("allowed_warning" "approaching limit")
                      (_ "requests allowed")))
            (when-let* ((used (map-elt info 'utilization)) ((numberp used)))
              (format ", %.0f%% used" (* 100 used)))
            (when-let* ((reset (agent-shell-anthropic-cli--rate-reset (map-elt info 'resetsAt))))
              (concat ", resets " reset))
            (when-let* ((overage (map-elt info 'overageStatus)))
              (format ", extra usage %s" overage))
            (when (or (eq (map-elt info 'isUsingOverage) t) (eq (map-elt info 'overageInUse) t))
              ", using extra usage")
            (when-let* ((reason (map-elt info 'overageDisabledReason)))
              (format ", extra usage unavailable: %s" reason))
            (when-let* ((reset (agent-shell-anthropic-cli--rate-reset (map-elt info 'overageResetsAt))))
              (concat ", extra usage resets " reset))
            (when-let* ((scope (map-elt info 'limitScope))) (format ", scope %s" scope))
            (when-let* ((code (map-elt info 'errorCode))) (format ", %s" code)))
           info))))))

(defun agent-shell-anthropic-cli--usage-limit (client result)
  "Return a list with the time CLIENT's usage limit resets if it ended RESULT.
The time is nil when Claude Code did not report it.  Without a limit,
return nil: too many requests at once give the same status."
  (when (map-elt result 'is_error)
    (let ((rejected (seq-filter (lambda (signature)
                                  (and (equal (car signature) "rejected")
                                       ;; An old one may be left over.
                                       (or (not (numberp (cadr signature)))
                                           (> (cadr signature) (float-time)))))
                                (hash-table-values
                                 (map-elt (agent-shell-anthropic-cli--upgrade client) :rate-limits))))
          (text (string-join (cons (or (map-elt result 'result) "") (map-elt result 'errors)) "\n")))
      (when (or (string-match-p "You've hit your .*limit" text)
                ;; Only a rejection since the last answer explains this one.
                (and rejected (equal (map-elt result 'api_error_status) 429)
                     (not (map-empty-p (map-elt client :blocked-limits)))))
        ;; All blocked windows must reset.
        (let ((resets (seq-filter #'numberp (mapcar #'cadr rejected))))
          (list (and resets (seq-max resets))))))))

(defun agent-shell-anthropic-cli--permission-denied (client denial)
  "Report CLIENT's tool DENIAL once, including result-only denials.
For example a Bash denial with auto_mode_unchecked no_verdict explains
that the safety check gave no verdict rather than judging it unsafe."
  (let* ((table (map-elt (agent-shell-anthropic-cli--upgrade client) :permission-denials))
         (id (map-elt denial 'tool_use_id)))
    (unless (and id (gethash id table))
      (when id
        (puthash id t table)
        (agent-shell-anthropic-cli--fail-open-tool
         client id (or (map-elt denial 'decision_reason) (map-elt denial 'message) "Permission denied")))
      (agent-shell-anthropic-cli--call-error-handlers
       client
       (concat (format "Claude permission denied: %s" (map-elt denial 'tool_name "tool"))
               (when-let* ((reason (or (map-elt denial 'decision_reason) (map-elt denial 'message))))
                 (concat ": " reason))
               (pcase (map-elt denial 'auto_mode_unchecked)
                 ("no_verdict" ", the safety check gave no verdict")
                 ("no_check_in_session" ", the safety check does not run in this session")))
       denial))))

(defun agent-shell-anthropic-cli--handle-system (client message)
  "Handle CLIENT's system MESSAGE: session metadata, mode and retries."
  (pcase (map-elt message 'subtype)
    ("model_refusal_fallback"
     (agent-shell-anthropic-cli--model-fallback client message))
    ("model_refusal_no_fallback"
     (when-let* (((agent-shell-anthropic-cli--session-message-p client message))
                 ((not (agent-shell-anthropic-cli--drop-output-p client message)))
                 ;; An explicit null denotes an autonomous follow-up.
                 ((map-elt message 'refused_user_message_uuid t))
                 (text (or (map-elt message 'api_refusal_explanation) (map-elt message 'content)))
                 ((stringp text)) ((not (string-empty-p text))))
       (agent-shell-anthropic-cli--call-error-handlers client text message)))
    ("permission_denied"
     (when (agent-shell-anthropic-cli--session-message-p client message)
       (agent-shell-anthropic-cli--permission-denied client message)))
    ("init"
     (unless (map-elt message 'parent_tool_use_id)
       (agent-shell-anthropic-cli--adopt-session client (map-elt message 'session_id))
       (when-let* ((model (map-elt message 'model)))
         (agent-shell-anthropic-cli--model-changed client model))
       (agent-shell-anthropic-cli--set-mode client (map-elt message 'permissionMode))))
    ("status"
     (when (and (agent-shell-anthropic-cli--session-message-p client message)
                (not (map-elt message 'parent_tool_use_id)))
       (agent-shell-anthropic-cli--set-mode client (map-elt message 'permissionMode))))
    ("session_title_changed"
     (let ((title (map-elt message 'title))
           (session (map-elt client :session-id)))
       (when (and (not (map-elt message 'parent_tool_use_id))
                  (equal session (map-elt message 'session_id session))
                  (stringp title) (not (string-empty-p (string-trim title)))
                  (not (string-match-p "[[:cntrl:]]" title)))
         (map-put! client :pending-name nil)
         (agent-shell-anthropic-cli--apply-session-name client session title))))
    ((or "mirror_error" "session_writes_lost")
     (agent-shell-anthropic-cli--call-error-handlers
      client "Claude Code could not save session data. Resuming may omit recent messages."))
    ("commands_changed"
     (agent-shell-anthropic-cli--update-commands client (map-elt message 'commands)))
    ("api_retry"
     (agent-shell-anthropic-cli--call-error-handlers
      client (format "Claude API request failed%s. Retrying%s (attempt %s of %s)"
                     (if-let* ((status (map-elt message 'error_status)))
                         (format " with status %s" status)
                       "")
                     (if-let* ((delay (map-elt message 'retry_delay_ms)) ((numberp delay)))
                         (format " in %.1f seconds" (/ delay 1000.0)) "")
                     (or (map-elt message 'attempt) "?")
                     (or (map-elt message 'max_retries) "?"))
      message))
    ("compact_boundary"
     (agent-shell-anthropic-cli--call-error-handlers client "Claude Code compacted the conversation"))
    ("session_state_changed"
     (agent-shell-anthropic-cli--handle-session-state client (map-elt message 'state)))
    ;; The full set of live background tasks, replacing the last one.
    ;; Once Claude Code sends it, task events no longer decide the set.
    ("background_tasks_changed"
     (let ((tasks (agent-shell-anthropic-cli--background-tasks client)))
       (map-put! client :task-level t)
       (clrhash tasks)
       (dolist (task (map-elt message 'tasks))
         (unless (map-elt task 'ambient)
           (puthash (map-elt task 'task_id) (agent-shell-anthropic-cli--task-description task) tasks)))
       (agent-shell-anthropic-cli--background-changed client)))
    ("task_started"
     ;; A foreground task blocks the tool call that started it, so it is
     ;; the turn's own work until it moves to the background.
     (when-let* ((table (cond ((not (eq (map-elt message 'is_backgrounded) t))
                               (map-elt (agent-shell-anthropic-cli--upgrade client) :foreground-tasks))
                              ((not (map-elt client :task-level))
                               (agent-shell-anthropic-cli--background-tasks client)))))
       (puthash (map-elt message 'task_id) (agent-shell-anthropic-cli--task-description message) table)
       (agent-shell-anthropic-cli--background-changed client)))
    ("task_notification"
     (agent-shell-anthropic-cli--end-background-task client (map-elt message 'task_id)))
    ("task_updated"
     (let ((task-id (map-elt message 'task_id)))
       (when (and (eq (map-nested-elt message '(patch is_backgrounded)) t)
                  (not (map-elt client :task-level)))
         (when-let* ((description (gethash task-id (map-elt client :foreground-tasks))))
           (remhash task-id (map-elt client :foreground-tasks))
           (puthash task-id description (agent-shell-anthropic-cli--background-tasks client))
           (agent-shell-anthropic-cli--background-changed client)))
       (when (member (map-nested-elt message '(patch status)) '("completed" "failed" "killed" "stopped"))
         (agent-shell-anthropic-cli--end-background-task client task-id))))
    ("local_command_output"
     (unless (agent-shell-anthropic-cli--drop-output-p client message)
       (agent-shell-anthropic-cli--render-local-output client (map-elt message 'content))))))

(defun agent-shell-anthropic-cli--update-commands (client commands)
  "Replace CLIENT's available COMMANDS and update shell completion.
An empty COMMANDS list removes all previously advertised commands."
  (map-put! client :commands commands)
  (agent-shell-anthropic-cli--dispatch-update
   client `((sessionUpdate . "available_commands_update")
            (availableCommands
             . ,(mapcar (lambda (command)
                          `((name . ,(map-elt command 'name))
                            (description . ,(or (map-elt command 'description) ""))
                            ,@(when-let* ((hint (map-elt command 'argumentHint)))
                                (unless (string-empty-p hint)
                                  `((input . ((hint . ,hint))))))))
                        commands)))))

(defun agent-shell-anthropic-cli--ensure-slot (client key value)
  "Add KEY with VALUE to CLIENT unless present, keeping CLIENT's identity.
Clients made by an earlier version of this file lack newer slots, and
`map-put!' cannot add a key to an alist in place."
  (unless (assq key client)
    (nconc client (list (cons key value)))))

(defun agent-shell-anthropic-cli--background-tasks (client)
  "Return CLIENT's table of running background task descriptions by ID."
  (map-elt (agent-shell-anthropic-cli--upgrade client) :background-tasks))

(defun agent-shell-anthropic-cli--task-description (task)
  "Return a short description of TASK for the mode line."
  (or (map-elt task 'description) (map-elt task 'subagent_type)
      (map-elt task 'task_type) "background task"))

(defun agent-shell-anthropic-cli--end-background-task (client task-id)
  "Forget CLIENT's finished task TASK-ID."
  (remhash task-id (map-elt (agent-shell-anthropic-cli--upgrade client) :foreground-tasks))
  (when (and (not (map-elt client :task-level))
             (gethash task-id (agent-shell-anthropic-cli--background-tasks client)))
    (remhash task-id (agent-shell-anthropic-cli--background-tasks client))
    (agent-shell-anthropic-cli--background-changed client)))

(defun agent-shell-anthropic-cli--handle-session-state (client state)
  "Track CLIENT's Claude Code STATE: idle, running or requires_action.
Idle is Claude Code's authoritative sign that all work, background
agents included, is over.  Each result is followed by an idle, possibly
much later, so an idle no result owes ends a prompt whose result never
came, as when the model stream dropped."
  (agent-shell-anthropic-cli--upgrade client)
  (let ((previous (map-elt client :session-state)))
    (map-put! client :session-state state)
    (pcase state
      ("running"
       ;; Entering running proves earlier idles were all sent.
       (unless (equal previous "running")
         (map-put! client :owed-idles 0)))
      ("idle"
       (cond
        ((> (map-elt client :owed-idles) 0)
         (map-put! client :owed-idles (1- (map-elt client :owed-idles))))
        ;; An interrupt can pre-empt the cancelled cycle's result.
        ((map-elt client :draining-cancelled)
         (map-put! client :draining-cancelled nil))
        ((map-elt client :pending-prompt)
         (agent-shell-anthropic-cli--settle
          client :on-failure
          (agent-shell-anthropic-cli--make-error
           "The turn ended without a result; its output may be incomplete. Please retry.")
          nil)))))
    (unless (equal previous state)
      (agent-shell-anthropic-cli--background-changed client))))

(defun agent-shell-anthropic-cli-background-work (client)
  "Return descriptions of CLIENT's background work, or nil when there is none.
Running subagents and background commands are listed, and so is work
Claude Code does on its own after one of them ends."
  (when (agent-shell-anthropic-cli-client-p client)
    (let ((tasks (sort (hash-table-values (agent-shell-anthropic-cli--background-tasks client))
                       #'string<)))
      (or tasks
          (and (not (map-elt client :pending-prompt))
               (member (map-elt client :session-state) '("running" "requires_action"))
               (list "Answering a finished background task"))))))

(defun agent-shell-anthropic-cli--background-changed (client)
  "Refresh the mode line of CLIENT's shell after its background work changed."
  (when-let* ((buffer (map-elt client :context-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (force-mode-line-update))))

(defun agent-shell-anthropic-cli--render-local-output (client text)
  "Render output TEXT of a local slash command such as /cost for CLIENT.
Claude Code may report the same output as a system message, a synthetic
assistant message and a replayed user message; each is shown once."
  (let ((text (string-trim
               (if (and (stringp text)
                        (string-match "<local-command-stdout>\\(\\(?:.\\|\n\\)*?\\)</local-command-stdout>" text))
                   (match-string 1 text)
                 (or text "")))))
    (cond
     ((string-empty-p text))
     ;; Outside a prompt, this confirms a setting such as the model.
     ;; Written to the shell it would land after the input prompt, so it
     ;; goes to the echo area, once however many ways Claude Code says it.
     ((not (map-elt client :pending-prompt))
      (let ((last (get 'agent-shell-anthropic-cli--render-local-output 'last)))
        (unless (and (equal (car last) text)
                     (< (float-time (time-subtract nil (cdr last))) 2))
          (put 'agent-shell-anthropic-cli--render-local-output 'last (cons text (current-time)))
          (agent-shell-anthropic-cli--call-with-buffer client (lambda () (message "%s" text))))))
     ((not (member text (map-elt client :local-output)))
      (map-put! client :local-output (cons text (map-elt client :local-output)))
      (agent-shell-anthropic-cli--dispatch-update
       client (agent-shell-anthropic-cli--text-update "agent_message_chunk" text))))))

(defun agent-shell-anthropic-cli--handle-control-response (client message)
  "Resolve CLIENT's pending control request answered by MESSAGE."
  (let* ((response (map-elt message 'response))
         (request-id (map-elt response 'request_id))
         (pending (gethash request-id (map-elt client :pending-controls))))
    (when pending
      (remhash request-id (map-elt client :pending-controls))
      (when-let* ((timer (map-elt pending :timer))) (cancel-timer timer))
      (if (equal (map-elt response 'subtype) "error")
          (when-let* ((on-failure (map-elt pending :on-failure)))
            (agent-shell-anthropic-cli--call-with-buffer
             client on-failure
             (agent-shell-anthropic-cli--make-error (or (map-elt response 'error) "Control request failed"))
             response))
        (when-let* ((on-success (map-elt pending :on-success)))
          (agent-shell-anthropic-cli--call-with-buffer
           client on-success (map-elt response 'response)))))))

(defun agent-shell-anthropic-cli--drop-output-p (client message)
  "Return non-nil when CLIENT should not render MESSAGE.
Ignore other sessions and subagents, and drain cancelled turns until
their result arrives."
  (or (not (agent-shell-anthropic-cli--session-message-p client message))
      (map-elt message 'parent_tool_use_id)
      (map-elt client :draining-cancelled)))

(defun agent-shell-anthropic-cli--handle-stream-event (client message)
  "Render CLIENT's streamed text and thinking from MESSAGE."
  (unless (agent-shell-anthropic-cli--drop-output-p client message)
    (let ((event (map-elt message 'event)))
      (pcase (map-elt event 'type)
        ("message_start"
         (map-put! client :message-id (map-nested-elt event '(message id))))
        ("content_block_delta"
         (let* ((delta (map-elt event 'delta))
                (type (map-elt delta 'type))
                (text (pcase type
                        ("text_delta" (map-elt delta 'text))
                        ("thinking_delta" (map-elt delta 'thinking)))))
           (when (and (stringp text) (not (string-empty-p text)))
             (if (equal type "text_delta")
                 (progn
                   (agent-shell-anthropic-cli--note-text client (map-elt client :message-id))
                   (agent-shell-anthropic-cli--dispatch-update
                    client (agent-shell-anthropic-cli--text-update
                            "agent_message_chunk" text (map-elt client :message-id))))
               (let ((key (cons 'thinking (map-elt client :message-id))))
                 (unless (member key (map-elt client :streamed-messages))
                   (push key (alist-get :streamed-messages client))))
               (agent-shell-anthropic-cli--dispatch-update
                client (agent-shell-anthropic-cli--text-update "agent_thought_chunk" text))))))))))

(defun agent-shell-anthropic-cli--note-text (client message-id)
  "Record that CLIENT showed text of MESSAGE-ID in the current turn.
MESSAGE-ID is (ID . TEXT) for one block of a message that never streamed."
  (agent-shell-anthropic-cli--upgrade client)
  (map-put! client :turn-text t)
  (when (and message-id (not (member message-id (map-elt client :streamed-messages))))
    (map-put! client :streamed-messages (cons message-id (map-elt client :streamed-messages)))))

(defun agent-shell-anthropic-cli--text-update (kind text &optional message-id)
  "Return an ACP KIND chunk update carrying TEXT and optional MESSAGE-ID."
  `((sessionUpdate . ,kind)
    ,@(when message-id `((messageId . ,message-id)))
    (content . ((type . "text") (text . ,text)))))

;;; Tools

(defun agent-shell-anthropic-cli--tool-kind (name)
  "Return the ACP tool kind for Claude Code tool NAME."
  (pcase name
    ("Bash" "execute")
    ((or "Read" "NotebookRead") "read")
    ((or "Edit" "MultiEdit" "Write" "NotebookEdit") "edit")
    ((or "Grep" "Glob" "LS") "search")
    ((or "WebFetch" "WebSearch") "fetch")
    ((or "Task" "Agent" "TodoWrite" "AskUserQuestion") "think")
    ((or "ExitPlanMode" "EnterPlanMode") "switch_mode")
    (_ "other")))

(defun agent-shell-anthropic-cli--tool-title (name input)
  "Return a display title for tool NAME called with INPUT.
For example, a Read of /tmp/a.el is titled \"Read /tmp/a.el\"."
  (let ((detail (or (map-elt input 'description)
                    (map-elt input 'file_path)
                    (map-elt input 'notebook_path)
                    (map-elt input 'pattern)
                    (map-elt input 'url)
                    (map-elt input 'query)
                    (map-elt (seq-first (map-elt input 'questions)) 'question))))
    (if (and (stringp detail) (not (string-empty-p detail)))
        (format "%s %s" name detail)
      name)))

(defun agent-shell-anthropic-cli--tool-content (name input)
  "Return ACP content for tool NAME with INPUT: edit diffs or a plan."
  (let ((path (map-elt input 'file_path)))
    (pcase name
      ((guard (not (listp input))) nil)
      ("Edit" (when path
                `(((type . "diff") (path . ,path)
                   (oldText . ,(or (map-elt input 'old_string) ""))
                   (newText . ,(or (map-elt input 'new_string) ""))))))
      ("MultiEdit" (when path
                     (mapcar (lambda (edit)
                               `((type . "diff") (path . ,path)
                                 (oldText . ,(or (map-elt edit 'old_string) ""))
                                 (newText . ,(or (map-elt edit 'new_string) ""))))
                             (map-elt input 'edits))))
      ("Write" (when path
                 `(((type . "diff") (path . ,path) (oldText . nil)
                    (newText . ,(or (map-elt input 'content) ""))))))
      ("ExitPlanMode" (when-let* ((plan (map-elt input 'plan)))
                        `(((type . "content") (content . ((type . "text") (text . ,plan))))))))))

(defun agent-shell-anthropic-cli--render-tool-use (client block &optional uuid)
  "Render CLIENT's tool use BLOCK from assistant message UUID."
  (let ((id (map-elt block 'id))
        (name (map-elt block 'name))
        (input (map-elt block 'input)))
    (if (equal name "TodoWrite")
        (progn
          (puthash id t (map-elt client :hidden-tool-uses))
          (agent-shell-anthropic-cli--dispatch-update
           client `((sessionUpdate . "plan")
                    (entries . ,(mapcar (lambda (todo)
                                          `((content . ,(or (map-elt todo 'content) ""))
                                            (status . ,(or (map-elt todo 'status) "pending"))
                                            (priority . "medium")))
                                        (map-elt input 'todos))))))
      (remhash id (map-elt client :hidden-tool-uses))
      (puthash id `((:name . ,name) (:input . ,input) (:message-uuid . ,uuid)) (map-elt client :tool-uses))
      (agent-shell-anthropic-cli--dispatch-update
       client `((sessionUpdate . "tool_call")
                (toolCallId . ,id)
                (title . ,(agent-shell-anthropic-cli--tool-title name input))
                (kind . ,(agent-shell-anthropic-cli--tool-kind name))
                (status . "in_progress")
                (rawInput . ,(or input '()))
                (content . ,(or (agent-shell-anthropic-cli--tool-content name input) [])))))))

(defun agent-shell-anthropic-cli--tool-result-text (content)
  "Return tool result CONTENT, a string or block list, as text."
  (if (stringp content)
      content
    (mapconcat (lambda (block)
                 (pcase (map-elt block 'type)
                   ("text" (or (map-elt block 'text) ""))
                   ("image" "[Image]")
                   (_ "")))
               content "\n")))

(defun agent-shell-anthropic-cli--render-tool-result (client block)
  "Render CLIENT's tool_result BLOCK as an update of its tool call."
  (let* ((id (map-elt block 'tool_use_id))
         (tool (gethash id (map-elt client :tool-uses)))
         (failed (map-elt block 'is_error)))
    (remhash id (map-elt client :tool-uses))
    (unless (gethash id (map-elt client :hidden-tool-uses))
      (agent-shell-anthropic-cli--dispatch-update
       client `((sessionUpdate . "tool_call_update")
                (toolCallId . ,id)
                (status . ,(if failed "failed" "completed"))
                ;; A successful edit keeps its diff rather than the result text.
                ,@(unless (and (not failed)
                               (equal (agent-shell-anthropic-cli--tool-kind (map-elt tool :name)) "edit"))
                    `((content . (((type . "content")
                                   (content . ((type . "text")
                                               (text . ,(agent-shell-anthropic-cli--tool-result-text
                                                         (map-elt block 'content)))))))))))))
    (remhash id (map-elt client :hidden-tool-uses))))

(defun agent-shell-anthropic-cli--input-tokens (usage)
  "Return ACP input tokens from Claude USAGE, including cached input."
  (+ (or (map-elt usage 'input_tokens) 0)
     (or (map-elt usage 'cache_creation_input_tokens) 0)
     (or (map-elt usage 'cache_read_input_tokens) 0)))

(defun agent-shell-anthropic-cli--context-tokens (usage)
  "Return the context window tokens an API call with USAGE occupied."
  (+ (agent-shell-anthropic-cli--input-tokens usage)
     (or (map-elt usage 'output_tokens) 0)))

(defun agent-shell-anthropic-cli--handle-assistant (client message)
  "Render CLIENT's tool calls from assistant MESSAGE.
Text and thinking were already rendered from stream events."
  (unless (agent-shell-anthropic-cli--drop-output-p client message)
    (when-let* ((usage (map-nested-elt message '(message usage))))
      (map-put! client :context-used (agent-shell-anthropic-cli--context-tokens usage))))
  (unless (agent-shell-anthropic-cli--drop-output-p client message)
    (agent-shell-anthropic-cli--retract-tools
     client (map-elt message 'supersedes) (map-nested-elt message '(message content)))
    (let* ((id (map-nested-elt message '(message id)))
           (streamed (and id (member id (map-elt (agent-shell-anthropic-cli--upgrade client)
                                                 :streamed-messages)))))
      (dolist (block (map-nested-elt message '(message content)))
        (pcase (map-elt block 'type)
          ("tool_use" (agent-shell-anthropic-cli--render-tool-use client block (map-elt message 'uuid)))
          ("thinking"
           (when-let* ((text (map-elt block 'thinking))
                       ((stringp text)) ((not (string-empty-p text)))
                       ((not (member (cons 'thinking id) (map-elt client :streamed-messages))))
                       (key (list 'thinking id text))
                       ((not (member key (map-elt client :streamed-messages)))))
             (push key (alist-get :streamed-messages client))
             (agent-shell-anthropic-cli--dispatch-update
              client (agent-shell-anthropic-cli--text-update "agent_thought_chunk" text))))
          ("text"
           (cond
            ;; Synthetic messages (local command output) are not streamed.
            ((equal (map-nested-elt message '(message model)) "<synthetic>")
             (agent-shell-anthropic-cli--render-local-output client (map-elt block 'text)))
            ;; Without partial messages, as for a cached reply, the text
            ;; arrives only here.
            ((and (stringp (map-elt block 'text))
                  (not (string-empty-p (map-elt block 'text)))
                  (not streamed)
                  (not (and id (member (cons id (map-elt block 'text))
                                       (map-elt client :streamed-messages)))))
             ;; Claude Code sends each block as a message with the same ID,
             ;; so record the block rather than the whole message.
             (agent-shell-anthropic-cli--note-text
              client (and id (cons id (map-elt block 'text))))
             (agent-shell-anthropic-cli--dispatch-update
              client (agent-shell-anthropic-cli--text-update
                      "agent_message_chunk" (map-elt block 'text) id))))))))))

(defun agent-shell-anthropic-cli--handle-user (client message)
  "Handle CLIENT's user MESSAGE: steer echoes and tool results."
  (if (map-elt message 'isReplay)
      (let ((content (map-nested-elt message '(message content))))
        (if (gethash (map-elt message 'uuid) (map-elt client :steers))
            (agent-shell-anthropic-cli--accept-steer client (map-elt message 'uuid))
          (when (and (stringp content) (string-search "<local-command-stdout>" content)
                     (not (agent-shell-anthropic-cli--drop-output-p client message)))
            (agent-shell-anthropic-cli--render-local-output client content))))
    (unless (agent-shell-anthropic-cli--drop-output-p client message)
      (let ((content (map-nested-elt message '(message content))))
        (when (listp content)
          (dolist (block content)
            (when (equal (map-elt block 'type) "tool_result")
              (agent-shell-anthropic-cli--render-tool-result client block))))))))

;;; Turns

(defun agent-shell-anthropic-cli--prompt-response (stop-reason result)
  "Return an ACP prompt response with STOP-REASON and RESULT's usage."
  (let ((usage (map-elt result 'usage)))
    `((stopReason . ,stop-reason)
      (usage . ((inputTokens . ,(agent-shell-anthropic-cli--input-tokens usage))
                (outputTokens . ,(map-elt usage 'output_tokens))
                (cachedReadTokens . ,(map-elt usage 'cache_read_input_tokens))
                (cachedWriteTokens . ,(map-elt usage 'cache_creation_input_tokens))
                ,@(when-let* ((thought (map-nested-elt usage '(output_tokens_details thinking_tokens))))
                    `((thoughtTokens . ,thought)))
                (totalTokens . ,(agent-shell-anthropic-cli--context-tokens usage)))))))

(defun agent-shell-anthropic-cli--report-usage (client result)
  "Report CLIENT's context window use and cumulative cost after RESULT."
  (let ((size (seq-max (cons 0 (delq nil (mapcar (lambda (entry) (map-elt (cdr entry) 'contextWindow))
                                                 (map-elt result 'modelUsage))))))
        (used (map-elt client :context-used))
        (cost (map-elt result 'total_cost_usd)))
    (when (or (and used (> size 0)) (numberp cost))
      (agent-shell-anthropic-cli--dispatch-update
       client `((sessionUpdate . "usage_update")
                ,@(when (and used (> size 0)) `((used . ,used) (size . ,size)))
                ,@(when (numberp cost) `((cost . ((amount . ,cost) (currency . "USD"))))))))))

(defun agent-shell-anthropic-cli--settle (client callback-key value &rest args)
  "Finish CLIENT's pending prompt with its CALLBACK-KEY callback on VALUE and ARGS."
  (when-let* ((prompt (map-elt client :pending-prompt)))
    (map-put! client :pending-prompt nil)
    (apply #'agent-shell-anthropic-cli--finish client prompt callback-key value args)))

(defun agent-shell-anthropic-cli--finish (client prompt callback-key value &rest args)
  "Reset CLIENT's turn state, then finish detached PROMPT.
Call PROMPT's CALLBACK-KEY callback with VALUE and ARGS."
  (map-put! client :local-output nil)
  (agent-shell-anthropic-cli--upgrade client)
  (map-put! client :streamed-messages nil)
  (map-put! client :turn-text nil)
  ;; A foreground task cannot outlive the turn whose tool call it blocked.
  (clrhash (map-elt client :foreground-tasks))
  (clrhash (map-elt client :tool-uses))
  (clrhash (map-elt client :hidden-tool-uses))
  (when-let* ((callback (map-elt prompt callback-key)))
    (apply #'agent-shell-anthropic-cli--call-with-buffer client callback value args)))

(defun agent-shell-anthropic-cli--result-end (result)
  "Return how RESULT ends a turn: (stop STOP-REASON) or (error MESSAGE).
Mirrors the Claude ACP adapter's `resultEnd'."
  (let ((subtype (map-elt result 'subtype))
        (max-tokens (equal (map-elt result 'stop_reason) "max_tokens"))
        (message (seq-find (lambda (text) (and (stringp text) (not (string-blank-p text))))
                           (list (string-join (map-elt result 'errors) ", ")
                                 (map-elt result 'result)
                                 (when-let* ((status (map-elt result 'api_error_status)))
                                   (format "Claude API error (HTTP %s)" status))))))
    (unless message
      (setq message (format "Claude Code turn failed: %s" subtype)))
    (cond
     ((member (map-elt result 'terminal_reason) '("aborted_streaming" "aborted_tools"))
      '(stop "cancelled"))
     ((equal (map-elt result 'stop_reason) "refusal") '(stop "refusal"))
     ((member subtype '("success" "error_during_execution"))
      (cond (max-tokens '(stop "max_tokens"))
            ((map-elt result 'is_error) (list 'error message))
            (t '(stop "end_turn"))))
     ((map-elt result 'is_error) (list 'error message))
     (t '(stop "max_turn_requests")))))

(defun agent-shell-anthropic-cli--handle-result (client result)
  "Settle CLIENT's turn when RESULT answers every message it is waiting for.
A steer at priority now aborts the running cycle, whose result names only
the earlier message, so the turn waits for the result naming the steer.
Older Claude Code without message names settles on the first result."
  (agent-shell-anthropic-cli--upgrade client)
  ;; After a reset, the result can be the first message naming the new session.
  (when (and (map-elt client :session-reset)
             (not (map-elt result 'parent_tool_use_id)))
    (agent-shell-anthropic-cli--adopt-session client (map-elt result 'session_id)))
  (when (and (agent-shell-anthropic-cli--session-message-p client result)
             (not (map-elt result 'parent_tool_use_id)))
    (agent-shell-anthropic-cli--report-usage client result)
    (dolist (denial (map-elt result 'permission_denials))
      (agent-shell-anthropic-cli--permission-denied client denial))
    (agent-shell-anthropic-cli--persist-pending-name client)
    ;; Claude Code reports idle after each result, possibly much later.
    (map-put! client :owed-idles (1+ (map-elt client :owed-idles)))
    (let ((named (or (map-elt result 'user_message_uuids)
                     (when-let* ((uuid (map-elt result 'user_message_uuid)))
                       (list uuid))))
          (draining (map-elt client :draining-cancelled)))
      ;; A cancelled generation ends at its own result.  An unnamed result
      ;; is its result too; a result naming newer messages shows it ended.
      (when draining
        (map-put! client :draining-cancelled nil))
      (unless (and draining (or (null named) (seq-intersection named draining)))
        (agent-shell-anthropic-cli--answer-result client result named)))))

(defun agent-shell-anthropic-cli--answer-result (client result named)
  "Settle CLIENT's pending prompt if RESULT, naming messages NAMED, ends it."
  (progn
    (unless (map-elt result 'is_error)
      (clrhash (map-elt (agent-shell-anthropic-cli--upgrade client) :blocked-limits)))
    (when-let* ((prompt (map-elt client :pending-prompt)))
      (let* ((waiting (map-elt prompt :waiting))
             (autonomous (member (map-nested-elt result '(origin kind))
                                 agent-shell-anthropic-cli--autonomous-origins)))
        (setq waiting
              (cond
               ;; A cycle Claude Code started itself (a background task
               ;; notification, for example) answers no prompt unless it names one.
               ((and autonomous (not (seq-intersection waiting named))) waiting)
               (named (seq-difference waiting named))
               ;; An unnamed error while a steer awaits its echo ends only the
               ;; cycle the steer interrupted.
               ((and (map-elt result 'is_error)
                     (> (hash-table-count (map-elt client :steers)) 0))
                waiting)
               (t nil)))
        (map-put! prompt :waiting waiting)
        (unless waiting
          ;; A reply that never streamed, such as a cached one, is the result.
          (when-let* (((not (map-elt client :turn-text)))
                      ((not (map-elt result 'is_error)))
                      (text (map-elt result 'result))
                      ((stringp text))
                      ((not (string-empty-p (string-trim text)))))
            (agent-shell-anthropic-cli--dispatch-update
             client (agent-shell-anthropic-cli--text-update "agent_message_chunk" text)))
          (pcase (agent-shell-anthropic-cli--result-end result)
            (`(error ,message)
             (agent-shell-anthropic-cli--settle
              client :on-failure (agent-shell-anthropic-cli--make-error message) result)
             (when-let* ((limit (agent-shell-anthropic-cli--usage-limit client result)))
               (agent-shell-anthropic-cli--call-with-buffer
                client (lambda ()
                         (agent-shell--emit-event :event 'usage-limited
                                                  :data (list (cons :resets-at (car limit))))))))
            (`(stop ,reason)
             (agent-shell-anthropic-cli--settle
              client :on-success (agent-shell-anthropic-cli--prompt-response reason result)))))))))

(defun agent-shell-anthropic-cli--translate-prompt (blocks)
  "Translate ACP prompt BLOCKS into Anthropic message content blocks."
  (delq nil
        (mapcar
         (lambda (block)
           (pcase (map-elt block 'type)
             ("text" `((type . "text") (text . ,(or (map-elt block 'text) ""))))
             ("image"
              (when (map-elt block 'data)
                `((type . "image")
                  (source . ((type . "base64")
                             (media_type . ,(or (map-elt block 'mimeType) "image/png"))
                             (data . ,(map-elt block 'data)))))))
             ("resource_link"
              (let ((uri (map-elt block 'uri)))
                `((type . "text")
                  (text . ,(if (string-prefix-p "file://" uri)
                               (concat "@" (url-unhex-string (string-remove-prefix "file://" uri)))
                             uri)))))
             ("resource"
              (when-let* ((text (map-nested-elt block '(resource text))))
                `((type . "text") (text . ,text))))))
         (append blocks nil))))

(defun agent-shell-anthropic-cli--write-user (client uuid content &optional priority)
  "Write user CONTENT named UUID to CLIENT with optional PRIORITY."
  (progn
    (agent-shell-anthropic-cli--write
     client `((type . "user")
              (message . ((role . "user") (content . ,(vconcat content))))
              (parent_tool_use_id . :null)
              (session_id . ,(map-elt client :session-id))
              (uuid . ,uuid)
              (origin . ((kind . "human")))
              ,@(when priority `((priority . ,priority)))))
    uuid))

(defun agent-shell-anthropic-cli--prompt (client params buffer on-success on-failure)
  "Start a turn on CLIENT for ACP prompt PARAMS in BUFFER.
Call ON-SUCCESS with the prompt response or ON-FAILURE with an error.
If Claude Code exited since the last turn, resume the session first."
  (cond
   ((map-elt client :pending-prompt)
    (funcall on-failure (agent-shell-anthropic-cli--make-error "A prompt is already in progress") nil))
   ((and (not (agent-shell-anthropic-cli--started-p client))
         (map-elt client :launch)
         (not (map-elt client :shutting-down)))
    (agent-shell-anthropic-cli--restart
     client
     (lambda () (agent-shell-anthropic-cli--prompt client params buffer on-success on-failure))
     on-failure))
   (t
    ;; A cancelled generation still draining keeps its own messages, so its
    ;; late result cannot settle this turn.
    ;; Register the prompt before writing it: output, including its
    ;; result, can be handled while a long write is in progress.
    (let* ((uuid (agent-shell-anthropic-cli--uuid))
           (prompt `((:waiting . (,uuid)) (:buffer . ,buffer)
                     (:on-success . ,on-success) (:on-failure . ,on-failure))))
      (agent-shell-anthropic-cli--upgrade client)
      (map-put! client :pending-prompt prompt)
      (map-put! client :streamed-messages nil)
      (map-put! client :turn-text nil)
      (clrhash (map-elt client :permission-denials))
      (condition-case err
          (agent-shell-anthropic-cli--write-user
           client uuid (agent-shell-anthropic-cli--translate-prompt (map-elt params 'prompt)))
        (error
         (when (eq (map-elt client :pending-prompt) prompt)
           (map-put! client :pending-prompt nil)
           (funcall on-failure (agent-shell-anthropic-cli--make-error (error-message-string err)) nil))))))))

(defun agent-shell-anthropic-cli--restart (client on-success on-failure)
  "Start Claude Code again for CLIENT's session, keeping the user's choices.
Call ON-SUCCESS with no arguments or ON-FAILURE with an error."
  (agent-shell-anthropic-cli--call-error-handlers client "Restarting Claude Code")
  (let* ((launch (map-elt client :launch))
         (session-id (map-elt client :session-id))
         (model (map-elt client :chosen-model-id))
         (mode (map-elt client :current-mode-id))
         (effort (map-elt client :effort))
         (fork-source (map-elt client :fork-source))
         (args (cond
                ((agent-shell-anthropic-cli--transcript-file client session-id (map-elt launch :cwd))
                 (list "--resume" session-id))
                ;; A fork that never finished a turn is still only its source.
                (fork-source
                 (list "--resume" fork-source "--fork-session" "--session-id" session-id))
                ;; A session that never finished a turn has no transcript to resume.
                (t (list "--session-id" session-id)))))
    (agent-shell-anthropic-cli--open-session
     client (map-elt launch :params) args
     (lambda (_response)
       ;; A new process starts from the defaults.  The prompt waits for the
       ;; user's settings, and a permission mode that cannot be restored
       ;; fails it rather than run it in another mode.
       (let ((remaining 1)
             (failed nil))
         (cl-flet ((done () (when (and (not failed) (zerop (cl-decf remaining)))
                              (funcall on-success)))
                   (fail (error &rest _)
                     (unless failed
                       (setq failed t)
                       (funcall on-failure error nil)))
                   (warn (what)
                     (lambda (&rest _)
                       (agent-shell-anthropic-cli--call-error-handlers
                        client (format "Could not restore the %s after restarting Claude Code" what)))))
           (when model
             (cl-incf remaining)
             (agent-shell-anthropic-cli--control
              client `((subtype . "set_model") (model . ,model))
              :on-success (lambda (_) (map-put! client :current-model-id model) (done))
              :on-failure (lambda (&rest args) (apply (warn "model") args) (done))))
           (when mode
             (cl-incf remaining)
             (agent-shell-anthropic-cli--change-mode
              client mode (lambda (_) (done)) #'fail))
           (when effort
             (cl-incf remaining)
             (agent-shell-anthropic-cli--set-effort
              client effort (lambda (&rest _) (done))
              (lambda (&rest args) (apply (warn "effort") args) (done))))
           (done))))
     on-failure)))

(defun agent-shell-anthropic-cli--set-or-defer (client request apply on-success on-failure)
  "Send control REQUEST to CLIENT, then APPLY the change and call ON-SUCCESS.
While Claude Code is stopped between turns, APPLY the change at once;
the restart for the next prompt sends it.  ON-FAILURE gets errors."
  (cond
   ((agent-shell-anthropic-cli--started-p client)
    (agent-shell-anthropic-cli--control
     client request
     :on-success (lambda (response) (funcall apply) (funcall on-success response))
     :on-failure on-failure))
   ((and (map-elt client :launch) (not (map-elt client :shutting-down)))
    (funcall apply)
    (funcall on-success nil))
   (t
    (funcall on-failure (agent-shell-anthropic-cli--make-error "Claude Code is not running") nil))))

(defun agent-shell-anthropic-cli--change-mode (client mode on-success on-failure)
  "Request permission MODE for CLIENT and check its accepted mode.
Call ON-SUCCESS after acknowledgement, or ON-FAILURE if Claude Code
kept another mode.  For example, a request for auto can return default
when automatic permissions are unavailable."
  (let ((accept (lambda (response)
                  (let ((actual (or (map-elt response 'mode) mode)))
                    (agent-shell-anthropic-cli--set-mode client actual)
                    (if (equal (map-elt client :current-mode-id)
                               (agent-shell-anthropic-cli--canonical-mode mode))
                        (funcall on-success response)
                      (funcall on-failure
                               (agent-shell-anthropic-cli--make-error
                                (format "Claude Code kept permission mode %s instead of %s"
                                        (map-elt client :current-mode-id) mode))
                               response))))))
    (if (agent-shell-anthropic-cli--started-p client)
        (agent-shell-anthropic-cli--control
         client `((subtype . "set_permission_mode") (mode . ,mode))
         :on-success accept :on-failure on-failure)
      (agent-shell-anthropic-cli--set-or-defer
       client `((subtype . "set_permission_mode") (mode . ,mode))
       #'ignore accept on-failure))))

(defun agent-shell-anthropic-cli-interrupt (client)
  "Interrupt CLIENT's running turn and resolve its prompt as cancelled.
The prompt is detached before the interrupt is written, so output read
during the write drains it without settling anything, and completed
only after: completion can send the next queued prompt, which the
interrupt must neither cancel nor be mistaken for."
  (when-let* ((prompt (map-elt client :pending-prompt)))
    (let ((steers (hash-table-keys (map-elt client :steers)))
          (started (agent-shell-anthropic-cli--started-p client)))
      (map-put! client :pending-prompt nil)
      ;; The cancelled cycle still streams until its own result arrives.
      (map-put! client :draining-cancelled
                (and started (seq-uniq (append (map-elt prompt :waiting) steers))))
      (agent-shell-anthropic-cli--withdraw-questions client)
      (if (not started)
          (agent-shell-anthropic-cli--fail-steers client)
        ;; Queued steers would otherwise run after the interrupt.
        (condition-case nil
            (agent-shell-anthropic-cli--control
             client '((subtype . "interrupt") (cancel_queued . t))
             :on-success (lambda (response)
                           (agent-shell-anthropic-cli--resolve-interrupted-steers
                            client steers response))
             :on-failure (lambda (&rest _)
                           (agent-shell-anthropic-cli--resolve-interrupted-steers
                            client steers nil)))
          (error (agent-shell-anthropic-cli--fail-steers client))))
      (agent-shell-anthropic-cli--finish
       client prompt :on-success (agent-shell-anthropic-cli--prompt-response "cancelled" nil)))))

(defun agent-shell-anthropic-cli--resolve-interrupted-steers (client uuids response)
  "Resolve CLIENT's steers UUIDS outstanding at an interrupt from its RESPONSE.
Only steers the receipt says were cancelled are offered again: one whose
fate is unknown may already be running, and sending it twice is worse
than not at all."
  (let ((cancelled (map-elt response 'cancelled))
        (queued (map-elt response 'still_queued)))
    (dolist (uuid uuids)
      (when-let* ((event (gethash uuid (map-elt client :steers))))
        (cond
         ((member uuid queued))
         ((member uuid cancelled)
          (remhash uuid (map-elt client :steers))
          (when-let* ((fallback (map-elt event :fallback)))
            (funcall fallback)))
         (t (agent-shell-anthropic-cli--accept-steer client uuid)))))))

;;; Steering

(defun agent-shell-anthropic-cli--accept-steer (client uuid)
  "Acknowledge CLIENT's steer UUID once Claude Code has taken it in."
  (when-let* ((event (gethash uuid (map-elt client :steers))))
    (remhash uuid (map-elt client :steers))
    (agent-shell--active-input-accepted event)
    (when-let* ((on-success (map-elt event :on-success)))
      (funcall on-success))))

(defun agent-shell-anthropic-cli--fail-steers (client &optional steers)
  "Report CLIENT's unacknowledged STEERS as not delivered.
STEERS defaults to all of CLIENT's outstanding steers."
  (let ((steers (or steers (map-elt client :steers)))
        events)
    (maphash (lambda (_uuid event) (push event events)) steers)
    (clrhash steers)
    (dolist (event events)
      (when-let* ((fallback (map-elt event :fallback)))
        (funcall fallback)))))

;;;###autoload
(defun agent-shell-anthropic-cli-handle-busy-prompt (event)
  "Steer busy-prompt EVENT into the running Claude Code turn.
Return non-nil when the prompt was sent.  It is acknowledged once Claude
Code replays it; a turn that ends first calls the fallback."
  (when-let* ((state (map-elt event :state))
              (client (map-elt state :client))
              ((agent-shell-anthropic-cli-client-p client))
              ((agent-shell-anthropic-cli--upgrade client))
              (prompt (map-elt client :pending-prompt))
              ((not (map-elt client :draining-cancelled)))
              (text (map-elt event :prompt)))
    (let ((uuid (agent-shell-anthropic-cli--uuid)))
      ;; Register the steer before writing it: its echo or the turn's
      ;; result can be handled while a long write is in progress.
      (puthash uuid event (map-elt client :steers))
      (map-put! prompt :waiting (append (map-elt prompt :waiting) (list uuid)))
      (condition-case nil
          (progn
            (agent-shell-anthropic-cli--write-user
             client uuid
             (agent-shell-anthropic-cli--translate-prompt
              (agent-shell--build-content-blocks text))
             ;; An interrupting steer would cancel an open permission or question.
             (if (agent-shell-anthropic-cli--awaiting-user-p client) "later" "now"))
            t)
        (error
         (remhash uuid (map-elt client :steers))
         (map-put! prompt :waiting (delete uuid (map-elt prompt :waiting)))
         nil)))))

;;; Permissions

(defun agent-shell-anthropic-cli--handle-control-request (client message exact)
  "Answer CLIENT's control request MESSAGE from Claude Code.
EXACT is the same message decoded with its JSON shape preserved, for
values sent back to Claude Code."
  (let* ((request-id (map-elt message 'request_id))
         (request (map-elt message 'request))
         (exact-request (map-elt exact 'request)))
    (pcase (map-elt request 'subtype)
      ("can_use_tool"
       (cond
        ((not (equal (map-elt request 'tool_name) "AskUserQuestion"))
         (agent-shell-anthropic-cli--request-permission client request-id request exact-request))
        ((seq-some (lambda (question) (stringp (map-elt question 'question)))
                   (map-nested-elt request '(input questions)))
         (agent-shell-anthropic-cli--show-questions client request-id request exact-request))
        (t
         (agent-shell-anthropic-cli--respond
          client request-id
          '((behavior . "deny") (message . "AskUserQuestion called with no valid questions."))))))
      ("elicitation"
       (puthash request-id (map-elt client :process) (agent-shell-anthropic-cli--pending-forms client))
       (run-at-time 0 nil #'agent-shell-anthropic-cli--answer-elicitation client request-id request))
      (subtype
       (agent-shell-anthropic-cli--respond-error
        client request-id (format "Unsupported control request: %s" subtype))))))

(defun agent-shell-anthropic-cli--request-permission (client request-id request exact-request)
  "Ask CLIENT's shell to approve tool permission REQUEST-ID with REQUEST.
EXACT-REQUEST keeps the JSON shape of the input and suggestions."
  (let* ((name (map-elt request 'tool_name))
         (input (map-elt request 'input))
         ;; No lasting rule when the user's own ask rule forced this prompt,
         ;; or when Claude Code says its rule would allow more than this call.
         (suggestions (unless (or (map-elt request 'matched_ask_rule)
                                  (eq (map-elt request 'suppress_always_allow_rule) t))
                        (map-elt request 'permission_suggestions)))
         (plan (equal name "ExitPlanMode")))
    (puthash request-id `((:name . ,name)
                          (:tool-call-id . ,(or (map-elt request 'tool_use_id) request-id))
                          (:input . ,(map-elt exact-request 'input))
                          (:suggestions . ,(and suggestions
                                                (map-elt exact-request 'permission_suggestions))))
             (map-elt client :pending-permissions))
    (let ((translated
           `((id . ,request-id)
             (method . "session/request_permission")
             (params . ((sessionId . ,(map-elt client :session-id))
                        (toolCall . ((toolCallId . ,(or (map-elt request 'tool_use_id) request-id))
                                     (title . ,(cond
                                                (plan "Ready to code?")
                                                ((map-elt request 'title))
                                                (t (agent-shell-anthropic-cli--tool-title name input))))
                                     (kind . ,(agent-shell-anthropic-cli--tool-kind name))
                                     (status . "pending")
                                     (rawInput . ,(or input '()))
                                     ,@(when-let* ((content (agent-shell-anthropic-cli--tool-content name input)))
                                         `((content . ,content)))))
                        (options
                         . ,(if plan
                                (mapcar (pcase-lambda (`(,id ,kind ,label ,_mode))
                                          `((kind . ,kind) (name . ,label) (optionId . ,id)))
                                        agent-shell-anthropic-cli--plan-options)
                              `(((kind . "allow_once") (name . "Allow") (optionId . "allow"))
                                ,@(when suggestions
                                    '(((kind . "allow_always") (name . "Always allow")
                                       (optionId . "allow_always"))))
                                ((kind . "reject_once") (name . "Deny") (optionId . "deny"))))))))))
      (dolist (handler (map-elt client :request-handlers))
        (agent-shell-anthropic-cli--call-with-buffer client handler translated)))))

(defun agent-shell-anthropic-cli--withdraw-permission (client request-id pending)
  "Close the shell's row for CLIENT's permission REQUEST-ID with PENDING data.
Claude Code withdrew it, so nothing is sent back."
  (when-let* ((buffer (map-elt client :context-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'agent-shell-mode)
                 (fboundp 'agent-shell--send-permission-response))
        (ignore-errors
          (agent-shell--send-permission-response
           :client client :request-id request-id :cancelled t
           :state agent-shell--state :tool-call-id (map-elt pending :tool-call-id)))))))

(defun agent-shell-anthropic-cli--answer-permission (client request-id option-id cancelled)
  "Send CLIENT's decision OPTION-ID or CANCELLED for permission REQUEST-ID."
  (when-let* ((pending (gethash request-id (map-elt client :pending-permissions))))
    (remhash request-id (map-elt client :pending-permissions))
    (let ((plan-mode (nth 3 (assoc option-id agent-shell-anthropic-cli--plan-options))))
      (agent-shell-anthropic-cli--respond
       client request-id
       (cond
        ((and (not cancelled) plan-mode (equal (map-elt pending :name) "ExitPlanMode"))
         `((behavior . "allow")
           (updatedInput . ,(or (map-elt pending :input) '()))
           (updatedPermissions . [((type . "setMode") (mode . ,plan-mode) (destination . "session"))])))
        ((and (not cancelled) (member option-id '("allow" "allow_always")))
         `((behavior . "allow")
           (updatedInput . ,(or (map-elt pending :input) '()))
           ,@(when-let* (((equal option-id "allow_always"))
                         (suggestions (map-elt pending :suggestions)))
               `((updatedPermissions . ,suggestions)))))
        (t
         `((behavior . "deny")
           (message . ,(if cancelled "The user cancelled this tool call" "The user denied this tool call"))
           ,@(when cancelled '((interrupt . t)))))))
      (when (and (not cancelled) plan-mode (equal (map-elt pending :name) "ExitPlanMode"))
        (agent-shell-anthropic-cli--set-mode client plan-mode)))))

;;; Questions

(defvar-local agent-shell-anthropic-cli--question-context nil
  "Claude question context owned by the current question buffer.")

(defvar agent-shell-anthropic-cli-question-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") #'agent-shell-anthropic-cli-question-answer)
    (define-key map (kbd "q") #'agent-shell-anthropic-cli-question-dismiss)
    map)
  "Keymap for Claude questions.")

(define-derived-mode agent-shell-anthropic-cli-question-mode special-mode "Claude Questions"
  "Read Claude's questions; use `a' to answer or `q' to dismiss them.")

(defun agent-shell-anthropic-cli-question-answer ()
  "Answer the questions in the current question buffer."
  (interactive)
  (unless agent-shell-anthropic-cli--question-context
    (user-error "No Claude question in this buffer"))
  (agent-shell-anthropic-cli--answer-questions agent-shell-anthropic-cli--question-context))

(defun agent-shell-anthropic-cli-question-dismiss ()
  "Dismiss the current questions; Claude continues without answers."
  (interactive)
  (unless agent-shell-anthropic-cli--question-context
    (user-error "No Claude question in this buffer"))
  (agent-shell-anthropic-cli--send-answers agent-shell-anthropic-cli--question-context nil))

(defun agent-shell-anthropic-cli--question-prompt (question)
  "Return a minibuffer prompt for QUESTION."
  (let ((header (map-elt question 'header))
        (text (or (map-elt question 'question) "Answer")))
    (if (and (stringp header) (not (string-empty-p header)))
        (format "%s: %s " header text)
      (format "%s " text))))

(defun agent-shell-anthropic-cli--join-answers (items)
  "Join multi-select answer ITEMS the way Claude Code reads them back.
Items containing a comma-space or a double quote are JSON-quoted."
  (mapconcat (lambda (item)
               (if (or (string-search ", " item) (string-search "\"" item))
                   (json-serialize item)
                 item))
             items ", "))

(defun agent-shell-anthropic-cli--read-question (question)
  "Read the user's non-empty answer to QUESTION from the minibuffer.
The answer may be one of the options, an option followed by the user's
own words, or entirely the user's own text: Claude reads it as written."
  (let* ((options (seq-filter (lambda (option) (stringp (map-elt option 'label)))
                              (map-elt question 'options)))
         (labels (mapcar (lambda (option) (map-elt option 'label)) options))
         (prompt (concat agent-shell-ui--question-prefix
                         (agent-shell-anthropic-cli--question-prompt question)))
         (completion-extra-properties
          `(:annotation-function
            ,(lambda (candidate)
               (when-let* ((option (seq-find (lambda (option) (equal candidate (map-elt option 'label)))
                                             options))
                           (description (map-elt option 'description))
                           ((not (string-empty-p description))))
                 (concat "  " description)))))
         answer)
    (while (string-empty-p (string-trim (or answer "")))
      (setq answer
            (cond
             ((null labels) (read-string prompt))
             ((map-elt question 'multiSelect)
              ;; Labels may contain commas, so separate choices with semicolons then.
              (let* ((semicolons (seq-some (lambda (label) (string-search "," label)) labels))
                     (crm-separator (if semicolons "[ \t]*;[ \t]*" crm-separator)))
                (agent-shell-anthropic-cli--join-answers
                 (seq-remove #'string-empty-p
                             (mapcar #'string-trim
                                     (completing-read-multiple
                                      (format "%s(%s-separated, any text allowed) "
                                              prompt (if semicolons "semicolon" "comma"))
                                      labels))))))
             (t (completing-read (concat prompt "(pick or type your own) ") labels nil nil)))))
    (string-trim answer)))

(defun agent-shell-anthropic-cli--question-buffer-killed ()
  "Dismiss the questions of a question buffer killed while still open."
  (when-let* ((context agent-shell-anthropic-cli--question-context)
              ((memq (map-elt context :status) '(pending answering))))
    (setf (map-elt context :buffer) nil)
    (agent-shell-anthropic-cli--send-answers context nil)))

(defun agent-shell-anthropic-cli--show-questions (client request-id request exact-request)
  "Pop up CLIENT's AskUserQuestion REQUEST-ID with REQUEST and prompt for answers.
EXACT-REQUEST keeps the JSON shape of the tool input sent back."
  (let* ((questions (map-nested-elt request '(input questions)))
         (shell (map-elt client :context-buffer))
         (source (agent-shell-ui--question-source shell "Claude"))
         (buffer (generate-new-buffer (format "*Claude questions: %s*" source)))
         (context (list (cons :client client)
                        (cons :buffer buffer)
                        (cons :request-id request-id)
                        (cons :questions questions)
                        (cons :input (map-elt exact-request 'input))
                        (cons :status 'pending))))
    (puthash request-id context (map-elt client :async-questions))
    (with-current-buffer buffer
      (agent-shell-anthropic-cli-question-mode)
      (setq-local agent-shell-anthropic-cli--question-context context)
      (add-hook 'kill-buffer-hook #'agent-shell-anthropic-cli--question-buffer-killed nil t)
      (let ((inhibit-read-only t))
        (insert (propertize source 'face 'bold) "\n\n")
        (dolist (question questions)
          (when-let* ((header (map-elt question 'header)))
            (insert (propertize header 'face 'bold) "\n"))
          (insert (or (map-elt question 'question) "") "\n")
          (dolist (option (map-elt question 'options))
            (insert "  - " (or (map-elt option 'label) ""))
            (when-let* ((description (map-elt option 'description))
                        ((not (string-empty-p description))))
              (insert ": " description))
            (insert "\n"))
          (when (map-elt question 'multiSelect)
            (insert "  (Select one or more)\n"))
          (insert "\n"))
        (insert-text-button "Answer (a)" 'follow-link t
                            'action (lambda (_button) (agent-shell-anthropic-cli-question-answer)))
        (insert "  ")
        (insert-text-button "Dismiss (q)" 'follow-link t
                            'action (lambda (_button) (agent-shell-anthropic-cli-question-dismiss)))
        (goto-char (point-min))))
    (display-buffer buffer)
    (force-mode-line-update t)
    (run-hook-with-args 'agent-shell-anthropic-cli-question-hook context)
    ;; Prompt right away unless another minibuffer is in use; the buffer
    ;; keeps the questions answerable after a quit either way.
    (run-at-time 0 nil (lambda ()
                         (when (and (eq (map-elt context :status) 'pending)
                                    (not (active-minibuffer-window)))
                           (condition-case nil
                               (agent-shell-anthropic-cli--answer-questions context)
                             (quit nil)))))
    context))

(defun agent-shell-anthropic-cli--answer-questions (context)
  "Read answers for question CONTEXT and send them to Claude Code.
Quitting leaves the questions pending in their buffer."
  (unless (eq (map-elt context :status) 'pending)
    (user-error "These questions are already answered or closed"))
  (setf (map-elt context :status) 'answering)
  (let ((enable-recursive-minibuffers t)
        (agent-shell-ui--question-prefix
         (agent-shell-ui--make-question-prefix (map-nested-elt context '(:client :context-buffer)) "Claude"))
        answers)
    (unwind-protect
        (progn
          (dolist (question (map-elt context :questions))
            (push (cons (intern (or (map-elt question 'question) ""))
                        (agent-shell-anthropic-cli--read-question question))
                  answers))
          (agent-shell-anthropic-cli--send-answers context (nreverse answers)))
      (when (eq (map-elt context :status) 'answering)
        (setf (map-elt context :status) 'pending)
        (force-mode-line-update t)))))

(defun agent-shell-anthropic-cli--send-answers (context answers)
  "Send ANSWERS, an alist keyed by question text, for question CONTEXT.
No ANSWERS dismisses the questions, which Claude reads as declined."
  (when (memq (map-elt context :status) '(pending answering))
    (let ((client (map-elt context :client)))
      (agent-shell-anthropic-cli--respond
       client (map-elt context :request-id)
       `((behavior . "allow")
         (updatedInput . ((answers . ,answers)
                          ,@(assq-delete-all 'answers
                                             (copy-alist (and (listp (map-elt context :input))
                                                              (map-elt context :input))))))))
      (agent-shell-anthropic-cli--close-question context (if answers 'answered 'dismissed)))))

(defun agent-shell-anthropic-cli--close-question (context status)
  "Mark question CONTEXT with STATUS and remove its buffer."
  (setf (map-elt context :status) status)
  (remhash (map-elt context :request-id) (map-elt (map-elt context :client) :async-questions))
  (when (buffer-live-p (map-elt context :buffer))
    (kill-buffer (map-elt context :buffer)))
  (force-mode-line-update t))

(defun agent-shell-anthropic-cli--withdraw-questions (client)
  "Close CLIENT's open questions, which no longer have a turn to answer."
  (dolist (context (hash-table-values (map-elt client :async-questions)))
    (agent-shell-anthropic-cli--close-question context 'withdrawn)))

;;; MCP elicitation

(defun agent-shell-anthropic-cli--read-form-field (server name schema required)
  "Read form field NAME with SCHEMA for MCP SERVER; REQUIRED disallows skipping.
Return the value, or nil when an optional field is left empty."
  (let* ((title (or (map-elt schema 'title) name))
         (description (map-elt schema 'description))
         (prompt (format "%s %s%s%s: " server title (if required "" " (optional)")
                         (if (and (stringp description) (not (string-empty-p description)))
                             (format " - %s" description)
                           "")))
         (choices (or (map-elt schema 'enum)
                      (map-elt (map-elt schema 'items) 'enum)))
         value)
    (while (null value)
      (let ((text (pcase (map-elt schema 'type)
                    ("boolean" (if (y-or-n-p prompt) "true" "false"))
                    ("array" (string-join (completing-read-multiple prompt choices nil t) ","))
                    (_ (if choices (completing-read prompt choices nil t) (read-string prompt))))))
        (setq value
              (cond
               ((string-empty-p text) (if required nil :skip))
               ((equal (map-elt schema 'type) "boolean") (if (equal text "true") t :json-false))
               ((member (map-elt schema 'type) '("number" "integer"))
                (if (string-match-p "\\`-?[0-9]+\\(\\.[0-9]+\\)?\\'" text) (string-to-number text) nil))
               ((equal (map-elt schema 'type) "array") (vconcat (split-string text "," t)))
               (t text)))))
    (unless (eq value :skip) value)))

(defun agent-shell-anthropic-cli--form-open-p (client request-id)
  "Return non-nil while CLIENT's form REQUEST-ID awaits its answer.
A form belongs to the process that asked, so a restart withdraws it."
  (let ((process (gethash request-id (agent-shell-anthropic-cli--pending-forms client) 'none)))
    (and (not (eq process 'none))
         (eq process (map-elt client :process))
         (agent-shell-anthropic-cli--started-p client))))

(defun agent-shell-anthropic-cli--answer-form (client request-id response)
  "Send RESPONSE to CLIENT's form REQUEST-ID unless Claude Code withdrew it."
  (when (agent-shell-anthropic-cli--form-open-p client request-id)
    (remhash request-id (agent-shell-anthropic-cli--pending-forms client))
    (agent-shell-anthropic-cli--respond client request-id response)))

(defun agent-shell-anthropic-cli--answer-elicitation (client request-id request)
  "Collect an MCP elicitation REQUEST-ID with REQUEST for CLIENT."
  (unwind-protect
      (when (agent-shell-anthropic-cli--form-open-p client request-id)
        (let ((server (format "[%s] [%s]"
                              (agent-shell-ui--question-source (map-elt client :context-buffer) "Claude")
                              (or (map-elt request 'mcp_server_name) "MCP"))))
          (condition-case err
              (agent-shell-anthropic-cli--call-with-buffer
               client
               (lambda ()
                 (let ((enable-recursive-minibuffers t))
                   (if (equal (map-elt request 'mode) "url")
                       (if (y-or-n-p (format "%s %s Open %s? " server
                                             (or (map-elt request 'message) "")
                                             (map-elt request 'url)))
                           (when (agent-shell-anthropic-cli--form-open-p client request-id)
                             (browse-url (map-elt request 'url))
                             (agent-shell-anthropic-cli--answer-form
                              client request-id '((action . "accept"))))
                         (agent-shell-anthropic-cli--answer-form client request-id '((action . "decline"))))
                     (message "%s %s" server (or (map-elt request 'message) ""))
                     (let* ((schema (map-elt request 'requested_schema))
                            (properties (map-elt schema 'properties))
                            (names (or (map-elt request 'property_order)
                                       (mapcar (lambda (entry) (symbol-name (car entry))) properties)))
                            content)
                       (dolist (name names)
                         (when (agent-shell-anthropic-cli--form-open-p client request-id)
                           (when-let* ((value (agent-shell-anthropic-cli--read-form-field
                                               server name (map-elt properties (intern name))
                                               (member name (map-elt schema 'required)))))
                             (push (cons (intern name) value) content))))
                       (agent-shell-anthropic-cli--answer-form
                        client request-id `((action . "accept") (content . ,(nreverse content)))))))))
            (quit (agent-shell-anthropic-cli--answer-form client request-id '((action . "decline"))))
            (error
             (agent-shell-anthropic-cli--answer-form client request-id '((action . "decline")))
             (agent-shell-anthropic-cli--call-error-handlers
              client (format "Could not collect MCP input: %s" (error-message-string err)))))))
    (remhash request-id (agent-shell-anthropic-cli--pending-forms client))))

;;; Saved sessions

(defun agent-shell-anthropic-cli--config-dir (client)
  "Return the Claude Code configuration directory CLIENT's process uses."
  (expand-file-name
   (or (seq-some (lambda (entry)
                   (and (string-prefix-p "CLAUDE_CONFIG_DIR=" entry)
                        (substring entry (length "CLAUDE_CONFIG_DIR="))))
                 (map-elt client :environment-variables))
       (getenv "CLAUDE_CONFIG_DIR")
       "~/.claude")))

(defun agent-shell-anthropic-cli--simple-hash (string)
  "Return Claude Code's base-36 32-bit hash of STRING for long directory names."
  (let ((hash 0))
    (dolist (char (string-to-list string))
      (setq hash (logand (+ (- (ash hash 5) hash) char) #xFFFFFFFF))
      (when (>= hash #x80000000)
        (setq hash (- hash #x100000000))))
    (setq hash (abs hash))
    (if (zerop hash)
        "0"
      (let (digits)
        (while (> hash 0)
          (push (aref "0123456789abcdefghijklmnopqrstuvwxyz" (% hash 36)) digits)
          (setq hash (/ hash 36)))
        (concat digits)))))

(defun agent-shell-anthropic-cli--sanitize-path (path)
  "Return Claude Code's project directory name for PATH.
For example, \"/home/me/app\" becomes \"-home-me-app\"."
  (let ((sanitized (replace-regexp-in-string "[^a-zA-Z0-9]" "-" path)))
    (if (<= (length sanitized) 200)
        sanitized
      (format "%s-%s" (substring sanitized 0 200) (agent-shell-anthropic-cli--simple-hash path)))))

(defun agent-shell-anthropic-cli--project-dir (client cwd)
  "Return CLIENT's existing Claude Code project directory for CWD, or nil."
  (let* ((projects (expand-file-name "projects" (agent-shell-anthropic-cli--config-dir client)))
         (name (agent-shell-anthropic-cli--sanitize-path
                (directory-file-name (file-truename (expand-file-name cwd)))))
         (exact (expand-file-name name projects)))
    (cond
     ((file-directory-p exact) exact)
     ;; Long paths may carry a different hash suffix.
     ((and (> (length name) 200) (file-directory-p projects))
      (seq-find (lambda (dir) (string-prefix-p (concat (substring name 0 200) "-")
                                               (file-name-nondirectory dir)))
                (directory-files projects t "\\`[^.]"))))))

(defun agent-shell-anthropic-cli--transcript-file (client session-id cwd)
  "Return CLIENT's transcript file for SESSION-ID, looking under CWD first."
  (when (string-match-p "\\`[0-9a-fA-F-]+\\'" (or session-id ""))
    (let ((name (concat session-id ".jsonl"))
          (projects (expand-file-name "projects" (agent-shell-anthropic-cli--config-dir client))))
      (or (when-let* ((cwd)
                      (dir (agent-shell-anthropic-cli--project-dir client cwd))
                      (file (expand-file-name name dir))
                      ((file-exists-p file)))
            file)
          (when (file-directory-p projects)
            (seq-some (lambda (dir)
                        (let ((file (expand-file-name name dir)))
                          (and (file-exists-p file) file)))
                      (directory-files projects t "\\`[^.]")))))))

(defun agent-shell-anthropic-cli--read-chunk (file beg end)
  "Return FILE's text between byte offsets BEG and END."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file nil beg end))
    (buffer-string)))

(defun agent-shell-anthropic-cli--last-record-field (text type key)
  "Return KEY's string value in the last record of TYPE in transcript TEXT.
Only top-level records count, so a field quoted inside a message does not."
  (let ((regexp (format "^{\"type\": ?\"%s\", ?\"%s\": ?\"\\(\\(?:[^\"\\\\]\\|\\\\.\\)*\\)\""
                        (regexp-quote type) (regexp-quote key)))
        (start 0)
        value)
    (while (string-match regexp text start)
      (setq value (match-string 1 text)
            start (match-end 0)))
    (when value
      (condition-case nil
          (json-parse-string (concat "\"" value "\""))
        (error value)))))

(defun agent-shell-anthropic-cli--last-field (text key)
  "Return the last JSON string value of KEY found in TEXT, or nil."
  (let ((regexp (format "\"%s\": ?\"\\(\\(?:[^\"\\\\]\\|\\\\.\\)*\\)\"" (regexp-quote key)))
        (start 0)
        value)
    (while (string-match regexp text start)
      (setq value (match-string 1 text)
            start (match-end 0)))
    (when value
      (condition-case nil
          (json-parse-string (concat "\"" value "\""))
        (error value)))))

(defun agent-shell-anthropic-cli--first-field (text key)
  "Return the first JSON string value of KEY found in TEXT, or nil."
  (when (string-match (format "\"%s\": ?\"\\(\\(?:[^\"\\\\]\\|\\\\.\\)*\\)\"" (regexp-quote key)) text)
    (condition-case nil
        (json-parse-string (concat "\"" (match-string 1 text) "\""))
      (error (match-string 1 text)))))

(defconst agent-shell-anthropic-cli--skipped-prompt-regexp
  (concat "\\`\\(?:<local-command-stdout>\\|<local-command-stderr>\\|<local-command-caveat>"
          "\\|<session-start-hook>\\|<tick>\\|<goal>\\|<system-reminder>"
          "\\|\\[Request interrupted by user\\|<ide_opened_file>\\|<ide_selection>\\)")
  "User text Claude Code generates rather than the user typing it.")

(defun agent-shell-anthropic-cli--user-text (content)
  "Return the user-visible text blocks of user message CONTENT."
  (if (stringp content)
      (list content)
    (delq nil (mapcar (lambda (block)
                        (pcase (map-elt block 'type)
                          ("text" (map-elt block 'text))
                          ("image" "[Image]")))
                      content))))

(defun agent-shell-anthropic-cli--display-prompt (text)
  "Return user TEXT as shown in history, or nil for generated text.
Slash commands are shown as typed, for example \"/review src\"."
  (let ((text (string-trim text)))
    (cond
     ((string-match "<command-name>\\(.*?\\)</command-name>" text)
      (let ((name (match-string 1 text))
            (args (and (string-match "<command-args>\\(\\(?:.\\|\n\\)*?\\)</command-args>" text)
                       (string-trim (match-string 1 text)))))
        (string-trim (concat (if (string-prefix-p "/" name) name (concat "/" name))
                             " " (or args "")))))
     ((or (string-empty-p text)
          (string-match-p agent-shell-anthropic-cli--skipped-prompt-regexp text))
      nil)
     (t text))))

(defun agent-shell-anthropic-cli--first-prompt (head)
  "Return the first prompt the user typed in transcript HEAD, or nil."
  (catch 'found
    (let (command)
      (dolist (line (split-string head "\n" t))
        (when (and (string-match-p "\"type\": ?\"user\"" line)
                   (not (string-search "\"tool_result\"" line))
                   (not (string-match-p "\"isMeta\": ?true" line))
                   (not (string-match-p "\"isCompactSummary\": ?true" line)))
          (when-let* ((entry (ignore-errors
                               (json-parse-string line :object-type 'alist :array-type 'list
                                                  :null-object nil :false-object nil))))
            (dolist (text (agent-shell-anthropic-cli--user-text (map-nested-elt entry '(message content))))
              (let ((flat (string-trim (replace-regexp-in-string "\n" " " text))))
                (if (string-match "<command-name>\\(.*?\\)</command-name>" flat)
                    (setq command (or command (match-string 1 flat)))
                  (when-let* ((shown (agent-shell-anthropic-cli--display-prompt flat)))
                    (throw 'found (truncate-string-to-width shown 200 nil nil "...")))))))))
      command)))

(defun agent-shell-anthropic-cli--session-info (file)
  "Return ACP session list info for transcript FILE, or nil to omit it."
  (let* ((size (file-attribute-size (file-attributes file)))
         (head (agent-shell-anthropic-cli--read-chunk file 0 (min size 65536)))
         (tail (if (<= size 65536) head
                 (agent-shell-anthropic-cli--read-chunk file (- size 65536) size)))
         (first-line (car (split-string head "\n"))))
    (unless (or (zerop size) (string-match-p "\"isSidechain\": ?true" first-line))
      (let* ((custom (or (agent-shell-anthropic-cli--last-record-field tail "custom-title" "customTitle")
                         (agent-shell-anthropic-cli--last-record-field head "custom-title" "customTitle")
                         (agent-shell-anthropic-cli--last-record-field tail "ai-title" "aiTitle")
                         (agent-shell-anthropic-cli--last-record-field head "ai-title" "aiTitle")))
             (title (or custom
                        (agent-shell-anthropic-cli--last-field tail "lastPrompt")
                        (agent-shell-anthropic-cli--last-field tail "summary")
                        (agent-shell-anthropic-cli--first-prompt head))))
        (when title
          `((sessionId . ,(file-name-base file))
            (title . ,title)
            (cwd . ,(agent-shell-anthropic-cli--first-field head "cwd"))
            (createdAt . ,(agent-shell-anthropic-cli--first-field head "timestamp"))
            (updatedAt . ,(format-time-string "%Y-%m-%dT%H:%M:%SZ"
                                              (file-attribute-modification-time (file-attributes file))
                                              t))))))))

(defun agent-shell-anthropic-cli--list-sessions (client cwd)
  "Return the ACP session list response for CLIENT's sessions in CWD."
  (let* ((dir (and cwd (agent-shell-anthropic-cli--project-dir client cwd)))
         (files (and dir (directory-files
                          dir t "\\`[0-9a-fA-F]\\{8\\}-[0-9a-fA-F-]\\{27\\}\\.jsonl\\'")))
         (sessions (delq nil (mapcar (lambda (file)
                                       (ignore-errors (agent-shell-anthropic-cli--session-info file)))
                                     files))))
    `((sessions . ,(sort sessions (lambda (a b) (string> (map-elt a 'updatedAt)
                                                         (map-elt b 'updatedAt))))))))

(defun agent-shell-anthropic-cli--transcript-entries (file &optional max-bytes)
  "Return the conversation entries of transcript FILE in file order.
With MAX-BYTES, read only that much of the end of FILE."
  (with-temp-buffer
    (let* ((coding-system-for-read 'utf-8)
           (size (file-attribute-size (file-attributes file)))
           (start (if (and max-bytes (> size max-bytes)) (- size max-bytes) 0)))
      (insert-file-contents file nil start size)
      (goto-char (point-min))
      ;; Reading from the middle starts within a line.
      (unless (zerop start)
        (forward-line 1)))
    (let (entries)
      (while (not (eobp))
        (let ((end (line-end-position)))
          (when (< (point) end)
            (when-let* ((entry (ignore-errors
                                 (json-parse-buffer :object-type 'alist :array-type 'list
                                                    :null-object nil :false-object nil)))
                        ((member (map-elt entry 'type) '("user" "assistant" "progress" "system" "attachment")))
                        ((stringp (map-elt entry 'uuid))))
              (push entry entries)))
          (goto-char (min (point-max) (1+ end)))))
      (nreverse entries))))

(defun agent-shell-anthropic-cli--conversation-chain (entries)
  "Return the main conversation of transcript ENTRIES, oldest first.
Like the SDK's `getSessionMessages', walk `parentUuid' links back from
the newest main-chain leaf, so abandoned branches are left out."
  (let ((by-uuid (make-hash-table :test #'equal))
        (index (make-hash-table :test #'equal))
        (parents (make-hash-table :test #'equal))
        leaves)
    (seq-do-indexed (lambda (entry position)
                      (puthash (map-elt entry 'uuid) entry by-uuid)
                      (puthash (map-elt entry 'uuid) position index)
                      (when-let* ((parent (map-elt entry 'parentUuid)))
                        (puthash parent t parents)))
                    entries)
    (dolist (entry entries)
      (unless (gethash (map-elt entry 'uuid) parents)
        (let ((current entry)
              (seen (make-hash-table :test #'equal)))
          (while (and current (not (gethash (map-elt current 'uuid) seen)))
            (puthash (map-elt current 'uuid) t seen)
            (if (member (map-elt current 'type) '("user" "assistant"))
                (progn (push current leaves) (setq current nil))
              (setq current (gethash (map-elt current 'parentUuid) by-uuid)))))))
    (when leaves
      (let* ((main (seq-remove (lambda (leaf) (or (map-elt leaf 'isSidechain) (map-elt leaf 'teamName)
                                                  (map-elt leaf 'isMeta)))
                               leaves))
             (leaf (seq-reduce (lambda (best leaf)
                                 (if (> (gethash (map-elt leaf 'uuid) index)
                                        (gethash (map-elt best 'uuid) index))
                                     leaf best))
                               (or main leaves) (car (or main leaves))))
             (current leaf)
             (seen (make-hash-table :test #'equal))
             chain)
        (while (and current (not (gethash (map-elt current 'uuid) seen)))
          (puthash (map-elt current 'uuid) t seen)
          (push current chain)
          (setq current (gethash (map-elt current 'parentUuid) by-uuid)))
        chain))))

(defun agent-shell-anthropic-cli--replay-history (client entries)
  "Replay transcript ENTRIES into CLIENT's shell as session updates.
Parallel tool calls leave sibling entries off the main chain, so every
entry of a response is replayed with it, and each tool result follows
its call."
  (let ((chain (agent-shell-anthropic-cli--conversation-chain entries))
        (responses (make-hash-table :test #'equal))
        (results (make-hash-table :test #'equal))
        (replayed-responses (make-hash-table :test #'equal))
        (replayed-results (make-hash-table :test #'equal)))
    (dolist (entry entries)
      (let ((content (map-nested-elt entry '(message content))))
        (pcase (map-elt entry 'type)
          ("assistant"
           (when-let* ((id (map-nested-elt entry '(message id))))
             (puthash id (append (gethash id responses) (list entry)) responses)))
          ("user"
           (when (listp content)
             (dolist (block content)
               (when (equal (map-elt block 'type) "tool_result")
                 (puthash (map-elt block 'tool_use_id) block results))))))))
    (cl-flet ((result (id)
                (when-let* (((not (gethash id replayed-results)))
                            (block (gethash id results)))
                  (puthash id t replayed-results)
                  (agent-shell-anthropic-cli--render-tool-result client block))))
      (dolist (entry chain)
        (unless (or (map-elt entry 'isMeta) (map-elt entry 'isSidechain) (map-elt entry 'teamName)
                    (map-elt entry 'isCompactSummary))
          (let ((content (map-nested-elt entry '(message content))))
            (pcase (map-elt entry 'type)
              ("user"
               (dolist (text (agent-shell-anthropic-cli--user-text content))
                 (when-let* ((shown (agent-shell-anthropic-cli--display-prompt text)))
                   (agent-shell-anthropic-cli--dispatch-update
                    client (agent-shell-anthropic-cli--text-update "user_message_chunk" shown))))
               (when (listp content)
                 (dolist (block content)
                   (when (equal (map-elt block 'type) "tool_result")
                     (result (map-elt block 'tool_use_id))))))
              ("assistant"
               (let ((id (map-nested-elt entry '(message id))))
                 (unless (and id (gethash id replayed-responses))
                   (when id (puthash id t replayed-responses))
                   (dolist (response (if id (gethash id responses) (list entry)))
                     (dolist (block (map-nested-elt response '(message content)))
                       (pcase (map-elt block 'type)
                         ("text"
                          (agent-shell-anthropic-cli--dispatch-update
                           client (agent-shell-anthropic-cli--text-update
                                   "agent_message_chunk" (map-elt block 'text) id)))
                         ("thinking"
                          (when-let* ((thinking (map-elt block 'thinking))
                                      ((not (string-empty-p thinking))))
                            (agent-shell-anthropic-cli--dispatch-update
                             client (agent-shell-anthropic-cli--text-update
                                     "agent_thought_chunk" thinking))))
                         ("tool_use"
                          (agent-shell-anthropic-cli--render-tool-use client block)
                          (result (map-elt block 'id))))))))))))))
    ;; A call with no result in the transcript was interrupted.
    (maphash (lambda (id _tool)
               (agent-shell-anthropic-cli--dispatch-update
                client `((sessionUpdate . "tool_call_update") (toolCallId . ,id) (status . "failed"))))
             (map-elt client :tool-uses))
    (clrhash (map-elt client :tool-uses))
    (clrhash (map-elt client :hidden-tool-uses))))

;;; Session naming

(defun agent-shell-anthropic-cli--append-title (client session-id cwd name)
  "Persist NAME for CLIENT's saved SESSION-ID, looking under CWD first.
Writes the same `custom-title' entry Claude Code and the SDKs write."
  (let ((file (agent-shell-anthropic-cli--transcript-file client session-id cwd)))
    (unless file
      (error "No Claude Code transcript for session %s" session-id))
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region (concat (json-serialize `((type . "custom-title")
                                              (customTitle . ,name)
                                              (sessionId . ,session-id)))
                            "\n")
                    nil file t 'silent))))

(defun agent-shell-anthropic-cli--custom-title (file)
  "Return the name the user gave the session in transcript FILE, or nil."
  (let* ((size (file-attribute-size (file-attributes file)))
         (tail (agent-shell-anthropic-cli--read-chunk file (max 0 (- size 65536)) size)))
    (or (agent-shell-anthropic-cli--last-record-field tail "custom-title" "customTitle")
        (and (> size 65536)
             (agent-shell-anthropic-cli--last-record-field
              (agent-shell-anthropic-cli--read-chunk file 0 65536) "custom-title" "customTitle")))))

(defun agent-shell-anthropic-cli--apply-session-name (client session-id name)
  "Show NAME as SESSION-ID's name in CLIENT's shell, as a confirmed rename does."
  (when-let* ((buffer (map-elt client :context-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'agent-shell-mode)
                 (boundp 'agent-shell--state)
                 (eq (map-elt agent-shell--state :client) client)
                 (fboundp 'agent-shell-session-name--apply))
        (agent-shell-session-name--apply session-id name t)))))

(defun agent-shell-anthropic-cli--persist-pending-name (client)
  "Write CLIENT's name given before the session's first turn to its transcript.
Claude Code holds such a name in memory until the transcript exists."
  (when-let* ((name (map-elt client :pending-name))
              (session-id (map-elt client :session-id))
              (file (agent-shell-anthropic-cli--transcript-file
                     client session-id (map-elt (map-elt client :launch) :cwd))))
    (map-put! client :pending-name nil)
    (unless (equal (agent-shell-anthropic-cli--custom-title file) name)
      (ignore-errors
        (agent-shell-anthropic-cli--append-title
         client session-id (map-elt (map-elt client :launch) :cwd) name)))))

;;;###autoload
(defun agent-shell-anthropic-cli-set-session-name (event)
  "Persist the session name requested by naming EVENT.
EVENT contains :state, :session-id, :name, :on-success and :on-failure.
A running session is renamed through Claude Code; a saved one by
appending to its transcript."
  (let* ((state (map-elt event :state))
         (client (map-elt state :client))
         (session-id (map-elt event :session-id))
         (name (map-elt event :name))
         (on-success (map-elt event :on-success))
         (on-failure (map-elt event :on-failure))
         (cwd (or (map-elt (map-elt client :launch) :cwd)
                  (and (buffer-live-p (map-elt state :buffer))
                       (buffer-local-value 'default-directory (map-elt state :buffer)))))
         (offline (lambda (&rest _)
                    (condition-case err
                        (progn (agent-shell-anthropic-cli--append-title client session-id cwd name)
                               (funcall on-success))
                      (error (funcall on-failure (error-message-string err)))))))
    (unless (agent-shell-anthropic-cli-client-p client)
      (user-error "Use a Claude Code shell"))
    (if (and (agent-shell-anthropic-cli--started-p client)
             (equal (map-elt client :session-id) session-id))
        (agent-shell-anthropic-cli--control
         client `((subtype . "rename_session") (title . ,name) (source . "host"))
         :on-success (lambda (_)
                       (unless (agent-shell-anthropic-cli--transcript-file client session-id cwd)
                         (map-put! client :pending-name name))
                       (funcall on-success))
         ;; Claude Code versions without rename_session take the transcript entry.
         :on-failure offline)
      (funcall offline))))

;;; Sessions

(defun agent-shell-anthropic-cli--session-response (client)
  "Return the ACP session response for CLIENT's running session."
  (let ((models (map-elt client :models))
        (mode (or (map-elt client :current-mode-id) "default")))
    `((sessionId . ,(map-elt client :session-id))
      (models . ((currentModelId . ,(or (map-elt client :current-model-id) "default"))
                 (availableModels
                  . ,(mapcar (lambda (model)
                               `((modelId . ,(map-elt model 'value))
                                 (name . ,(or (map-elt model 'displayName) (map-elt model 'value)))
                                 (description . ,(map-elt model 'description))))
                             models))))
      (modes . ((currentModeId . ,mode)
                (availableModes
                 . ,(mapcar (lambda (entry)
                              `((id . ,(car entry)) (name . ,(car entry)) (description . ,(cdr entry))))
                            agent-shell-anthropic-cli--permission-modes))))
      ,@(when-let* ((options (agent-shell-anthropic-cli--config-options client)))
          `((configOptions . ,options))))))

(defun agent-shell-anthropic-cli--model-changed (client model)
  "Refresh CLIENT's effort picker after Claude selects MODEL."
  (let ((before (agent-shell-anthropic-cli--config-options client))
        (previous (map-elt client :current-model-id)))
    (map-put! client :current-model-id model)
    (when-let* ((buffer (map-elt client :context-buffer))
                ((buffer-live-p buffer))
                ((local-variable-p 'agent-shell--state buffer))
                (state (buffer-local-value 'agent-shell--state buffer))
                ((eq (map-elt state :client) client))
                (session (map-elt state :session))
                ((equal (map-elt session :id) (map-elt client :session-id))))
      (map-put! session :model-id model))
    (let ((after (agent-shell-anthropic-cli--config-options client)))
      (unless (and (equal previous model) (equal before after))
        (agent-shell-anthropic-cli--dispatch-update
         client `((sessionUpdate . "config_option_update") (configOptions . ,(or after []))))))))

(defun agent-shell-anthropic-cli--config-options (client)
  "Return effort options for CLIENT's selected alias or resolved model."
  (let* ((id (or (map-elt client :current-model-id) "default"))
         (models (map-elt client :models))
         (model (or (seq-find (lambda (entry) (equal id (map-elt entry 'value))) models)
                    (seq-find (lambda (entry) (equal id (map-elt entry 'resolvedModel))) models)))
         (levels (append (map-elt model 'supportedEffortLevels) nil))
         (pin (map-elt client :effort)))
    (when levels
      (vector
       `((id . "effort")
         (name . "Effort")
         (description . "How much effort Claude spends on a response")
         (category . "thought_level")
         (type . "select")
         (currentValue . ,(or pin "default"))
         (options . ,(vconcat
                      '(((value . "default") (name . "Default")
                         (description . "The model's default effort")))
                      (mapcar (lambda (level) `((value . ,level) (name . ,(capitalize level)))) levels)
                      ;; The CLI can clamp a user pin after a model switch.
                      (when (and pin (not (member pin levels)))
                        `(((value . ,pin) (name . ,(format "%s (requested)" (capitalize pin)))))))))))))

(defun agent-shell-anthropic-cli--set-effort (client effort on-success on-failure)
  "Set CLIENT's EFFORT level, \"default\" for the model's own.
Call ON-SUCCESS with the updated config options or ON-FAILURE with an error."
  (agent-shell-anthropic-cli--set-or-defer
   client `((subtype . "apply_flag_settings")
            (settings . ((effortLevel . ,(if (member effort '(nil "default")) :null effort)))))
   (lambda () (map-put! client :effort (unless (equal effort "default") effort)))
   (lambda (_)
     (funcall on-success `((configOptions . ,(agent-shell-anthropic-cli--config-options client)))))
   on-failure))

(defun agent-shell-anthropic-cli--mcp-config (servers)
  "Return Claude Code's --mcp-config JSON for ACP MCP SERVERS, or nil."
  (when (> (length servers) 0)
    (cl-flet ((pairs (entries)
                (mapcar (lambda (entry) (cons (intern (map-elt entry 'name)) (map-elt entry 'value)))
                        entries)))
      (json-serialize
       `((mcpServers
          . ,(mapcar (lambda (server)
                       (cons (intern (map-elt server 'name))
                             (if (map-elt server 'url)
                                 `((type . ,(or (map-elt server 'type) "http"))
                                   (url . ,(map-elt server 'url))
                                   (headers . ,(pairs (map-elt server 'headers))))
                               `((type . "stdio")
                                 (command . ,(map-elt server 'command))
                                 (args . ,(vconcat (map-elt server 'args)))
                                 (env . ,(pairs (map-elt server 'env)))))))
                     servers)))))))

(defun agent-shell-anthropic-cli--launch-args (params)
  "Return Claude Code launch arguments from session PARAMS.
Translate MCP servers, additional directories and append system prompts."
  (when-let* ((prompt (map-elt params 'systemPrompt)))
    (unless (equal (map-elt prompt 'mode) "append")
      (error "Unsupported Claude Code system prompt mode: %s" (map-elt prompt 'mode)))
    (unless (seq-every-p (lambda (block)
                          (and (equal (map-elt block 'type) "text")
                               (stringp (map-elt block 'text))))
                        (map-elt prompt 'content))
      (error "Claude Code system prompts require text content blocks")))
  (let ((mcp (agent-shell-anthropic-cli--mcp-config (map-elt params 'mcpServers)))
        (prompt (string-join (delq nil (mapcar (lambda (block) (map-elt block 'text))
                                               (map-nested-elt params '(systemPrompt content))))
                             "\n\n")))
    (append (seq-mapcat (lambda (directory) (list "--add-dir" directory))
                       (map-elt params 'additionalDirectories))
            (when mcp (list "--mcp-config" mcp))
            (unless (string-empty-p prompt) (list "--append-system-prompt" prompt)))))

(defun agent-shell-anthropic-cli--open-session (client params args on-success on-failure &optional before-success)
  "Start CLIENT for session PARAMS with ARGS, then initialize the protocol.
Call ON-SUCCESS with the session response or ON-FAILURE with an error.
BEFORE-SUCCESS, when non-nil, runs just before ON-SUCCESS."
  (condition-case err
      (progn
        (map-put! client :launch `((:params . ,params) (:cwd . ,(map-elt params 'cwd))))
        (agent-shell-anthropic-cli--start
         client (map-elt params 'cwd) (append args (agent-shell-anthropic-cli--launch-args params)))
        (agent-shell-anthropic-cli--control
         client `((subtype . "initialize") (hooks . :null)
                  ,@(when (map-elt params 'systemPrompt)
                      '((systemPromptSnapshot . :json-false))))
         :on-success
         (lambda (response)
           (let ((version (map-elt response 'claude_code_version)))
             (map-put! client :claude-version version)
             (when (agent-shell-anthropic-cli--version< version agent-shell-anthropic-cli--minimum-version)
               (agent-shell-anthropic-cli--call-error-handlers
                client (format "Claude Code %s is older than the supported %s"
                               version agent-shell-anthropic-cli--minimum-version))))
           (map-put! client :models (map-elt response 'models))
           (map-put! client :commands (map-elt response 'commands))
           (when-let* ((mode (map-elt response 'current_permission_mode)))
             (map-put! client :current-mode-id (agent-shell-anthropic-cli--canonical-mode mode)))
           (condition-case err
               (when before-success
                 (funcall before-success))
             (error
              (agent-shell-anthropic-cli--call-error-handlers
               client (format "Could not replay the session history: %s" (error-message-string err)))))
           (funcall on-success (agent-shell-anthropic-cli--session-response client))
           (agent-shell-anthropic-cli--update-commands client (map-elt client :commands)))
         :on-failure
         (lambda (error &rest raw)
           (let ((flag (agent-shell-anthropic-cli--rejected-optional-flag client (map-elt error 'message))))
             (if flag
                 (progn
                   (map-put! client :unsupported-flags (cons flag (map-elt client :unsupported-flags)))
                   (agent-shell-anthropic-cli--open-session
                    client params args on-success on-failure before-success))
               (apply on-failure error raw))))))
    (error (funcall on-failure (agent-shell-anthropic-cli--make-error (error-message-string err)) nil))))

(defun agent-shell-anthropic-cli--restore-session (client params replay on-success on-failure)
  "Resume CLIENT's saved session in PARAMS, replaying its history when REPLAY.
Call ON-SUCCESS with the session response or ON-FAILURE with an error."
  (let* ((session-id (map-elt params 'sessionId))
         ;; Loading a fork that is already running shows its source's history,
         ;; since the fork has no transcript of its own before its first turn.
         (running (and (agent-shell-anthropic-cli--started-p client)
                       (equal session-id (map-elt client :session-id))))
         (file (or (agent-shell-anthropic-cli--transcript-file client session-id (map-elt params 'cwd))
                   (and running (map-elt client :fork-source)
                        (agent-shell-anthropic-cli--transcript-file
                         client (map-elt client :fork-source) (map-elt params 'cwd)))))
         ;; Only a load replays history; transcripts can be very large.
         (entries (and replay file
                       (ignore-errors (agent-shell-anthropic-cli--transcript-entries
                                       file agent-shell-anthropic-cli-history-max-bytes))))
         (omitted (and entries
                       (> (file-attribute-size (file-attributes file))
                          agent-shell-anthropic-cli-history-max-bytes)))
         (name (and file (not running)
                    (ignore-errors (agent-shell-anthropic-cli--custom-title file))))
         (restore (lambda ()
                    (when omitted
                      (agent-shell-anthropic-cli--dispatch-update
                       client (agent-shell-anthropic-cli--text-update
                               "agent_message_chunk"
                               (format "Earlier history is not shown: the transcript is %d MB. \
See `agent-shell-anthropic-cli-history-max-bytes'.\n\n"
                                       (/ (file-attribute-size (file-attributes file)) 1048576)))))
                    (when entries
                      (agent-shell-anthropic-cli--replay-history client entries))))
         (succeed (lambda (response)
                    (funcall on-success response)
                    ;; Like a Codex thread name, a persisted name labels the shell.
                    (when name
                      (agent-shell-anthropic-cli--apply-session-name client session-id name)))))
    (if running
        (if (seq-some (lambda (key)
                        (and (map-elt params key)
                             (not (equal (map-elt params key)
                                         (map-elt (map-nested-elt client '(:launch :params)) key)))))
                      '(systemPrompt additionalDirectories))
            (funcall on-failure
                     (agent-shell-anthropic-cli--make-error
                      "Cannot change the system prompt or directories of a running Claude Code session")
                     nil)
          (funcall restore)
          (funcall on-success (agent-shell-anthropic-cli--session-response client)))
      (map-put! client :session-id session-id)
      (agent-shell-anthropic-cli--open-session
       client params (list "--resume" session-id) succeed on-failure restore))))

;;; ACP surface

(cl-defun agent-shell-anthropic-cli-send-request (&key client request buffer on-success on-failure sync)
  "Handle ACP REQUEST for Claude Code CLIENT in BUFFER.
Call ON-SUCCESS with the ACP result or ON-FAILURE with an error."
  (when sync
    (error "Synchronous requests are not supported by the Claude Code transport"))
  (agent-shell-anthropic-cli--upgrade client)
  (let* ((params (or (map-elt request :params) '()))
         ;; Like ACP, run callbacks in the requesting buffer: the shell's
         ;; handlers depend on its buffer-local state.
         (buffer (or buffer (map-elt client :context-buffer)))
         (on-success (let ((callback (or on-success #'ignore)))
                       (lambda (&rest args)
                         (apply #'agent-shell-anthropic-cli--call-in buffer callback args))))
         (on-failure (let ((callback (or on-failure #'ignore)))
                       (lambda (&rest args)
                         (apply #'agent-shell-anthropic-cli--call-in buffer callback args))))
         ;; Answer locally handled requests from the event loop, as a
         ;; process response would be: callers subscribe to the events
         ;; these answers trigger only after sending the request.
         (respond (lambda (result)
                    (run-at-time 0 nil on-success result)))
         (fail (lambda (message)
                 (run-at-time 0 nil on-failure
                              (agent-shell-anthropic-cli--make-error message) nil))))
    (pcase (map-elt request :method)
      ("initialize"
       (funcall respond
                '((protocolVersion . 1)
                  (agentCapabilities . ((loadSession . t)
                                        (promptCapabilities . ((image . t)))
                                        (mcpCapabilities . ((http . t) (sse . t)))
                                        (sessionCapabilities . ((list) (resume) (fork)
                                                                (additionalDirectories) (systemPrompt))))))))
      ("authenticate" (funcall respond '()))
      ("session/new"
       (let ((session-id (agent-shell-anthropic-cli--uuid)))
         (map-put! client :session-id session-id)
         (agent-shell-anthropic-cli--open-session
          client params (list "--session-id" session-id) on-success on-failure)))
      ("session/list"
       (condition-case err
           (funcall respond (agent-shell-anthropic-cli--list-sessions client (map-elt params 'cwd)))
         (error (funcall fail (error-message-string err)))))
      ("session/load"
       (agent-shell-anthropic-cli--restore-session client params t on-success on-failure))
      ("session/resume"
       (agent-shell-anthropic-cli--restore-session client params nil on-success on-failure))
      ("session/fork"
       (let ((session-id (agent-shell-anthropic-cli--uuid)))
         (map-put! client :session-id session-id)
         (map-put! client :fork-source (map-elt params 'sessionId))
         (agent-shell-anthropic-cli--open-session
          client params
          (list "--resume" (map-elt params 'sessionId) "--fork-session" "--session-id" session-id)
          on-success on-failure)))
      ("session/prompt"
       (agent-shell-anthropic-cli--prompt client params buffer on-success on-failure))
      ("session/set_model"
       (let ((model (map-elt params 'modelId)))
         (agent-shell-anthropic-cli--set-or-defer
          client `((subtype . "set_model") (model . ,model))
          (lambda ()
            (map-put! client :chosen-model-id model)
            (agent-shell-anthropic-cli--model-changed client model))
          (lambda (_) (funcall on-success '()))
          on-failure)))
      ("session/set_config_option"
       (if (equal (map-elt params 'configId) "effort")
           (agent-shell-anthropic-cli--set-effort client (map-elt params 'value) on-success on-failure)
         (funcall fail (format "Unknown Claude Code config option: %s" (map-elt params 'configId)))))
      ("session/set_mode"
       (agent-shell-anthropic-cli--change-mode
        client (map-elt params 'modeId)
        (lambda (_) (funcall on-success '())) on-failure))
      (method
       (funcall fail (format "Claude Code transport does not support %s" method))))))

(cl-defun agent-shell-anthropic-cli-send-notification (&key client notification sync)
  "Handle ACP NOTIFICATION for Claude Code CLIENT."
  (when sync
    (error "Synchronous notifications are not supported by the Claude Code transport"))
  (pcase (map-elt notification :method)
    ("session/cancel" (agent-shell-anthropic-cli-interrupt client))
    (method (error "Unsupported ACP notification for Claude Code: %s" method))))

(cl-defun agent-shell-anthropic-cli-send-response (&key client response)
  "Route the shell's ACP permission RESPONSE for CLIENT back to Claude Code."
  (when-let* ((outcome (map-nested-elt response '(:result outcome)))
              (request-id (map-elt response :request-id)))
    (agent-shell-anthropic-cli--answer-permission
     client request-id (map-elt outcome 'optionId)
     (equal (map-elt outcome 'outcome) "cancelled"))))

(cl-defun agent-shell-anthropic-cli-subscribe-to-errors (&key client on-error buffer)
  "Subscribe ON-ERROR in BUFFER to CLIENT errors."
  (push (lambda (error) (agent-shell-anthropic-cli--call-in buffer on-error error))
        (alist-get :error-handlers client))
  on-error)

(cl-defun agent-shell-anthropic-cli-subscribe-to-notifications (&key client on-notification buffer)
  "Subscribe ON-NOTIFICATION in BUFFER to CLIENT notifications."
  (push (lambda (notification) (agent-shell-anthropic-cli--call-in buffer on-notification notification))
        (alist-get :notification-handlers client))
  on-notification)

(cl-defun agent-shell-anthropic-cli-subscribe-to-requests (&key client on-request buffer)
  "Subscribe ON-REQUEST in BUFFER to CLIENT requests."
  (push (lambda (request) (agent-shell-anthropic-cli--call-in buffer on-request request))
        (alist-get :request-handlers client))
  on-request)

(defun agent-shell-anthropic-cli--call-in (buffer callback &rest args)
  "Call CALLBACK with ARGS in BUFFER when it is live."
  (if (buffer-live-p buffer)
      (with-current-buffer buffer (apply callback args))
    (apply callback args)))

(cl-defun agent-shell-anthropic-cli-shutdown (&key client)
  "Shut down CLIENT by closing Claude Code's input."
  (map-put! client :shutting-down t)
  (agent-shell-anthropic-cli--withdraw-questions client)
  (when-let* ((process (map-elt client :process))
              ((process-live-p process)))
    (process-send-eof process))
  (let ((process (map-elt client :process))
        (stderr (map-elt client :stderr-buffer)))
    (run-at-time 2 nil (lambda ()
                         (when (and process (process-live-p process))
                           (delete-process process))
                         (when (buffer-live-p stderr)
                           (kill-buffer stderr))))))

;;; ACP routing

(defun agent-shell-anthropic-cli--route (original-fn custom-fn args)
  "Call CUSTOM-FN with ARGS for Claude Code clients, else ORIGINAL-FN."
  (if (agent-shell-anthropic-cli-client-p (plist-get args :client))
      (apply custom-fn args)
    (apply original-fn args)))

(dolist (entry '((acp-send-request . agent-shell-anthropic-cli-send-request)
                 (acp-send-notification . agent-shell-anthropic-cli-send-notification)
                 (acp-send-response . agent-shell-anthropic-cli-send-response)
                 (acp-subscribe-to-errors . agent-shell-anthropic-cli-subscribe-to-errors)
                 (acp-subscribe-to-notifications . agent-shell-anthropic-cli-subscribe-to-notifications)
                 (acp-subscribe-to-requests . agent-shell-anthropic-cli-subscribe-to-requests)
                 (acp-shutdown . agent-shell-anthropic-cli-shutdown)))
  (let ((advice (intern (format "agent-shell-anthropic-cli--around-%s" (car entry))))
        (custom (cdr entry)))
    (defalias advice
      (lambda (original-fn &rest args)
        (agent-shell-anthropic-cli--route original-fn custom args))
      (format "Route `%s' to `%s' for Claude Code clients." (car entry) custom))
    (unless (advice-member-p advice (car entry))
      (advice-add (car entry) :around advice))))

(provide 'agent-shell-anthropic-cli)

;;; agent-shell-anthropic-cli.el ends here
