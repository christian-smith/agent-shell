;;; agent-shell-codex-app-server.el --- Codex app-server transport -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Christian Smith

;; Author: Christian Smith
;; URL: https://github.com/xenodium/agent-shell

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
;; Native Codex app-server transport.
;;

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'acp)
(require 'agent-shell-ui)
(require 'agent-shell-goal)
(require 'agent-shell-session-name)
(require 'agent-shell-status-display)
(require 'button)
(require 'crm)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(defconst agent-shell-codex-app-server--jsonrpc-version "2.0")
(defconst agent-shell-codex-app-server--client-name "agent-shell"
  "Client name reported to Codex during app-server initialization.

Keep this distinct from first-party Codex clients so app-server usage
and compliance logs identify Agent Shell separately.")

(defvar agent-shell--state)
(defvar agent-shell--version)
(defvar agent-shell-codex-app-server--instance-count 0)

(defcustom agent-shell-codex-app-server-show-hook-activity nil
  "Whether to show routine Codex hook activity in the shell.
When nil, successful hooks and context-only output stay hidden.  Failed,
blocked, or stopped hooks, and hooks reporting warnings, errors, stops, or
feedback, remain visible.  When non-nil, show all hook runs, including
progress.  This affects display only, not hook execution."
  :type 'boolean
  :group 'agent-shell)

(defvar agent-shell-codex-app-server-question-hook nil
  "Hook run once when asynchronous Codex questions are displayed.
Each function receives a context alist with :client, :buffer,
:questions, and :status.  For example, :buffer is the question buffer
and :questions contains the server's question titles and options.")
(defvar agent-shell-codex-app-server--output-flush-interval 0.25
  "Seconds to debounce streamed tool output updates.")

(declare-function agent-shell--send-permission-response "agent-shell")
(declare-function agent-shell--resolve-path "agent-shell")
(declare-function agent-shell-cwd "agent-shell")
(declare-function agent-shell--build-content-blocks "agent-shell")
(declare-function agent-shell--active-input-accepted "agent-shell")
(declare-function agent-shell--agent-exited "agent-shell")
(declare-function agent-shell--emit-event "agent-shell")
(declare-function agent-shell--insert-to-shell-buffer "agent-shell")
(declare-function shell-maker-busy "shell-maker")
(declare-function agent-shell--update-header-and-mode-line "agent-shell")
(declare-function agent-shell--finish-output "agent-shell-prompt")
(declare-function agent-shell-heartbeat-stop "agent-shell-heartbeat")
(declare-function agent-shell--sync-system-sleep "agent-shell")
(declare-function shell-maker--current-request-id "shell-maker")
(defvar shell-maker--config)

(defconst agent-shell-codex-app-server--tool-output-display-limit
  (* 256 1024)
  "Maximum number of tool output characters sent to the UI.")

(defconst agent-shell-codex-app-server--tool-output-truncated-prefix
  "[... earlier tool output omitted ...]\n"
  "Prefix added to truncated tool output.")

(defconst agent-shell-codex-app-server--citation-open "cite"
  "Opening delimiter for a Codex web citation.")

(defconst agent-shell-codex-app-server--citation-separator ""
  "Delimiter between Codex web citation reference ids.")

(defconst agent-shell-codex-app-server--citation-close ""
  "Closing delimiter for a Codex web citation.")

(defconst agent-shell-codex-app-server--web-search-result-limit 4096
  "Maximum number of web search results retained for citation resolution.")

(defconst agent-shell-codex-app-server--auto-resolved
  'agent-shell-codex-app-server--auto-resolved
  "Sentinel returned when a user-input request times out.")

(defconst agent-shell-codex-app-server--withdrawn
  'agent-shell-codex-app-server--withdrawn
  "Sentinel returned when Codex withdraws a question before its answer.")

(defconst agent-shell-codex-app-server--user-input-timeout 120000
  "Milliseconds before a non-blocking user-input request auto-resolves.")

(defconst agent-shell-codex-app-server--reconnect-timeout 300
  "Seconds allowed for reconnect initialization, model refresh, and thread resume.")

(defconst agent-shell-codex-app-server--omitted
  'agent-shell-codex-app-server--omitted
  "Sentinel returned for an omitted optional form value.")

(defvar agent-shell-codex-app-server-connection-type 'pty
  "Connection type used for Codex app-server processes.

Codex app-server currently flushes JSON-RPC responses reliably over
PTYs, while pipe-based startup can stall during initialization.")

(defun agent-shell-codex-app-server--prepare-resume-buffer (client)
  "Prepare CLIENT's shell buffer to resume a potentially large thread."
  (when-let* ((buffer (map-elt client :context-buffer))
              (_ (buffer-live-p buffer)))
    (with-current-buffer buffer
      ;; Emacs can loop in `visual-wrap-prefix-function' when redisplay
      ;; reaches an unsafe display property at point-max.
      (when (and (bound-and-true-p visual-wrap-prefix-mode)
                 (fboundp 'visual-wrap-prefix-mode))
        (funcall 'visual-wrap-prefix-mode -1)))))

(defun agent-shell-codex-app-server--next-instance-count ()
  "Return the next unique client instance id."
  (setq agent-shell-codex-app-server--instance-count
        (1+ agent-shell-codex-app-server--instance-count)))

(defun agent-shell-codex-app-server--ensure-session-title-slot (client)
  "Ensure CLIENT's shell session has a mutable `:title' slot.

Core agent-shell updates session titles with `map-put!', which can update an
existing alist key but cannot add a missing key in place."
  (when-let* ((buffer (map-elt client :context-buffer))
              (_ (buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (and (boundp 'agent-shell--state)
                 (map-elt agent-shell--state :session)
                 (not (assoc :title (map-elt agent-shell--state :session))))
        (map-put! agent-shell--state
                  :session
                  (map-insert (map-elt agent-shell--state :session)
                              :title
                              nil))))))

(defun agent-shell-codex-app-server--current-session-id (client)
  "Return the current Agent Shell session id for CLIENT."
  (or (when-let* ((buffer (map-elt client :context-buffer))
                  (_ (buffer-live-p buffer)))
        (with-current-buffer buffer
          (when (boundp 'agent-shell--state)
            (map-nested-elt agent-shell--state '(:session :id)))))
      (map-elt client :thread-id)))

(defun agent-shell-codex-app-server--update-session-title (client params)
  "Apply a thread title update from PARAMS to CLIENT's shell state."
  (let ((thread-id (map-elt params 'threadId)))
    (when (and thread-id
               (equal thread-id
                      (agent-shell-codex-app-server--current-session-id client))
               (map-contains-key params 'threadName))
      (when-let* ((buffer (map-elt client :context-buffer))
                  (_ (buffer-live-p buffer)))
        (with-current-buffer buffer
          (when (and (boundp 'agent-shell--state)
                     (eq (map-elt agent-shell--state :client) client)
                     (map-elt agent-shell--state :session))
            (agent-shell-codex-app-server--ensure-session-title-slot client)
            (if (derived-mode-p 'agent-shell-mode)
                (agent-shell-session-name--apply thread-id (map-elt params 'threadName) t)
              (map-put! (map-elt agent-shell--state :session)
                        :title (map-elt params 'threadName)))))))))

(defun agent-shell-codex-app-server--restore-session-name (client result)
  "Restore CLIENT's persisted name from a successful thread RESULT."
  (when-let* (((map-contains-key (map-elt result 'thread) 'name))
              (buffer (map-elt client :context-buffer))
              ((buffer-live-p buffer))
              ((with-current-buffer buffer
                 (and (boundp 'agent-shell--state)
                      (eq (map-elt agent-shell--state :client) client)))))
    (agent-shell-codex-app-server--update-session-title
     client `((threadId . ,(map-nested-elt result '(thread id)))
              (threadName . ,(map-nested-elt result '(thread name)))))))

;;;###autoload
(defun agent-shell-codex-app-server-set-session-name (event)
  "Persist the session name requested by naming EVENT without starting a turn.
EVENT contains :state, :session-id, :name, :on-success and :on-failure."
  (let* ((state (map-elt event :state))
         (client (map-elt state :client))
         (buffer (map-elt state :buffer)))
    (unless (and (agent-shell-codex-app-server-client-p client)
                 (agent-shell-codex-app-server--client-started-p client)
                 (buffer-live-p buffer)
                 (eq (buffer-local-value 'agent-shell--state buffer) state)
                 (not (map-elt client :shutting-down))
                 (not (map-elt client :reconnecting)))
      (user-error "Use a connected Codex app-server shell; wait for reconnect to finish"))
    (agent-shell-codex-app-server--send-rpc-request
     :client client :buffer buffer :method "thread/name/set"
     :params `((threadId . ,(map-elt event :session-id))
               (name . ,(map-elt event :name)))
     :on-success (lambda (_result) (funcall (map-elt event :on-success)))
     :on-failure (lambda (reason &rest _)
                   (funcall (map-elt event :on-failure)
                            (agent-shell-codex-app-server--error-message-text reason))))))

;;;###autoload
(cl-defun agent-shell-codex-app-server-make-client (&key command
                                                         command-params
                                                         environment-variables
                                                         context-buffer
                                                         approval-policy
                                                         sandbox-mode
                                                         connection-type)
  "Create a Codex app-server client.

Use COMMAND, COMMAND-PARAMS, ENVIRONMENT-VARIABLES, CONTEXT-BUFFER,
APPROVAL-POLICY, SANDBOX-MODE, and CONNECTION-TYPE."
  (unless command
    (error ":command is required"))
  (unless (executable-find command)
    (error "\"%s\" command line utility not found. Please install it" command))
  (list (cons :backend 'codex-app-server)
        (cons :instance-count (agent-shell-codex-app-server--next-instance-count))
        (cons :process nil)
        (cons :stderr-buffer nil)
        (cons :command command)
        (cons :command-params command-params)
        (cons :connection-type (or connection-type
                                   agent-shell-codex-app-server-connection-type))
        (cons :environment-variables environment-variables)
        (cons :context-buffer context-buffer)
        (cons :partial-output "")
        (cons :partial-chunks nil)
        (cons :agent-waits (make-hash-table :test #'equal))
        (cons :streamed-messages (make-hash-table :test #'equal))
        (cons :sub-agents (make-hash-table :test #'equal))
        (cons :echo-lines nil)
        (cons :message-queue nil)
        (cons :message-queue-busy nil)
        (cons :message-drain-timer nil)
        (cons :request-id 0)
        (cons :pending-requests (make-hash-table :test #'equal))
        (cons :notification-handlers nil)
        (cons :request-handlers nil)
        (cons :error-handlers nil)
        (cons :mcp-server-statuses nil)
        (cons :pending-permissions (make-hash-table :test #'equal))
        (cons :reading-request nil)
        (cons :async-questions (make-hash-table :test #'equal))
        (cons :tool-items (make-hash-table :test #'equal))
        (cons :tool-outputs (make-hash-table :test #'equal))
        (cons :tool-output-chunks (make-hash-table :test #'equal))
        (cons :pending-tool-output-items (make-hash-table :test #'equal))
        (cons :tool-output-flush-timer nil)
        (cons :web-search-results (make-hash-table :test #'equal))
        (cons :web-search-result-ids nil)
        (cons :citation-buffers (make-hash-table :test #'equal))
        (cons :thread-id nil)
        (cons :active-turn-id nil)
        (cons :current-model-id nil)
        (cons :available-models nil)
        (cons :model-provider nil)
        (cons :catalog-request nil)
        (cons :catalog-dirty nil)
        (cons :reasoning-effort "medium")
        (cons :effort-before-persistent nil)
        (cons :daybreak nil)
        (cons :daybreak-pending nil)
        (cons :reconnecting nil)
        (cons :latest-token-usage nil)
        (cons :turn-diff nil)
        (cons :proposed-plan nil)
        (cons :review-text nil)
        (cons :thread-ended nil)
        (cons :codex-status nil)
        (cons :last-error-turn nil)
        (cons :early-completion nil)
        (cons :pending-agent-message nil)
        (cons :pending-prompt nil)
        (cons :dismissed-turn-ids nil)
        (cons :interrupt-next-turn nil)
        (cons :approval-policy (or approval-policy "on-request"))
        (cons :sandbox-mode (or sandbox-mode "workspace-write"))
        (cons :shutting-down nil)))

;;;###autoload
(defun agent-shell-codex-app-server-client-p (client)
  "Return non-nil if CLIENT is a Codex app-server client."
  (eq (map-elt client :backend) 'codex-app-server))

(defun agent-shell-codex-app-server--agent-table (client key)
  "Return CLIENT's agent tracking table KEY, adding it to older clients."
  (unless (assq key client)
    (nconc client (list (cons key (make-hash-table :test #'equal)))))
  (map-elt client key))

(defun agent-shell-codex-app-server--track-agent-item (client item started)
  "Track CLIENT's waits and sub-agents from ITEM, STARTED or completed."
  (let ((changed t))
    (pcase (map-elt item 'type)
      ("sleep"
       (let ((waits (agent-shell-codex-app-server--agent-table client :agent-waits)))
         (if started
             (puthash (map-elt item 'id)
                      (format "Sleeping for %gs" (/ (or (map-elt item 'durationMs) 0) 1000.0))
                      waits)
           (remhash (map-elt item 'id) waits))))
      ("collabAgentToolCall"
       (if (not (equal (map-elt item 'tool) "wait"))
           (setq changed nil)
         (if started
             (puthash (map-elt item 'id) t (agent-shell-codex-app-server--agent-table client :agent-waits))
           (remhash (map-elt item 'id) (agent-shell-codex-app-server--agent-table client :agent-waits)))))
      ("subAgentActivity"
       (let ((agents (agent-shell-codex-app-server--agent-table client :sub-agents))
             (thread (or (map-elt item 'agentThreadId) (map-elt item 'agentPath))))
         (pcase (map-elt item 'kind)
           ("started" (puthash thread (or (map-elt item 'agentPath) "agent") agents))
           ((or "completed" "interrupted") (remhash thread agents))
           (_ (setq changed nil)))))
      (_ (setq changed nil)))
    (when changed
      (agent-shell-codex-app-server--agents-changed client))))

(defun agent-shell-codex-app-server--clear-agent-waits (client &optional agents)
  "Forget CLIENT's agent waits, and its sub-agents too when AGENTS."
  (clrhash (agent-shell-codex-app-server--agent-table client :agent-waits))
  (when agents
    (clrhash (agent-shell-codex-app-server--agent-table client :sub-agents)))
  (agent-shell-codex-app-server--agents-changed client))

(defun agent-shell-codex-app-server--agents-changed (client)
  "Refresh the mode line of CLIENT's shell after its agent work changed."
  (when-let* ((buffer (map-elt client :context-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (force-mode-line-update))))

(defun agent-shell-codex-app-server-background-work (client)
  "Return descriptions of sleeps and agent waits blocking CLIENT's turn."
  (when (agent-shell-codex-app-server-client-p client)
    (let ((waits (hash-table-values (agent-shell-codex-app-server--agent-table client :agent-waits))))
      (append (seq-filter #'stringp waits)
              (when (memq t waits)
                (or (sort (hash-table-values
                           (agent-shell-codex-app-server--agent-table client :sub-agents))
                          #'string<)
                    (list "Waiting for agents")))))))

(defun agent-shell-codex-app-server--client-started-p (client)
  "Return non-nil if CLIENT has a live process."
  (and (map-elt client :process)
       (process-live-p (map-elt client :process))))

(defun agent-shell-codex-app-server--decode-display-json (text)
  "Parse JSON TEXT for display, keeping false, null and empty values distinct."
  (json-parse-string text :null-object nil :false-object :json-false))

(defun agent-shell-codex-app-server--decode-message (line)
  "Parse LINE as JSON-RPC data."
  (let ((message (json-parse-string line :object-type 'alist :array-type 'list
                                    :null-object nil :false-object nil)))
    ;; Decoding false as nil suits protocol fields, but it would show a
    ;; tool's own false and empty results as null.
    (when-let* (((string-search "\"structuredContent\"" line))
                (result (map-nested-elt message '(params item result)))
                ((consp result))
                (cell (assq 'structuredContent result)))
      (setcdr cell (map-nested-elt (agent-shell-codex-app-server--decode-display-json line)
                                   '("params" "item" "result" "structuredContent"))))
    message))

(defun agent-shell-codex-app-server--make-error (message &optional data)
  "Build an error object with MESSAGE and optional DATA."
  (append (list (cons 'message message))
          (when data
            (list (cons 'data data)))))

(defun agent-shell-codex-app-server--json-bool (value)
  "Return VALUE encoded as a JSON boolean."
  (if value t :json-false))

(defun agent-shell-codex-app-server--json-empty-object ()
  "Return an empty JSON object."
  (make-hash-table :test #'equal))

(defun agent-shell-codex-app-server--approval-request-method-p (method)
  "Return non-nil when METHOD is a supported approval request."
  (member method '("item/commandExecution/requestApproval"
                   "item/fileChange/requestApproval"
                   "item/permissions/requestApproval"
                   "mcpServer/elicitation/request"
                   "execCommandApproval"
                   "applyPatchApproval")))

(defun agent-shell-codex-app-server--user-input-prompt (question)
  "Return a minibuffer prompt for QUESTION."
  (let ((header (map-elt question 'header))
        (text (or (map-elt question 'question) "Answer required")))
    (concat agent-shell-ui--question-prefix
            (if (and (stringp header) (not (string-empty-p header)))
                (format "%s: %s " header text)
              (format "%s " text)))))

(defun agent-shell-codex-app-server--read-user-input-text (question)
  "Read a non-empty free-form answer for QUESTION."
  (let (answer)
    (while (string-empty-p (or answer ""))
      (setq answer
            (if (map-elt question 'isSecret)
                (read-passwd (agent-shell-codex-app-server--user-input-prompt
                              question))
              (read-string (agent-shell-codex-app-server--user-input-prompt
                            question)))))
    (concat "user_note: " answer)))

(defun agent-shell-codex-app-server--read-user-input-option (question options)
  "Read an answer to QUESTION from OPTIONS or free-form input."
  (let* ((other-label "Other (free-form)")
         (labels (seq-map (lambda (option)
                            (map-elt option 'label))
                          options))
         (choices (if (map-elt question 'isOther)
                      (append labels (list other-label))
                    labels))
         (completion-extra-properties
          `(:annotation-function
            ,(lambda (candidate)
               (when-let* ((option
                            (seq-find
                             (lambda (entry)
                               (equal candidate (map-elt entry 'label)))
                             options))
                           (description (map-elt option 'description))
                           ((not (string-empty-p description))))
                 (concat "  " description)))))
         (answer (completing-read
                  (agent-shell-codex-app-server--user-input-prompt question)
                  choices nil t)))
    (if (equal answer other-label)
        (agent-shell-codex-app-server--read-user-input-text question)
      answer)))

(defun agent-shell-codex-app-server--collect-user-input-answers (params)
  "Prompt for and return structured answers to PARAMS."
  (let (answers)
    (dolist (question (map-elt params 'questions))
      (when-let* ((id (map-elt question 'id)))
        (let ((options (seq-filter
                        (lambda (option)
                          (stringp (map-elt option 'label)))
                        (map-elt question 'options))))
          (push (cons id
                      ;; An empty choice leaves the question unanswered.
                      `((answers . ,(or (remove "" (list (if options
                                                             (agent-shell-codex-app-server--read-user-input-option
                                                              question options)
                                                           (agent-shell-codex-app-server--read-user-input-text
                                                            question))))
                                        []))))
                answers))))
    `((answers . ,(if answers
                      (nreverse answers)
                    (agent-shell-codex-app-server--json-empty-object))))))

(defun agent-shell-codex-app-server--user-input-timeout-ms (params)
  "Return the auto-resolution timeout from PARAMS when applicable.

For example, `((isBlocking . t))' returns nil, while
`((isBlocking . nil))' returns
`agent-shell-codex-app-server--user-input-timeout'.  A request without
`isBlocking' uses the current protocol's blocking compatibility default."
  (when (and (map-contains-key params 'isBlocking)
             (not (map-elt params 'isBlocking)))
    (or (map-elt params 'autoResolutionMs)
        agent-shell-codex-app-server--user-input-timeout)))

(defvar agent-shell-codex-app-server--innermost-reading nil
  "Bound to the request being answered in the innermost minibuffer.")

(defun agent-shell-codex-app-server--read-for-request (client request-id reader)
  "Return the value of READER, called in CLIENT's shell to answer REQUEST-ID.
Return `agent-shell-codex-app-server--withdrawn' if Codex stops waiting for
the answer first, however READER ends."
  ;; A request and its withdrawal can arrive together before the drain.
  (let* ((resolved (seq-some
                    (lambda (event)
                      (and (equal (map-elt event 'method) "serverRequest/resolved")
                           (equal request-id (map-nested-elt event '(params requestId)))))
                    (map-elt client :message-queue)))
         (reading (list request-id resolved))
         (agent-shell-codex-app-server--innermost-reading reading))
    (agent-shell-codex-app-server--set-state-value client :reading-request reading)
    (unwind-protect
        (let ((value (catch reading
                       (condition-case err
                           (unless resolved
                             (agent-shell-codex-app-server--call-with-buffer client nil reader))
                         ((error quit)
                          (unless (cadr reading)
                            (signal (car err) (cdr err))))))))
          (if (not (cadr reading))
              value
            (message "Codex no longer needs this answer")
            agent-shell-codex-app-server--withdrawn))
      (agent-shell-codex-app-server--set-state-value client :reading-request nil))))

(defun agent-shell-codex-app-server--withdraw-reading (client &optional request-id)
  "Abandon the minibuffer question open for CLIENT.
With REQUEST-ID, do so only if the question belongs to that request."
  (when-let* ((reading (map-elt client :reading-request))
              ((or (not request-id) (equal request-id (car reading)))))
    (setcar (cdr reading) t)
    ;; Leave the process filter first, or it would drop its remaining input.
    ;; Never unwind through a question opened on top of this one.
    (run-at-time 0 nil (lambda ()
                         (when (eq reading agent-shell-codex-app-server--innermost-reading)
                           (throw reading nil))))))

(defun agent-shell-codex-app-server--request-agent (client params)
  "Identify a sub-agent asking through CLIENT from request PARAMS."
  (when-let* ((thread (map-elt params 'threadId))
              (parent (map-elt client :thread-id))
              ((not (equal thread parent))))
    (let ((path (gethash thread (agent-shell-codex-app-server--agent-table client :sub-agents))))
      (if (and path (not (equal path "agent"))) path thread))))

(defun agent-shell-codex-app-server--request-prefix (client params)
  "Identify CLIENT and any requesting sub-agent in PARAMS."
  (concat (agent-shell-ui--make-question-prefix (map-elt client :context-buffer) "Codex")
          (when-let* ((agent (agent-shell-codex-app-server--request-agent client params)))
            (format "[%s] " agent))))

(defun agent-shell-codex-app-server--handle-user-input-request (client request)
  "Prompt for answers to app-server user-input REQUEST for CLIENT."
  (let* ((params (or (map-elt request 'params) '()))
         (agent-shell-ui--question-prefix
          (agent-shell-codex-app-server--request-prefix client params))
         (request-id (map-elt request 'id)))
    (condition-case err
        (let ((result
               (agent-shell-codex-app-server--read-for-request
                client request-id
                (lambda ()
                  (if-let* ((timeout-ms
                             (agent-shell-codex-app-server--user-input-timeout-ms
                              params)))
                      (with-timeout
                          ((/ timeout-ms 1000.0)
                           agent-shell-codex-app-server--auto-resolved)
                        (agent-shell-codex-app-server--collect-user-input-answers
                         params))
                    (agent-shell-codex-app-server--collect-user-input-answers
                     params))))))
          (unless (eq result agent-shell-codex-app-server--withdrawn)
            (agent-shell-codex-app-server--send-rpc-response
             :client client
             :request-id request-id
             :result (if (eq result agent-shell-codex-app-server--auto-resolved)
                         `((answers . ,(agent-shell-codex-app-server--json-empty-object)))
                       result))))
      (quit
       (agent-shell-codex-app-server-interrupt client))
      (error
       (agent-shell-codex-app-server--send-rpc-error
        :client client
        :request-id request-id
        :code -32603
        :message (error-message-string err))
       (agent-shell-codex-app-server--call-error-handlers
        client
        (format "Failed to request user input: %s" (error-message-string err))
        request)))))

(defun agent-shell-codex-app-server--mcp-form-request-p (params)
  "Return non-nil when PARAMS contain a non-empty standard MCP form."
  (and (equal (map-elt params 'mode) "form")
       (map-nested-elt params '(requestedSchema properties))))

(defun agent-shell-codex-app-server--mcp-form-prefix (params)
  "Return a prompt prefix attributing an MCP form in PARAMS to its server.

Form fields are collected straight from the minibuffer, so the prefix is
the only place the user sees who is asking for the value.  For example,
`((serverName . \"docs\"))' returns \"[docs] \" while PARAMS without a
server name returns an empty string."
  (if-let* ((server-name (map-elt params 'serverName))
            ((stringp server-name))
            ((not (string-empty-p server-name))))
      (format "[%s] " server-name)
    ""))

(defun agent-shell-codex-app-server--mcp-form-prompt (prefix name schema required)
  "Return a minibuffer prompt for MCP form NAME using SCHEMA and REQUIRED.

PREFIX attributes the form to its MCP server.  For example, prefix
\"[docs] \", name \"path\" and SCHEMA `((description . \"Doc path\"))'
with REQUIRED nil returns \"[docs] path (optional) - Doc path: \"."
  (let ((title (or (map-elt schema 'title) name))
        (description (map-elt schema 'description)))
    (format "%s%s%s%s: "
            prefix
            title
            (if required "" " (optional)")
            (if (and (stringp description)
                     (not (string-empty-p description)))
                (format " - %s" description)
              ""))))

(defun agent-shell-codex-app-server--mcp-form-choice-pairs (schema)
  "Return display/value pairs for an enum form SCHEMA."
  (let ((options (or (map-elt schema 'oneOf)
                     (map-elt schema 'anyOf))))
    (cond
     (options
      (seq-map (lambda (option)
                 (cons (or (map-elt option 'title)
                           (map-elt option 'const))
                       (map-elt option 'const)))
               options))
     ((map-elt schema 'enum)
      (let ((names (map-elt schema 'enumNames)))
        (seq-map-indexed
         (lambda (value index)
           (cons (or (and names
                          (< index (length names))
                          (seq-elt names index))
                     value)
                 value))
         (map-elt schema 'enum)))))))

(defun agent-shell-codex-app-server--mcp-form-default-label (schema choices)
  "Return the display label for SCHEMA's default among CHOICES."
  (when-let* (((map-contains-key schema 'default))
              (choice
               (seq-find (lambda (entry)
                           (equal (cdr entry) (map-elt schema 'default)))
                         choices)))
    (car choice)))

(defun agent-shell-codex-app-server--read-mcp-form-choice (prompt schema required)
  "Read one MCP form choice using PROMPT, SCHEMA, and REQUIRED."
  (let* ((choices (agent-shell-codex-app-server--mcp-form-choice-pairs schema))
         (labels (seq-map #'car choices)))
    (unless choices
      (error "MCP form choice has no supported values"))
    (let ((answer (completing-read
                   prompt
                   (if required labels (cons "" labels))
                   nil t nil nil
                   (agent-shell-codex-app-server--mcp-form-default-label
                    schema choices))))
      (if (string-empty-p answer)
          agent-shell-codex-app-server--omitted
        (map-elt choices answer)))))

(defun agent-shell-codex-app-server--mcp-form-number-valid-p (value schema)
  "Return non-nil when numeric VALUE satisfies form SCHEMA."
  (and (or (not (map-contains-key schema 'minimum))
           (>= value (map-elt schema 'minimum)))
       (or (not (map-contains-key schema 'maximum))
           (<= value (map-elt schema 'maximum)))))

(defun agent-shell-codex-app-server--read-mcp-form-number (prompt schema required)
  "Read a numeric MCP form value using PROMPT, SCHEMA, and REQUIRED."
  (let ((regexp (if (equal (map-elt schema 'type) "integer")
                    "\\`[+-]?[0-9]+\\'"
                  "\\`[+-]?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][+-]?[0-9]+\\)?\\'"))
        value
        done)
    (while (not done)
      (let ((answer
             (read-string prompt nil nil
                          (when (map-contains-key schema 'default)
                            (number-to-string (map-elt schema 'default))))))
        (cond
         ((and (not required) (string-empty-p answer))
          (setq value agent-shell-codex-app-server--omitted
                done t))
         ((string-match-p regexp answer)
          (let ((number (string-to-number answer)))
            (if (agent-shell-codex-app-server--mcp-form-number-valid-p
                 number schema)
                (setq value number
                      done t)
              (message "Value is outside the allowed range"))))
         (t
          (message "Enter a valid %s" (map-elt schema 'type))))))
    value))

(defun agent-shell-codex-app-server--mcp-form-string-valid-p (value schema)
  "Return non-nil when string VALUE satisfies form SCHEMA."
  (and (or (not (map-contains-key schema 'minLength))
           (>= (length value) (map-elt schema 'minLength)))
       (or (not (map-contains-key schema 'maxLength))
           (<= (length value) (map-elt schema 'maxLength)))))

(defun agent-shell-codex-app-server--read-mcp-form-string (prompt schema required)
  "Read a string MCP form value using PROMPT, SCHEMA, and REQUIRED."
  (let (value done)
    (while (not done)
      (let ((answer (read-string prompt nil nil (map-elt schema 'default))))
        (cond
         ((and (not required) (string-empty-p answer))
          (setq value agent-shell-codex-app-server--omitted
                done t))
         ((agent-shell-codex-app-server--mcp-form-string-valid-p answer schema)
          (setq value answer
                done t))
         (t
          (message "Text does not satisfy the requested length")))))
    value))

(defun agent-shell-codex-app-server--read-mcp-form-boolean (prompt schema required)
  "Read a boolean MCP form value using PROMPT, SCHEMA, and REQUIRED."
  (let* ((choices (if required '("Yes" "No") '("" "Yes" "No")))
         (default (when (map-contains-key schema 'default)
                    (if (map-elt schema 'default) "Yes" "No")))
         (answer (completing-read prompt choices nil t nil nil default)))
    (pcase answer
      ("Yes" t)
      ("No" (agent-shell-codex-app-server--json-bool nil))
      (_ agent-shell-codex-app-server--omitted))))

(defun agent-shell-codex-app-server--read-mcp-form-array (prompt schema required)
  "Read an array MCP form value using PROMPT, SCHEMA, and REQUIRED."
  (let* ((item-schema (map-elt schema 'items))
         (choices (agent-shell-codex-app-server--mcp-form-choice-pairs item-schema))
         (labels (seq-map #'car choices))
         (defaults (seq-keep (lambda (value) (car (rassoc value choices)))
                             (map-elt schema 'default)))
         (commas (seq-some (lambda (label) (string-search "," label)) labels))
         (crm-separator (if commas "[ \t]*;[ \t]*" crm-separator))
         (prompt (if commas (concat prompt "(separate with ;) ") prompt))
         (minimum (or (map-elt schema 'minItems) 0))
         (maximum (map-elt schema 'maxItems))
         value
         done)
    (unless choices
      (error "MCP form array has no supported values"))
    (while (not done)
      (let* ((answers (completing-read-multiple
                       prompt labels nil t
                       (when defaults (string-join defaults (if commas ";" ",")))))
             (values (seq-map (lambda (answer)
                                (map-elt choices answer))
                              answers)))
        (cond
         ((and (not required) (null values))
          (setq value agent-shell-codex-app-server--omitted
                done t))
         ((< (length values) minimum)
          (message "Select at least %s value(s)" minimum))
         ((and maximum (> (length values) maximum))
          (message "Select at most %s value(s)" maximum))
         (t
          (setq value (vconcat values)
                done t)))))
    value))

(defun agent-shell-codex-app-server--read-mcp-form-value (prefix name schema required)
  "Read MCP form field NAME from SCHEMA, honoring PREFIX and REQUIRED."
  (let ((prompt (agent-shell-codex-app-server--mcp-form-prompt
                 prefix name schema required)))
    (cond
     ((seq-contains-p '("integer" "number") (map-elt schema 'type))
      (agent-shell-codex-app-server--read-mcp-form-number
       prompt schema required))
     ((equal (map-elt schema 'type) "boolean")
      (agent-shell-codex-app-server--read-mcp-form-boolean
       prompt schema required))
     ((equal (map-elt schema 'type) "array")
      (agent-shell-codex-app-server--read-mcp-form-array
       prompt schema required))
     ((agent-shell-codex-app-server--mcp-form-choice-pairs schema)
      (agent-shell-codex-app-server--read-mcp-form-choice
       prompt schema required))
     ((equal (map-elt schema 'type) "string")
      (agent-shell-codex-app-server--read-mcp-form-string
       prompt schema required))
     (t
      (error "Unsupported MCP form field type: %s"
             (map-elt schema 'type))))))

(defun agent-shell-codex-app-server--collect-mcp-form-content (params)
  "Read and return structured MCP form content from PARAMS."
  (let ((properties (map-nested-elt params '(requestedSchema properties)))
        (required-fields (map-nested-elt params '(requestedSchema required)))
        (prefix (concat agent-shell-ui--question-prefix
                        (agent-shell-codex-app-server--mcp-form-prefix params)))
        content)
    (dolist (property properties)
      (let* ((name (symbol-name (car property)))
             (value (agent-shell-codex-app-server--read-mcp-form-value
                     prefix
                     name
                     (cdr property)
                     (seq-contains-p required-fields name))))
        (unless (eq value agent-shell-codex-app-server--omitted)
          (push (cons (car property) value) content))))
    (or (nreverse content)
        (agent-shell-codex-app-server--json-empty-object))))

(defun agent-shell-codex-app-server--send-mcp-elicitation-result (client request action content)
  "Respond to MCP elicitation REQUEST through CLIENT with ACTION and CONTENT."
  (agent-shell-codex-app-server--send-rpc-response
   :client client
   :request-id (map-elt request 'id)
   :result `((action . ,action)
             (content . ,content)
             (_meta . nil))))

(defun agent-shell-codex-app-server--handle-mcp-form-request (client request)
  "Collect and respond to a standard MCP form REQUEST for CLIENT."
  (condition-case err
      (let ((content
             (agent-shell-codex-app-server--read-for-request
              client (map-elt request 'id)
              (lambda ()
                (let ((agent-shell-ui--question-prefix
                       (agent-shell-codex-app-server--request-prefix client (map-elt request 'params))))
                  (agent-shell-codex-app-server--collect-mcp-form-content
                   (map-elt request 'params)))))))
        (unless (eq content agent-shell-codex-app-server--withdrawn)
          (agent-shell-codex-app-server--send-mcp-elicitation-result
           client request "accept" content)))
    (quit
     (agent-shell-codex-app-server--send-mcp-elicitation-result
      client request "cancel" nil))
    (error
     (agent-shell-codex-app-server--send-mcp-elicitation-result
      client request "decline" nil)
     (agent-shell-codex-app-server--call-error-handlers
      client
      (format "Failed to render MCP form: %s" (error-message-string err))
      request))))

(defun agent-shell-codex-app-server--decline-unsupported-mcp-form (client request)
  "Decline unsupported MCP form REQUEST for CLIENT."
  (agent-shell-codex-app-server--send-mcp-elicitation-result
   client request "decline" nil))

(defun agent-shell-codex-app-server--unsupported-request-message (method)
  "Return an error message for unsupported server request METHOD."
  (format "Unsupported Codex app-server request: %s" method))

(defun agent-shell-codex-app-server--read-command-action-p (action)
  "Return non-nil when ACTION represents a read-only command action."
  (member (map-elt action 'type) '("read" "listFiles" "search")))

(defun agent-shell-codex-app-server--command-actions-kind (actions)
  "Return the tool kind that best matches command ACTIONS."
  (if (and actions
           (seq-every-p #'agent-shell-codex-app-server--read-command-action-p
                        actions))
      "read"
    "execute"))

(defun agent-shell-codex-app-server--command-kind (item)
  "Return the tool kind that best matches command execution ITEM."
  (agent-shell-codex-app-server--command-actions-kind
   (map-elt item 'commandActions)))

(defun agent-shell-codex-app-server--command-text (command)
  "Return COMMAND as a displayable string, or nil without a command."
  (cond
   ((stringp command) command)
   ((consp command) (string-join command " "))))

(defun agent-shell-codex-app-server--display-kind-prefixes (kind)
  "Return display prefixes that should be stripped for KIND."
  (pcase kind
    ("execute" '("execute" "run"))
    ("search" '("search" "find"))
    ("read" '("read"))
    ("edit" '("edit"))
    (_ (delq nil (list kind)))))

(defun agent-shell-codex-app-server--strip-kind-prefix (text kind)
  "Return TEXT without redundant leading KIND prefix."
  (if (not (stringp text))
      text
    (let ((trimmed text)
          (case-fold-search t))
      (dolist (prefix (agent-shell-codex-app-server--display-kind-prefixes kind))
        (when (and prefix
                   (string-match (concat "\\`" (regexp-quote prefix) "[[:space:]]+")
                                 trimmed))
          (setq trimmed (string-trim-left
                         (substring trimmed (match-end 0))))))
      trimmed)))

(defun agent-shell-codex-app-server--callback-buffer (client &optional buffer)
  "Return a live callback buffer for CLIENT, preferring BUFFER."
  (or (and (buffer-live-p buffer) buffer)
      (let ((context-buffer (map-elt client :context-buffer)))
        (and (buffer-live-p context-buffer) context-buffer))))

(defun agent-shell-codex-app-server--call-with-buffer (client buffer callback &rest args)
  "Invoke CALLBACK for CLIENT in BUFFER context with ARGS."
  (if-let* ((target-buffer (agent-shell-codex-app-server--callback-buffer
                            client buffer)))
      (with-current-buffer target-buffer
        (apply callback args))
    (apply callback args)))

(defun agent-shell-codex-app-server--call-error-handlers (client message &optional data)
  "Forward MESSAGE and optional DATA to CLIENT error handlers."
  (dolist (handler (map-elt client :error-handlers))
    (funcall handler (agent-shell-codex-app-server--make-error message data))))

(defun agent-shell-codex-app-server--pty-wrapper-shell ()
  "Return a POSIX shell path for PTY-wrapped app-server commands."
  (or (executable-find "sh")
      (when (and shell-file-name
                 (file-executable-p shell-file-name))
        shell-file-name)))

(defun agent-shell-codex-app-server--pty-wrapper-command (client)
  "Return a raw-mode PTY wrapper command for CLIENT.

The wrapper disables canonical mode and terminal echo before `exec'-ing
the actual Codex command.  This avoids long JSON-RPC request lines being
held up or dropped by the PTY line discipline."
  (when-let* ((shell (agent-shell-codex-app-server--pty-wrapper-shell)))
    (list shell
          "-lc"
          (format "stty raw -echo < /dev/tty && exec %s"
                  (mapconcat #'shell-quote-argument
                             (cons (map-elt client :command)
                                   (map-elt client :command-params))
                             " ")))))

(defun agent-shell-codex-app-server--process-command (client)
  "Return the command list used to start CLIENT."
  (or (and (eq (map-elt client :connection-type) 'pty)
           (agent-shell-codex-app-server--pty-wrapper-command client))
      (cons (map-elt client :command)
            (map-elt client :command-params))))

(defun agent-shell-codex-app-server--track-pty-echo-p (client)
  "Return non-nil when CLIENT should track PTY echoed input."
  (and (eq (map-elt client :connection-type) 'pty)
       (not (agent-shell-codex-app-server--pty-wrapper-command client))))

(defun agent-shell-codex-app-server--write-message (client payload)
  "Write JSON-RPC PAYLOAD to CLIENT."
  (unless (agent-shell-codex-app-server--client-started-p client)
    (error "Codex app-server process is not running"))
  (let ((line (json-encode payload)))
    (when (agent-shell-codex-app-server--track-pty-echo-p client)
      (map-put! client :echo-lines
                (nconc (map-elt client :echo-lines)
                       (list line))))
    (process-send-string
     (map-elt client :process)
     (concat line "\n"))))

(defun agent-shell-codex-app-server--consume-echoed-line (client line)
  "Return non-nil when LINE matches the next echoed request for CLIENT."
  (let ((echo-lines (map-elt client :echo-lines)))
    (when (and echo-lines
               (agent-shell-codex-app-server--track-pty-echo-p client)
               (equal (string-trim-right line "\r+")
                      (seq-first echo-lines)))
      (map-put! client :echo-lines (seq-rest echo-lines))
      t)))

(defun agent-shell-codex-app-server--reject-pending-requests (client message)
  "Reject all pending requests for CLIENT with MESSAGE."
  (let ((pending-requests (map-elt client :pending-requests)))
    ;; A failure callback may enqueue new requests.
    (map-put! client :pending-requests (make-hash-table :test #'equal))
    (maphash
     (lambda (_id pending)
       (when-let* ((on-failure (map-elt pending :on-failure)))
         (agent-shell-codex-app-server--call-with-buffer
          client
          (map-elt pending :buffer)
          on-failure
          (agent-shell-codex-app-server--make-error message)
          nil)))
     pending-requests)
    (clrhash pending-requests))
  (dolist (thread (hash-table-keys (agent-shell-codex-app-server--state-table client :side-threads)))
    (agent-shell-codex-app-server--end-side-question client thread :on-failure message)))

(defun agent-shell-codex-app-server--make-stderr-buffer-name (client)
  "Return a stderr buffer name for CLIENT."
  (format "*agent-shell-codex-app-server-stderr-%s*"
          (map-elt client :instance-count)))

(defun agent-shell-codex-app-server--start-client (client)
  "Start CLIENT."
  (unless (map-elt client :command)
    (error "Client missing :command"))
  (unless (executable-find (map-elt client :command))
    (error "\"%s\" command line utility not found. Please install it"
           (map-elt client :command)))
  (when (agent-shell-codex-app-server--client-started-p client)
    (error "Client already started"))
  (let* ((process-environment (append (map-elt client :environment-variables)
                                      process-environment))
         (stderr-buffer (get-buffer-create
                         (agent-shell-codex-app-server--make-stderr-buffer-name client)))
         (process
          (make-process
           :name (format "agent-shell-codex-app-server-%s"
                         (map-elt client :instance-count))
           :command (agent-shell-codex-app-server--process-command client)
           :buffer nil
           :coding 'utf-8-unix
           :connection-type (map-elt client :connection-type)
           :stderr stderr-buffer
           :filter (lambda (_process output)
                     (agent-shell-codex-app-server--process-filter client output))
           :sentinel (lambda (_process event)
                       (agent-shell-codex-app-server--process-sentinel client event)))))
    (set-process-query-on-exit-flag process nil)
    (map-put! client :stderr-buffer stderr-buffer)
    (map-put! client :process process)
    client))

(defconst agent-shell-codex-app-server--stopped-message
  "Codex is not running.  Use M-x agent-shell-codex-app-server-reconnect"
  "Reason for refusing requests once the app-server process has ended.")

(defun agent-shell-codex-app-server--stopped-p (client)
  "Return non-nil if CLIENT's process ended, rather than never started."
  (or (map-elt client :shutting-down)
      (and (map-elt client :process)
           (not (agent-shell-codex-app-server--client-started-p client)))))

(defun agent-shell-codex-app-server--ensure-started (client)
  "Start CLIENT if needed, then return it."
  (unless (agent-shell-codex-app-server--client-started-p client)
    (agent-shell-codex-app-server--start-client client))
  client)

(defun agent-shell-codex-app-server--dispatch-notification (client notification)
  "Dispatch translated NOTIFICATION to CLIENT handlers."
  (dolist (handler (map-elt client :notification-handlers))
    (funcall handler notification)))

(defun agent-shell-codex-app-server--dispatch-request (client request)
  "Dispatch translated REQUEST to CLIENT handlers."
  (dolist (handler (map-elt client :request-handlers))
    (funcall handler request)))

(defun agent-shell-codex-app-server--next-request-id (client)
  "Increment and return CLIENT request id."
  (let ((next-id (1+ (map-elt client :request-id))))
    (map-put! client :request-id next-id)
    next-id))

(cl-defun agent-shell-codex-app-server--send-rpc-request (&key client
                                                               method
                                                               params
                                                               buffer
                                                               on-success
                                                               on-failure
                                                               pending-method)
  "Send raw JSON-RPC METHOD with PARAMS via CLIENT.
PENDING-METHOD names the request until its reply, when it must not count
as a request for the current thread."
  ;; Only initialization may replace a process that ended.  Later requests
  ;; rely on a handshake and a thread that a new process knows nothing about.
  (when (and (not (equal method "initialize"))
             (agent-shell-codex-app-server--stopped-p client))
    (error "%s" agent-shell-codex-app-server--stopped-message))
  (agent-shell-codex-app-server--ensure-started client)
  (let* ((id (agent-shell-codex-app-server--next-request-id client))
         (pending `((:method . ,(or pending-method method))
                    (:buffer . ,buffer)
                    (:on-success . ,on-success)
                    (:on-failure . ,on-failure))))
    (puthash id pending (map-elt client :pending-requests))
    (condition-case err
        (agent-shell-codex-app-server--write-message
         client
         `((jsonrpc . ,agent-shell-codex-app-server--jsonrpc-version)
           (id . ,id)
           (method . ,method)
           (params . ,(or params '()))))
      ((error quit)
       ;; A process filter can resolve this request during the write.
       (when (eq pending (gethash id (map-elt client :pending-requests)))
         (remhash id (map-elt client :pending-requests)))
       (signal (car err) (cdr err))))))

(cl-defun agent-shell-codex-app-server--send-rpc-response (&key client
                                                                request-id
                                                                result)
  "Send a JSON-RPC response for REQUEST-ID with RESULT via CLIENT."
  (agent-shell-codex-app-server--write-message
   client
   `((jsonrpc . ,agent-shell-codex-app-server--jsonrpc-version)
     (id . ,request-id)
     (result . ,result))))

(cl-defun agent-shell-codex-app-server--send-rpc-error (&key client
                                                             request-id
                                                             code
                                                             message
                                                             data)
  "Send a JSON-RPC error for REQUEST-ID via CLIENT."
  (let ((error `((code . ,code)
                 (message . ,message))))
    (when data
      (setq error (append error `((data . ,data)))))
    (agent-shell-codex-app-server--write-message
     client
     `((jsonrpc . ,agent-shell-codex-app-server--jsonrpc-version)
       (id . ,request-id)
       (error . ,error)))))

(cl-defun agent-shell-codex-app-server--send-rpc-notification (&key client
                                                                    method
                                                                    params)
  "Send a JSON-RPC notification METHOD with PARAMS via CLIENT."
  (agent-shell-codex-app-server--write-message
   client
   `((jsonrpc . ,agent-shell-codex-app-server--jsonrpc-version)
     (method . ,method)
     (params . ,(or params '())))))

(defun agent-shell-codex-app-server--normalize-status (status)
  "Translate app-server STATUS into an agent-shell status string."
  (pcase status
    ((or "inProgress" "running") "in_progress")
    ("completed" "completed")
    ("failed" "failed")
    ("declined" "failed")
    ((or "interrupted" "blocked" "stopped") "failed")
    (_ (or status "in_progress"))))

(defun agent-shell-codex-app-server--normalize-stop-reason (turn)
  "Translate TURN status to an ACP-like stop reason."
  (pcase (map-elt turn 'status)
    ("completed" "end_turn")
    ("failed"
     (if (string-match-p "cancel" (or (map-nested-elt turn '(error message)) ""))
         "cancelled"
       "refusal"))
    (_ "cancelled")))

(defun agent-shell-codex-app-server--format-timestamp (seconds)
  "Format unix SECONDS as ISO-8601 UTC."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ"
                      (seconds-to-time seconds)
                      t))

(defun agent-shell-codex-app-server--file-uri-to-path (uri)
  "Turn file URI into a local path."
  (when (and (stringp uri)
             (string-prefix-p "file://" uri))
    (url-unhex-string (string-remove-prefix "file://" uri))))

(defun agent-shell-codex-app-server--model-id (model)
  "Return the canonical identifier for MODEL."
  (or (map-elt model 'model)
      (map-elt model 'id)))

(defun agent-shell-codex-app-server--find-model (client &optional model-id)
  "Return CLIENT model matching MODEL-ID, or the current model."
  (let ((target-id (or model-id
                       (map-elt client :current-model-id))))
    (seq-find (lambda (model)
                (equal (agent-shell-codex-app-server--model-id model)
                       target-id))
              (map-elt client :available-models))))

(defun agent-shell-codex-app-server--efforts (model)
  "Return the reasoning options advertised by MODEL for interactive use."
  (seq-remove (lambda (option)
                (and (equal (map-elt option 'reasoningEffort) "persistent")
                     (or (map-elt model 'hidden)
                         (equal (agent-shell-codex-app-server--model-id model) "gpt-reserve"))))
              (append (map-elt model 'supportedReasoningEfforts) nil)))

(defun agent-shell-codex-app-server--reasoning-effort-supported-p (client effort &optional model-id)
  "Return non-nil when EFFORT is supported for CLIENT MODEL-ID."
  (when effort
    (let ((model (agent-shell-codex-app-server--find-model client model-id)))
      ;; Custom providers may omit the catalog.  Persistent needs explicit opt-in.
      (if (or (equal effort "persistent")
              (not (seq-empty-p (map-elt model 'supportedReasoningEfforts))))
          (seq-some (lambda (option)
                      (equal (map-elt option 'reasoningEffort) effort))
                    (agent-shell-codex-app-server--efforts model))
        t))))

(defun agent-shell-codex-app-server--default-reasoning-effort (client &optional model-id)
  "Return the default reasoning effort for CLIENT MODEL-ID."
  (let* ((model (agent-shell-codex-app-server--find-model client model-id))
         (options (agent-shell-codex-app-server--efforts model))
         (default (map-elt model 'defaultReasoningEffort)))
    (or (and (agent-shell-codex-app-server--reasoning-effort-supported-p
              client default model-id)
             default)
        (map-elt (car options) 'reasoningEffort)
        (unless (equal (map-elt client :reasoning-effort) "persistent")
          (map-elt client :reasoning-effort))
        "medium")))

(defun agent-shell-codex-app-server--resolve-reasoning-effort (client &optional model-id effort)
  "Return the best reasoning effort for CLIENT MODEL-ID and EFFORT."
  (let ((candidate (or effort
                       (map-elt client :reasoning-effort))))
    (if (agent-shell-codex-app-server--reasoning-effort-supported-p
         client candidate model-id)
        candidate
      (agent-shell-codex-app-server--default-reasoning-effort
       client model-id))))

(defun agent-shell-codex-app-server--reasoning-mode-id (effort)
  "Return the synthetic mode identifier for EFFORT."
  (when effort
    (format "reasoning:%s" effort)))

(defun agent-shell-codex-app-server--mode-id-to-reasoning-effort (mode-id)
  "Return the reasoning effort encoded in MODE-ID."
  (when (and (stringp mode-id)
             (string-prefix-p "reasoning:" mode-id))
    (string-remove-prefix "reasoning:" mode-id)))

(defun agent-shell-codex-app-server--reasoning-mode-name (effort)
  "Return the display name for reasoning EFFORT."
  (pcase effort
    ("xhigh" "XHigh")
    (_ (capitalize (or effort "")))))

(defun agent-shell-codex-app-server--translate-modes (client &optional model-id effort)
  "Translate CLIENT reasoning options for MODEL-ID and current EFFORT."
  (let* ((current (agent-shell-codex-app-server--resolve-reasoning-effort
                   client model-id effort))
         (options (agent-shell-codex-app-server--efforts
                   (agent-shell-codex-app-server--find-model client model-id))))
    `((currentModeId . ,(agent-shell-codex-app-server--reasoning-mode-id current))
      (availableModes
       . ,(mapcar
           (lambda (option)
             (let ((value (map-elt option 'reasoningEffort)))
               `((id . ,(agent-shell-codex-app-server--reasoning-mode-id value))
                 (name . ,(agent-shell-codex-app-server--reasoning-mode-name value))
                 (description . ,(or (map-elt option 'description)
                                     (format "Reasoning effort: %s" value))))))
           (or options (list (list (cons 'reasoningEffort current)))))))))

(defun agent-shell-codex-app-server--apply-settings (client model-id effort)
  "Apply confirmed MODEL-ID and EFFORT to CLIENT and its shell."
  (let ((previous (map-elt client :reasoning-effort)))
    ;; Both the RPC reply and the settings notification can arrive first.
    (when (and (equal effort "persistent") (not (equal effort previous)))
      (agent-shell-codex-app-server--set-state-value client :effort-before-persistent previous))
    (map-put! client :current-model-id model-id)
    (map-put! client :reasoning-effort effort)
    (agent-shell-codex-app-server--synchronize-models client)
    ;; Availability depends on the model: Reserve offers no Persistent mode.
    (agent-shell-codex-app-server--announce-commands client)
    (unless (equal previous effort)
      (agent-shell-codex-app-server--dispatch-current-mode-update client effort))))

(defun agent-shell-codex-app-server--dispatch-current-mode-update (client effort)
  "Notify CLIENT that the current reasoning EFFORT changed."
  (agent-shell-codex-app-server--dispatch-notification
   client
   `((method . "session/update")
     (params . ((update . ((sessionUpdate . "current_mode_update")
                           (currentModeId . ,(agent-shell-codex-app-server--reasoning-mode-id
                                              effort)))))))))

(defun agent-shell-codex-app-server--translate-models (models)
  "Translate MODELS to the shape used by agent-shell."
  (mapcar (lambda (model)
            `((modelId . ,(agent-shell-codex-app-server--model-id model))
              (name . ,(or (map-elt model 'displayName)
                           (map-elt model 'model)
                           (map-elt model 'id)))
              (description . ,(map-elt model 'description))))
          models))

(defun agent-shell-codex-app-server--session-response (client result)
  "Translate RESULT for CLIENT into an ACP-like session response."
  (let* ((thread (map-elt result 'thread))
         (thread-id (map-elt thread 'id))
         (model-id (or (map-elt result 'model)
                       (map-elt client :current-model-id)
                       (map-elt (seq-find (lambda (model)
                                            (map-elt model 'isDefault))
                                          (map-elt client :available-models))
                                'model)))
         (reasoning-effort
          (agent-shell-codex-app-server--resolve-reasoning-effort
           client
           model-id
           (or (map-elt result 'reasoningEffort)
               ;; An explicit null means the model's own default.
               (when (assq 'reasoningEffort result)
                 (agent-shell-codex-app-server--default-reasoning-effort client model-id))
               (map-elt client :reasoning-effort)))))
    (unless (equal thread-id (map-elt client :thread-id))
      (map-put! client :latest-token-usage nil)
      (agent-shell-codex-app-server--set-state-value client :turn-diff nil)
      (agent-shell-codex-app-server--set-state-value client :proposed-plan nil))
    (map-put! client :thread-id thread-id)
    (agent-shell-codex-app-server--set-state-value
     client :model-provider (or (map-elt result 'modelProvider) (map-elt thread 'modelProvider)))
    (agent-shell-codex-app-server--set-state-value client :thread-ended nil)
    (agent-shell-codex-app-server--record-status client (map-elt thread 'status))
    (agent-shell-codex-app-server--set-state-value
     client :daybreak (agent-shell-codex-app-server--daybreak-choice thread))
    (map-put! client :current-model-id model-id)
    (map-put! client :reasoning-effort reasoning-effort)
    `((sessionId . ,thread-id)
      (modes . ,(agent-shell-codex-app-server--translate-modes
                 client model-id reasoning-effort))
      (models . ((currentModelId . ,model-id)
                 (availableModels . ,(agent-shell-codex-app-server--translate-models
                                      (or (map-elt client :available-models) '()))))))))

(defun agent-shell-codex-app-server--session-list-response (result)
  "Translate thread/list RESULT into an ACP-like session list response."
  `((sessions . ,(mapcar (lambda (thread)
                           `((sessionId . ,(map-elt thread 'id))
                             (title . ,(or (map-elt thread 'name)
                                           (map-elt thread 'preview)
                                           "Untitled"))
                             (cwd . ,(map-elt thread 'cwd))
                             (createdAt . ,(agent-shell-codex-app-server--format-timestamp
                                            (map-elt thread 'createdAt)))
                             (updatedAt . ,(agent-shell-codex-app-server--format-timestamp
                                            (map-elt thread 'updatedAt)))))
                         (or (map-elt result 'data) '())))
    (nextCursor . ,(map-elt result 'nextCursor))))

(defun agent-shell-codex-app-server--extract-first-file-change (changes)
  "Extract the first relevant change from CHANGES."
  (let ((change (seq-first changes)))
    (when change
      (let ((diff (map-elt change 'diff))
            (path (map-elt change 'path)))
        (append (list (cons 'path path))
                (when diff
                  (list (cons 'diff diff))))))))

(defun agent-shell-codex-app-server--file-change-kind-type (change)
  "Return CHANGE kind as a string."
  (let ((kind (map-elt change 'kind)))
    (cond
     ((stringp kind)
      kind)
     ((listp kind)
      (map-elt kind 'type)))))

(defun agent-shell-codex-app-server--file-change-destination (change)
  "Return the destination path for a renamed file CHANGE."
  (when-let* ((kind (map-elt change 'kind))
              ((listp kind)))
    (map-elt kind 'move_path)))

(defun agent-shell-codex-app-server--file-change-content-blocks (changes)
  "Return one ACP diff block per hunk of Codex file CHANGES."
  (let (blocks)
    (seq-doseq (change changes)
      (when-let* ((path (or (agent-shell-codex-app-server--file-change-destination change)
                            (map-elt change 'path))))
        (let* ((diff (or (map-elt change 'diff) ""))
               (kind (agent-shell-codex-app-server--file-change-kind-type change))
               (hunks (unless (member kind '("add" "delete"))
                        (agent-shell-codex-app-server--parse-unified-diff diff))))
          (dolist (hunk (or hunks (list (if (equal kind "delete")
                                            (list diff "" nil)
                                          (list "" diff nil)))))
            (pcase-let ((`(,old ,new ,line) hunk))
              (push `((type . "diff") (path . ,path)
                      (oldText . ,old) (newText . ,new)
                      ,@(when line `((line . ,line))))
                    blocks))))))
    (nreverse blocks)))

(defun agent-shell-codex-app-server--file-change-title (changes)
  "Return a display title for Codex file CHANGES."
  (let ((changes (or changes '())))
    (cond
     ((= (length changes) 1)
      (let* ((change (seq-first changes))
             (path (or (map-elt change 'path) "File change")))
        (if-let* ((to (agent-shell-codex-app-server--file-change-destination change)))
            (format "%s -> %s" path to)
          path)))
     ((> (length changes) 1)
      (format "%d files" (length changes)))
     (t
      "File change"))))

(defun agent-shell-codex-app-server--alist-put (alist key value)
  "Return ALIST with KEY set to VALUE."
  (if-let* ((cell (assoc key alist)))
      (progn
        (setcdr cell value)
        alist)
    (cons (cons key value) alist)))

(defun agent-shell-codex-app-server--tool-entry-from-item (item)
  "Build a normalized tool entry from ITEM."
  (pcase (map-elt item 'type)
    ("commandExecution"
     (let* ((kind (agent-shell-codex-app-server--command-kind item))
            (command (or (agent-shell-codex-app-server--command-text
                          (map-elt item 'command))
                         "Run command"))
            (display-command (agent-shell-codex-app-server--strip-kind-prefix
                              command kind)))
       `((:title . ,display-command)
         (:kind . ,kind)
         (:command . ,command)
         (:description . ,display-command)
         (:raw-input . ((command . ,command)
                        (description . ,display-command)
                        (cwd . ,(map-elt item 'cwd)))))))
    ("fileChange"
     (let* ((changes (map-elt item 'changes))
            (change (agent-shell-codex-app-server--extract-first-file-change
                     changes))
            (path (map-elt change 'path)))
       `((:title . ,(agent-shell-codex-app-server--file-change-title changes))
         (:kind . "edit")
         (:description . ,(or path (agent-shell-codex-app-server--file-change-title changes)))
         (:raw-input . ,change))))
    ("mcpToolCall"
     (let ((tool-name (or (map-elt item 'tool)
                          (map-elt item 'name)
                          "tool")))
       `((:title . ,(format "%s/%s"
                            (or (map-elt item 'server) "mcp")
                            tool-name))
         (:kind . ,(if (map-elt item 'readOnlyHint)
                       "read"
                     "tool"))
         (:description . ,tool-name)
         (:raw-input . ((description . ,tool-name)
                        (arguments . ,(map-elt item 'arguments)))))))
    ("functionCallOutput"
     (let ((name (or (map-elt item 'name) "Function output"))
           (namespace (map-elt item 'namespace)))
       `((:title . ,(if namespace (concat namespace "/" name) name))
         (:kind . "tool")
         (:raw-input . ((description . ,name))))))
    ("dynamicToolCall"
     (let ((tool-name (or (map-elt item 'tool)
                          (map-elt item 'name)
                          (map-elt item 'title)
                          "Tool")))
       `((:title . ,tool-name)
         (:kind . "tool")
         (:description . ,tool-name)
         (:raw-input . ((description . ,tool-name)
                        (arguments . ,(or (map-elt item 'arguments)
                                          (map-elt item 'input))))))))
    ("collabAgentToolCall"
     (let* ((title (pcase (map-elt item 'tool)
                     ("spawnAgent" "Spawn agent")
                     ("sendInput" "Send agent input")
                     ("resumeAgent" "Resume agent")
                     ("wait" "Wait for agents")
                     ("closeAgent" "Close agent")
                     ("sendMessage" "Send agent message")
                     ("followupTask" "Follow up with agent")
                     ("interruptAgent" "Interrupt agent")
                     ("listAgents" "List agents")
                     (_ "Agent task")))
            (raw-input
             (delq nil
                   (list (cons 'description title)
                         (when-let* ((prompt (map-elt item 'prompt)))
                           (cons 'prompt prompt))
                         (when-let* ((model (map-elt item 'model)))
                           (cons 'model model))
                         (when-let* ((effort (map-elt item 'reasoningEffort)))
                           (cons 'reasoningEffort effort))
                         (when-let* ((receivers (map-elt item 'receiverThreadIds)))
                           (cons 'receiverThreadIds receivers))))))
       `((:title . ,title)
         (:kind . "other")
         (:description . ,(or (map-elt item 'prompt) title))
         (:raw-input . ,raw-input))))
    ("subAgentActivity"
     (let ((agent-path (or (map-elt item 'agentPath) "agent"))
           (action (pcase (map-elt item 'kind)
                     ("started" "Started")
                     ("interacted" "Contacted")
                     ("interrupted" "Interrupted")
                     ("completed" "Completed")
                     (_ "Agent activity"))))
       `((:title . ,(format "%s %s" action agent-path))
         (:kind . "other")
         (:description . ,action)
         (:raw-input . ((description . ,action)
                        (agentPath . ,agent-path)
                        (agentThreadId . ,(map-elt item 'agentThreadId))
                        ,@(when-let* ((model (map-elt item 'model)))
                            (list (cons 'model model)))
                        ,@(when-let* ((effort (map-elt item 'reasoningEffort)))
                            (list (cons 'reasoningEffort effort))))))))
    ("imageView"
     (let ((path (map-elt item 'path)))
       `((:title . ,(or path "View image"))
         (:kind . "read")
         (:description . "View image")
         (:raw-input . ((description . "View image")
                        (path . ,path))))))
    ("imageGeneration"
     `((:title . "Image generation")
       (:kind . "other")
       (:description . ,(or (map-elt item 'revisedPrompt)
                            "Generate image"))
       (:raw-input . ((description . "Generate image")
                      (prompt . ,(map-elt item 'revisedPrompt))))))
    ("contextCompaction"
     '((:title . "Compact context")
       (:kind . "other")
       (:description . "Compact context")))
    ("sleep"
     (let ((duration-ms (or (map-elt item 'durationMs) 0)))
       `((:title . ,(format "Wait %gs" (/ duration-ms 1000.0)))
         (:kind . "other")
         (:description . "Wait")
         (:raw-input . ((description . "Wait")
                        (durationMs . ,duration-ms))))))
    ("webSearch"
     (let ((query (map-elt item 'query))
           (action-type (map-nested-elt item '(action type))))
       `((:title . ,(if (and query (not (string-empty-p query)))
                        query
                      "Web search"))
         (:kind . "search")
         (:description . ,(if (and query (not (string-empty-p query)))
                              query
                            (or action-type "Web search")))
         (:raw-input . ((description . ,(if (and query (not (string-empty-p query)))
                                            query
                                          (or action-type "Web search")))
                        (query . ,query)
                        (action . ,(map-elt item 'action)))))))
    (_
     `((:title . ,(or (map-elt item 'type) "Tool"))
       (:kind . "tool")
       (:raw-input . ())))))

(defun agent-shell-codex-app-server--render-json (value)
  "Return VALUE as a compact pretty JSON string when possible."
  (when value
    (condition-case nil
        (let ((json-encoding-pretty-print t))
          (json-encode value))
      (error
       (format "%S" value)))))

(defun agent-shell-codex-app-server--error-message-text (value)
  "Return a human-readable string for app-server error VALUE."
  (cond
   ((stringp value) value)
   ((or (hash-table-p value)
        (and (listp value) value))
    (or (let ((message (map-elt value 'message)))
          (and (stringp message) message))
        (let ((error (map-elt value 'error)))
          (and (stringp error) error))
        (agent-shell-codex-app-server--render-json value)))
   ((null value) nil)
   (t
    (format "%s" value))))

(defvar-local agent-shell-codex-app-server--question-context nil
  "Asynchronous question context owned by the current question buffer.")

(defvar agent-shell-codex-app-server-question-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") #'agent-shell-codex-app-server-question-answer)
    (define-key map (kbd "q") #'agent-shell-codex-app-server-question-dismiss)
    map)
  "Keymap for asynchronous Codex questions.")

(define-derived-mode agent-shell-codex-app-server-question-mode special-mode "Codex Questions"
  "Read asynchronous Codex questions; use `a' to answer or `q' to dismiss."
  (setq-local mode-line-buffer-identification
              '((:eval (propertize (replace-regexp-in-string "%" "%%" (buffer-name) t t)
                                   'face 'agent-shell-status-input)))))

(defun agent-shell-codex-app-server-question-answer ()
  "Answer the current question buffer's questions."
  (interactive)
  (unless agent-shell-codex-app-server--question-context
    (user-error "No Codex question in this buffer"))
  (agent-shell-codex-app-server--answer-async-questions
   agent-shell-codex-app-server--question-context))

(defun agent-shell-codex-app-server-question-dismiss ()
  "Dismiss the current questions and kill their buffer without sending input."
  (interactive)
  (unless agent-shell-codex-app-server--question-context
    (user-error "No Codex question in this buffer"))
  (when (memq (map-elt agent-shell-codex-app-server--question-context :status)
              '(pending answering))
    (setf (map-elt agent-shell-codex-app-server--question-context :status) 'dismissed))
  (kill-buffer (current-buffer))
  (force-mode-line-update t))

(defun agent-shell-codex-app-server--answer-async-questions (context)
  "Collect and submit answers for the question CONTEXT.

Answers steer the originating shell's active turn or submit a new prompt.
If Codex rejects a steer, keep the question available for retry."
  (let ((enable-recursive-minibuffers t)
        submitted)
    (unless (eq (map-elt context :status) 'pending)
      (user-error "These questions are already answered or dismissed"))
    (setf (map-elt context :status) 'answering)
    (unwind-protect
        (let* ((prefix (agent-shell-ui--make-question-prefix
                        (map-nested-elt context '(:client :context-buffer)) "Codex"))
               (answers
                (seq-map
                 (lambda (question)
                   (let ((answer ""))
                     (while (string-empty-p (string-trim answer))
                       (setq answer
                             (completing-read
                              (concat prefix (map-elt question 'title) " ")
                              (map-elt question 'options) nil nil)))
                     (concat (map-elt question 'title) "\n" answer)))
                 (map-elt context :questions)))
               ;; Reconnect can transfer this question during minibuffer input.
               (client (map-elt context :client))
               (shell (map-elt client :context-buffer)))
          ;; A reconnecting client refuses prompts, which would lose the answer.
          (when (map-elt client :reconnecting)
            (user-error "Wait for the Codex reconnect to finish, then answer again"))
          (unless (and (eq (map-elt context :status) 'answering)
                       (buffer-live-p shell)
                       (not (map-elt client :shutting-down))
                       (with-current-buffer shell
                         (eq (map-elt agent-shell--state :client) client)))
            (user-error "The originating Codex session is no longer available"))
          (with-current-buffer shell
            (if (shell-maker-busy)
                (unless
                    (agent-shell-codex-app-server-handle-busy-prompt
                     `((:state . ,agent-shell--state)
                       (:prompt . ,(string-join answers "\n\n"))
                       (:source . codex-question)
                       (:on-success
                        . ,(lambda ()
                             (agent-shell-codex-app-server--finish-async-answer context)))
                       (:fallback
                        . ,(lambda ()
                             (when (eq (map-elt context :status) 'answering)
                               (setf (map-elt context :status) 'pending)
                               (message "Codex could not accept the answer; please retry"))))))
                  (user-error "No active Codex turn can accept the answer"))
              (agent-shell--insert-to-shell-buffer
               :text (string-join answers "\n\n") :shell-buffer shell
               :submit t :no-focus t)
              (agent-shell-codex-app-server--finish-async-answer context)))
          (setq submitted t))
      (when (and (not submitted)
                 (eq (map-elt context :status) 'answering))
        (setf (map-elt context :status) 'pending)))))

(defun agent-shell-codex-app-server--finish-async-answer (context)
  "Mark CONTEXT answered and close its question buffer after delivery."
  (when (eq (map-elt context :status) 'answering)
    (setf (map-elt context :status) 'answered)
    (when (buffer-live-p (map-elt context :buffer))
      (kill-buffer (map-elt context :buffer)))
    (force-mode-line-update t)))

(defun agent-shell-codex-app-server--show-async-questions (client item)
  "Display ITEM's questions for CLIENT without blocking notification handling."
  (when-let* ((questions (map-elt item 'questions))
              (id (map-elt item 'id))
              ((not (gethash id (map-elt client :async-questions)))))
    (let* ((source (agent-shell-ui--question-source (map-elt client :context-buffer) "Codex"))
           (buffer (generate-new-buffer (format "*Codex questions: %s*" source)))
           (context (list (cons :client client)
                          (cons :buffer buffer)
                          (cons :questions questions)
                          (cons :status 'pending))))
      (puthash id context (map-elt client :async-questions))
      (with-current-buffer buffer
        (agent-shell-codex-app-server-question-mode)
        (setq-local agent-shell-codex-app-server--question-context context)
        (let ((inhibit-read-only t))
          (insert (propertize source 'face 'bold) "\n\n")
          (seq-doseq (question questions)
            (insert (map-elt question 'title) "\n")
            (seq-doseq (option (map-elt question 'options))
              (insert "  - " option "\n"))
            (insert "\n"))
          (insert-text-button
           "Answer (a)" 'follow-link t
           'action (lambda (_button)
                     (agent-shell-codex-app-server-question-answer)))
          (insert "  ")
          (insert-text-button
           "Dismiss (q)" 'follow-link t
           'action (lambda (_button)
                     (agent-shell-codex-app-server-question-dismiss)))
          (goto-char (point-min))))
      (display-buffer buffer)
      (force-mode-line-update t)
      (run-hook-with-args 'agent-shell-codex-app-server-question-hook context))))

(defun agent-shell-codex-app-server--output-content-item (entry)
  "Translate a tool output ENTRY into a renderable ACP content block."
  (if (stringp entry)
      `((type . "text") (text . ,entry))
    (pcase (map-elt entry 'type)
      ((or "inputText" "input_text")
       `((type . "text") (text . ,(or (map-elt entry 'text) ""))))
      ((or "inputImage" "input_image")
       (if-let* ((uri (or (map-elt entry 'imageUrl)
                          (map-elt entry 'image_url))))
           `((type . "image") (uri . ,uri))
         `((type . "text")
           (text . ,(format "Image attachment: %s" (map-elt entry 'file_id))))))
      ((or "inputAudio" "input_audio")
       (if-let* ((uri (or (map-elt entry 'audioUrl)
                          (map-elt entry 'audio_url))))
           `((type . "resource_link") (name . "Audio output") (uri . ,uri))
         `((type . "text")
           (text . ,(format "Audio attachment: %s" (map-elt entry 'file_id))))))
      ((or "text" "image" "audio" "resource" "resource_link") entry)
      ("encrypted_content"
       '((type . "text") (text . "[Encrypted tool output]")))
      (_ `((type . "text")
           (text . ,(agent-shell-codex-app-server--render-json entry)))))))

(defun agent-shell-codex-app-server--result-content (item)
  "Return renderable ACP content blocks for ITEM's completed result."
  (pcase (map-elt item 'type)
    ("imageGeneration"
     (append
      (cond
       ((map-elt item 'savedPath)
        (list `((type . "image") (uri . ,(map-elt item 'savedPath)))))
       ((map-elt item 'fileId)
        (list `((type . "text")
                (text . ,(format "Image attachment: %s" (map-elt item 'fileId))))))
       ((let ((result (map-elt item 'result)))
          (and (stringp result) (not (string-empty-p result))))
        (list `((type . "image") (data . ,(map-elt item 'result))
                (mimeType . "image/png")))))
      (when-let* ((failure (map-elt item 'failure)))
        (list `((type . "text")
                (text . ,(agent-shell-codex-app-server--render-json failure)))))))
    ("dynamicToolCall"
     (seq-map #'agent-shell-codex-app-server--output-content-item
              (map-elt item 'contentItems)))
    ("functionCallOutput"
     (let ((output (map-elt item 'output)))
       (if (stringp output)
           (list `((type . "text") (text . ,output)))
         (seq-map #'agent-shell-codex-app-server--output-content-item output))))
    (_
     (let* ((result (map-elt item 'result))
            (content (seq-map #'agent-shell-codex-app-server--output-content-item
                              (map-elt result 'content)))
            (structured (map-elt result 'structuredContent))
            (structured-text (agent-shell-codex-app-server--render-json structured))
            (error (map-elt item 'error))
            (text (cond
                   ((equal (map-elt item 'type) "collabAgentToolCall")
                    (agent-shell-codex-app-server--render-json
                     (map-elt item 'agentsStates)))
                   ((equal (map-elt item 'type) "webSearch")
                    (map-nested-elt item '(action url))))))
       (append content
               (when (and structured-text
                          (not (seq-some
                                (lambda (block)
                                  (and (equal (map-elt block 'type) "text")
                                       (or (equal (map-elt block 'text) structured-text)
                                           (condition-case nil
                                               (equal (agent-shell-codex-app-server--render-json
                                                       (agent-shell-codex-app-server--decode-display-json
                                                        (map-elt block 'text)))
                                                      structured-text)
                                             (error nil)))))
                                content)))
                 (list `((type . "text") (text . ,structured-text))))
               (when error
                 (list `((type . "text")
                         (text . ,(agent-shell-codex-app-server--render-json error)))))
               (when text (list `((type . "text") (text . ,text)))))))))

(defun agent-shell-codex-app-server--tool-content (client item &optional complete)
  "Build tool-call content for ITEM using CLIENT state.
When COMPLETE is non-nil, include full output; otherwise bound streamed text."
  (let* ((item-id (map-elt item 'id))
         (output (if complete
                     (or (agent-shell-codex-app-server--tool-output-text client item-id)
                         (map-elt item 'aggregatedOutput))
                   (or (agent-shell-codex-app-server--tool-output-preview client item-id)
                       (agent-shell-codex-app-server--tool-output-display-text
                        (map-elt item 'aggregatedOutput)))))
         (content (if output
                      (list `((type . "text") (text . ,output)))
                    (agent-shell-codex-app-server--result-content item)))
         (blocks (seq-map (lambda (block) `((content . ,block))) content)))
    (when (and (equal (map-elt item 'type) "fileChange")
               (map-elt item 'changes))
      (setq blocks
            (append (agent-shell-codex-app-server--file-change-content-blocks
                     (map-elt item 'changes))
                    blocks)))
    (vconcat blocks)))

(defun agent-shell-codex-app-server--parse-unified-diff (diff-string)
  "Return (OLD NEW LINE) per hunk of unified DIFF-STRING."
  (let (old-lines new-lines start hunks)
    (cl-labels ((finish ()
                  (when start
                    (push (list (string-join (nreverse old-lines) "\n")
                                (string-join (nreverse new-lines) "\n")
                                start)
                          hunks)
                    (setq old-lines nil new-lines nil))))
      (dolist (line (split-string diff-string "\n"))
        (cond
         ((string-match "^@@ -\\([0-9]+\\)" line)
          (finish)
          (setq start (string-to-number (match-string 1 line))))
         ((and start (string-prefix-p " " line))
          (let ((text (substring line 1)))
            (push text old-lines)
            (push text new-lines)))
         ((and start (string-prefix-p "-" line))
          (push (substring line 1) old-lines))
         ((and start (string-prefix-p "+" line))
          (push (substring line 1) new-lines))))
      (finish))
    (nreverse hunks)))

(defun agent-shell-codex-app-server--save-tool-entry (client item status)
  "Store ITEM metadata with STATUS in CLIENT."
  (let* ((item-id (map-elt item 'id))
         (entry (agent-shell-codex-app-server--alist-put
                 (agent-shell-codex-app-server--tool-entry-from-item item)
                 :status
                 (agent-shell-codex-app-server--normalize-status status))))
    (puthash item-id entry (map-elt client :tool-items))
    entry))

(defun agent-shell-codex-app-server--get-tool-entry (client item-id)
  "Return the stored tool entry for CLIENT and ITEM-ID."
  (gethash item-id (map-elt client :tool-items)))

(defun agent-shell-codex-app-server--translate-tool-notification (session-update
                                                                  client
                                                                  item
                                                                  status
                                                                  &optional complete)
  "Translate a tool notification for CLIENT.

Use SESSION-UPDATE, ITEM, and STATUS to build the ACP-like payload.
When COMPLETE is non-nil, include complete output for transcript parity."
  (let* ((item-id (map-elt item 'id))
         (entry (or (agent-shell-codex-app-server--get-tool-entry client item-id)
                    (agent-shell-codex-app-server--save-tool-entry client item status))))
    (setq entry
          (agent-shell-codex-app-server--alist-put
           entry
           :status
           (agent-shell-codex-app-server--normalize-status status)))
    (puthash item-id entry (map-elt client :tool-items))
    `((method . "session/update")
      (params . ((update . ((sessionUpdate . ,session-update)
                            (toolCallId . ,item-id)
                            (title . ,(map-elt entry :title))
                            (status . ,(map-elt entry :status))
                            (kind . ,(map-elt entry :kind))
                            (rawInput . ,(or (map-elt entry :raw-input) '()))
                            (content . ,(agent-shell-codex-app-server--tool-content
                                         client item complete)))))))))

(defun agent-shell-codex-app-server--translate-command-output (client params)
  "Translate CLIENT command output PARAMS to a tool_call_update."
  (let* ((item-id (map-elt params 'itemId))
         (delta (or (map-elt params 'delta) "")))
    (unless (string-empty-p delta)
      (puthash item-id
               (cons delta (gethash item-id (map-elt client :tool-output-chunks)))
               (map-elt client :tool-output-chunks)))
    (if (or (null agent-shell-codex-app-server--output-flush-interval)
            (<= agent-shell-codex-app-server--output-flush-interval 0))
        (agent-shell-codex-app-server--tool-output-update client item-id)
      (puthash item-id t (map-elt client :pending-tool-output-items))
      (agent-shell-codex-app-server--schedule-tool-output-flush client)
      nil)))

(defun agent-shell-codex-app-server--tool-output-text (client item-id)
  "Return accumulated output text for ITEM-ID in CLIENT."
  (or (gethash item-id (map-elt client :tool-outputs))
      (when-let* ((chunks (gethash item-id (map-elt client :tool-output-chunks))))
        (mapconcat #'identity (reverse chunks) ""))))

(defun agent-shell-codex-app-server--tool-output-display-text (text)
  "Return a bounded tail of tool output TEXT.

For example, oversized TEXT retains its newest
`agent-shell-codex-app-server--tool-output-display-limit' characters and
gains `agent-shell-codex-app-server--tool-output-truncated-prefix'."
  (if (or (not (stringp text))
          (<= (length text)
              agent-shell-codex-app-server--tool-output-display-limit))
      text
    (concat
     agent-shell-codex-app-server--tool-output-truncated-prefix
     (substring text
                (- (length text)
                   agent-shell-codex-app-server--tool-output-display-limit)))))

(defun agent-shell-codex-app-server--tool-output-chunks-preview (chunks)
  "Return a bounded output tail from newest-first CHUNKS.

For example, CHUNKS (\"new\" \"old\") produce \"oldnew\" when both fit.
Older chunks are not concatenated once the display limit is reached."
  (let ((remaining agent-shell-codex-app-server--tool-output-display-limit)
        pieces
        truncated)
    (while (and chunks (> remaining 0))
      (let* ((chunk (seq-first chunks))
             (chunk-length (length chunk)))
        (if (<= chunk-length remaining)
            (progn
              (push chunk pieces)
              (setq remaining (- remaining chunk-length)))
          (push (substring chunk (- chunk-length remaining)) pieces)
          (setq remaining 0
                truncated t)))
      (setq chunks (seq-rest chunks)))
    (when chunks
      (setq truncated t))
    (concat
     (when truncated
       agent-shell-codex-app-server--tool-output-truncated-prefix)
     (mapconcat #'identity pieces ""))))

(defun agent-shell-codex-app-server--tool-output-preview (client item-id)
  "Return bounded output for ITEM-ID from CLIENT state.

Completed output uses the stored text.  Streaming output walks only enough
newest-first chunks to fill the display limit."
  (if-let* ((output (gethash item-id (map-elt client :tool-outputs))))
      (agent-shell-codex-app-server--tool-output-display-text output)
    (when-let* ((chunks (gethash item-id
                                 (map-elt client :tool-output-chunks))))
      (agent-shell-codex-app-server--tool-output-chunks-preview chunks))))

(defun agent-shell-codex-app-server--tool-text-update (client item-id text)
  "Build a tool update for ITEM-ID in CLIENT containing TEXT."
  (when-let* ((entry (agent-shell-codex-app-server--get-tool-entry client item-id)))
    `((method . "session/update")
      (params . ((update . ((sessionUpdate . "tool_call_update")
                            (toolCallId . ,item-id)
                            (title . ,(map-elt entry :title))
                            (status . ,(map-elt entry :status))
                            (kind . ,(map-elt entry :kind))
                            (rawInput . ,(or (map-elt entry :raw-input) '()))
                            (content . ,(vector
                                         `((content . ((type . "text")
                                                       (text . ,(or text ""))))))))))))))

(defun agent-shell-codex-app-server--tool-output-update (client item-id)
  "Build a bounded streamed output update for ITEM-ID in CLIENT."
  (agent-shell-codex-app-server--tool-text-update
   client
   item-id
   (agent-shell-codex-app-server--tool-output-preview client item-id)))

(defun agent-shell-codex-app-server--cancel-tool-output-flush (client)
  "Cancel any pending streamed tool output flush for CLIENT."
  (when-let* ((timer (map-elt client :tool-output-flush-timer)))
    (cancel-timer timer)
    (map-put! client :tool-output-flush-timer nil)))

(defun agent-shell-codex-app-server--clear-pending-tool-output (client)
  "Discard pending streamed tool output updates for CLIENT."
  (agent-shell-codex-app-server--cancel-tool-output-flush client)
  (clrhash (map-elt client :pending-tool-output-items))
  (clrhash (map-elt client :tool-output-chunks)))

(defun agent-shell-codex-app-server--clear-tool-item (client item-id)
  "Discard adapter state for completed ITEM-ID in CLIENT."
  (remhash item-id (map-elt client :tool-items))
  (remhash item-id (map-elt client :tool-outputs))
  (remhash item-id (map-elt client :tool-output-chunks))
  (remhash item-id (map-elt client :pending-tool-output-items))
  (when (zerop (hash-table-count (map-elt client :pending-tool-output-items)))
    (agent-shell-codex-app-server--cancel-tool-output-flush client)))

(defconst agent-shell-codex-app-server--max-open-hook-runs 64
  "Open hook runs retained after a turn ends, awaiting late completion.")

(defun agent-shell-codex-app-server--clear-tool-state (client &optional preserve-hooks)
  "Discard provider-side tool translation state for CLIENT.
When PRESERVE-HOOKS is non-nil, retain open asynchronous hook runs, up to
`agent-shell-codex-app-server--max-open-hook-runs', preferring displayed
runs and then the newest."
  (agent-shell-codex-app-server--clear-pending-tool-output client)
  (if preserve-hooks
      (let (hooks)
        (maphash (lambda (item-id entry)
                   (if (map-elt entry :hook-run)
                       (push (list (map-elt entry :hook-visible) (map-elt entry :hook-order) item-id)
                             hooks)
                     (remhash item-id (map-elt client :tool-items))))
                 (map-elt client :tool-items))
        ;; A run whose completion never arrives must not be kept forever, but
        ;; quiet runs must not displace a displayed card that still needs closing.
        (dolist (stale (nthcdr agent-shell-codex-app-server--max-open-hook-runs
                               (seq-sort (lambda (a b)
                                           (if (eq (not (car a)) (not (car b)))
                                               (> (nth 1 a) (nth 1 b))
                                             (car a)))
                                         hooks)))
          (remhash (nth 2 stale) (map-elt client :tool-items))))
    (clrhash (map-elt client :tool-items)))
  (clrhash (map-elt client :tool-outputs))
  (clrhash (agent-shell-codex-app-server--state-table client :streamed-messages))
  (clrhash (agent-shell-codex-app-server--state-table
            client :citation-buffers)))

(defun agent-shell-codex-app-server--flush-tool-output-updates (client)
  "Dispatch all queued streamed tool output updates for CLIENT."
  (let ((pending-items (map-elt client :pending-tool-output-items))
        item-ids)
    (map-put! client :tool-output-flush-timer nil)
    (maphash (lambda (item-id _value)
               (push item-id item-ids))
             pending-items)
    (clrhash pending-items)
    (dolist (item-id (nreverse item-ids))
      (when-let* ((notification
                   (agent-shell-codex-app-server--tool-output-update client item-id)))
        (agent-shell-codex-app-server--dispatch-notification client notification)))))

(defun agent-shell-codex-app-server--schedule-tool-output-flush (client)
  "Schedule a debounced streamed tool output flush for CLIENT."
  (unless (map-elt client :tool-output-flush-timer)
    (map-put! client :tool-output-flush-timer
              (run-at-time agent-shell-codex-app-server--output-flush-interval
                           nil
                           #'agent-shell-codex-app-server--flush-tool-output-updates
                           client))))

(defun agent-shell-codex-app-server--usage-notification (token-usage)
  "Translate TOKEN-USAGE to an ACP-like usage update."
  (when (numberp (map-nested-elt token-usage '(last totalTokens)))
    `((method . "session/update")
      (params . ((update . ((sessionUpdate . "usage_update")
                            ;; Total is cumulative across turns, including compacted history.
                            (used . ,(map-nested-elt token-usage '(last totalTokens)))
                            (size . ,(map-elt token-usage 'modelContextWindow)))))))))

(defun agent-shell-codex-app-server--prompt-response (client turn)
  "Build an ACP-like prompt response for TURN using CLIENT."
  `((stopReason . ,(agent-shell-codex-app-server--normalize-stop-reason turn))
    (usage . ((totalTokens . ,(map-nested-elt client '(:latest-token-usage total totalTokens)))
              (inputTokens . ,(map-nested-elt client '(:latest-token-usage total inputTokens)))
              (outputTokens . ,(map-nested-elt client '(:latest-token-usage total outputTokens)))
              (thoughtTokens . ,(map-nested-elt client '(:latest-token-usage total reasoningOutputTokens)))
              (cachedReadTokens . ,(map-nested-elt client '(:latest-token-usage total cachedInputTokens)))
              (cachedWriteTokens . ,(map-nested-elt client '(:latest-token-usage total cacheWriteInputTokens)))))))

(defun agent-shell-codex-app-server--cancelled-turn (&optional turn-id)
  "Return a synthetic cancelled turn using TURN-ID."
  `((id . ,turn-id)
    (status . "failed")
    (error . ((message . "Task cancelled")))))

(defun agent-shell-codex-app-server--current-turn-id (client)
  "Return the currently tracked turn id for CLIENT."
  (or (map-nested-elt client '(:pending-prompt :turn-id))
      (map-elt client :active-turn-id)))

;;;###autoload
(defun agent-shell-codex-app-server-handle-busy-prompt (event)
  "Steer Codex's active turn using busy-prompt EVENT.

EVENT contains `:state', `:prompt', and `:fallback'.  Return non-nil
after claiming the prompt.  A failed or stale steer calls the fallback
so Agent Shell submits the text as a later turn instead of losing it.
An optional `:on-success' callback runs after Codex accepts the input."
  (when-let* ((state (map-elt event :state))
              (client (map-elt state :client))
              ((agent-shell-codex-app-server-client-p client))
              (thread-id (map-elt client :thread-id))
              (turn-id (agent-shell-codex-app-server--current-turn-id client))
              (pending-turn-id (map-nested-elt client '(:pending-prompt :turn-id)))
              ((equal turn-id pending-turn-id))
              (prompt (map-elt event :prompt))
              ;; Local settings commands must never become turn/steer input.
              ((not (agent-shell-codex-app-server-local-command client prompt)))
              (fallback (map-elt event :fallback)))
    (condition-case nil
        (progn
          (agent-shell-codex-app-server--send-rpc-request
           :client client
           :method "turn/steer"
           :buffer (map-elt state :buffer)
           :params `((threadId . ,thread-id)
                     (input . ,(agent-shell-codex-app-server--translate-prompt-blocks
                                (agent-shell--build-content-blocks prompt)))
                     (expectedTurnId . ,turn-id))
           :on-success (lambda (result)
                         (if (equal (map-elt result 'turnId) turn-id)
                             (progn
                               (agent-shell--active-input-accepted event)
                               (when-let* ((on-success (map-elt event :on-success)))
                                 (funcall on-success)))
                           (funcall fallback)))
           :on-failure (lambda (&rest _)
                         (funcall fallback)))
          t)
      (error nil))))

(defun agent-shell-codex-app-server--dismiss-turn (client turn-id)
  "Remember TURN-ID as dismissed for CLIENT."
  (when (and turn-id
             (not (member turn-id (map-elt client :dismissed-turn-ids))))
    (map-put! client :dismissed-turn-ids
              (seq-take (cons turn-id (map-elt client :dismissed-turn-ids))
                        20))))

(defun agent-shell-codex-app-server--dismissed-turn-id-p (client turn-id)
  "Return non-nil when TURN-ID is currently dismissed for CLIENT."
  (and turn-id
       (member turn-id (map-elt client :dismissed-turn-ids))))

(defun agent-shell-codex-app-server--find-pending-request (client method)
  "Return the first pending request in CLIENT matching METHOD."
  (catch 'found
    (maphash
     (lambda (request-id pending)
       (when (equal (map-elt pending :method) method)
         (throw 'found (cons request-id pending))))
     (map-elt client :pending-requests))
    nil))

(defun agent-shell-codex-app-server--cancel-pending-turn-start (client)
  "Cancel any queued turn/start request for CLIENT.

The request is already on the wire, so its reply is repurposed rather
than dropped: a successful reply names the turn Codex just started and
is interrupted directly, while a failed reply disarms
`:interrupt-next-turn'.  Dropping the reply instead would leave the
flag armed forever whenever `turn/start' fails, silently killing the
next turn the user starts."
  (when-let* ((pending-request
               (agent-shell-codex-app-server--find-pending-request client "turn/start"))
              (request-id (car pending-request))
              (pending (cdr pending-request)))
    (map-put! client :interrupt-next-turn t)
    (puthash request-id
             `((:method . "turn/start")
               (:buffer . ,(map-elt pending :buffer))
               (:on-success . ,(lambda (result)
                                 (map-put! client :interrupt-next-turn nil)
                                 (agent-shell-codex-app-server--interrupt-turn
                                  client
                                  (map-nested-elt result '(turn id)))))
               (:on-failure . ,(lambda (_error _raw)
                                 (map-put! client :interrupt-next-turn nil))))
             (map-elt client :pending-requests))
    pending))

(defun agent-shell-codex-app-server--interrupt-turn (client turn-id)
  "Best-effort interrupt TURN-ID for CLIENT.

Dismissed turns are skipped so repeated interrupts, and a `turn/started'
notification racing the `turn/start' reply, send at most one
`turn/interrupt' per turn."
  (when (and (agent-shell-codex-app-server--client-started-p client)
             (map-elt client :thread-id)
             turn-id
             (not (agent-shell-codex-app-server--dismissed-turn-id-p client turn-id)))
    (agent-shell-codex-app-server--dismiss-turn client turn-id)
    (agent-shell-codex-app-server--send-rpc-request
     :client client
     :method "turn/interrupt"
     :params `((threadId . ,(map-elt client :thread-id))
               (turnId . ,turn-id))
     :on-success (lambda (_result) nil)
     :on-failure (lambda (_error _raw) nil))))

(defconst agent-shell-codex-app-server--local-audio-extensions
  '("wav" "mp3" "m4a" "webm" "ogg")
  "File extensions Codex accepts as local audio input.")

(defun agent-shell-codex-app-server--local-audio-p (path mime-type)
  "Return non-nil when PATH with MIME-TYPE is local audio Codex accepts.
Codex chooses the audio format by extension, so an unknown MIME-TYPE is
accepted.  For example, \"/tmp/a.ogg\" qualifies, while \"/tmp/a.flac\"
or a \".webm\" file typed \"video/webm\" does not."
  (and (member (downcase (or (file-name-extension path) ""))
               agent-shell-codex-app-server--local-audio-extensions)
       (not (and (stringp mime-type)
                 (string-match-p "\\`\\(?:video\\|image\\|text\\)/" mime-type)))))

(defun agent-shell-codex-app-server--translate-media-input (block)
  "Translate an ACP image or audio BLOCK into Codex media input.
For example, inline PNG data becomes an image URL with a data URI."
  (let* ((type (map-elt block 'type))
         (uri (map-elt block 'uri))
         (path (agent-shell-codex-app-server--file-uri-to-path uri)))
    (cond
     ((and path (equal type "audio")
           (not (agent-shell-codex-app-server--local-audio-p path (map-elt block 'mimeType))))
      `((type . "mention") (name . ,(file-name-nondirectory path)) (path . ,path)))
     (path
      `((type . ,(if (equal type "image") "localImage" "localAudio"))
        (path . ,path)))
     ((and (stringp uri) (not (string-empty-p uri)))
      `((type . ,type) (url . ,uri)))
     ((and (stringp (map-elt block 'data))
           (not (string-empty-p (map-elt block 'data)))
           (stringp (map-elt block 'mimeType))
           (string-prefix-p (concat type "/") (map-elt block 'mimeType)))
      `((type . ,type)
        (url . ,(format "data:%s;base64,%s" (map-elt block 'mimeType) (map-elt block 'data)))))
     (t (user-error "Codex %s input needs a URI or base64 data with a MIME type" type)))))

(defun agent-shell-codex-app-server--translate-prompt-block (block)
  "Translate a single ACP content BLOCK into a Codex user input item."
  (pcase (map-elt block 'type)
    ("text"
     `((type . "text")
       (text . ,(or (map-elt block 'text) ""))
       (textElements . [])))
    ((or "image" "audio")
     (agent-shell-codex-app-server--translate-media-input block))
    ("resource"
     (let* ((resource (map-elt block 'resource))
            (path (agent-shell-codex-app-server--file-uri-to-path (map-elt resource 'uri))))
       (cond
        (path `((type . "mention") (name . ,(file-name-nondirectory path)) (path . ,path)))
        ((stringp (map-elt resource 'text))
         `((type . "text") (text . ,(map-elt resource 'text)) (textElements . [])))
        (t (user-error "Codex cannot translate this embedded resource")))))
    ("resource_link"
     (if-let* ((path (agent-shell-codex-app-server--file-uri-to-path
                      (map-elt block 'uri))))
         ;; File mentions arrive as links; supported audio becomes model input.
         (if (agent-shell-codex-app-server--local-audio-p path (map-elt block 'mimeType))
             `((type . "localAudio") (path . ,path))
           `((type . "mention")
             (name . ,(or (map-elt block 'name)
                          (file-name-nondirectory path)))
             (path . ,path)))
       (if-let* ((uri (map-elt block 'uri)) ((stringp uri)))
           `((type . "text")
             (text . ,(format "%s: %s" (or (map-elt block 'name) "Resource") uri))
             (textElements . []))
         (user-error "Codex resource link needs a URI"))))
    (_
     (user-error "Unsupported Codex prompt content type: %s" (map-elt block 'type)))))

(defun agent-shell-codex-app-server--translate-prompt-blocks (prompt-blocks)
  "Translate ACP PROMPT-BLOCKS to Codex app-server user input."
  (mapcar #'agent-shell-codex-app-server--translate-prompt-block
          (append prompt-blocks nil)))

(defun agent-shell-codex-app-server--make-option (kind name option-id)
  "Return an ACP-like permission option for KIND, NAME, and OPTION-ID."
  `((kind . ,kind)
    (name . ,name)
    (optionId . ,option-id)))

(defun agent-shell-codex-app-server--decision-option-spec (decision)
  "Return UI metadata for app-server DECISION."
  (cond
   ((stringp decision)
    (pcase decision
      ((or "accept" "approved")
       `((:kind . "allow_once")
         (:name . "Allow")
         (:payload . ,decision)))
      ((or "acceptForSession" "approved_for_session")
       `((:kind . "allow_always")
         (:name . "Allow for this session")
         (:payload . ,decision)))
      ((or "decline" "denied")
       `((:kind . "reject_once")
         (:name . "Reject")
         (:payload . ,decision)))
      ((or "cancel" "abort")
       `((:kind . "allow_once")
         (:name . "Cancel")
         (:payload . ,decision)))
      ("grant"
       `((:kind . "allow_once")
         (:name . "Allow")
         (:payload . ,decision)))
      (_ nil)))
   ((map-contains-key decision 'acceptWithExecpolicyAmendment)
    (let ((prefix (map-nested-elt decision '(acceptWithExecpolicyAmendment execpolicy_amendment))))
      `((:kind . "allow_always")
        ;; Name the saved rule, which can cover more than this command.
        (:name . ,(if (and prefix (seq-every-p #'stringp prefix))
                      (format "Always Allow: %s"
                              (truncate-string-to-width
                               (replace-regexp-in-string "[[:cntrl:]]+" " " (string-join prefix " "))
                               60 nil nil "..."))
                    "Allow via Policy"))
        (:payload . ,decision))))
   ((map-contains-key decision 'applyNetworkPolicyAmendment)
    (let* ((amendment (map-nested-elt decision
                                       '(applyNetworkPolicyAmendment network_policy_amendment)))
           (action (map-elt amendment 'action)))
      (when (member action '("allow" "deny"))
        `((:kind . ,(if (equal action "deny") "reject_always" "allow_always"))
          (:name . ,(format "%s Network: %s"
                           (if (equal action "deny") "Deny" "Allow")
                           (map-elt amendment 'host)))
          (:payload . ,decision)))))
   (t nil)))

(defun agent-shell-codex-app-server--empty-granted-permissions ()
  "Return an empty granted permissions object."
  (agent-shell-codex-app-server--json-empty-object))

(defun agent-shell-codex-app-server--permissions-request-options (params)
  "Return ACP-like options and response payloads for permissions PARAMS."
  (let* ((granted (or (agent-shell-codex-app-server--grant-permissions
                       (map-elt params 'permissions))
                      (agent-shell-codex-app-server--empty-granted-permissions)))
         (options (list
                   (agent-shell-codex-app-server--make-option
                    "allow_once" "Allow" "grant")
                   (agent-shell-codex-app-server--make-option
                    "allow_always" "Allow for this session" "grantForSession")
                   (agent-shell-codex-app-server--make-option
                    "reject_once" "Reject" "decline"))))
    `((:options . ,options)
      (:payloads . (("grant" . ((permissions . ,granted)
                                (scope . "turn")))
                    ("grantForSession" . ((permissions . ,granted)
                                          (scope . "session")))
                    ("decline" . ((permissions . ,(agent-shell-codex-app-server--empty-granted-permissions))
                                  (scope . "turn"))))))))

(defun agent-shell-codex-app-server--elicitation-persist-supported-p (params scope)
  "Return non-nil when elicitation PARAMS support persistence SCOPE."
  (let ((persist (map-nested-elt params '(_meta persist))))
    (if (listp persist)
        (seq-contains-p persist scope)
      (equal persist scope))))

(defun agent-shell-codex-app-server--elicitation-request-options (params)
  "Return ACP-like options and response payloads for elicitation PARAMS."
  (let ((options (list
                  (agent-shell-codex-app-server--make-option
                   "allow_once" "Allow" "accept")))
        (payloads '(("accept" . ((action . "accept")
                                 (content . nil)
                                 (_meta . nil))))))
    (when (agent-shell-codex-app-server--elicitation-persist-supported-p
           params "session")
      (setq options
            (append options
                    (list (agent-shell-codex-app-server--make-option
                           "allow_always" "Allow for this session"
                           "acceptForSession")))
            payloads
            (append payloads
                    '(("acceptForSession" . ((action . "accept")
                                             (content . nil)
                                             (_meta . ((persist . "session")))))))))
    (when (agent-shell-codex-app-server--elicitation-persist-supported-p
           params "always")
      (setq options
            (append options
                    (list (agent-shell-codex-app-server--make-option
                           "allow_always" "Always allow" "acceptAlways")))
            payloads
            (append payloads
                    '(("acceptAlways" . ((action . "accept")
                                         (content . nil)
                                         (_meta . ((persist . "always")))))))))
    (setq options
          (append options
                  (list (agent-shell-codex-app-server--make-option
                         "reject_once" "Decline" "decline")
                        (agent-shell-codex-app-server--make-option
                         "reject_once" "Cancel" "cancel")))
          payloads
          (append payloads
                  '(("decline" . ((action . "decline")
                                  (content . nil)
                                  (_meta . nil)))
                    ("cancel" . ((action . "cancel")
                                 (content . nil)
                                 (_meta . nil))))))
    `((:options . ,options)
      (:payloads . ,payloads))))

(defun agent-shell-codex-app-server--decision-response (method decision)
  "Return the response value for approval METHOD and DECISION."
  (if (and (seq-contains-p '("execCommandApproval" "applyPatchApproval") method)
           (equal decision "denied"))
      '((denied . ((rejection . "Denied by user"))))
    decision))

(defun agent-shell-codex-app-server--decision-options (method decisions)
  "Return ACP-like options and response payloads for METHOD and DECISIONS."
  (let ((index 0)
        options
        payloads)
    (dolist (decision decisions)
      (when-let* ((spec (agent-shell-codex-app-server--decision-option-spec
                         decision))
                  (option-id (format "decision-%s" index)))
        (push (agent-shell-codex-app-server--make-option
               (map-elt spec :kind)
               (map-elt spec :name)
               option-id)
              options)
        (push (cons option-id
                    `((decision . ,(agent-shell-codex-app-server--decision-response
                                    method
                                    (map-elt spec :payload)))))
              payloads))
      (setq index (1+ index)))
    `((:options . ,(nreverse options))
      (:payloads . ,(nreverse payloads)))))

(defun agent-shell-codex-app-server--request-decisions (method params)
  "Return supported decision options for METHOD and PARAMS.

File-change approvals do not surface explicit cancel buttons because
`agent-shell' diff acceptance resolves the first `allow_once' action,
which would otherwise collide with a transport-local cancel shim."
  (let ((decisions
         (or (map-elt params 'availableDecisions)
             (pcase method
               ((or "item/commandExecution/requestApproval"
                    "item/fileChange/requestApproval")
                '("accept" "acceptForSession" "decline" "cancel"))
               ((or "execCommandApproval" "applyPatchApproval")
                '("approved" "approved_for_session" "denied" "abort"))
               (_ nil)))))
    (if (member method '("item/fileChange/requestApproval" "applyPatchApproval"))
        (seq-remove (lambda (decision)
                      (and (stringp decision)
                           (member decision '("cancel" "abort"))))
                    decisions)
      decisions)))

(defun agent-shell-codex-app-server--request-options (method params)
  "Translate app-server METHOD and PARAMS into ACP permission options.

Return an alist containing `:options' and `:payloads'."
  (pcase method
    ("item/permissions/requestApproval"
     (agent-shell-codex-app-server--permissions-request-options params))
    ("mcpServer/elicitation/request"
     (agent-shell-codex-app-server--elicitation-request-options params))
    (_
     (agent-shell-codex-app-server--decision-options
      method
      (agent-shell-codex-app-server--request-decisions method params)))))

(defun agent-shell-codex-app-server--approval-title (method params)
  "Build a permission title for METHOD with PARAMS."
  (pcase method
    ((or "item/commandExecution/requestApproval" "execCommandApproval")
     (if (equal (map-elt params 'kind) "writeStdin")
         (or (map-elt params 'reason) "Send terminal input")
       (agent-shell-codex-app-server--strip-kind-prefix
        (or (agent-shell-codex-app-server--command-text
             (map-elt params 'command))
            (map-elt params 'reason)
            (when (map-elt params 'networkApprovalContext) "Allow network access")
            "Run command")
        (agent-shell-codex-app-server--approval-kind method params))))
    ((or "item/fileChange/requestApproval" "applyPatchApproval")
     (or (map-elt params 'reason)
         (map-elt params 'grantRoot)
         "Apply patch"))
    ("item/permissions/requestApproval"
     (or (map-elt params 'reason)
         "Grant additional permissions"))
    ("mcpServer/elicitation/request"
     (or (map-elt params 'message)
         (when-let* ((server-name (map-elt params 'serverName)))
           (format "%s needs your approval" server-name))
         "MCP server needs your approval"))
    (_ (or (map-elt params 'reason)
           method))))

(defun agent-shell-codex-app-server--network-target (params)
  "Return the network target awaiting approval in PARAMS, if any.
For example, \"https://example.com\"."
  (when-let* ((host (map-nested-elt params '(networkApprovalContext host))))
    (format "%s://%s"
            (pcase (map-nested-elt params '(networkApprovalContext protocol))
              ("socks5Tcp" "socks5-tcp")
              ("socks5Udp" "socks5-udp")
              (protocol (or protocol "network")))
            host)))

(defun agent-shell-codex-app-server--approval-context (method params raw-input)
  "Return text the user needs besides the title to judge METHOD's request.
Use RAW-INPUT for a permissions request, and PARAMS for a command whose
reason, network target or extra permissions the command does not show."
  (pcase method
    ("item/permissions/requestApproval"
     (concat "Requested permissions and context:\n\n```json\n"
             (agent-shell-codex-app-server--render-json raw-input)
             "\n```"))
    ("item/commandExecution/requestApproval"
     (let ((target (agent-shell-codex-app-server--network-target params))
           (reason (map-elt params 'reason))
           (permissions (map-elt params 'additionalPermissions)))
       (string-join
        (delq nil
              (list (when (and reason (map-elt params 'command))
                      (concat "Reason: " reason))
                    (when target (concat "Network access: " target))
                    (when permissions
                      (concat "Additional permissions:\n\n```json\n"
                              (agent-shell-codex-app-server--render-json permissions)
                              "\n```"))))
        "\n\n")))))

(defun agent-shell-codex-app-server--approval-kind (method params)
  "Return an ACP-like tool kind for app-server METHOD and PARAMS."
  (pcase method
    ((or "item/commandExecution/requestApproval" "execCommandApproval")
     (if (equal (map-elt params 'kind) "writeStdin")
         "execute"
       (agent-shell-codex-app-server--command-actions-kind
        (map-elt params 'commandActions))))
    ((or "item/fileChange/requestApproval" "applyPatchApproval") "edit")
    ("mcpServer/elicitation/request" "other")
    (_ "tool")))

(defun agent-shell-codex-app-server--approval-raw-input (method params)
  "Build ACP-like raw input for METHOD with PARAMS."
  (pcase method
    ((or "item/commandExecution/requestApproval" "execCommandApproval")
     (let ((command (agent-shell-codex-app-server--command-text
                     (map-elt params 'command))))
       (delq nil
             (list (when (and command (not (string-empty-p command)))
                     (cons 'command command))
                   (when-let* ((kind (map-elt params 'kind)))
                     (cons 'kind kind))
                   (when-let* ((approval-id (map-elt params 'approvalId)))
                     (cons 'approvalId approval-id))
                   (cons 'description
                         (if (equal (map-elt params 'kind) "writeStdin")
                             (or (map-elt params 'reason) "Send terminal input")
                           (agent-shell-codex-app-server--strip-kind-prefix
                            (or (map-elt params 'reason)
                                command)
                            (agent-shell-codex-app-server--approval-kind
                             method params))))))))
    ((or "item/fileChange/requestApproval" "applyPatchApproval")
     (let ((file-changes (map-elt params 'fileChanges)))
       (cond
        ((and (hash-table-p file-changes) (> (hash-table-count file-changes) 0))
         (let (first)
           (maphash (lambda (path change)
                      (unless first
                        (setq first
                              `((path . ,path)
                                (diff . ,(map-elt change 'unified_diff)))))
                      nil)
                    file-changes)
           first))
        ((map-elt params 'grantRoot)
         `((path . ,(map-elt params 'grantRoot))))
        (t nil))))
    ("item/permissions/requestApproval"
     `((cwd . ,(map-elt params 'cwd))
       (environmentId . ,(map-elt params 'environmentId))
       (permissions . ,(map-elt params 'permissions))))
    ("mcpServer/elicitation/request"
     (delq nil `((serverName . ,(map-elt params 'serverName))
                 (mode . ,(map-elt params 'mode))
                 (message . ,(map-elt params 'message))
                 (url . ,(map-elt params 'url))
                 (elicitationId . ,(map-elt params 'elicitationId))
                 (requestedSchema . ,(map-elt params 'requestedSchema)))))
    (_ nil)))

(defun agent-shell-codex-app-server--translate-request (client request)
  "Translate app-server REQUEST for CLIENT."
  (let* ((method (map-elt request 'method))
         (params (or (map-elt request 'params) '()))
         (request-id (map-elt request 'id))
         (raw-input (agent-shell-codex-app-server--approval-raw-input method params))
         (agent (agent-shell-codex-app-server--request-agent client params))
         (title (agent-shell-codex-app-server--approval-title method params))
         (context (agent-shell-codex-app-server--approval-context method params raw-input))
         (content
          (when (and context (not (string-empty-p context)))
            (vector
             `((type . "content")
               (content . ((type . "text") (text . ,context)))))))
         (request-options (agent-shell-codex-app-server--request-options method params))
         (tool-call-id (or (map-elt params 'approvalId)
                           (map-elt params 'itemId)
                           (map-elt params 'callId)
                           request-id))
         (translated
          `((id . ,request-id)
            (method . "session/request_permission")
            (params . ((toolCall . ((toolCallId . ,tool-call-id)
                                    (title . ,(if agent (format "[%s] %s" agent title) title))
                                    (status . "in_progress")
                                    (kind . ,(agent-shell-codex-app-server--approval-kind method params))
                                    (rawInput . ,(or raw-input '()))
                                    ,@(when content `((content . ,content)))))
                       (options . ,(map-elt request-options :options)))))))
    (puthash request-id `((:request . ,request)
                          (:tool-call-id . ,tool-call-id)
                          (:payloads . ,(map-elt request-options :payloads)))
             (map-elt client :pending-permissions))
    translated))

(defun agent-shell-codex-app-server--clear-pending-permission (client request-id)
  "Withdraw REQUEST-ID from CLIENT and close its shell row if still pending."
  (let* ((table (map-elt client :pending-permissions))
         (tool (map-elt (gethash request-id table) :tool-call-id))
         (shell (map-elt client :context-buffer)))
    ;; The shell's cancellation path calls back into this transport.  Remove
    ;; the entry first so it cannot send a second response to the server.
    (remhash request-id table)
    (when (and tool (buffer-live-p shell) (fboundp 'agent-shell--send-permission-response))
      (with-current-buffer shell
        (when (and (eq client (map-elt (bound-and-true-p agent-shell--state) :client))
                   (equal request-id (map-nested-elt agent-shell--state
                                                    (list :tool-calls tool :permission-request-id))))
          (condition-case err
              (agent-shell--send-permission-response
               :client client :request-id request-id :cancelled t
               :state agent-shell--state :tool-call-id tool)
            (error (message "Could not dismiss Codex approval %s (%s)"
                            request-id (error-message-string err)))))))))

(defun agent-shell-codex-app-server--clear-pending-permissions-for-tool-call (client tool-call-id)
  "Remove pending permissions for TOOL-CALL-ID from CLIENT."
  (when tool-call-id
    (let (request-ids)
      (maphash (lambda (request-id pending)
                 (when (equal (map-elt pending :tool-call-id) tool-call-id)
                   (push request-id request-ids)))
               (map-elt client :pending-permissions))
      (dolist (request-id request-ids)
        (agent-shell-codex-app-server--clear-pending-permission client request-id)))))

(defun agent-shell-codex-app-server--clear-all-pending-permissions (client)
  "Remove all pending permissions from CLIENT."
  (dolist (id (hash-table-keys (map-elt client :pending-permissions)))
    (agent-shell-codex-app-server--clear-pending-permission client id)))

(defun agent-shell-codex-app-server--clear-thread-permissions (client)
  "Remove pending permissions of CLIENT's own thread.
Sub-agents outlive the parent's turn and still wait for their answers.
Codex resolves their requests separately."
  (dolist (id (hash-table-keys (map-elt client :pending-permissions)))
    (let ((thread (map-nested-elt (gethash id (map-elt client :pending-permissions))
                                  '(:request params threadId))))
      (when (or (not thread) (equal thread (map-elt client :thread-id)))
        (agent-shell-codex-app-server--clear-pending-permission client id)))))

(defun agent-shell-codex-app-server--respond-to-pending-prompt (client turn)
  "Resolve the active prompt in CLIENT using TURN."
  (when-let* ((pending (map-elt client :pending-prompt)))
    (map-put! client :pending-prompt nil)
    (map-put! client :active-turn-id nil)
    (when-let* ((on-success (map-elt pending :on-success)))
      (agent-shell-codex-app-server--call-with-buffer
       client
       (map-elt pending :buffer)
       on-success
       (agent-shell-codex-app-server--prompt-response client turn)))))

(defun agent-shell-codex-app-server--normalize-plan-entries (entries)
  "Return app-server plan ENTRIES in ACP-compatible shape.

Codex names the step text `step' and reports camelCase statuses, while
agent-shell renders the ACP `content' key and snake_case statuses.  For
example, ENTRIES

  \\='(((step . \"Run tests\") (status . \"inProgress\")))

returns

  \\='(((content . \"Run tests\") (status . \"in_progress\")))"
  (seq-map (lambda (entry)
             `((content . ,(or (map-elt entry 'content)
                               (map-elt entry 'step)))
               (status . ,(agent-shell-codex-app-server--normalize-status
                           (map-elt entry 'status)))))
           entries))

(defun agent-shell-codex-app-server--notice-message (params fallback)
  "Return a displayable notice message from PARAMS or FALLBACK."
  (let ((summary (map-elt params 'summary))
        (details (map-elt params 'details))
        (message (map-elt params 'message)))
    (cond
     ((and (stringp summary)
           (stringp details)
           (not (string-empty-p details)))
      (format "%s: %s" summary details))
     ((and (stringp summary) (not (string-empty-p summary)))
      summary)
     ((and (stringp message) (not (string-empty-p message)))
      message)
     ((and (stringp details) (not (string-empty-p details)))
      details)
     (t fallback))))

(defun agent-shell-codex-app-server--notification-for-current-thread-p (client params)
  "Return non-nil when PARAMS apply to CLIENT's current thread."
  (let ((thread-id (or (map-elt params 'threadId)
                       (map-nested-elt params '(thread id)))))
    (or (not thread-id)
        (not (map-elt client :thread-id))
        (equal thread-id (map-elt client :thread-id)))))

(defun agent-shell-codex-app-server--record-mcp-server-status (client params)
  "Record MCP server startup PARAMS for CLIENT and report startup failures."
  (let ((name (map-elt params 'name))
        (status (map-elt params 'status))
        (error-message (map-elt params 'error))
        (failure-reason (map-elt params 'failureReason)))
    (when (and (stringp name) (stringp status))
      (let ((statuses (map-elt client :mcp-server-statuses))
            (server-status `((:status . ,status)
                             (:error . ,error-message)
                             (:failure-reason . ,failure-reason))))
        (if (map-contains-key statuses name)
            (map-put! statuses name server-status)
          (setq statuses (map-insert statuses name server-status)))
        (map-put! client :mcp-server-statuses statuses))
      (when (equal status "failed")
        (agent-shell-codex-app-server--call-error-handlers
         client
         (if (and (stringp error-message)
                  (not (string-empty-p error-message)))
             (format "MCP server %s failed to start: %s" name error-message)
           (format "MCP server %s failed to start" name))
         params)))))

(defun agent-shell-codex-app-server--markdown-headings-only-p (text)
  "Return non-nil when TEXT contains only Markdown headings and blank lines."
  (when-let* ((lines (split-string text "\n" t "[ \t]+")))
    (seq-every-p
     (lambda (line)
       (string-match-p "\\`[ \t]*#+[ \t]+[^ \t\n]" line))
     lines)))

(defun agent-shell-codex-app-server--state-table (client key)
  "Return CLIENT's hash table at KEY, creating it when absent.

Creating missing slots keeps clients made before a live module reload usable."
  (or (map-elt client key)
      (let ((table (make-hash-table :test #'equal)))
        (nconc client (list (cons key table)))
        table)))

(defun agent-shell-codex-app-server--set-state-value (client key value)
  "Set CLIENT's KEY to VALUE, including for clients missing the slot."
  (if-let* ((entry (assq key client)))
      (setcdr entry value)
    (nconc client (list (cons key value))))
  value)

(defun agent-shell-codex-app-server--record-web-search-results (client item)
  "Record structured web search results from ITEM for CLIENT."
  (let ((results-table
         (agent-shell-codex-app-server--state-table client :web-search-results))
        (result-ids (map-elt client :web-search-result-ids)))
    (unless (assq :web-search-result-ids client)
      (maphash (lambda (reference-id _result)
                 (push reference-id result-ids))
               results-table))
    (dolist (result (append (map-elt item 'results) nil))
      (let ((reference-id (or (map-elt result 'ref_id)
                              (map-elt result 'refId)))
            (url (map-elt result 'url))
            (title (map-elt result 'title)))
        (when (and (stringp reference-id)
                   (stringp url)
                   (not (string-empty-p reference-id))
                   (not (string-empty-p url)))
          (unless (gethash reference-id results-table)
            (push reference-id result-ids))
          (puthash reference-id
                   `((:url . ,url)
                     (:title . ,title))
                   results-table))))
    (while (> (hash-table-count results-table)
              agent-shell-codex-app-server--web-search-result-limit)
      (remhash (car (last result-ids)) results-table)
      (setq result-ids (butlast result-ids)))
    (agent-shell-codex-app-server--set-state-value
     client :web-search-result-ids result-ids)))

(defun agent-shell-codex-app-server--citation-replacement (client body)
  "Return Markdown links for the Codex web citation BODY in CLIENT."
  (let* ((references (split-string
                      body
                      (regexp-quote
                       agent-shell-codex-app-server--citation-separator)
                      t))
         (multiple (> (length references) 1))
         (results-table
          (agent-shell-codex-app-server--state-table client :web-search-results)))
    (string-join
     (seq-map-indexed
      (lambda (reference-id index)
        (let* ((result (gethash reference-id results-table))
               (url (map-elt result :url))
               (label (if multiple
                          (format "source %d" (1+ index))
                        "source")))
          (if (and (stringp url) (not (string-empty-p url)))
              (format "[%s](<%s>)"
                      label
                      (replace-regexp-in-string ">" "%3E" url t t))
            (format "(%s unavailable)" label))))
      references)
     " ")))

(defun agent-shell-codex-app-server--citation-prefix-length (text)
  "Return the length of TEXT's suffix that begins a citation delimiter."
  (let ((maximum (min (length text)
                      (1- (length agent-shell-codex-app-server--citation-open)))))
    (or (seq-find
         (lambda (size)
           (string= (substring text (- (length text) size))
                    (substring agent-shell-codex-app-server--citation-open
                               0 size)))
         (number-sequence maximum 1 -1))
        0)))

(defun agent-shell-codex-app-server--resolve-citation-text (client item-id text
                                                                   &optional finish)
  "Resolve Codex web citations in streamed TEXT for CLIENT and ITEM-ID.

Incomplete delimiters are buffered across deltas.  When FINISH is non-nil,
return any incomplete trailing text unchanged and discard the buffer."
  (let* ((buffers
          (agent-shell-codex-app-server--state-table client :citation-buffers))
         (input (concat (or (gethash item-id buffers) "") text))
         (position 0)
         pieces
         done)
    (remhash item-id buffers)
    (while (not done)
      (if-let* ((start (string-match
                        (regexp-quote agent-shell-codex-app-server--citation-open)
                        input position)))
          (progn
            (push (substring input position start) pieces)
            (let ((body-start (+ start
                                 (length agent-shell-codex-app-server--citation-open))))
              (if-let* ((close (string-match
                                (regexp-quote
                                 agent-shell-codex-app-server--citation-close)
                                input body-start)))
                  (progn
                    (push (agent-shell-codex-app-server--citation-replacement
                           client
                           (substring input body-start close))
                          pieces)
                    (setq position (+ close
                                      (length
                                       agent-shell-codex-app-server--citation-close))))
                (if finish
                    (push (substring input start) pieces)
                  (puthash item-id (substring input start) buffers))
                (setq done t))))
        (let* ((remaining (substring input position))
               (prefix-length
                (unless finish
                  (agent-shell-codex-app-server--citation-prefix-length remaining))))
          (if (and prefix-length (> prefix-length 0))
              (progn
                (push (substring remaining 0 (- (length remaining) prefix-length))
                      pieces)
                (puthash item-id
                         (substring remaining (- (length remaining) prefix-length))
                         buffers))
            (push remaining pieces))
          (setq done t))))
    (apply #'concat (nreverse pieces))))

(defun agent-shell-codex-app-server--dispatch-agent-message (client item-id text)
  "Dispatch agent message TEXT for CLIENT's ITEM-ID as an ACP update."
  (when (and (stringp text) (not (string-empty-p text)))
    (agent-shell-codex-app-server--dispatch-notification
     client
     `((method . "session/update")
       (params . ((update . ((sessionUpdate . "agent_message_chunk")
                             ,@(when (and (stringp item-id)
                                          (not (string-empty-p item-id)))
                                 (list (cons 'messageId item-id)))
                             (content . ((type . "text")
                                         (text . ,text)))))))))))

(defun agent-shell-codex-app-server--flush-pending-agent-message (client)
  "Dispatch CLIENT's pending heading-only agent message, if any."
  (when-let* ((pending (map-elt client :pending-agent-message))
              (text (map-elt pending :text)))
    (map-put! client :pending-agent-message nil)
    ;; A trailing newline on a heading-only first chunk is hidden by the
    ;; incremental renderer.  Without it, the incomplete heading stays visible.
    (agent-shell-codex-app-server--dispatch-agent-message
     client
     (map-elt pending :item-id)
     (string-trim-right text))))

(defun agent-shell-codex-app-server--handle-agent-message-text (client item-id text)
  "Dispatch resolved agent message TEXT for CLIENT and ITEM-ID."
  (when (and (stringp text) (not (string-empty-p text)))
    (let ((pending (map-elt client :pending-agent-message)))
      (when (and pending
                 (not (equal item-id (map-elt pending :item-id))))
        (agent-shell-codex-app-server--flush-pending-agent-message client)
        (setq pending nil))
      (cond
       (pending
        (map-put! client :pending-agent-message nil)
        (agent-shell-codex-app-server--dispatch-agent-message
         client
         item-id
         (concat (map-elt pending :text) text)))
       ((agent-shell-codex-app-server--markdown-headings-only-p text)
        (map-put! client :pending-agent-message
                  `((:item-id . ,item-id)
                    (:text . ,text))))
       (t
        (agent-shell-codex-app-server--dispatch-agent-message client item-id text))))))

(defun agent-shell-codex-app-server--handle-agent-message-delta (client params)
  "Translate an agent message delta in PARAMS for CLIENT."
  (let* ((item-id (map-elt params 'itemId))
         (delta (or (map-elt params 'delta) ""))
         (resolved (agent-shell-codex-app-server--resolve-citation-text
                    client item-id delta)))
    (unless (string-empty-p delta)
      (let ((streamed (agent-shell-codex-app-server--state-table client :streamed-messages)))
        (puthash item-id (cons delta (gethash item-id streamed)) streamed)))
    (agent-shell-codex-app-server--handle-agent-message-text
     client item-id resolved)))

(defun agent-shell-codex-app-server--repeated-review-p (client item)
  "Return non-nil when ITEM repeats the review CLIENT just showed.
Codex reports a finished review in its `exitedReviewMode' item, then
records the same text as an unstreamed agent message."
  (when-let* (((equal (map-elt item 'type) "agentMessage"))
              (review (map-elt client :review-text))
              (text (map-elt item 'text)))
    (and (equal (string-trim text) (string-trim review))
         (not (gethash (map-elt item 'id)
                       (agent-shell-codex-app-server--state-table client :streamed-messages))))))

(defun agent-shell-codex-app-server--complete-agent-message (client item)
  "Show ITEM's unstreamed text and structured questions once for CLIENT."
  (let* ((id (map-elt item 'id))
         (streamed (agent-shell-codex-app-server--state-table client :streamed-messages))
         (display (map-nested-elt item '(moderation display mode)))
         (withheld (or (member display '("hide" "block"))
                       (and (map-nested-elt item '(moderation moderated))
                            (not (equal display "show"))))))
    (cond
     ((gethash id streamed)
      (let ((previous (mapconcat #'identity (reverse (gethash id streamed)) ""))
            (text (or (map-elt item 'text) "")))
        (when (and (not withheld) (string-prefix-p previous text))
          (agent-shell-codex-app-server--dispatch-agent-message
           client id (agent-shell-codex-app-server--resolve-citation-text
                      client id (substring text (length previous)) t)))))
     ;; Say so, or the turn would end with no answer and no reason.
     (withheld
      (agent-shell-codex-app-server--call-error-handlers
       client "Codex withheld an answer after moderation"))
     (t
      (agent-shell-codex-app-server--dispatch-agent-message
       client id (agent-shell-codex-app-server--resolve-citation-text
                  client id (or (map-elt item 'text) "") t))))
    (unless withheld
      (agent-shell-codex-app-server--show-async-questions client item))
    (remhash id streamed)))

(defun agent-shell-codex-app-server--flush-agent-message-citations (client item-id)
  "Flush buffered citations for CLIENT's agent message ITEM-ID."
  (agent-shell-codex-app-server--handle-agent-message-text
   client
   item-id
   (agent-shell-codex-app-server--resolve-citation-text
    client item-id "" t)))

(defun agent-shell-codex-app-server--flush-all-agent-message-citations (client)
  "Flush all buffered agent message citations for CLIENT."
  (let (item-ids)
    (maphash (lambda (item-id _text)
               (push item-id item-ids))
             (agent-shell-codex-app-server--state-table client :citation-buffers))
    (dolist (item-id (nreverse item-ids))
      (agent-shell-codex-app-server--flush-agent-message-citations
       client item-id))))

(defun agent-shell-codex-app-server--reasoning-delta (client params channel index-key)
  "Show CLIENT's reasoning PARAMS in CHANNEL at INDEX-KEY without joining parts."
  (let* ((id (map-elt params 'itemId))
         (index (or (map-elt params index-key) 0))
         (key (cons channel index))
         (entry (agent-shell-codex-app-server--get-tool-entry client id))
         (parts (map-elt entry :reasoning-parts))
         (previous (map-elt entry :reasoning-part))
         (delta (or (map-elt params 'delta) ""))
         (separator (and (not (equal previous key))
                         (or previous (> index 0))))
         (text (concat (when separator "\n\n") delta)))
    (setq parts (agent-shell-codex-app-server--alist-put
                 parts key (cons delta (map-elt parts key))))
    (setq entry (agent-shell-codex-app-server--alist-put entry :reasoning-parts parts))
    (setq entry (agent-shell-codex-app-server--alist-put entry :reasoning-part key))
    (puthash id entry (map-elt client :tool-items))
    (unless (string-empty-p text)
      (agent-shell-codex-app-server--dispatch-notification
       client
       `((method . "session/update")
         (params . ((update . ((sessionUpdate . "agent_thought_chunk")
                               (content . ((type . "text") (text . ,text))))))))))))

(defun agent-shell-codex-app-server--complete-reasoning (client item)
  "Show ITEM's completed reasoning parts not already streamed for CLIENT."
  (let* ((id (map-elt item 'id))
         (parts (map-elt (agent-shell-codex-app-server--get-tool-entry client id)
                         :reasoning-parts)))
    (dolist (channel '(summary content))
      (seq-do-indexed
       (lambda (text index)
         (let* ((previous (mapconcat #'identity
                                     (reverse (map-elt parts (cons channel index))) ""))
                (delta (if (string-prefix-p previous text)
                           (substring text (length previous))
                         "")))
           (unless (string-empty-p delta)
             (agent-shell-codex-app-server--reasoning-delta
              client `((itemId . ,id) (index . ,index) (delta . ,delta))
              channel 'index))))
       (map-elt item channel)))
    (agent-shell-codex-app-server--clear-tool-item client id)))

(defun agent-shell-codex-app-server--turn-bound-notification-method-p (method)
  "Return non-nil when METHOD is scoped to a single app-server turn."
  (member method '("turn/plan/updated"
                   "turn/diff/updated"
                   "thread/tokenUsage/updated"
                   "item/fileChange/patchUpdated"
                   "item/commandExecution/terminalInteraction"
                   "model/safetyBuffering/updated"
                   "model/verification"
                   "autoApprovalReview/strictReviewRequired"
                   "item/autoApprovalReview/completed"
                   "model/rerouted"
                   "item/agentMessage/delta"
                   "item/plan/delta"
                   "item/reasoning/textDelta"
                   "item/reasoning/summaryTextDelta"
                   "item/reasoning/summaryPartAdded"
                   "item/started"
                   "item/commandExecution/outputDelta"
                   "item/fileChange/outputDelta"
                   "item/mcpToolCall/progress"
                   "item/completed"
                   "modelProvider/authRecoveryStarted"
                   "modelProvider/authRecoveryCompleted")))

(defun agent-shell-codex-app-server--dismissed-turn-notification-p (client
                                                                    notification)
  "Return non-nil when NOTIFICATION belongs to a dismissed turn for CLIENT."
  (let* ((method (map-elt notification 'method))
         (item (map-nested-elt notification '(params item)))
         (late-sub-agent-completion
          (and (member method '("item/started" "item/completed"))
               (equal (map-elt item 'type) "subAgentActivity")
               (equal (map-elt item 'kind) "completed"))))
    (and (agent-shell-codex-app-server--turn-bound-notification-method-p method)
         (not late-sub-agent-completion)
         (agent-shell-codex-app-server--dismissed-turn-id-p
          client
          (map-nested-elt notification '(params turnId))))))

(defvar agent-shell-codex-app-server--hook-run-count 0
  "Count of received hook runs, used to give each run its own tool call.")

(defun agent-shell-codex-app-server--hook-attention-p (run)
  "Return non-nil when hook RUN needs attention rather than routine display."
  (or (not (member (map-elt run 'status) '("running" "completed")))
      (seq-some (lambda (entry) (not (equal (map-elt entry 'kind) "context")))
                (map-elt run 'entries))))

(defun agent-shell-codex-app-server--oldest-hook-run (client key)
  "Return the ID of CLIENT's oldest open hook run whose identity begins with KEY.
For example, KEY (ID TURN) matches runs of hook ID in TURN at any start time."
  (let (oldest-id oldest-order)
    (maphash (lambda (item-id entry)
               (when-let* ((run (map-elt entry :hook-run))
                           ((equal (seq-take run (length key)) key))
                           ((or (not oldest-order)
                                (< (map-elt entry :hook-order) oldest-order))))
                 (setq oldest-id item-id oldest-order (map-elt entry :hook-order))))
             (map-elt client :tool-items))
    oldest-id))

(defun agent-shell-codex-app-server--hook-item-id (client hook complete)
  "Return CLIENT's tool call ID for a run of HOOK, completing it when COMPLETE.
HOOK identifies the definition, turn, and start timestamp.  Each start gets
a new ID; a completion closes the oldest matching open run.  For example,
two runs of hook \"preToolUse:0:/x\" become distinct tool calls."
  (or (and complete
           (or (agent-shell-codex-app-server--oldest-hook-run client hook)
               ;; Codex stamps a completed run's start separately from its
               ;; announcement, so the second can differ.
               (agent-shell-codex-app-server--oldest-hook-run client (butlast hook))))
      (format "hook/%s/%d" (car hook)
              (setq agent-shell-codex-app-server--hook-run-count
                    (1+ agent-shell-codex-app-server--hook-run-count)))))

(defun agent-shell-codex-app-server--handle-hook-notification (client notification)
  "Track a hook run in NOTIFICATION and display relevant updates for CLIENT."
  (let* ((params (map-elt notification 'params))
         (run (map-elt params 'run))
         (hook (list (map-elt run 'id) (map-elt params 'turnId) (map-elt run 'startedAt)))
         (complete (equal (map-elt notification 'method) "hook/completed"))
         (item-id (agent-shell-codex-app-server--hook-item-id client hook complete))
         (previous (gethash item-id (map-elt client :tool-items)))
         (was-visible (map-elt previous :hook-visible))
         (visible (or was-visible agent-shell-codex-app-server-show-hook-activity
                      (agent-shell-codex-app-server--hook-attention-p run)))
         (order (or (map-elt previous :hook-order)
                    agent-shell-codex-app-server--hook-run-count))
         (status (map-elt run 'status))
         (title (format "Hook: %s" (map-elt run 'eventName)))
         (text (string-join
                (delq nil
                      (cons (map-elt run 'statusMessage)
                            (seq-map (lambda (entry)
                                       (format "%s: %s" (map-elt entry 'kind) (or (map-elt entry 'text) "")))
                                     (map-elt run 'entries))))
                "\n"))
         (item `((id . ,item-id)
                 (result . ((content . (((type . "text") (text . ,text)))))))))
    (puthash item-id
             `((:title . ,title) (:kind . "other") (:status . ,status)
               (:hook-run . ,hook) (:hook-order . ,order) (:hook-visible . ,visible)
               (:raw-input . ((eventName . ,(map-elt run 'eventName))
                              (handlerType . ,(map-elt run 'handlerType))
                              (executionMode . ,(map-elt run 'executionMode))
                              (sourcePath . ,(map-elt run 'sourcePath)))))
             (map-elt client :tool-items))
    (unwind-protect
        (when visible
          ;; A quiet start (or missing start) needs a card before its update.
          (unless was-visible
            (agent-shell-codex-app-server--dispatch-notification
             client
             (agent-shell-codex-app-server--translate-tool-notification
              "tool_call" client item status complete)))
          (when complete
            (agent-shell-codex-app-server--dispatch-notification
             client
             (agent-shell-codex-app-server--translate-tool-notification
              "tool_call_update" client item status t))))
      (when complete (agent-shell-codex-app-server--clear-tool-item client item-id)))))

(defun agent-shell-codex-app-server--record-status (client status)
  "Update CLIENT's mode-line hint from the server's thread STATUS.
A status change never completes a prompt.  Only turn events own that."
  (let ((hint (pcase (map-elt status 'type)
                ("active"
                 (if (seq-some (lambda (flag) (member flag '("waitingOnApproval" "waitingOnUserInput")))
                               (map-elt status 'activeFlags))
                     'input 'active))
                ("systemError" 'failed))))
    (unless (eq hint (map-elt client :codex-status))
      (agent-shell-codex-app-server--set-state-value client :codex-status hint)
      (agent-shell-codex-app-server--agents-changed client))))

(defun agent-shell-codex-app-server--limit-reset (limits)
  "Return when the used up windows of account LIMITS reset, or nil if unknown."
  (let (resets)
    (dolist (limit (or (map-values (map-elt limits 'rateLimitsByLimitId))
                       (list (map-elt limits 'rateLimits))))
      (dolist (key '(primary secondary))
        (when-let* ((window (map-elt limit key))
                    (used (map-elt window 'usedPercent))
                    ((>= used 100))
                    (reset (map-elt window 'resetsAt))
                    ((> reset (float-time))))
          (push reset resets))))
    (and resets (seq-max resets))))

(defun agent-shell-codex-app-server--report-usage-limit (client turn)
  "Emit `usage-limited' in CLIENT's shell if its usage limit ended TURN.
The error does not tell when the limit resets, so ask for that first."
  (agent-shell-codex-app-server--set-state-value client :last-ended-turn turn)
  (when (equal (map-nested-elt turn '(error codexErrorInfo)) "usageLimitExceeded")
    (let* ((thread (map-elt client :thread-id))
           (report (lambda (limits)
                     ;; Another turn or thread meanwhile has its own end.
                     (when (and (eq turn (map-elt client :last-ended-turn))
                                (equal thread (map-elt client :thread-id))
                                (not (map-elt client :pending-prompt))
                                (not (map-elt client :active-turn-id)))
                       (agent-shell--emit-event
                        :event 'usage-limited
                        :data (list (cons :resets-at (agent-shell-codex-app-server--limit-reset limits))))))))
      (agent-shell-codex-app-server--send-rpc-request
       :client client :buffer (map-elt client :context-buffer) :method "account/rateLimits/read"
       :params `((threadId . ,thread))
       :on-success report
       :on-failure (lambda (&rest _) (funcall report nil))))))

(defconst agent-shell-codex-app-server--side-question-timeout 600
  "Seconds to wait for the answer to a side question.")

(defun agent-shell-codex-app-server--side-thread (client message)
  "Return the thread of MESSAGE if CLIENT forked it for a side question.
Threads stay known after their answer, since messages can still follow."
  (when-let* ((thread (map-nested-elt message '(params threadId))))
    (and (gethash thread (agent-shell-codex-app-server--state-table client :side-threads)) thread)))

(defun agent-shell-codex-app-server--forget-requests (client on-failure)
  "Stop waiting for the replies to CLIENT's requests that have ON-FAILURE.
A reply that never comes would otherwise count as work forever."
  (let ((requests (map-elt client :pending-requests)))
    (maphash (lambda (id pending)
               (when (eq (map-elt pending :on-failure) on-failure) (remhash id requests)))
             requests)))

(defun agent-shell-codex-app-server--end-side-question (client thread key text)
  "Settle CLIENT's side question in THREAD, calling its KEY function with TEXT."
  (let* ((sides (agent-shell-codex-app-server--state-table client :side-threads))
         (side (gethash thread sides)))
    (when (consp side)
      (puthash thread 'ended sides)
      (cancel-timer (map-elt side :timer))
      (agent-shell-codex-app-server--forget-requests client (map-elt side :failed))
      ;; Nothing depends on the reply.
      (let ((unanswered (lambda (&rest _))))
        (ignore-errors
          (agent-shell-codex-app-server--send-rpc-request
           :client client :method "thread/unsubscribe" :params `((threadId . ,thread))
           :on-failure unanswered))
        (agent-shell-codex-app-server--forget-requests client unanswered))
      (funcall (map-elt side key) text))))

(defun agent-shell-codex-app-server--note-side-answer (client notification)
  "Collect CLIENT's answer to a side question from NOTIFICATION."
  (when-let* ((thread (agent-shell-codex-app-server--side-thread client notification))
              (side (gethash thread (agent-shell-codex-app-server--state-table client :side-threads)))
              ((consp side)))
    (let ((params (map-elt notification 'params)))
      (pcase (map-elt notification 'method)
        ("item/completed"
         (when (equal (map-nested-elt params '(item type)) "agentMessage")
           (setcdr (assq :text side) (map-nested-elt params '(item text)))))
        ("turn/completed"
         (let ((text (map-elt side :text)))
           ;; The last message of a turn that was cut off is no answer.
           (if (and (equal (map-nested-elt params '(turn status)) "completed")
                    (stringp text) (not (string-blank-p text)))
               (agent-shell-codex-app-server--end-side-question client thread :on-answer text)
             (agent-shell-codex-app-server--end-side-question
              client thread :on-failure
              (or (agent-shell-codex-app-server--error-message-text
                   (map-nested-elt params '(turn error)))
                  "Codex gave no answer")))))))))

(defun agent-shell-codex-app-server--decline-side-request (client request)
  "Decline REQUEST, which a side question of CLIENT makes.
Its readers belong to the conversation, and would interrupt that."
  (if (equal (map-elt request 'method) "mcpServer/elicitation/request")
      (agent-shell-codex-app-server--send-mcp-elicitation-result client request "decline" nil)
    (agent-shell-codex-app-server--send-rpc-error
     :client client :request-id (map-elt request 'id) :code -32601
     :message "A side question cannot ask the user anything")))

(defconst agent-shell-codex-app-server--side-question-prefix
  "The user asks this beside the conversation.  Answer it briefly from what \
you know, and only read files if you must.  Do not continue the task, change \
anything or act on earlier instructions.\n\nQuestion: "
  "Text before a side question.")

(defun agent-shell-codex-app-server--side-question (client question on-answer on-failure)
  "Ask CLIENT QUESTION in a temporary fork of its thread, also during a turn.
Call ON-ANSWER with the text of the answer or ON-FAILURE with a reason."
  (let (thread timer settled failed)
    (setq failed
          (lambda (err &rest _)
            (unless settled
              (setq settled t)
              (cancel-timer timer)
              (agent-shell-codex-app-server--forget-requests client failed)
              (let ((text (or (agent-shell-codex-app-server--error-message-text err)
                              "The question failed")))
                (if thread
                    (agent-shell-codex-app-server--end-side-question client thread :on-failure text)
                  (funcall on-failure text)))))
          timer (run-at-time agent-shell-codex-app-server--side-question-timeout nil
                             failed "Codex did not answer in time"))
    (condition-case err
        (agent-shell-codex-app-server--send-rpc-request
         :client client :buffer (map-elt client :context-buffer) :method "thread/fork"
         :params `((threadId . ,(or (map-elt client :thread-id) (user-error "No Codex session yet")))
                   (ephemeral . t) (excludeTurns . t)
                   (sandbox . "read-only") (approvalPolicy . "never")
                   ,@(when-let* ((model (map-elt client :current-model-id))) `((model . ,model))))
         :on-failure failed
         :on-success
         (lambda (result)
           (unless settled
             (setq thread (map-nested-elt result '(thread id)))
             (puthash thread
                      (list (cons :text nil) (cons :on-answer on-answer) (cons :on-failure on-failure)
                            (cons :timer timer) (cons :failed failed))
                      (agent-shell-codex-app-server--state-table client :side-threads))
             (condition-case err
                 (agent-shell-codex-app-server--send-rpc-request
                  :client client :buffer (map-elt client :context-buffer)
                  :method "turn/start" :pending-method 'side-question
                  :params `((threadId . ,thread)
                            (input . [((type . "text")
                                       (text . ,(concat agent-shell-codex-app-server--side-question-prefix
                                                        question)))]))
                  :on-failure failed)
               (error (funcall failed (error-message-string err)))))))
      ((error quit)
       (setq settled t)
       (cancel-timer timer)
       (signal (car err) (cdr err))))))

(defun agent-shell-codex-app-server--handle-notification (client notification)
  "Handle app-server NOTIFICATION for CLIENT."
  (agent-shell-codex-app-server--note-side-answer client notification)
  (if (or (not (or (agent-shell-codex-app-server--notification-for-current-thread-p
                    client
                    (or (map-elt notification 'params) '()))
                   ;; Sub-agents ask through this connection too, and request
                   ;; IDs are unique across its threads.
                   (equal (map-elt notification 'method) "serverRequest/resolved")))
          (agent-shell-codex-app-server--dismissed-turn-notification-p
           client
           notification))
      nil
    (pcase (map-elt notification 'method)
      ("error"
       (let* ((params (or (map-elt notification 'params) '()))
              (message (or (agent-shell-codex-app-server--error-message-text
                            (map-elt params 'message))
                           (agent-shell-codex-app-server--error-message-text
                            (map-elt params 'error))
                           "Codex app-server error")))
         (unless (eq t (map-elt params 'willRetry))
           (agent-shell-codex-app-server--set-state-value client :last-error-turn (map-elt params 'turnId)))
         (unless (agent-shell-codex-app-server--reject-compaction client message params)
           (agent-shell-codex-app-server--call-error-handlers client message params))))
      ((or "warning" "guardianWarning")
       (let ((params (or (map-elt notification 'params) '())))
         (agent-shell-codex-app-server--call-error-handlers
          client
          (agent-shell-codex-app-server--notice-message
           params
           "Codex app-server warning")
          params)))
      ((or "configWarning" "deprecationNotice")
       (let ((params (or (map-elt notification 'params) '())))
         (agent-shell-codex-app-server--call-error-handlers
          client
          (agent-shell-codex-app-server--notice-message
           params
           "Codex app-server notice")
          params)))
      ((or "modelProvider/authRecoveryStarted" "modelProvider/authRecoveryCompleted")
       (let ((params (or (map-elt notification 'params) '())))
         (agent-shell-codex-app-server--dispatch-notification
          client
          `((method . "session/update")
            (params . ((update . ((sessionUpdate . "agent_thought_chunk")
                                  (content . ((type . "text")
                                              (text . ,(concat (map-elt params 'message) "\n"))))))))))))
      ((or "hook/started" "hook/completed")
       (agent-shell-codex-app-server--handle-hook-notification client notification))
      ("model/rerouted"
       (let ((params (or (map-elt notification 'params) '())))
         (when (agent-shell-codex-app-server--notification-for-current-thread-p
                client params)
           (agent-shell-codex-app-server--call-error-handlers
            client
            (format "Codex rerouted this turn from %s to %s (%s)"
                    (or (map-elt params 'fromModel) "an unknown model")
                    (or (map-elt params 'toModel) "an unknown model")
                    (or (map-elt params 'reason) "unspecified reason"))
            params))))
      ("model/list/changed"
       (agent-shell-codex-app-server--catalog-changed
        client (map-nested-elt notification '(params modelProvider))))
      ("thread/status/changed"
       (when (and (map-elt client :thread-id) (not (map-elt client :thread-ended)))
         (agent-shell-codex-app-server--record-status client (map-nested-elt notification '(params status)))))
      ((or "thread/closed" "thread/deleted")
       (when (and (map-elt client :thread-id)
                  (not (map-elt client :shutting-down))
                  (not (map-elt client :thread-ended)))
         (let ((reason (if (equal (map-elt notification 'method) "thread/deleted")
                           "Codex thread deleted.  Start a new session"
                         "Codex thread closed.  Reconnect to resume it")))
           (agent-shell-codex-app-server--set-state-value client :thread-ended reason)
           (agent-shell-codex-app-server--end-thread client reason))))
      ((or "thread/archived" "thread/unarchived" "thread/reverted"
           "thread/environment/disconnected" "thread/environment/connected"
           "autoApprovalReview/strictReviewRequired" "model/verification")
       (let ((params (map-elt notification 'params)))
         (agent-shell-codex-app-server--call-error-handlers
          client
          (pcase (map-elt notification 'method)
            ("thread/archived" "Codex archived this thread")
            ("thread/unarchived" "Codex restored this thread from the archive")
            ("thread/reverted" "Codex reverted the thread.  Earlier local output may no longer match")
            ("thread/environment/connected" "Codex connected to the thread environment")
            ("thread/environment/disconnected" "Codex disconnected from the thread environment")
            ("model/verification" "Codex reports extra safety checks.  Review Trusted Access for Cyber in your account")
            (_ "Codex requires strict approval review for this turn"))
          params)))
      ("item/autoApprovalReview/completed"
       (let* ((review (map-nested-elt notification '(params review)))
              (status (map-elt review 'status)))
         (when (member status '("denied" "timedOut" "aborted"))
           (agent-shell-codex-app-server--call-error-handlers
            client (format "Codex approval review %s.  %s" status (or (map-elt review 'rationale) ""))
            review))))
      ("model/safetyBuffering/updated"
       (when (eq t (map-nested-elt notification '(params showBufferingUi)))
         (agent-shell-codex-app-server--call-error-handlers
          client "Codex is checking this response before displaying it")))
      ("account/updated"
       ;; An authenticated owner change invalidates caller-specific offers.
       (when (and (map-elt client :thread-id)
                  (not (equal (map-nested-elt notification '(params reason)) "workspaceRoutingReady")))
         (map-put! client :available-models
                   (mapcar (lambda (model) (assq-delete-all 'availableAccessPrograms (copy-sequence model)))
                           (map-elt client :available-models)))
         (agent-shell-codex-app-server--announce-commands client)
         (agent-shell-codex-app-server--call-error-handlers
          client "Codex account changed.  Run M-x agent-shell-codex-app-server-refresh-models")))
      ("thread/started"
       (map-put! client :thread-id
                 (or (map-nested-elt notification '(params thread id))
                     (map-nested-elt notification '(params threadId)))))
      ("thread/name/updated"
       (agent-shell-codex-app-server--update-session-title
        client
        (or (map-elt notification 'params) '())))
      ((or "thread/goal/updated" "thread/goal/cleared")
       (agent-shell-codex-app-server--goal-notification client (map-elt notification 'params)))
      ("thread/settings/updated"
       (let* ((settings (map-nested-elt notification '(params threadSettings)))
              (model (or (map-elt settings 'model) (map-elt client :current-model-id)))
              (effort (if (and (assq 'effort settings) (not (map-elt settings 'effort)))
                          (agent-shell-codex-app-server--default-reasoning-effort client model)
                        (agent-shell-codex-app-server--resolve-reasoning-effort
                         client model (map-elt settings 'effort)))))
         (agent-shell-codex-app-server--apply-settings client model effort)))
      ("mcpServer/startupStatus/updated"
       (let ((params (or (map-elt notification 'params) '())))
         (when (agent-shell-codex-app-server--notification-for-current-thread-p
                client params)
           (agent-shell-codex-app-server--record-mcp-server-status client params))))
      ("serverRequest/resolved"
       (agent-shell-codex-app-server--clear-pending-permission
        client
        (map-nested-elt notification '(params requestId))))
      ("turn/started"
       (when-let* ((turn-id (map-nested-elt notification '(params turn id))))
         (cond
          ;; The turn/start reply already interrupted this turn.  Leaving it
          ;; as the active turn would strand an id no turn/completed clears.
          ((agent-shell-codex-app-server--dismissed-turn-id-p client turn-id)
           (map-put! client :interrupt-next-turn nil))
          ((map-elt client :interrupt-next-turn)
           (map-put! client :interrupt-next-turn nil)
           (agent-shell-codex-app-server--interrupt-turn client turn-id))
          (t
           (agent-shell-codex-app-server--set-state-value client :turn-diff nil)
           (agent-shell-codex-app-server--set-state-value client :proposed-plan nil)
           (agent-shell-codex-app-server--set-state-value client :review-text nil)
           (map-put! client :active-turn-id turn-id)))))
      ("turn/diff/updated"
       (let ((diff (map-nested-elt notification '(params diff)))
             (turn (map-nested-elt notification '(params turnId))))
         (when (and (stringp diff)
                    (or (not (agent-shell-codex-app-server--current-turn-id client))
                        (equal turn (agent-shell-codex-app-server--current-turn-id client))))
           ;; Each update replaces the entire aggregate patch.
           (agent-shell-codex-app-server--set-state-value client :turn-diff diff))))
      ("thread/tokenUsage/updated"
       (let ((token-usage (map-nested-elt notification '(params tokenUsage))))
         (map-put! client :latest-token-usage token-usage)
         (when-let* ((translated
                      (agent-shell-codex-app-server--usage-notification token-usage)))
           (agent-shell-codex-app-server--dispatch-notification client translated))))
      ("turn/plan/updated"
       (agent-shell-codex-app-server--dispatch-notification
        client
        `((method . "session/update")
          (params . ((update . ((sessionUpdate . "plan")
                                (entries . ,(agent-shell-codex-app-server--normalize-plan-entries
                                             (or (map-nested-elt notification '(params plan))
                                                 '()))))))))))
      ("item/plan/delta"
       ;; Preview only.  The protocol allows the final plan to differ.
       (when-let* ((params (map-elt notification 'params))
                   (id (map-elt params 'itemId))
                   (delta (map-elt params 'delta)))
         (let ((plan (map-elt client :proposed-plan)))
           (unless (equal id (car plan))
             (setq plan (list id 'draft))
             (agent-shell-codex-app-server--set-state-value client :proposed-plan plan))
           (when (eq (cadr plan) 'draft)
             (push delta (cddr plan))))))
      ("item/agentMessage/delta"
       (agent-shell-codex-app-server--handle-agent-message-delta
        client
        (map-elt notification 'params)))
      ("item/reasoning/textDelta"
       (agent-shell-codex-app-server--reasoning-delta
        client (map-elt notification 'params) 'content 'contentIndex))
      ("item/reasoning/summaryTextDelta"
       (agent-shell-codex-app-server--reasoning-delta
        client (map-elt notification 'params) 'summary 'summaryIndex))
      ("item/reasoning/summaryPartAdded"
       (agent-shell-codex-app-server--reasoning-delta
        client (map-elt notification 'params) 'summary 'summaryIndex))
      ("item/started"
       (let ((item (map-nested-elt notification '(params item))))
         (agent-shell-codex-app-server--track-agent-item client item t)
         ;; Background activity can arrive between deltas of an open message.
         (unless (or (equal (map-elt item 'type) "subAgentActivity")
                     (and (equal (map-elt item 'type) "agentMessage")
                          (equal (map-elt item 'delivery) "async")))
           (agent-shell-codex-app-server--flush-pending-agent-message client))
         (when (member (map-elt item 'type)
                       '("commandExecution" "fileChange" "mcpToolCall"
                         "dynamicToolCall" "collabAgentToolCall"
                         "subAgentActivity" "webSearch" "imageView" "sleep"
                         "imageGeneration" "contextCompaction"))
           (agent-shell-codex-app-server--save-tool-entry client item "inProgress")
           (agent-shell-codex-app-server--dispatch-notification
            client
            (agent-shell-codex-app-server--translate-tool-notification
             "tool_call" client item "inProgress")))))
      ("item/commandExecution/outputDelta"
       (when-let* ((translated
                    (agent-shell-codex-app-server--translate-command-output
                     client (map-elt notification 'params))))
         (agent-shell-codex-app-server--dispatch-notification client translated)))
      ("item/fileChange/outputDelta"
       (when-let* ((translated
                    (agent-shell-codex-app-server--translate-command-output
                     client (map-elt notification 'params))))
         (agent-shell-codex-app-server--dispatch-notification client translated)))
      ("item/commandExecution/terminalInteraction"
       (let* ((item-id (map-nested-elt notification '(params itemId)))
              (output (agent-shell-codex-app-server--tool-output-preview client item-id))
              (translated (agent-shell-codex-app-server--tool-text-update
                           client item-id
                           (concat (or output "") "\n[Sent input to terminal]"))))
         (when translated
           (agent-shell-codex-app-server--dispatch-notification client translated))))
      ("item/mcpToolCall/progress"
       (when-let* ((params (map-elt notification 'params))
                   (translated
                    (agent-shell-codex-app-server--tool-text-update
                     client
                     (map-elt params 'itemId)
                     (map-elt params 'message))))
         (agent-shell-codex-app-server--dispatch-notification client translated)))
      ("item/fileChange/patchUpdated"
       (let* ((params (map-elt notification 'params))
              (item-id (map-elt params 'itemId)))
         (when item-id
           (let* ((item `((id . ,item-id)
                          (type . "fileChange")
                          (changes . ,(or (map-elt params 'changes) '()))))
                  (entry (agent-shell-codex-app-server--get-tool-entry client item-id))
                  (status (or (map-elt entry :status) "inProgress")))
             (agent-shell-codex-app-server--save-tool-entry client item status)
             (agent-shell-codex-app-server--dispatch-notification
              client
              (agent-shell-codex-app-server--translate-tool-notification
               "tool_call_update" client item status))))))
      ("item/completed"
       (let ((item (map-nested-elt notification '(params item))))
         (agent-shell-codex-app-server--track-agent-item client item nil)
         (unless (or (equal (map-elt item 'type) "subAgentActivity")
                     (and (equal (map-elt item 'type) "agentMessage")
                          (equal (map-elt item 'delivery) "async")
                          (not (equal (map-elt item 'id)
                                      (map-nested-elt client '(:pending-agent-message :item-id))))))
           (agent-shell-codex-app-server--flush-pending-agent-message client))
         (cond
          ((agent-shell-codex-app-server--repeated-review-p client item)
           (agent-shell-codex-app-server--set-state-value client :review-text nil))
          ((equal (map-elt item 'type) "agentMessage")
           (agent-shell-codex-app-server--complete-agent-message client item)
           (agent-shell-codex-app-server--flush-agent-message-citations
            client (map-elt item 'id))
           (agent-shell-codex-app-server--flush-pending-agent-message client))
          ((member (map-elt item 'type) '("enteredReviewMode" "exitedReviewMode"))
           (agent-shell-codex-app-server--set-state-value
            client :review-text (when (equal (map-elt item 'type) "exitedReviewMode")
                                  (map-elt item 'review)))
           (agent-shell-codex-app-server--dispatch-agent-message
            client (map-elt item 'id) (map-elt item 'review)))
          ((equal (map-elt item 'type) "reasoning")
           (agent-shell-codex-app-server--complete-reasoning client item))
          ((equal (map-elt item 'type) "plan")
           (agent-shell-codex-app-server--set-state-value
            client :proposed-plan (list (map-elt item 'id) 'complete (map-elt item 'text)))
           (agent-shell-codex-app-server--dispatch-agent-message
            client
            (map-elt item 'id)
            (map-elt item 'text)))
          ((member (map-elt item 'type)
                   '("commandExecution" "fileChange" "mcpToolCall" "functionCallOutput"
                     "dynamicToolCall" "collabAgentToolCall"
                     "subAgentActivity" "webSearch" "imageView" "sleep"
                     "imageGeneration" "contextCompaction"))
           (let ((item-id (map-elt item 'id)))
             (agent-shell-codex-app-server--save-tool-entry
              client item (or (map-elt item 'status) "completed"))
             (when (equal (map-elt item 'type) "webSearch")
               (agent-shell-codex-app-server--record-web-search-results
                client item))
             (agent-shell-codex-app-server--clear-pending-permissions-for-tool-call
              client item-id)
             (if-let* ((output (map-elt item 'aggregatedOutput)))
                 (puthash item-id output (map-elt client :tool-outputs))
               (when-let* ((output
                            (agent-shell-codex-app-server--tool-output-text
                             client item-id)))
                 (puthash item-id output (map-elt client :tool-outputs))))
             (unwind-protect
                 (agent-shell-codex-app-server--dispatch-notification
                  client
                  (agent-shell-codex-app-server--translate-tool-notification
                   "tool_call_update"
                   client
                   item
                   (or (map-elt item 'status) "completed")
                   t))
               (agent-shell-codex-app-server--clear-tool-item client item-id)))))))
      ("turn/completed"
       (let* ((turn (map-nested-elt notification '(params turn)))
              (turn-id (map-elt turn 'id))
              (current-turn-id (agent-shell-codex-app-server--current-turn-id client)))
         (unless (or (agent-shell-codex-app-server--dismissed-turn-id-p client turn-id)
                     (and turn-id
                          current-turn-id
                          (not (equal turn-id current-turn-id))))
           (agent-shell-codex-app-server--record-status client nil)
           (agent-shell-codex-app-server--clear-agent-waits client)
           (agent-shell-codex-app-server--flush-all-agent-message-citations client)
           (agent-shell-codex-app-server--flush-pending-agent-message client)
           ;; Some servers send a terminal error only on the completion.
           (when-let* (((member (map-elt turn 'status) '("failed" "interrupted")))
                       ((not (and turn-id (equal turn-id (map-elt client :last-error-turn)))))
                       (error (map-elt turn 'error)))
             (agent-shell-codex-app-server--call-error-handlers
              client (agent-shell-codex-app-server--error-message-text error) error))
           (when (and turn-id (not (map-elt client :pending-prompt))
                      (agent-shell-codex-app-server--find-pending-request client "turn/start"))
             ;; A completion can beat the request reply. Keep only its
             ;; status and usage, never a second copy of the turn's items.
             (agent-shell-codex-app-server--set-state-value
              client :early-completion
              (cons turn-id (agent-shell-codex-app-server--prompt-response client turn))))
           (agent-shell-codex-app-server--clear-thread-permissions client)
           (unless (map-elt client :pending-prompt)
             (map-put! client :active-turn-id nil))
           ;; The completion callback can synchronously start another turn.
           (agent-shell-codex-app-server--clear-tool-state client t)
           (agent-shell-codex-app-server--dismiss-turn client turn-id)
           (agent-shell-codex-app-server--respond-to-pending-prompt client turn)
           (agent-shell-codex-app-server--report-usage-limit client turn))))
      (_ nil))))

(defun agent-shell-codex-app-server--handle-response (client response)
  "Handle raw JSON-RPC RESPONSE for CLIENT."
  (let* ((id (map-elt response 'id))
         (pending (gethash id (map-elt client :pending-requests))))
    (when pending
      (remhash id (map-elt client :pending-requests))
      (if-let* ((error (map-elt response 'error)))
          (when-let* ((on-failure (map-elt pending :on-failure)))
            (agent-shell-codex-app-server--call-with-buffer
             client
             (map-elt pending :buffer)
             on-failure
             (agent-shell-codex-app-server--make-error
              (or (map-elt error 'message)
                  "Codex app-server request failed")
              error)
             response))
        (when-let* ((on-success (map-elt pending :on-success)))
          (agent-shell-codex-app-server--call-with-buffer
           client
           (map-elt pending :buffer)
           on-success
           (map-elt response 'result)))))))

(defun agent-shell-codex-app-server--route-message (client message)
  "Route decoded MESSAGE for CLIENT."
  (cond
   ((and (map-contains-key message 'method)
         (map-contains-key message 'id))
    (cond
     ((equal (map-elt message 'method) "currentTime/read")
      (agent-shell-codex-app-server--send-rpc-response
       :client client
       :request-id (map-elt message 'id)
       :result `((currentTimeAt . ,(floor (float-time))))))
     ((agent-shell-codex-app-server--side-thread client message)
      (agent-shell-codex-app-server--decline-side-request client message))
     ((equal (map-elt message 'method) "item/tool/requestUserInput")
      (agent-shell-codex-app-server--handle-user-input-request client message))
     ((equal (map-elt message 'method) "mcpServer/elicitation/request")
      (let ((params (or (map-elt message 'params) '())))
        (cond
         ((agent-shell-codex-app-server--mcp-form-request-p params)
          (agent-shell-codex-app-server--handle-mcp-form-request client message))
         ((member (map-elt params 'mode)
                  '("openai/form" "openaiForm" "openai/userVerification"))
          (agent-shell-codex-app-server--decline-unsupported-mcp-form
           client message))
         (t
          (agent-shell-codex-app-server--dispatch-request
           client
           (agent-shell-codex-app-server--translate-request client message))))))
     ((agent-shell-codex-app-server--approval-request-method-p
       (map-elt message 'method))
      (agent-shell-codex-app-server--dispatch-request
       client
       (agent-shell-codex-app-server--translate-request client message)))
     (t
      (let ((error-message
             (agent-shell-codex-app-server--unsupported-request-message
              (map-elt message 'method))))
        (agent-shell-codex-app-server--send-rpc-error
         :client client
         :request-id (map-elt message 'id)
         :code -32601
         :message error-message)
        (agent-shell-codex-app-server--call-error-handlers
         client
         error-message
         message)))))
   ((map-contains-key message 'method)
    (agent-shell-codex-app-server--handle-notification client message))
   ((map-contains-key message 'id)
    (agent-shell-codex-app-server--handle-response client message))
   (t
    (agent-shell-codex-app-server--call-error-handlers
     client
     "Received malformed JSON-RPC payload"
     message))))

(defun agent-shell-codex-app-server--drain-message-queue (client)
  "Process queued decoded messages for CLIENT."
  (unless (map-elt client :message-queue-busy)
    (when-let* ((timer (map-elt client :message-drain-timer))
                ((memq timer timer-list)))
      (cancel-timer timer))
    (map-put! client :message-drain-timer nil)
    (unwind-protect
        (progn
          (map-put! client :message-queue-busy t)
          (while-let ((queue (map-elt client :message-queue)))
            (let ((message (seq-first queue)))
              (map-put! client :message-queue (seq-rest queue))
              (condition-case err
                  (agent-shell-codex-app-server--route-message client message)
                (error
                 (run-at-time
                  0 nil
                  (lambda ()
                    (agent-shell-codex-app-server--call-error-handlers
                     client
                     (format "Failed to handle app-server message: %s"
                             (error-message-string err))
                     message))))))))
      (map-put! client :message-queue-busy nil)
      (when (map-elt client :message-queue)
        (agent-shell-codex-app-server--schedule-message-drain client)))))

(defun agent-shell-codex-app-server--schedule-message-drain (client)
  "Schedule queued message processing for CLIENT."
  ;; Migrate clients created before drain timers were tracked separately.
  (unless (assq :message-drain-timer client)
    (nconc client (list (cons :message-drain-timer nil))))
  (when-let* ((timer (map-elt client :message-drain-timer))
              ((not (memq timer timer-list))))
    (map-put! client :message-drain-timer nil))
  (unless (or (map-elt client :message-queue-busy)
              (map-elt client :message-drain-timer))
    (map-put! client :message-drain-timer
              (run-at-time
               0 nil
               #'agent-shell-codex-app-server--drain-message-queue
               client))))

(defun agent-shell-codex-app-server--enqueue-message (client message)
  "Queue decoded MESSAGE for CLIENT."
  ;; The queue waits for an open question, so withdraw the question now.
  (when-let* (((equal (map-elt message 'method) "serverRequest/resolved"))
              (request-id (map-nested-elt message '(params requestId))))
    (agent-shell-codex-app-server--withdraw-reading client request-id))
  (map-put! client :message-queue
            (nconc (map-elt client :message-queue)
                   (list message)))
  (agent-shell-codex-app-server--schedule-message-drain client))

(defun agent-shell-codex-app-server--process-filter (client output)
  "Handle process OUTPUT for CLIENT."
  ;; Clients made by an earlier version of this file lack this slot, and
  ;; `map-put!' cannot add a key to an alist in place.
  (unless (assq :partial-chunks client)
    (nconc client (list (cons :partial-chunks nil))))
  ;; Join chunks once a newline arrives: appending each chunk to the
  ;; pending text copies it again, quadratic in the message size.
  (if (not (string-search "\n" output))
      (map-put! client :partial-chunks (cons output (map-elt client :partial-chunks)))
    (let ((pending (apply #'concat (map-elt client :partial-output)
                          (nreverse (cons output (map-elt client :partial-chunks))))))
      (map-put! client :partial-chunks nil)
      (agent-shell-codex-app-server--process-lines client pending))))

(defun agent-shell-codex-app-server--process-lines (client pending)
  "Handle CLIENT's complete lines in PENDING and keep the rest."
  (let ((start 0))
    (while-let ((end (string-search "\n" pending start)))
      (let ((line (substring pending start end)))
        (setq start (1+ end))
        (unless (or (string-blank-p line)
                    (agent-shell-codex-app-server--consume-echoed-line client line))
          (condition-case err
              (agent-shell-codex-app-server--enqueue-message
               client
               (agent-shell-codex-app-server--decode-message line))
            (error
             (run-at-time
              0 nil
              (lambda ()
                (agent-shell-codex-app-server--call-error-handlers
                 client
                 (format "Failed to decode app-server payload: %s"
                         (error-message-string err))
                 line))))))))
    (map-put! client :partial-output (substring pending start))))

(defun agent-shell-codex-app-server--end-thread (client reason)
  "Detach CLIENT's outstanding work before reporting REASON to callbacks."
  (let ((pending (map-elt client :pending-prompt)))
    (agent-shell-codex-app-server--dismiss-turn client (agent-shell-codex-app-server--current-turn-id client))
    (map-put! client :pending-prompt nil)
    (map-put! client :active-turn-id nil)
    (map-put! client :interrupt-next-turn nil)
    (map-put! client :pending-agent-message nil)
    (agent-shell-codex-app-server--record-status client nil)
    (agent-shell-codex-app-server--withdraw-reading client)
    (agent-shell-codex-app-server--clear-all-pending-permissions client)
    (agent-shell-codex-app-server--clear-tool-state client)
    (agent-shell-codex-app-server--clear-agent-waits client t)
    (unless (map-elt client :shutting-down)
      (agent-shell-codex-app-server--reject-pending-requests client reason)
      (when-let* ((failure (map-elt pending :on-failure)))
        (agent-shell-codex-app-server--call-with-buffer
         client (map-elt pending :buffer) failure
         (agent-shell-codex-app-server--make-error reason) nil))
      (agent-shell-codex-app-server--call-error-handlers client reason))))

(defun agent-shell-codex-app-server--process-sentinel (client event)
  "Handle CLIENT process EVENT."
  (unless (process-live-p (map-elt client :process))
    (let ((reason (format "Codex app-server exited: %s" (string-trim event)))
          (expected (map-elt client :shutting-down))
          (turn-running (or (map-elt client :pending-prompt) (map-elt client :active-turn-id))))
      (agent-shell-codex-app-server--end-thread client reason)
      (unless expected
        (agent-shell-codex-app-server--call-with-buffer
         client nil #'agent-shell--agent-exited
         :client client :reason reason :turn-running turn-running)))))

;;;###autoload
(cl-defun agent-shell-codex-app-server-subscribe-to-errors (&key client on-error buffer)
  "Subscribe CLIENT to errors using ON-ERROR in BUFFER."
  (unless on-error
    (error ":on-error is required"))
  (push (lambda (error)
          (agent-shell-codex-app-server--call-with-buffer
           client buffer on-error error))
        (alist-get :error-handlers client))
  on-error)

;;;###autoload
(cl-defun agent-shell-codex-app-server-subscribe-to-notifications (&key client on-notification buffer)
  "Subscribe CLIENT to translated notifications using ON-NOTIFICATION in BUFFER."
  (unless on-notification
    (error ":on-notification is required"))
  (push (lambda (notification)
          (agent-shell-codex-app-server--call-with-buffer
           client buffer on-notification notification))
        (alist-get :notification-handlers client))
  on-notification)

;;;###autoload
(cl-defun agent-shell-codex-app-server-subscribe-to-requests (&key client on-request buffer)
  "Subscribe CLIENT to translated requests using ON-REQUEST in BUFFER."
  (unless on-request
    (error ":on-request is required"))
  (push (lambda (request)
          (agent-shell-codex-app-server--call-with-buffer
           client buffer on-request request))
        (alist-get :request-handlers client))
  on-request)

(cl-defun agent-shell-codex-app-server--collect-pages
    (&key client method params buffer on-success on-failure)
  "Collect METHOD's data pages for CLIENT with PARAMS in BUFFER.
Call ON-SUCCESS with the complete list or ON-FAILURE with the error."
  (let (rows cursors)
    (cl-labels
        ((page (cursor)
           (agent-shell-codex-app-server--send-rpc-request
            :client client :method method :buffer buffer
            :params (or (if cursor (cons (cons 'cursor cursor) params) params)
                        (agent-shell-codex-app-server--json-empty-object))
            :on-failure on-failure
            :on-success
            (lambda (result)
              (let ((next (map-elt result 'nextCursor)))
                (seq-doseq (row (map-elt result 'data)) (push row rows))
                (cond
                 ((null next) (funcall on-success (nreverse rows)))
                 ((or (not (stringp next)) (string-empty-p next) (member next cursors))
                  (funcall on-failure (agent-shell-codex-app-server--make-error
                                       (format "Invalid or repeated cursor from %s" method)) result))
                 (t (push next cursors) (page next))))))))
      (page nil))))

(defun agent-shell-codex-app-server--fetch-models (client on-success &optional on-failure)
  "Refresh model metadata for CLIENT, then call ON-SUCCESS.
Call ON-FAILURE if any page fails.  Publish only the latest complete list."
  (let ((request (list (map-elt client :model-provider))))
    (agent-shell-codex-app-server--set-state-value client :catalog-request request)
    (agent-shell-codex-app-server--set-state-value client :catalog-dirty nil)
    (cl-labels
        ((finish (callback)
           (when (eq request (map-elt client :catalog-request))
             (map-put! client :catalog-request nil))
           (funcall callback)
           (when (and (map-elt client :catalog-dirty)
                      (not (map-elt client :catalog-request)))
             (agent-shell-codex-app-server--catalog-changed client nil))))
      (condition-case err
          (agent-shell-codex-app-server--collect-pages
           :client client :method "model/list"
           :params (when (car request) (list (cons 'modelProvider (car request))))
           :on-success
           (lambda (models)
             (when (and (eq request (map-elt client :catalog-request))
                        (equal (car request) (map-elt client :model-provider)))
               (map-put! client :available-models models))
             (finish (or on-success #'ignore)))
           :on-failure
           (lambda (error raw)
             (finish (lambda ()
                       (if on-failure
                           (funcall on-failure error raw)
                         (agent-shell-codex-app-server--call-error-handlers
                          client (agent-shell-codex-app-server--error-message-text error) raw))))))
        ((error quit)
         (when (eq request (map-elt client :catalog-request))
           (map-put! client :catalog-request nil))
         (signal (car err) (cdr err)))))))

(defun agent-shell-codex-app-server--catalog-changed (client provider)
  "Refresh CLIENT after a catalog change for PROVIDER.
Coalesce changes during pagination into one subsequent refresh."
  (let ((thread (map-elt client :thread-id))
        (current (map-elt client :model-provider)))
    (when (and thread (or (not provider) (not current) (equal provider current))
               (agent-shell-codex-app-server--thread-current-p client thread)
               (not (agent-shell-codex-app-server--stopped-p client)))
      (if (map-elt client :catalog-request)
          (agent-shell-codex-app-server--set-state-value client :catalog-dirty t)
        (agent-shell-codex-app-server--fetch-models
         client (lambda ()
                  (when (agent-shell-codex-app-server--thread-current-p client thread)
                    (agent-shell-codex-app-server--refresh-settings client))))))))

(defun agent-shell-codex-app-server--open-saved-thread (client result on-success on-failure)
  "Finish opening CLIENT's saved thread from RESULT.
Resolve the saved effort against its provider's catalog before calling
ON-SUCCESS.  Report discovery errors through ON-FAILURE."
  (when on-success
    (let ((provider (or (map-elt result 'modelProvider)
                        (map-nested-elt result '(thread modelProvider))))
          (finish (lambda ()
                    (funcall on-success
                             (agent-shell-codex-app-server--session-response client result))
                    (agent-shell-codex-app-server--ensure-session-title-slot client)
                    (agent-shell-codex-app-server--restore-session-name client result)
                    (agent-shell-codex-app-server--announce-commands client))))
      ;; The preflight catalog belongs to the default or previous provider.
      (if (or (not provider) (equal provider (map-elt client :model-provider)))
          (funcall finish)
        (agent-shell-codex-app-server--set-state-value client :model-provider provider)
        (agent-shell-codex-app-server--fetch-models client finish on-failure)))))

(defun agent-shell-codex-app-server--session-models (models)
  "Translate app-server MODELS into Agent Shell session models."
  (mapcar (lambda (model)
            `((:model-id . ,(agent-shell-codex-app-server--model-id model))
              (:name . ,(or (map-elt model 'displayName)
                            (map-elt model 'model)
                            (map-elt model 'id)))
              (:description . ,(map-elt model 'description))))
          models))

(defun agent-shell-codex-app-server--session-modes (client)
  "Return CLIENT's reasoning modes in Agent Shell session form."
  (let ((modes (agent-shell-codex-app-server--translate-modes
                client
                (map-elt client :current-model-id)
                (map-elt client :reasoning-effort))))
    (cons (map-elt modes 'currentModeId)
          (mapcar (lambda (mode)
                    `((:id . ,(map-elt mode 'id))
                      (:name . ,(map-elt mode 'name))
                      (:description . ,(map-elt mode 'description))))
                  (map-elt modes 'availableModes)))))

(defun agent-shell-codex-app-server--synchronize-models (client)
  "Synchronize CLIENT's model metadata with its live Agent Shell session."
  (when-let* ((buffer (map-elt client :context-buffer))
              (_ (buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (and (boundp 'agent-shell--state)
                 (eq (map-elt agent-shell--state :client) client)
                 (map-elt agent-shell--state :session))
        (let* ((session (map-elt agent-shell--state :session))
               (modes (agent-shell-codex-app-server--session-modes client)))
          (agent-shell-codex-app-server--set-state-value session :model-id (map-elt client :current-model-id))
          (agent-shell-codex-app-server--set-state-value
           session :models (agent-shell-codex-app-server--session-models
                            (map-elt client :available-models)))
          (agent-shell-codex-app-server--set-state-value session :mode-id (car modes))
          (agent-shell-codex-app-server--set-state-value session :modes (cdr modes))
          (when (and (derived-mode-p 'agent-shell-mode)
                     (fboundp 'agent-shell--update-header-and-mode-line))
            (agent-shell--update-header-and-mode-line)))))))

(defun agent-shell-codex-app-server--running-client ()
  "Return the active Codex app-server client for the current shell."
  (let ((client (map-elt (bound-and-true-p agent-shell--state) :client)))
    (unless (and (agent-shell-codex-app-server-client-p client)
                 (agent-shell-codex-app-server--client-started-p client)
                 (map-elt client :thread-id))
      (user-error "Use this command in a running Codex app-server session"))
    (when (map-elt client :reconnecting)
      (user-error "Wait for the current reconnect to finish"))
    client))

;;; Thread goals

(defvar-local agent-shell-codex-app-server--goal-buffer nil
  "Goal view belonging to this shell, if open.")

(defvar-local agent-shell-codex-app-server--goal-client nil)
(defvar-local agent-shell-codex-app-server--goal-thread nil)
(defvar-local agent-shell-codex-app-server--goal-value nil)
(defvar-local agent-shell-codex-app-server--goal-pending nil)
(defvar-local agent-shell-codex-app-server--goal-error nil)

(defconst agent-shell-codex-app-server--goal-actions
  '(("s" edit "Save paused objective") ("b" budget "Token budget")
    ("r" start "Start or resume") ("p" pause "Pause")
    ("c" clear "Clear") ("g" refresh "Refresh")))

(defvar agent-shell-codex-app-server-goal-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (entry agent-shell-codex-app-server--goal-actions)
      (let ((action (cadr entry)))
        (define-key map (kbd (car entry))
                    (lambda () (interactive)
                      (agent-shell-codex-app-server--goal-action action)))))
    map))

(define-derived-mode agent-shell-codex-app-server-goal-mode special-mode "Codex Goal"
  "Manage the saved goal for a Codex thread.  Use g to refresh and q to quit."
  (buffer-disable-undo)
  (setq-local truncate-lines nil))

(defun agent-shell-codex-app-server--thread-current-p (client thread)
  "Return non-nil if CLIENT still owns THREAD in its original shell."
  (when-let* ((shell (map-elt client :context-buffer))
              ((buffer-live-p shell)))
    (with-current-buffer shell
      (and (eq client (map-elt (bound-and-true-p agent-shell--state) :client))
           (equal thread (map-elt client :thread-id))
           (equal thread (map-nested-elt agent-shell--state '(:session :id)))
           (not (map-elt client :reconnecting))
           (not (map-elt client :shutting-down))))))

(defun agent-shell-codex-app-server--goal-render ()
  "Render the last server-confirmed goal without selecting a window."
  (let* ((inhibit-read-only t)
         (pos (point))
         (goal agent-shell-codex-app-server--goal-value)
         (status (map-elt goal 'status))
         (shell (map-elt agent-shell-codex-app-server--goal-client :context-buffer)))
    (erase-buffer)
    (insert (propertize (agent-shell-ui--question-source shell "Codex") 'face 'bold) "\n\n")
    (cond
     (agent-shell-codex-app-server--goal-error
      (insert (propertize agent-shell-codex-app-server--goal-error 'face 'error) "\n\n"))
     (goal
      (insert (propertize (pcase status
                            ("usageLimited" "Usage limit reached")
                            ("budgetLimited" "Token budget reached")
                            (_ (capitalize (or status "unknown"))))
                          'face 'bold)
              (format "    %s / %s tokens    %ss elapsed\n\n"
                      (or (map-elt goal 'tokensUsed) 0)
                      (or (map-elt goal 'tokenBudget) "unlimited")
                      (or (map-elt goal 'timeUsedSeconds) 0))
              (map-elt goal 'objective) "\n\n"))
     ((not agent-shell-codex-app-server--goal-pending)
      (insert "No saved goal. New goals start paused.\n\n")))
    (if agent-shell-codex-app-server--goal-pending
        (insert "Waiting for Codex…")
      (dolist (entry agent-shell-codex-app-server--goal-actions)
        (let ((action (cadr entry)))
          (when (pcase action
                  ('refresh t)
                  (_ (and (not agent-shell-codex-app-server--goal-error)
                          (pcase action
                            ('edit t)
                            ('pause (equal status "active"))
                            ('start (and goal (not (equal status "active"))))
                            (_ goal)))))
            (insert-text-button
             (format "[%s] %s" (car entry) (nth 2 entry))
             'follow-link t 'action (lambda (_) (agent-shell-codex-app-server--goal-action action)))
            (insert "   ")))))
    (insert "\n\nStarting a goal can immediately run Codex. Pausing or clearing it does not cancel an ongoing turn.\n")
    (goto-char (min pos (point-max)))))

(defun agent-shell-codex-app-server--goal-notification (client params)
  "Apply a goal update or clear from CLIENT with PARAMS to its open view."
  (let ((thread (map-elt params 'threadId))
        (goal (map-elt params 'goal)))
    (when (and thread (or (null goal) (equal thread (map-elt goal 'threadId)))
               (agent-shell-codex-app-server--thread-current-p client thread))
      (when-let* ((view (buffer-local-value 'agent-shell-codex-app-server--goal-buffer
                                            (map-elt client :context-buffer)))
                  ((buffer-live-p view)))
        (with-current-buffer view
          (when (and (eq client agent-shell-codex-app-server--goal-client)
                     (equal thread agent-shell-codex-app-server--goal-thread))
            (setq agent-shell-codex-app-server--goal-value goal
                  agent-shell-codex-app-server--goal-error nil)
            ;; A queued snapshot response must not overwrite a newer notification.
            (when agent-shell-codex-app-server--goal-pending
              (setcdr agent-shell-codex-app-server--goal-pending t))
            (agent-shell-codex-app-server--goal-render)))))))

(defun agent-shell-codex-app-server--goal-request (method fields)
  "Send goal METHOD with FIELDS from the current goal view.
Only an explicit action in the view supplies user provenance."
  (let* ((view (current-buffer))
         (client agent-shell-codex-app-server--goal-client)
         (thread agent-shell-codex-app-server--goal-thread)
         (pending (cons method nil))
         (finish
          (lambda (goal error)
            (when (buffer-live-p view)
              (with-current-buffer view
                (when (eq pending agent-shell-codex-app-server--goal-pending)
                  (setq agent-shell-codex-app-server--goal-pending nil)
                  (cond
                   ((not (agent-shell-codex-app-server--thread-current-p client thread))
                    (setq agent-shell-codex-app-server--goal-error "Connection changed. Reopen the goal from its shell."))
                   (error (setq agent-shell-codex-app-server--goal-error error))
                   ((and goal (not (equal thread (map-elt goal 'threadId))))
                    (setq agent-shell-codex-app-server--goal-error "Goal belongs to another thread"))
                   ((not (and (equal method "thread/goal/get") (cdr pending)))
                    (setq agent-shell-codex-app-server--goal-value goal
                          agent-shell-codex-app-server--goal-error nil)))
                  (agent-shell-codex-app-server--goal-render)))))))
    (unless (and (agent-shell-codex-app-server--thread-current-p client thread)
                 (agent-shell-codex-app-server--client-started-p client))
      (user-error "Reopen the goal from the connected Codex shell"))
    (when agent-shell-codex-app-server--goal-pending
      (user-error "Wait for Codex to finish the goal request"))
    (setq agent-shell-codex-app-server--goal-pending pending)
    (agent-shell-codex-app-server--goal-render)
    (condition-case err
        (agent-shell-codex-app-server--send-rpc-request
         :client client :buffer view :method method
         :params `((threadId . ,thread)
                   ,@(unless (equal method "thread/goal/get") '((origin . "user")))
                   ,@fields)
         :on-success (lambda (result)
                       (funcall finish (map-elt result 'goal) nil))
         :on-failure (lambda (error _raw)
                       (funcall finish nil (or (map-elt error 'message) "Goal request failed"))))
      (quit (funcall finish nil "Request interrupted. Refresh to check the goal.")
            (signal (car err) (cdr err)))
      (error (funcall finish nil (error-message-string err))))))

(defun agent-shell-codex-app-server--goal-action (action)
  "Perform ACTION on the displayed Codex goal."
  (let* ((goal agent-shell-codex-app-server--goal-value)
         (client agent-shell-codex-app-server--goal-client)
         (thread agent-shell-codex-app-server--goal-thread)
         (prefix (agent-shell-ui--make-question-prefix (map-elt client :context-buffer) "Codex"))
         (method "thread/goal/set")
         fields)
    (when agent-shell-codex-app-server--goal-pending (user-error "Goal request pending"))
    (when (and agent-shell-codex-app-server--goal-error (not (eq action 'refresh)))
      (user-error "Refresh the goal first"))
    (unless (or goal (memq action '(edit refresh))) (user-error "Set an objective first"))
    (when (and (eq action 'start) (equal (map-elt goal 'status) "active"))
      (user-error "Goal already active"))
    (when (and (eq action 'pause) (not (equal (map-elt goal 'status) "active")))
      (user-error "Goal is not active"))
    (pcase action
      ('refresh (setq method "thread/goal/get"))
      ('clear
       (unless (yes-or-no-p (concat prefix "Clear the saved goal? ")) (user-error "Goal kept"))
       (setq method "thread/goal/clear"))
      ('edit
       (let ((text (string-trim (read-string (concat prefix "Objective: ") (map-elt goal 'objective)))))
         (unless (<= 1 (length text) 4000) (user-error "Enter 1 to 4000 characters"))
         ;; Codex defaults to active if a concurrent clear removed the goal.
         (setq fields `((objective . ,text) (status . "paused")))))
      ('budget
       (let ((text (string-trim
                    (read-string (concat prefix "Token budget (blank to remove): ")
                                 (when-let* ((budget (map-elt goal 'tokenBudget)))
                                   (number-to-string budget))))))
         (unless (or (string-empty-p text) (string-match-p "\\`[1-9][0-9]*\\'" text))
           (user-error "Enter a positive whole number or leave blank"))
         ;; Omission preserves the budget.  JSON null removes it.
         (setq fields `((tokenBudget . ,(unless (string-empty-p text) (string-to-number text)))))))
      ('start (setq fields '((status . "active"))))
      ('pause (setq fields '((status . "paused"))))
      (_ (user-error "Unknown goal action")))
    ;; Reading input can run filters, including a goal change or reconnect.
    (unless (and (eq client agent-shell-codex-app-server--goal-client)
                 (equal thread agent-shell-codex-app-server--goal-thread)
                 (equal (map-elt goal 'objective) (map-elt agent-shell-codex-app-server--goal-value 'objective))
                 (equal (map-elt goal 'status) (map-elt agent-shell-codex-app-server--goal-value 'status))
                 (equal (map-elt goal 'tokenBudget) (map-elt agent-shell-codex-app-server--goal-value 'tokenBudget)))
      (user-error "Goal changed while reading input.  Review it and try again"))
    (unless (eq action 'refresh)
      (with-current-buffer (map-elt client :context-buffer)
        (agent-shell-goal--stop-writing "you changed the goal")))
    (agent-shell-codex-app-server--goal-request method fields)))

(defun agent-shell-codex-app-server--change-goal (action &optional objective)
  "Perform ACTION on the current shell's goal without opening its view.
ACTION is \"set\", to start pursuing OBJECTIVE, or \"pause\", \"resume\" or
\"clear\".  Call this for an explicit user command only, since it
supplies user provenance."
  (let* ((client (agent-shell-codex-app-server--running-client))
         (thread (map-elt client :thread-id))
         (name (buffer-name)))
    (unless (agent-shell-codex-app-server--thread-current-p client thread)
      (user-error "Wait for Codex to connect"))
    (agent-shell-codex-app-server--send-rpc-request
     :client client :buffer (current-buffer)
     :method (if (equal action "clear") "thread/goal/clear" "thread/goal/set")
     :params `((threadId . ,thread) (origin . "user")
               ,@(pcase-exhaustive action
                   ("set" `((objective . ,objective) (status . "active")))
                   ("pause" '((status . "paused")))
                   ("resume" '((status . "active")))
                   ("clear" nil)))
     :on-success (lambda (_result)
                   (message "%s: goal %s" name
                            (pcase action
                              ("set" "set") ("pause" "paused")
                              ("resume" "resumed") (_ "cleared"))))
     :on-failure (lambda (error _raw)
                   (message "%s: Codex did not change the goal: %s" name
                            (or (map-elt error 'message) "unknown error"))))))

(defun agent-shell-codex-app-server--close-goal ()
  "Release the current shell's goal view when the shell exits."
  (when (buffer-live-p agent-shell-codex-app-server--goal-buffer)
    (kill-buffer agent-shell-codex-app-server--goal-buffer)))

;;;###autoload
(defun agent-shell-codex-app-server-goal ()
  "View and manage the current Codex thread's saved goal and token budget."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (thread (map-elt client :thread-id))
         (shell (current-buffer))
         (view (or (and (buffer-live-p agent-shell-codex-app-server--goal-buffer)
                        agent-shell-codex-app-server--goal-buffer)
                   (setq agent-shell-codex-app-server--goal-buffer
                         (generate-new-buffer (format "*Codex goal: %s*" (buffer-name shell)))))))
    (with-current-buffer view
      (unless (and (eq client agent-shell-codex-app-server--goal-client)
                   (equal thread agent-shell-codex-app-server--goal-thread))
        (agent-shell-codex-app-server-goal-mode)
        (setq agent-shell-codex-app-server--goal-client client
              agent-shell-codex-app-server--goal-thread thread))
      (unless agent-shell-codex-app-server--goal-pending
        (agent-shell-codex-app-server--goal-action 'refresh)))
    (add-hook 'kill-buffer-hook #'agent-shell-codex-app-server--close-goal nil t)
    (if (called-interactively-p 'interactive)
        (pop-to-buffer view)
      (display-buffer view))))


;;; Daybreak

(defun agent-shell-codex-app-server--daybreak-choice (thread)
  "Return the saved choice for THREAD, or nil on servers without the field.
Codex treats a missing preference on a supported thread as off."
  (when (assq 'daybreakEnabled thread)
    (if (eq t (map-elt thread 'daybreakEnabled)) 'on 'off)))

(defun agent-shell-codex-app-server--daybreak-options (client)
  "Return CLIENT's current model's advertised access programs."
  (map-elt (agent-shell-codex-app-server--find-model client) 'availableAccessPrograms))

(defun agent-shell-codex-app-server--daybreak-offer (options)
  "Select a Daybreak program from OPTIONS in Codex preference order."
  (unless (member (map-elt options 'daybreakAvailability)
                  '("enrollmentRequired" "unavailableForModel"))
    (seq-find (lambda (program) (seq-contains-p (map-elt options 'cyber) program #'equal))
              '("daybreakBlue" "daybreakRed"))))

(defun agent-shell-codex-app-server--daybreak-program (client choice)
  "Resolve CLIENT's CHOICE for the next turn against the current catalog.
An older server without metadata keeps automatic selection.  Never silently
downgrade an explicit request for Daybreak to Standard."
  (let* ((options (agent-shell-codex-app-server--daybreak-options client))
         (standard (seq-contains-p (map-elt options 'cyber) "standard" #'equal))
         (offer (agent-shell-codex-app-server--daybreak-offer options)))
    (cond
     ((null choice) nil)
     ((eq choice 'on)
      (or offer
          (user-error "Daybreak unavailable for %s.  Change models or use /daybreak off"
                      (map-elt client :current-model-id))))
     (standard "standard")
     (t offer))))

(defun agent-shell-codex-app-server--daybreak-status (client)
  "Describe CLIENT's current thread preference and available programs."
  (let* ((options (agent-shell-codex-app-server--daybreak-options client))
         (offer (agent-shell-codex-app-server--daybreak-offer options))
         (enabled (eq (map-elt client :daybreak) 'on)))
    (cond
     ((and offer (not (seq-contains-p (map-elt options 'cyber) "standard" #'equal))) "required by this model")
     ((and enabled offer) (if (equal offer "daybreakBlue") "on (Blue)" "on (Red)"))
     (enabled "on but unavailable for this model")
     (offer "off")
     ((equal (map-elt options 'daybreakAvailability) "enrollmentRequired") "off (enrollment required)")
     (t "off (unavailable for this model)"))))

(defun agent-shell-codex-app-server--daybreak (client action buffer success failure)
  "Apply ACTION to CLIENT's thread, calling SUCCESS or FAILURE in BUFFER.
Read only metadata, including for clients already live at package reload.
The saved preference and the turn's access program are separate settings."
  (let ((thread (map-elt client :thread-id))
        (model (map-elt client :current-model-id)))
    (unless (and thread (agent-shell-codex-app-server--thread-current-p client thread))
      (user-error "Use Daybreak in a connected Codex shell"))
    (when (map-elt client :daybreak-pending)
      (user-error "Wait for the previous Daybreak request"))
    (agent-shell-codex-app-server--set-state-value client :daybreak-pending t)
    (cl-labels
        ((fail (err raw)
           (when (map-elt client :daybreak-pending)
             (map-put! client :daybreak-pending nil)
             (funcall failure err raw)))
         (reject (reason)
           (fail (agent-shell-codex-app-server--make-error reason) nil))
         (current (data)
           (and (equal (map-elt data 'id) thread)
                (agent-shell-codex-app-server--thread-current-p client thread)))
         (finish (choice)
           (agent-shell-codex-app-server--set-state-value client :daybreak choice)
           (map-put! client :daybreak-pending nil)
           (message "%s - Daybreak %s (%s)"
                    (buffer-name (map-elt client :context-buffer))
                    (agent-shell-codex-app-server--daybreak-status client)
                    (map-elt client :current-model-id))
           (when success (funcall success '((stopReason . "end_turn")))))
         (save (choice)
           (agent-shell-codex-app-server--send-rpc-request
            :client client :buffer buffer :method "thread/metadata/update"
            :params `((threadId . ,thread)
                      (daybreakEnabled . ,(agent-shell-codex-app-server--json-bool (eq choice 'on))))
            :on-failure #'fail
            :on-success
            (lambda (result)
              (let ((data (map-elt result 'thread)))
                (if (and (current data)
                         (eq choice (agent-shell-codex-app-server--daybreak-choice data)))
                    (finish choice)
                  (reject "Codex did not confirm this thread's Daybreak setting"))))))
         (apply-choice (data)
           (unless (and (current data) (equal model (map-elt client :current-model-id)))
             (user-error "Codex thread or model changed.  Try /daybreak again"))
           (let* ((ephemeral (map-elt data 'ephemeral))
                  (previous (if ephemeral (or (map-elt client :daybreak) 'off)
                              (agent-shell-codex-app-server--daybreak-choice data)))
                  (options (agent-shell-codex-app-server--daybreak-options client))
                  (offer (agent-shell-codex-app-server--daybreak-offer options))
                  (choice (pcase action
                            ('daybreak-status previous)
                            ('daybreak-on 'on)
                            ('daybreak-off 'off)
                            ('daybreak (if (eq previous 'on) 'off 'on)))))
             (unless previous (user-error "This Codex app-server lacks Daybreak thread support"))
             (cond
              ((eq action 'daybreak-status) (finish previous))
              ((and offer (not (seq-contains-p (map-elt options 'cyber) "standard" #'equal)))
               (user-error "%s requires Daybreak.  Choose a model offering Standard access" model))
              ((and (eq choice 'on) (not offer))
               (user-error "Cannot enable Daybreak for %s (%s)"
                           model (or (map-elt options 'daybreakAvailability) "no advertised access")))
              ((or ephemeral (eq choice previous)) (finish choice))
              (t (save choice))))))
      (condition-case err
          (agent-shell-codex-app-server--send-rpc-request
           :client client :buffer buffer :method "thread/read"
           :params `((threadId . ,thread) (includeTurns . :json-false))
           :on-failure #'fail
           :on-success (lambda (result)
                         (condition-case err
                             (apply-choice (map-elt result 'thread))
                           ((error quit) (reject (error-message-string err))))))
        ((error quit) (reject (error-message-string err)))))))

;;;###autoload
(defun agent-shell-codex-app-server-toggle-daybreak ()
  "Toggle Daybreak for subsequent turns in the current Codex thread."
  (interactive)
  (agent-shell-codex-app-server--daybreak
   (agent-shell-codex-app-server--running-client) 'daybreak (current-buffer)
   nil #'agent-shell-codex-app-server--settings-failed))

;;; Reasoning effort

(defun agent-shell-codex-app-server--persistent-models (client)
  "Return the visible model IDs available for Persistent mode on CLIENT."
  (unless (equal (map-elt client :current-model-id) "gpt-reserve")
    (mapcar #'agent-shell-codex-app-server--model-id
            (seq-filter
             (lambda (model)
               (seq-some (lambda (option) (equal (map-elt option 'reasoningEffort) "persistent"))
                         (agent-shell-codex-app-server--efforts model)))
             (map-elt client :available-models)))))

(defun agent-shell-codex-app-server--effort-after-persistent (client)
  "Restore CLIENT's earlier effort when the current model still supports it."
  (let* ((model (agent-shell-codex-app-server--find-model client))
         (choices (mapcar (lambda (option) (map-elt option 'reasoningEffort))
                          (agent-shell-codex-app-server--efforts model))))
    (or (seq-find (lambda (value)
                    (and (not (equal value "persistent")) (member value choices)))
                  (append (list (map-elt client :effort-before-persistent)
                                (map-elt model 'defaultReasoningEffort))
                          choices))
        (user-error "No non-persistent effort available for this model"))))

(cl-defun agent-shell-codex-app-server--update-settings
    (&key client buffer thread model effort on-success on-failure)
  "Set EFFORT and optional MODEL for CLIENT's THREAD.
Run ON-SUCCESS or ON-FAILURE in BUFFER after the server replies."
  (agent-shell-codex-app-server--send-rpc-request
   :client client :buffer buffer :method "thread/settings/update"
   :params `((threadId . ,thread)
             ,@(when model (list (cons 'model model)))
             (effort . ,effort))
   :on-success (lambda (_result)
                 (agent-shell-codex-app-server--apply-settings
                  client (or model (map-elt client :current-model-id)) effort)
                 (when on-success (funcall on-success)))
   :on-failure on-failure))

(defun agent-shell-codex-app-server--persistent (client enable-only buffer success failure)
  "Toggle Persistent for CLIENT, or only enable it when ENABLE-ONLY.
Call SUCCESS or FAILURE in BUFFER.  Never send a prompt to change settings."
  (let ((active (equal (map-elt client :reasoning-effort) "persistent"))
        (current (map-elt client :current-model-id))
        (thread (map-elt client :thread-id)))
    (cond
     ((agent-shell-codex-app-server--find-pending-request client "thread/settings/update")
      (user-error "Wait for the previous Codex settings change"))
     ((and active enable-only) (funcall success))
     (t
      (let* ((models (unless active (agent-shell-codex-app-server--persistent-models client)))
             (model (unless (or active (member current models))
                      (unless models
                        (user-error "No available Codex model advertises Persistent mode"))
                      ;; A queued command can ask while another shell has focus.
                      (completing-read
                       (concat (agent-shell-ui--make-question-prefix
                                (map-elt client :context-buffer) "Codex")
                               "Switch to a Persistent model: ")
                       models nil t)))
             (effort (if active
                         (agent-shell-codex-app-server--effort-after-persistent client)
                       "persistent")))
        (when (or (and model (not (member model models)))
                  (not (equal current (map-elt client :current-model-id)))
                  (not (equal thread (map-elt client :thread-id)))
                  (map-elt client :reconnecting))
          (user-error "Codex selection changed or cancelled"))
        (agent-shell-codex-app-server--update-settings
         :client client :buffer buffer :thread thread :model model :effort effort
         :on-success success :on-failure failure))))))

(defun agent-shell-codex-app-server--settings-failed (error _raw)
  "Report a settings ERROR from Codex."
  (message "Codex settings failed: %s" (agent-shell-codex-app-server--error-message-text error)))

;;;###autoload
(defun agent-shell-codex-app-server-toggle-persistent ()
  "Toggle Persistent mode for subsequent turns of this Codex session.
Offer a model switch if necessary.  Turning off restores the previous
reasoning effort when supported, keeping the selected model."
  (interactive)
  (let ((client (agent-shell-codex-app-server--running-client)))
    (agent-shell-codex-app-server--persistent
     client nil (current-buffer)
     (lambda ()
       (message "Codex next turns: %s (%s)"
                (map-elt client :current-model-id) (map-elt client :reasoning-effort)))
     #'agent-shell-codex-app-server--settings-failed)))

;;;###autoload
(defun agent-shell-codex-app-server-set-turn-effort ()
  "Change reasoning effort for later steps of the running Codex turn only."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (turn (or (agent-shell-codex-app-server--current-turn-id client)
                   (user-error "No active Codex turn")))
         (model (agent-shell-codex-app-server--find-model
                 client (map-nested-elt client '(:pending-prompt :model))))
         (choices (mapcar (lambda (option) (map-elt option 'reasoningEffort))
                          (agent-shell-codex-app-server--efforts model))))
    (unless choices (user-error "No reasoning efforts advertised for this turn"))
    (let ((effort (completing-read
                   (concat (agent-shell-ui--make-question-prefix
                            (map-elt client :context-buffer) "Codex")
                           "Effort for this turn only: ")
                   choices nil t)))
      (unless (and (member effort choices)
                   (eq client (agent-shell-codex-app-server--running-client))
                   (equal turn (agent-shell-codex-app-server--current-turn-id client)))
        (user-error "Codex turn changed or selection cancelled"))
      (agent-shell-codex-app-server--send-rpc-request
       :client client :buffer (current-buffer) :method "turn/settings/update"
       :params `((threadId . ,(map-elt client :thread-id)) (turnId . ,turn) (effort . ,effort))
       :on-success (lambda (result)
                     (pcase (map-elt result 'status)
                       ("applied" (message "Codex effort for later steps this turn: %s" effort))
                       ("targetUnavailable" (message "Codex turn no longer available"))
                       (_ (message "Codex did not confirm the effort change"))))
       :on-failure #'agent-shell-codex-app-server--settings-failed))))

(defun agent-shell-codex-app-server-local-command (client text)
  "Return the local operation for CLIENT's bare command TEXT.
Only a single command is local.  Additional text is ordinary model input."
  (when (and (stringp text) (string-prefix-p "/" text)
             (consp client) (agent-shell-codex-app-server-client-p client))
    (pcase (downcase (string-trim-right text))
      ("/daybreak" 'daybreak)
      ("/daybreak on" 'daybreak-on)
      ("/daybreak off" 'daybreak-off)
      ("/daybreak status" 'daybreak-status)
      ("/review" 'review)
      ("/compact" 'compact)
      ("/thread-goal" 'manage)
      ("/persistent" 'toggle)
      ("/goal" 'enable))))

(defun agent-shell-codex-app-server--announce-commands (client)
  "Advertise local Codex commands to CLIENT's shell."
  (let ((commands
         (append
          (when (or (agent-shell-codex-app-server--persistent-models client)
                    (equal (map-elt client :reasoning-effort) "persistent"))
            '(((name . "persistent") (description . "Toggle Persistent mode"))
              ((name . "goal") (description . "Enable Persistent mode"))))
          (when (or (eq (map-elt client :daybreak) 'on)
                    (agent-shell-codex-app-server--daybreak-options client))
            '(((name . "daybreak") (description . "Toggle Daybreak for this Codex thread"))))
          '(((name . "review") (description . "Review staged, unstaged and untracked changes"))
            ((name . "compact") (description . "Compact the current Codex thread"))
            ((name . "thread-goal") (description . "Manage the saved goal and token budget")))))
        ;; Settings notifications arrive in whichever buffer is current.
        (state (when-let* ((shell (map-elt client :context-buffer))
                           ((buffer-live-p shell))
                           ((local-variable-p 'agent-shell--state shell)))
                 (buffer-local-value 'agent-shell--state shell))))
    (unless (equal commands (map-elt state :available-commands))
      (agent-shell-codex-app-server--dispatch-notification
       client
       `((method . "session/update")
         (params . ((update . ((sessionUpdate . "available_commands_update")
                               (availableCommands . ,commands))))))))))

(defun agent-shell-codex-app-server--refresh-settings (client)
  "Reconcile CLIENT's effort and shell with a newly fetched catalog."
  (map-put! client :reasoning-effort
            (agent-shell-codex-app-server--resolve-reasoning-effort client))
  (agent-shell-codex-app-server--synchronize-models client)
  (agent-shell-codex-app-server--announce-commands client))

;;;###autoload
(defun agent-shell-codex-app-server-refresh-models ()
  "Refresh model choices from the running Codex app-server."
  (interactive)
  (let* ((state (and (boundp 'agent-shell--state) agent-shell--state))
         (client (map-elt state :client)))
    (unless (and (agent-shell-codex-app-server-client-p client)
                 (agent-shell-codex-app-server--client-started-p client))
      (user-error "Use this command in a running Codex app-server shell"))
    (when (map-elt client :reconnecting)
      (user-error "Wait for the current reconnect to finish"))
    (let ((old-model-ids
           (mapcar #'agent-shell-codex-app-server--model-id
                   (map-elt client :available-models))))
      (message "Refreshing Codex models...")
      (agent-shell-codex-app-server--fetch-models
       client
       (lambda ()
         (agent-shell-codex-app-server--refresh-settings client)
         (let* ((model-ids
                 (mapcar #'agent-shell-codex-app-server--model-id
                         (map-elt client :available-models)))
                (added (seq-remove (lambda (model-id)
                                     (member model-id old-model-ids))
                                   model-ids)))
           (message "Codex models refreshed: %d available%s"
                    (length model-ids)
                    (if added
                        (format "; added %s" (string-join added ", "))
                      "; no new models"))))
       (lambda (error _raw)
         (message "Could not refresh Codex models: %s"
                  (or (agent-shell-codex-app-server--error-message-text error)
                      "Unexpected app-server error")))))))

(defun agent-shell-codex-app-server--thread-params (client cwd)
  "Return common thread parameters for CLIENT using CWD."
  `((cwd . ,cwd)
    (approvalPolicy . ,(map-elt client :approval-policy))
    (sandbox . ,(map-elt client :sandbox-mode))
    ,@(when-let* ((model-id (map-elt client :current-model-id)))
        (list (cons 'model model-id)))))

;;;###autoload
(cl-defun agent-shell-codex-app-server-send-request (&key client
                                                          request
                                                          buffer
                                                          on-success
                                                          on-failure
                                                          sync)
  "Send translated ACP REQUEST through app-server CLIENT."
  (when sync
    (error "Synchronous requests are not supported by codex app-server transport"))
  (let* ((method (map-elt request :method))
         (params (or (map-elt request :params) '()))
         (command (when-let* (((equal method "session/prompt"))
                              (blocks (map-elt params 'prompt))
                              ((= (length blocks) 1))
                              (block (seq-first blocks))
                              ((equal (map-elt block 'type) "text")))
                    (agent-shell-codex-app-server-local-command client (map-elt block 'text)))))
    (pcase method
      ((and _ (guard (map-elt client :reconnecting)))
       (when on-failure
         (funcall on-failure
                  (agent-shell-codex-app-server--make-error
                   "Codex is reconnecting; wait before sending another request")
                  nil)))
      ((and (guard (not (equal method "initialize")))
            (guard (agent-shell-codex-app-server--stopped-p client)))
       (funcall (or on-failure #'agent-shell-codex-app-server--settings-failed)
                (agent-shell-codex-app-server--make-error
                 agent-shell-codex-app-server--stopped-message)
                nil))
      ("initialize"
       (agent-shell-codex-app-server--send-rpc-request
        :client client
        :method "initialize"
        :buffer buffer
        :params `((clientInfo . ((name . ,agent-shell-codex-app-server--client-name)
                                 (title . "Emacs Agent Shell")
                                 (version . ,(or (bound-and-true-p agent-shell--version)
                                                 "unknown"))))
                  (capabilities . ((experimentalApi . t))))
        :on-success (lambda (_result)
                      (agent-shell-codex-app-server--send-rpc-notification
                       :client client
                       :method "initialized"
                       :params nil)
                      (when on-success
                        (funcall on-success
                                 '((protocolVersion . 1)
                                   (agentCapabilities
                                    (sessionCapabilities (list) (resume) (fork))
                                    (promptCapabilities (image . t) (audio . t)))))))
        :on-failure on-failure))
      ("authenticate"
       (when on-success
         (funcall on-success '())))
      ("session/new"
       (agent-shell-codex-app-server--fetch-models
        client
        (lambda ()
          (agent-shell-codex-app-server--send-rpc-request
           :client client
           :method "thread/start"
           :buffer buffer
           :params (agent-shell-codex-app-server--thread-params
                    client
                    (map-elt params 'cwd))
           :on-success (lambda (result)
                         (when on-success
                           (funcall on-success
                                    (agent-shell-codex-app-server--session-response
                                     client result))
                           (agent-shell-codex-app-server--ensure-session-title-slot
                            client)
                           (agent-shell-codex-app-server--restore-session-name client result)
                           (agent-shell-codex-app-server--announce-commands client)))
           :on-failure on-failure))
        on-failure))
      ("session/list"
       (agent-shell-codex-app-server--collect-pages
        :client client :method "thread/list" :buffer buffer
        :params `((cwd . ,(map-elt params 'cwd))
                  (archived . ,(agent-shell-codex-app-server--json-bool nil))
                  (sortKey . "updated_at") (limit . 25))
        :on-success (lambda (threads)
                      (when on-success
                        (funcall on-success
                                 (agent-shell-codex-app-server--session-list-response
                                  (list (cons 'data threads))))))
        :on-failure (or on-failure #'agent-shell-codex-app-server--settings-failed)))
      ((or "session/resume" "session/load" "session/fork")
       (unless (equal method "session/fork")
         (agent-shell-codex-app-server--prepare-resume-buffer client))
       (agent-shell-codex-app-server--fetch-models
        client
        (lambda ()
          (agent-shell-codex-app-server--send-rpc-request
           :client client
           :method (if (equal method "session/fork") "thread/fork" "thread/resume")
           :buffer buffer
           ;; Codex restores model history independently of response turns.
           :params (append (list (cons 'threadId (map-elt params 'sessionId))
                                 (cons 'excludeTurns t))
                           (agent-shell-codex-app-server--thread-params
                            client (map-elt params 'cwd)))
           :on-success (lambda (result)
                         (agent-shell-codex-app-server--open-saved-thread
                          client result on-success on-failure))
           :on-failure on-failure))
        on-failure))
      ("session/set_model"
       (let* ((model-id (map-elt params 'modelId))
              (resolved-effort
               (agent-shell-codex-app-server--resolve-reasoning-effort
                client model-id (map-elt client :reasoning-effort))))
         (agent-shell-codex-app-server--update-settings
          :client client :buffer buffer
          :thread (or (map-elt client :thread-id) (map-elt params 'sessionId))
          :model model-id :effort resolved-effort
          :on-success (lambda ()
                        (when on-success (funcall on-success `((modelId . ,model-id)))))
          :on-failure on-failure)))
      ("session/set_mode"
       (let* ((mode-id (map-elt params 'modeId))
              (effort (agent-shell-codex-app-server--mode-id-to-reasoning-effort
                       mode-id))
              (model-id (map-elt client :current-model-id)))
         (cond
          ((not effort)
           (let ((message
                  (format "Unsupported Codex app-server session mode: %s"
                          mode-id)))
             (if on-failure
                 (funcall on-failure
                          (agent-shell-codex-app-server--make-error message)
                          nil)
               (agent-shell-codex-app-server--call-error-handlers
                client
                message))))
          ((not (agent-shell-codex-app-server--reasoning-effort-supported-p
                 client effort model-id))
           (let ((message
                  (format "Reasoning effort %s is not supported by %s"
                          effort
                          (or (map-elt (agent-shell-codex-app-server--find-model
                                        client model-id)
                                       'displayName)
                              model-id
                              "the current model"))))
             (if on-failure
                 (funcall on-failure
                          (agent-shell-codex-app-server--make-error message)
                          nil)
               (agent-shell-codex-app-server--call-error-handlers
                client
                message))))
          (t
           (agent-shell-codex-app-server--update-settings
            :client client :buffer buffer
            :thread (or (map-elt client :thread-id) (map-elt params 'sessionId))
            :effort effort
            :on-success (lambda ()
                          (when on-success (funcall on-success `((modeId . ,mode-id)))))
            :on-failure on-failure)))))
      ((and "session/prompt" (guard (map-elt client :thread-ended)))
       (funcall (or on-failure #'agent-shell-codex-app-server--settings-failed)
                (agent-shell-codex-app-server--make-error (map-elt client :thread-ended)) nil))
      ((and "session/prompt" (guard (not (map-elt client :pending-prompt)))
            (guard (and command (not (eq command 'review)))))
       (let ((failure (or on-failure #'agent-shell-codex-app-server--settings-failed)))
         (condition-case err
             (pcase command
               ((or 'daybreak 'daybreak-on 'daybreak-off 'daybreak-status)
                (agent-shell-codex-app-server--daybreak client command buffer on-success failure))
               ('compact
                (agent-shell-codex-app-server--compact client buffer on-success failure))
               ('manage
                (unless (agent-shell-codex-app-server--thread-current-p client (map-elt client :thread-id))
                  (user-error "Codex session changed"))
                (with-current-buffer (map-elt client :context-buffer)
                  (agent-shell-codex-app-server-goal))
                (when on-success (funcall on-success '((stopReason . "end_turn")))))
               (_
                (agent-shell-codex-app-server--persistent
                 client (eq command 'enable)
                 buffer
                 (lambda ()
                   (message "Codex: %s (%s)" (map-elt client :current-model-id)
                            (map-elt client :reasoning-effort))
                   (when on-success (funcall on-success '((stopReason . "end_turn")))))
                 failure)))
           (quit (when on-success (funcall on-success '((stopReason . "cancelled")))))
           (error
            (funcall failure (agent-shell-codex-app-server--make-error
                              (error-message-string err)) nil)))))
      ("session/prompt"
       (if (map-elt client :pending-prompt)
           (if on-failure
               (funcall on-failure
                        (agent-shell-codex-app-server--make-error
                         "A prompt is already in progress")
                        nil)
             (agent-shell-codex-app-server--call-error-handlers
              client
              "A prompt is already in progress"))
         (let ((model (map-elt client :current-model-id))
               (thread (or (map-elt client :thread-id) (map-elt params 'sessionId)))
               (review (eq command 'review))
               program input input-error)
           (condition-case err
               (progn
                 (when (map-elt client :daybreak-pending)
                   (user-error "Wait for the Daybreak request to finish"))
                 (when (and review
                            (or (agent-shell-codex-app-server--current-turn-id client)
                                (agent-shell-codex-app-server--find-pending-request client "turn/start")
                                (map-elt client :interrupt-next-turn)))
                   (user-error "Wait for the previous Codex request to finish"))
                 (unless review
                   (setq program (agent-shell-codex-app-server--daybreak-program client (map-elt client :daybreak))
                         input (agent-shell-codex-app-server--translate-prompt-blocks
                                (map-elt params 'prompt)))))
             (error (setq input-error (error-message-string err))))
           (if input-error
               (if on-failure
                   (funcall on-failure (agent-shell-codex-app-server--make-error input-error) nil)
                 (agent-shell-codex-app-server--call-error-handlers client input-error))
             (agent-shell-codex-app-server--set-state-value client :early-completion nil)
             ;; A late report about the previous turn must not stop this one.
             (agent-shell-codex-app-server--set-state-value client :last-ended-turn nil)
             (agent-shell-codex-app-server--send-rpc-request
              :client client
              :method (if review "review/start" "turn/start")
              :pending-method "turn/start"
              :buffer buffer
              :params (if review
                          `((threadId . ,thread) (delivery . "inline")
                            (target . ((type . "uncommittedChanges"))))
                        `((threadId . ,thread)
                          (input . ,input)
                          ,@(when program (list (cons 'cyberAccessProgram program)))
                          ,@(when model (list (cons 'model model)))
                          ,@(when-let* ((effort (map-elt client :reasoning-effort)))
                              (list (cons 'effort effort)))))
              :on-success (lambda (result)
                            (let ((turn-id (map-nested-elt result '(turn id))))
                              (cond
                               ((or (not turn-id)
                                    (and review (not (equal thread (map-elt result 'reviewThreadId)))))
                                (funcall (or on-failure #'agent-shell-codex-app-server--settings-failed)
                                         (agent-shell-codex-app-server--make-error
                                          (if turn-id "Codex returned a different review thread"
                                            "Codex omitted the turn ID")) result))
                               ((equal turn-id (car (map-elt client :early-completion)))
                                (when on-success
                                  (funcall on-success (cdr (map-elt client :early-completion)))))
                               ((agent-shell-codex-app-server--dismissed-turn-id-p client turn-id)
                                (when on-success
                                  (funcall on-success
                                           (agent-shell-codex-app-server--prompt-response
                                            client (agent-shell-codex-app-server--cancelled-turn turn-id)))))
                               ((member (map-nested-elt result '(turn status)) '("completed" "failed" "interrupted"))
                                (agent-shell-codex-app-server--dismiss-turn client turn-id)
                                (when on-success
                                  (funcall on-success
                                           (agent-shell-codex-app-server--prompt-response client (map-elt result 'turn)))))
                               (t
                                (map-put! client :active-turn-id turn-id)
                                (map-put! client :pending-prompt
                                          `((:turn-id . ,turn-id)
                                            (:model . ,model)
                                            (:buffer . ,buffer)
                                            (:on-success . ,on-success)
                                            (:on-failure . ,on-failure)))))))
              :on-failure on-failure)))))
      (_
       (if on-failure
           (funcall on-failure
                    (agent-shell-codex-app-server--make-error
                     (format "Unsupported ACP method for Codex app-server: %s" method))
                    nil)
         (agent-shell-codex-app-server--call-error-handlers
          client
          (format "Unsupported ACP method for Codex app-server: %s" method)))))))

(defun agent-shell-codex-app-server--grant-permissions (permissions)
  "Convert requested PERMISSIONS to a granted permission payload."
  (delq nil
        (list (when-let* ((network (map-elt permissions 'network)))
                (cons 'network network))
              (when-let* ((file-system (map-elt permissions 'fileSystem)))
                (cons 'fileSystem file-system))
              (when-let* ((macos (map-elt permissions 'macos)))
                (cons 'macos macos)))))

(defun agent-shell-codex-app-server--default-permission-response (method
                                                                  params
                                                                  option-id
                                                                  cancelled)
  "Build a fallback response payload for METHOD, PARAMS, OPTION-ID, and CANCELLED."
  (let ((decision
         (cond
          (cancelled "cancel")
          ((equal option-id "cancel") "cancel")
          ((equal option-id "decline") "decline")
          ((equal option-id "grant") "grant")
          ((equal option-id "grantForSession") "acceptForSession")
          ((equal option-id "acceptForSession") "acceptForSession")
          (t "accept"))))
    (pcase method
      ((or "item/commandExecution/requestApproval"
           "item/fileChange/requestApproval")
       `((decision . ,decision)))
      ("item/permissions/requestApproval"
       `((permissions . ,(if (member decision '("accept" "grant" "acceptForSession"))
                             (or (agent-shell-codex-app-server--grant-permissions
                                  (map-elt params 'permissions))
                                 (agent-shell-codex-app-server--empty-granted-permissions))
                           (agent-shell-codex-app-server--empty-granted-permissions)))
         (scope . ,(if (equal decision "acceptForSession")
                       "session"
                     "turn"))))
      ("mcpServer/elicitation/request"
       `((action . ,(pcase decision
                      ("decline" "decline")
                      ("cancel" "cancel")
                      (_ "accept")))
         (content . nil)
         (_meta . nil)))
      ("execCommandApproval"
       `((decision . ,(pcase decision
                        ("accept" "approved")
                        ("acceptForSession" "approved_for_session")
                        ("decline" '((denied . ((rejection . "Denied by user")))))
                        (_ "abort")))))
      ("applyPatchApproval"
       `((decision . ,(pcase decision
                        ("accept" "approved")
                        ("acceptForSession" "approved_for_session")
                        ("decline" '((denied . ((rejection . "Denied by user")))))
                        (_ "abort")))))
      (_
       `((decision . ,decision))))))

;;;###autoload
(cl-defun agent-shell-codex-app-server-send-permission-response (&key client
                                                                      request-id
                                                                      option-id
                                                                      cancelled)
  "Respond to a pending app-server permission request for CLIENT.

Use REQUEST-ID with OPTION-ID or CANCELLED to pick the response."
  (let ((request (gethash request-id (map-elt client :pending-permissions))))
    (when request
      ;; The caller is already resolving this row in the UI.
      (remhash request-id (map-elt client :pending-permissions))
      (let* ((original-request (or (map-elt request :request) request))
             (payloads (map-elt request :payloads))
             (method (map-elt original-request 'method))
             (params (or (map-elt original-request 'params) '()))
             (result (or (and option-id
                              (cdr (assoc option-id payloads)))
                         (agent-shell-codex-app-server--default-permission-response
                          method params option-id cancelled))))
        (agent-shell-codex-app-server--send-rpc-response
         :client client
         :request-id request-id
         :result result)))))

(cl-defun agent-shell-codex-app-server-send-response (&key client response)
  "Translate ACP RESPONSE for CLIENT into an app-server response."
  (unless response
    (error ":response is required"))
  (when-let* ((result (map-elt response :result))
              (outcome-info (map-elt result 'outcome))
              (request-id (map-elt response :request-id)))
    (agent-shell-codex-app-server-send-permission-response
     :client client
     :request-id request-id
     :option-id (map-elt outcome-info 'optionId)
     :cancelled (equal (map-elt outcome-info 'outcome) "cancelled"))))

(cl-defun agent-shell-codex-app-server-send-notification (&key client notification sync)
  "Translate ACP NOTIFICATION for CLIENT into an app-server notification."
  (when sync
    (error "Synchronous notifications are not supported by codex app-server transport"))
  (pcase (map-elt notification :method)
    ("session/cancel"
     (agent-shell-codex-app-server-interrupt client))
    (_
     (error "Unsupported ACP notification for Codex app-server: %s"
            (map-elt notification :method)))))

;;;###autoload
(defun agent-shell-codex-app-server-interrupt (client)
  "Interrupt the current turn for CLIENT."
  (let* ((pending (map-elt client :pending-prompt))
         (turn-id (agent-shell-codex-app-server--current-turn-id client))
         (starting (agent-shell-codex-app-server--cancel-pending-turn-start client)))
    (map-put! client :pending-agent-message nil)
    (map-put! client :pending-prompt nil)
    (map-put! client :active-turn-id nil)
    (agent-shell-codex-app-server--clear-agent-waits client)
    (agent-shell-codex-app-server--clear-tool-state client t)
    (agent-shell-codex-app-server--clear-thread-permissions client)
    (agent-shell-codex-app-server--record-status client nil)
    (when (and (map-elt pending :compaction) (not turn-id))
      (map-put! pending :cancelled-before-start t)
      (map-put! client :interrupt-next-turn 'compaction))
    ;; A callback can synchronously submit the next prompt. Interrupt the
    ;; captured turn first and never clear the new prompt's state afterward.
    (unwind-protect
        (agent-shell-codex-app-server--interrupt-turn client turn-id)
      (when-let* ((failure (map-elt starting :on-failure)))
        (agent-shell-codex-app-server--call-with-buffer
         client (map-elt starting :buffer) failure
         (agent-shell-codex-app-server--make-error "Task cancelled") nil))
      (when-let* ((success (map-elt pending :on-success)))
        (agent-shell-codex-app-server--call-with-buffer
         client (map-elt pending :buffer) success
         (agent-shell-codex-app-server--prompt-response
          client (agent-shell-codex-app-server--cancelled-turn turn-id)))))))

;;; Native thread controls

(defun agent-shell-codex-app-server--compact (client buffer success failure)
  "Start manual compaction on CLIENT and finish its prompt in BUFFER.
The RPC acknowledges submission only.  Wait for the standalone turn to
complete before calling SUCCESS, or call FAILURE on a rejected request."
  (when (or (agent-shell-codex-app-server--current-turn-id client)
            (agent-shell-codex-app-server--find-pending-request client "turn/start")
            (agent-shell-codex-app-server--find-pending-request client "thread/compact/start")
            (map-elt client :interrupt-next-turn))
    (user-error "Wait until Codex is idle before compacting"))
  (let ((pending (list (cons :compaction t) (cons :cancelled-before-start nil) (cons :buffer buffer)
                       (cons :on-success success) (cons :on-failure failure))))
    (map-put! client :pending-prompt pending)
    (condition-case err
        (agent-shell-codex-app-server--send-rpc-request
         :client client :buffer buffer :method "thread/compact/start"
         :params `((threadId . ,(map-elt client :thread-id)))
         :on-failure (lambda (err raw)
                       (cond
                        ((eq pending (map-elt client :pending-prompt))
                         (map-put! client :pending-prompt nil)
                         (funcall failure err raw))
                        ((and (map-elt pending :cancelled-before-start)
                              (eq (map-elt client :interrupt-next-turn) 'compaction))
                         (map-put! client :interrupt-next-turn nil)))))
      ((error quit)
       (when (eq pending (map-elt client :pending-prompt))
         (map-put! client :pending-prompt nil)
         (signal (car err) (cdr err)))))))

(defun agent-shell-codex-app-server--reject-compaction (client message params)
  "Fail CLIENT's unstarted compaction with MESSAGE from error PARAMS.
Codex can refuse compaction after acknowledging it.  It then reports only an
error, with no turn to complete.  Return non-nil if a prompt was failed."
  (let ((pending (map-elt client :pending-prompt)))
    (unless (or (map-elt params 'willRetry)
                (agent-shell-codex-app-server--current-turn-id client)
                (agent-shell-codex-app-server--dismissed-turn-id-p client (map-elt params 'turnId)))
      ;; A cancelled compaction has no turn left to interrupt either.
      (when (eq (map-elt client :interrupt-next-turn) 'compaction)
        (map-put! client :interrupt-next-turn nil))
      (when (map-elt pending :compaction)
        (map-put! client :pending-prompt nil)
        (agent-shell-codex-app-server--call-with-buffer
         client (map-elt pending :buffer) (map-elt pending :on-failure)
         (agent-shell-codex-app-server--make-error message) params)
        t))))

(defun agent-shell-codex-app-server--display-report (client title text &optional diff)
  "Display TEXT under TITLE for CLIENT, optionally in DIFF mode."
  (let* ((shell (map-elt client :context-buffer))
         (buffer (get-buffer-create (format "*Codex %s: %s*" title (buffer-name shell)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (buffer-disable-undo)
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        (if diff (diff-mode) (special-mode))
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)))
    (display-buffer buffer)))

;;;###autoload
(defun agent-shell-codex-app-server-show-proposed-plan ()
  "Show a snapshot of the latest proposed plan, including interrupted drafts."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (plan (map-elt client :proposed-plan)))
    (unless plan (user-error "No plan reported for this turn"))
    (agent-shell-codex-app-server--display-report
     client "proposed plan"
     (if (eq (cadr plan) 'complete)
         (caddr plan)
       (concat "Incomplete draft\n\n" (apply #'concat (reverse (cddr plan))))))))

;;;###autoload
(defun agent-shell-codex-app-server-show-turn-diff ()
  "View Codex's latest aggregate diff for this thread's current or last turn."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (diff (map-elt client :turn-diff)))
    (unless (and (stringp diff) (not (string-empty-p diff)))
      (user-error "No diff reported for this turn"))
    (agent-shell-codex-app-server--display-report client "turn diff" diff t)))

(defun agent-shell-codex-app-server--format-limit (snapshot)
  "Format an account rate limit SNAPSHOT without inferring eligibility."
  (let ((name (or (map-elt snapshot 'limitName) (map-elt snapshot 'limitId) "Codex")))
    (concat
     name
     (when (eq t (map-elt snapshot 'spendControlReached)) " (spending limit reached)")
     (mapconcat
      (lambda (key)
        (when-let* ((window (map-elt snapshot key))
                    (used (map-elt window 'usedPercent)))
          (format "\n  %s  %s%% used%s"
                  (if-let* ((minutes (map-elt window 'windowDurationMins)))
                      (format "%s min" minutes) (symbol-name key))
                  used
                  (if-let* ((reset (map-elt window 'resetsAt)))
                      (format ", resets %s" (agent-shell-codex-app-server--format-timestamp reset))
                    ""))))
      '(primary secondary) ""))))

;;;###autoload
(defun agent-shell-codex-app-server-show-rate-limits ()
  "Read and display the account limits for the current Codex thread."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (thread (map-elt client :thread-id)))
    (agent-shell-codex-app-server--send-rpc-request
     :client client :buffer (current-buffer) :method "account/rateLimits/read"
     :params `((threadId . ,thread))
     :on-success
     (lambda (result)
       (when (agent-shell-codex-app-server--thread-current-p client thread)
         (let ((limits (or (map-values (map-elt result 'rateLimitsByLimitId))
                           (when-let* ((single (map-elt result 'rateLimits))) (list single)))))
           (agent-shell-codex-app-server--display-report
            client "rate limits"
            (if limits (mapconcat #'agent-shell-codex-app-server--format-limit limits "\n\n")
              "Codex returned no rate limits.")))))
     :on-failure #'agent-shell-codex-app-server--settings-failed)))

;;;###autoload
(defun agent-shell-codex-app-server-show-background-terminals ()
  "List background terminals for the current Codex thread without stopping them."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (thread (map-elt client :thread-id)))
    (agent-shell-codex-app-server--collect-pages
     :client client :buffer (current-buffer) :method "thread/backgroundTerminals/list"
     :params `((threadId . ,thread))
     :on-failure #'agent-shell-codex-app-server--settings-failed
     :on-success
     (lambda (terminals)
       (when (agent-shell-codex-app-server--thread-current-p client thread)
         (agent-shell-codex-app-server--display-report
          client "background terminals"
          (if terminals
              (mapconcat (lambda (terminal)
                           (format "%s  %s\n  %s" (map-elt terminal 'processId)
                                   (or (map-elt terminal 'cwd) "")
                                   (or (map-elt terminal 'command) "")))
                         terminals "\n\n")
            "No background terminals.")))))))

;;;###autoload
(defun agent-shell-codex-app-server-show-mcp-servers ()
  "Show the current Codex thread's MCP servers, authentication and tools."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (thread (map-elt client :thread-id)))
    (agent-shell-codex-app-server--collect-pages
     :client client :buffer (current-buffer) :method "mcpServerStatus/list"
     :params `((threadId . ,thread) (detail . "toolsAndAuthOnly"))
     :on-failure #'agent-shell-codex-app-server--settings-failed
     :on-success
     (lambda (servers)
       (when (agent-shell-codex-app-server--thread-current-p client thread)
         (agent-shell-codex-app-server--display-report
          client "MCP servers"
          (if servers
              (mapconcat
               (lambda (server)
                 (let ((names (mapcar (lambda (key) (format "%s" key))
                                      (map-keys (map-elt server 'tools)))))
                   (format "%s  (%s)\n  %s"
                           (map-elt server 'name) (or (map-elt server 'authStatus) "unknown")
                           (cond ((map-elt server 'toolsError) "Tool discovery failed")
                                 (names (string-join (sort names #'string<) ", "))
                                 (t "No tools")))))
               servers "\n\n")
            "No MCP servers.")))))))

;;;###autoload
(defun agent-shell-codex-app-server-show-skills ()
  "Reload and show skills and their source paths for this Codex workspace."
  (interactive)
  (let* ((client (agent-shell-codex-app-server--running-client))
         (thread (map-elt client :thread-id))
         (cwd (agent-shell--resolve-path (agent-shell-cwd))))
    (agent-shell-codex-app-server--send-rpc-request
     :client client :buffer (current-buffer) :method "skills/list"
     :params `((cwds . [,cwd]) (forceReload . t))
     :on-failure #'agent-shell-codex-app-server--settings-failed
     :on-success
     (lambda (response)
       (when (agent-shell-codex-app-server--thread-current-p client thread)
         (let (rows)
           (seq-doseq (entry (map-elt response 'data))
             (seq-doseq (skill (map-elt entry 'skills))
               (push (format "%s%s  %s\n  %s"
                             (map-elt skill 'name) (if (map-elt skill 'enabled) "" " (disabled)")
                             (map-elt skill 'path) (or (map-elt skill 'description) "")) rows))
             (seq-doseq (problem (map-elt entry 'errors))
               (push (format "Could not load %s: %s" (map-elt problem 'path)
                             (map-elt problem 'message)) rows)))
           (agent-shell-codex-app-server--display-report
            client "skills" (if rows (string-join (nreverse rows) "\n\n") "No skills."))))))))

;;;###autoload
(defun agent-shell-codex-app-server-show-account ()
  "Show the running Codex shell's account without refreshing credentials.
For example, display the account email and plan reported by app-server,
not the account selected on disk by an external account switcher."
  (interactive)
  (let ((client (and (boundp 'agent-shell--state)
                     (map-elt agent-shell--state :client)))
        (name (buffer-name)))
    (unless (and (agent-shell-codex-app-server-client-p client)
                 (agent-shell-codex-app-server--client-started-p client))
      (user-error "Use this command in a running Codex app-server shell"))
    (agent-shell-codex-app-server--send-rpc-request
     :client client
     :buffer (current-buffer)
     :method "account/read"
     :params `((refreshToken . ,(agent-shell-codex-app-server--json-bool nil)))
     :on-success
     (lambda (result)
       (let ((account (map-elt result 'account)))
         (message "%s: Codex account: %s%s"
                  name
                  (or (map-elt account 'email)
                      (map-elt account 'type)
                      "Not signed in")
                  (if-let* ((plan (map-elt account 'planType)))
                      (format " (%s)" plan)
                    ""))))
     :on-failure
     (lambda (&rest _error)
       (message "%s: Could not read the running Codex account" name)))))

(defun agent-shell-codex-app-server--recovery-idle-p (state client)
  "Return non-nil when STATE and CLIENT have no tracked work to recover."
  (and (not (map-elt client :active-turn-id))
       (not (map-elt client :pending-prompt))
       (not (map-elt client :reconnecting))
       (not (map-elt state :active-requests))
       (= (hash-table-count (map-elt client :pending-requests)) 0)))

;;;###autoload
(defun agent-shell-codex-app-server-recover ()
  "Repair an idle Codex shell's busy flag or missing input prompt.
For example, use this when Codex has stopped but the shell still looks busy
or its last output is read-only with no prompt below it.  Verify runtime
status with `thread/read' before repairing the shell.  Preserve drafts,
queued prompts, questions, and the running process; never submit queued
input automatically.  Refuse active work: use `agent-shell-interrupt' to
cancel a tracked turn first.  A failed or timed-out check changes nothing."
  (interactive)
  (let* ((shell (current-buffer))
         (state (and (boundp 'agent-shell--state) agent-shell--state))
         (client (map-elt state :client))
         (thread (map-elt client :thread-id))
         request-count finished timer success failure)
    (unless (and (derived-mode-p 'agent-shell-mode)
                 (agent-shell-codex-app-server-client-p client)
                 thread (agent-shell-codex-app-server--client-started-p client))
      (user-error "Use this command in a running Codex app-server shell"))
    (unless (agent-shell-codex-app-server--recovery-idle-p state client)
      (user-error "Codex has tracked work; interrupt the turn or wait for requests to finish first"))
    (setq request-count (shell-maker--current-request-id))
    (setq failure
          (lambda (error &rest _raw)
            (unless finished
              (setq finished t)
              (when timer (cancel-timer timer))
              ;; Only remove this probe, never a later request or turn.
              (let (ids)
                (maphash (lambda (id pending)
                           (when (eq (map-elt pending :on-success) success) (push id ids)))
                         (map-elt client :pending-requests))
                (dolist (id ids) (remhash id (map-elt client :pending-requests))))
              (message "Codex recovery stopped: %s"
                       (or (agent-shell-codex-app-server--error-message-text error)
                           "Could not verify runtime status")))))
    (setq success
          (lambda (result)
            (unless finished
              (setq finished t)
              (when timer (cancel-timer timer))
              (if (not (and (buffer-live-p shell)
                            (eq (buffer-local-value 'agent-shell--state shell) state)
                            (eq (map-elt state :client) client)
                            (equal (map-elt client :thread-id) thread)
                            (equal (map-nested-elt result '(thread id)) thread)
                            (equal (map-nested-elt result '(thread status type)) "idle")
                            (agent-shell-codex-app-server--client-started-p client)
                            (agent-shell-codex-app-server--recovery-idle-p state client)
                            (with-current-buffer shell
                              (= request-count (shell-maker--current-request-id)))))
                  (message "Codex recovery stopped: thread is not idle or the shell changed")
                (with-current-buffer shell
                  (agent-shell-heartbeat-stop :heartbeat (map-elt state :heartbeat))
                  (agent-shell--finish-output :config shell-maker--config :success nil)
                  ;; No event follows recovery, so release sleep inhibition here.
                  (agent-shell--sync-system-sleep state)
                  (agent-shell--update-header-and-mode-line)
                  (message "Codex shell recovered; draft and queued prompts retained"))))))
    (condition-case err
        (progn
          (agent-shell-codex-app-server--send-rpc-request
           :client client :buffer shell :method "thread/read"
           :params `((threadId . ,thread)) :on-success success :on-failure failure)
          (unless finished
            (setq timer (run-at-time 10 nil failure "Runtime status check timed out"))
            (message "Checking Codex runtime status...")))
      (error (funcall failure (error-message-string err))))))

(cl-defun agent-shell-codex-app-server-reconnect (&key no-confirm on-success on-failure)
  "Reconnect an idle Codex shell using the credentials currently on disk.
Run `codex-auth switch' first, then invoke this command in the shell.
Preserve the buffer and resume its thread without replaying history.
Keep asynchronous questions answerable on the resumed connection.
Allow up to five minutes for initialization, model refresh, and thread resume.
Background terminals and browser connections may not survive reconnecting.

From Lisp, non-nil NO-CONFIRM reconnects without asking.  Once done, call
ON-SUCCESS with no arguments or ON-FAILURE with the reason, a string, in
the shell buffer.  A shell that cannot reconnect now signals a
`user-error' instead.  Never sends a prompt, so a turn cut off by an exit
stays unfinished.

For example:

  (agent-shell-codex-app-server-reconnect
   :no-confirm t
   :on-failure (lambda (reason) (message \"Still offline: %s\" reason)))"
  (interactive)
  (let* ((shell (current-buffer))
         (state (and (boundp 'agent-shell--state) agent-shell--state))
         (old (map-elt state :client))
         (thread (map-elt old :thread-id)))
    (unless (and (agent-shell-codex-app-server-client-p old) thread)
      (user-error "Use this command in an initialized Codex app-server shell"))
    (when (or (map-elt old :active-turn-id)
              (map-elt old :pending-prompt)
              (map-elt state :active-requests)
              (> (hash-table-count (map-elt old :pending-requests)) 0)
              (map-elt old :reconnecting))
      (user-error "Wait for the current requests or reconnect to finish"))
    (unless (or no-confirm
                (yes-or-no-p "Background terminals and browser connections may be lost.  Reconnect Codex? "))
      (user-error "Reconnect cancelled"))
    (let ((replacement
           (agent-shell-codex-app-server-make-client
            :command (map-elt old :command)
            :command-params (map-elt old :command-params)
            :environment-variables (map-elt old :environment-variables)
            :context-buffer shell
            :approval-policy (map-elt old :approval-policy)
            :sandbox-mode (map-elt old :sandbox-mode)
            :connection-type (map-elt old :connection-type)))
          (cwd default-directory)
          finished timer failure retired resume-with-replacement)
      (unless (assq :reconnecting old)
        (nconc old (list (cons :reconnecting nil))))
      (map-put! old :reconnecting t)
      (setq failure
            (lambda (&optional reason &rest _error)
              (unless finished
                (setq finished t)
                (when timer (cancel-timer timer))
                (map-put! old :reconnecting nil)
                (map-put! replacement :reconnecting nil)
                (agent-shell-codex-app-server-shutdown :client replacement)
                (let ((reason (or (and (stringp reason) reason)
                                  (and (listp reason) (map-elt reason 'message))
                                  "Unexpected reconnect error")))
                  (message "Codex reconnect failed: %s. %s" reason
                           (if retired
                               "Buffer retained; run reconnect again to retry"
                             "Original connection and buffer retained"))
                  (when (and on-failure (buffer-live-p shell))
                    (with-current-buffer shell
                      (funcall on-failure reason)))))))
      (setq timer
            (run-at-time
             agent-shell-codex-app-server--reconnect-timeout nil
             (lambda ()
               (funcall failure
                        (format "Timed out after %d seconds%s"
                                agent-shell-codex-app-server--reconnect-timeout
                                (if-let* ((pending (hash-table-values
                                                   (map-elt replacement :pending-requests))))
                                    (format " waiting for %s"
                                            (string-join (mapcar (lambda (request)
                                                                  (map-elt request :method))
                                                                pending)
                                                         ", "))
                                  ""))))))
      (map-put! replacement :current-model-id (map-elt old :current-model-id))
      (map-put! replacement :model-provider (map-elt old :model-provider))
      (map-put! replacement :reasoning-effort (map-elt old :reasoning-effort))
      (map-put! replacement :effort-before-persistent (map-elt old :effort-before-persistent))
      (setq resume-with-replacement
            (lambda ()
              (unless finished
                (if (not (and (buffer-live-p shell)
                              (eq (buffer-local-value 'agent-shell--state shell) state)
                              (eq (map-elt state :client) old)
                              (not (map-elt old :active-turn-id))
                              (not (map-elt old :pending-prompt))
                              (not (map-elt state :active-requests))
                              (= (hash-table-count (map-elt old :pending-requests)) 0)))
                    (funcall failure "Session became busy or changed")
                  (setq retired t)
                  (agent-shell-codex-app-server-shutdown :client old)
                  (map-put! replacement :thread-id thread)
                  (map-put! replacement :reconnecting t)
                  (dolist (key '(:notification-handlers :request-handlers :error-handlers))
                    (map-put! replacement key (map-elt old key)))
                  ;; Keep any question the replacement saw, so replays stay deduplicated.
                  (maphash (lambda (id context)
                             (unless (gethash id (map-elt old :async-questions))
                               (puthash id context (map-elt old :async-questions))))
                           (map-elt replacement :async-questions))
                  (map-put! replacement :async-questions (map-elt old :async-questions))
                  (map-put! old :async-questions (make-hash-table :test #'equal))
                  (maphash (lambda (_id context)
                             (setf (map-elt context :client) replacement))
                           (map-elt replacement :async-questions))
                  (map-put! state :client replacement)
                  (agent-shell-codex-app-server--refresh-settings replacement)
                  (agent-shell-codex-app-server--send-rpc-request
                   :client replacement :buffer shell :method "thread/resume"
                   :params (append `((threadId . ,thread) (excludeTurns . t))
                                   (agent-shell-codex-app-server--thread-params replacement cwd))
                   :on-failure failure
                   :on-success
                   (lambda (result)
                     (unless finished
                       (if (not (and (buffer-live-p shell)
                                     (eq (buffer-local-value 'agent-shell--state shell) state)
                                     (eq (map-elt state :client) replacement)
                                     (not (map-elt replacement :active-turn-id))
                                     (not (map-elt replacement :pending-prompt))
                                     (not (map-elt state :active-requests))
                                     (= (hash-table-count (map-elt old :pending-requests)) 0)
                                     (equal (map-nested-elt result '(thread id)) thread)))
                           (funcall failure "Session changed while resuming")
                         (setq finished t)
                         (cancel-timer timer)
                         (map-put! replacement :reconnecting nil)
                         (map-put! old :reconnecting nil)
                         (agent-shell-codex-app-server--set-state-value
                          replacement :daybreak
                          (or (agent-shell-codex-app-server--daybreak-choice (map-elt result 'thread))
                              (map-elt old :daybreak)))
                         (when-let* ((provider (or (map-elt result 'modelProvider)
                                                   (map-nested-elt result '(thread modelProvider))))
                                     ((not (equal provider (map-elt replacement :model-provider)))))
                           (map-put! replacement :model-provider provider)
                           (agent-shell-codex-app-server--catalog-changed replacement provider))
                         (agent-shell-codex-app-server--announce-commands replacement)
                         (agent-shell-codex-app-server--restore-session-name replacement result)
                         (message "Codex reconnected using current credentials; conversation preserved")
                         (when on-success
                           (with-current-buffer shell
                             (funcall on-success)))))))))))
      (condition-case err
          (agent-shell-codex-app-server-send-request
           :client replacement :buffer shell
           :request '((:method . "initialize"))
           :on-failure failure
           :on-success
           (lambda (_result)
             (unless finished
               (agent-shell-codex-app-server--fetch-models
                replacement
                (lambda ()
                  ;; Metadata can be readable before the thread has a
                  ;; resumable history.  Check for storage without loading
                  ;; item content or releasing the original writer lock.
                  (unless finished
                    (if (not (agent-shell-codex-app-server--client-started-p old))
                        (funcall resume-with-replacement)
                      (agent-shell-codex-app-server--send-rpc-request
                       :client replacement :buffer shell :method "thread/turns/list"
                       :params `((threadId . ,thread) (limit . 1) (itemsView . "notLoaded"))
                       :on-failure
                       (lambda (err &rest _)
                         (funcall failure
                                  (format "Cannot read saved history.  A new thread needs a first message (%s)"
                                          (agent-shell-codex-app-server--error-message-text err))))
                       :on-success (lambda (_reply) (funcall resume-with-replacement))))))
                failure))))
        (error (funcall failure (error-message-string err)))))))

(cl-defun agent-shell-codex-app-server-shutdown (&key client)
  "Shut down CLIENT."
  (when client
    (map-put! client :shutting-down t)
    (agent-shell-codex-app-server--withdraw-reading client)
    (map-put! client :pending-agent-message nil)
    (map-put! client :pending-prompt nil)
    (map-put! client :active-turn-id nil)
    (agent-shell-codex-app-server--clear-tool-state client)
    (agent-shell-codex-app-server--clear-agent-waits client t)
    (agent-shell-codex-app-server--reject-pending-requests
     client
     "Codex app-server shut down")
    (when-let* ((process (map-elt client :process)))
      (when (process-live-p process)
        (delete-process process))
      (map-put! client :process nil))))

(defun agent-shell-codex-app-server--acp-dispatch (original-fn custom-fn args)
  "Call CUSTOM-FN with ARGS when client uses the app-server backend.
Otherwise call ORIGINAL-FN with ARGS."
  (if (agent-shell-codex-app-server-client-p (plist-get args :client))
      (apply custom-fn args)
    (apply original-fn args)))

(defun agent-shell-codex-app-server--around-acp-send-request (original-fn &rest args)
  "Route `acp-send-request' ARGS for app-server clients.

Call ORIGINAL-FN when the client uses another backend."
  (agent-shell-codex-app-server--acp-dispatch
   original-fn #'agent-shell-codex-app-server-send-request args))

(defun agent-shell-codex-app-server--around-acp-send-notification (original-fn &rest args)
  "Route `acp-send-notification' ARGS for app-server clients.

Call ORIGINAL-FN when the client uses another backend."
  (agent-shell-codex-app-server--acp-dispatch
   original-fn #'agent-shell-codex-app-server-send-notification args))

(defun agent-shell-codex-app-server--around-acp-send-response (original-fn &rest args)
  "Route `acp-send-response' ARGS for app-server clients.

Call ORIGINAL-FN when the client uses another backend."
  (agent-shell-codex-app-server--acp-dispatch
   original-fn #'agent-shell-codex-app-server-send-response args))

(defun agent-shell-codex-app-server--around-acp-subscribe-to-errors (original-fn &rest args)
  "Route `acp-subscribe-to-errors' ARGS for app-server clients.

Call ORIGINAL-FN when the client uses another backend."
  (agent-shell-codex-app-server--acp-dispatch
   original-fn #'agent-shell-codex-app-server-subscribe-to-errors args))

(defun agent-shell-codex-app-server--around-acp-subscribe-to-notifications (original-fn &rest args)
  "Route `acp-subscribe-to-notifications' for app-server clients.

Pass ARGS through ORIGINAL-FN when the client is not app-server-backed."
  (agent-shell-codex-app-server--acp-dispatch
   original-fn #'agent-shell-codex-app-server-subscribe-to-notifications args))

(defun agent-shell-codex-app-server--around-acp-subscribe-to-requests (original-fn &rest args)
  "Route `acp-subscribe-to-requests' for app-server clients.

Pass ARGS through ORIGINAL-FN when the client is not app-server-backed."
  (agent-shell-codex-app-server--acp-dispatch
   original-fn #'agent-shell-codex-app-server-subscribe-to-requests args))

(defun agent-shell-codex-app-server--around-acp-shutdown (original-fn &rest args)
  "Route `acp-shutdown' ARGS for app-server clients.

Call ORIGINAL-FN when the client uses another backend."
  (agent-shell-codex-app-server--acp-dispatch
   original-fn #'agent-shell-codex-app-server-shutdown args))

(dolist (entry '((acp-send-request . agent-shell-codex-app-server--around-acp-send-request)
                 (acp-send-notification . agent-shell-codex-app-server--around-acp-send-notification)
                 (acp-send-response . agent-shell-codex-app-server--around-acp-send-response)
                 (acp-subscribe-to-errors . agent-shell-codex-app-server--around-acp-subscribe-to-errors)
                 (acp-subscribe-to-notifications . agent-shell-codex-app-server--around-acp-subscribe-to-notifications)
                 (acp-subscribe-to-requests . agent-shell-codex-app-server--around-acp-subscribe-to-requests)
                 (acp-shutdown . agent-shell-codex-app-server--around-acp-shutdown)))
  (unless (advice-member-p (cdr entry) (car entry))
    (advice-add (car entry) :around (cdr entry))))

(provide 'agent-shell-codex-app-server)

;;; agent-shell-codex-app-server.el ends here
