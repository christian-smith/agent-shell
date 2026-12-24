;;; agent-shell-opencode.el --- OpenCode agent configurations -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Alvaro Ramirez

;; Author: Alvaro Ramirez https://xenodium.com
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
;; This file includes OpenCode-specific configurations.
;;

;;; Code:

(require 'cl-lib)
(require 'agent-shell-ui)
(require 'shell-maker)
(require 'acp)
(require 'button)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function agent-shell--indent-string "agent-shell")
(declare-function agent-shell-welcome-message "agent-shell")
(declare-function agent-shell-make-agent-config "agent-shell")
(autoload 'agent-shell-make-agent-config "agent-shell")
(declare-function agent-shell--make-acp-client "agent-shell")
(declare-function agent-shell--dwim "agent-shell")
(declare-function agent-shell-shell-buffer "agent-shell")
(declare-function agent-shell-initialized-p "agent-shell")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell--prompt-input "agent-shell")
(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell--save-tool-call "agent-shell")
(declare-function agent-shell-status-display--set-goal "agent-shell-status-display")

(defvar agent-shell-outgoing-request-decorator-functions)

(defconst agent-shell-opencode--child-limit 32
  "Maximum number of recently observed children retained per shell.")

(defconst agent-shell-opencode--history-limit 32768
  "Maximum number of recent history characters retained per child.")

(defvar-local agent-shell-opencode--view-state nil
  "Shell state displayed by an OpenCode child view.")

(defvar-local agent-shell-opencode--view-child-id nil
  "Child displayed by this view, or nil for the overview.")

(cl-defun agent-shell-opencode-make-authentication (&key api-key none)
  "Create OpenCode authentication configuration.

API-KEY is the OpenCode API key string or function that returns it.
NONE when non-nil disables API key authentication.

Only one of API-KEY or NONE should be provided, never both."
  (when (and api-key none)
    (error "Cannot specify both :api-key and :none - choose one"))
  (unless (or api-key none)
    (error "Must specify either :api-key or :none"))
  (cond
   (api-key `((:api-key . ,api-key)))
   (none `((:none . t)))))

(defcustom agent-shell-opencode-authentication
  (agent-shell-opencode-make-authentication :none t)
  "Configuration for OpenCode authentication.
For API key (string):

  (setq agent-shell-opencode-authentication
        (agent-shell-opencode-make-authentication :api-key \"your-key\"))

For API key (function):

  (setq agent-shell-opencode-authentication
        (agent-shell-opencode-make-authentication :api-key (lambda () ...)))

For no authentication (when using `opencode auth login`):

  (setq agent-shell-opencode-authentication
        (agent-shell-opencode-make-authentication :none t))"
  :type 'alist
  :group 'agent-shell)

(defcustom agent-shell-opencode-default-model-id
  nil
  "Default OpenCode model ID.

Must be one of the model ID's displayed under \"Available models\"
when starting a new shell."
  :type '(choice (const nil) string)
  :group 'agent-shell)

(defcustom agent-shell-opencode-default-config-options
  nil
  "Default OpenCode config options, applied at session start.

An alist of (OPTION . VALUE).  Both are the ids listed under
\"Available config options\" when starting a new shell, so whatever
OpenCode advertises can be set here without further `agent-shell'
changes.  OPTION also accepts the ACP category names (\"model\",
\"mode\", \"thought_level\") for options carrying one.

OpenCode exposes model variants (provider-specific reasoning effort)
as its \"effort\" option:

  (setq agent-shell-opencode-default-config-options
        \\='((\"model\" . \"anthropic/claude-opus-4-5\")
          (\"effort\" . \"high\")
          (\"mode\" . \"plan\")))

Options are applied in the order listed.  Order matters: OpenCode
scopes the available efforts to the active model, so \"effort\" belongs
after \"model\".  An option or value OpenCode does not offer is
reported and skipped."
  :type '(alist :key-type string :value-type string)
  :group 'agent-shell)

(defcustom agent-shell-opencode-default-session-mode-id
  nil
  "Default OpenCode session mode ID.

Must be one of the mode ID's displayed under \"Available modes\"
when starting a new shell."
  :type '(choice (const nil) string)
  :group 'agent-shell)

(defcustom agent-shell-opencode-acp-command
  '("opencode" "acp")
  "Command and parameters for the OpenCode client.

The first element is the command name, and the rest are command parameters."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-opencode-environment
  nil
  "Environment variables for the OpenCode client.

This should be a list of environment variables to be used when
starting the OpenCode client process.

A value given as a function is resolved each time the agent starts,
rather than when this variable is set.  See
`agent-shell-make-environment-variables'.

Example usage to set custom environment variables:

  (setq agent-shell-opencode-environment
        (`agent-shell-make-environment-variables'
         \"MY_VAR\" \"some-value\"
         \"MY_OTHER_VAR\" \"another-value\"))"
  :type '(repeat (choice (string :tag "NAME=VALUE")
                         (cons :tag "Resolved at agent start"
                               (string :tag "Name")
                               (function :tag "Value function"))))
  :group 'agent-shell)

(defun agent-shell-opencode--api-command (command)
  "Return the API command for an OpenCode ACP COMMAND, or nil.
For example, `opencode-private acp' becomes `opencode-private api'.
DeepSeek Harness also accepts an acp profile but has a different CLI."
  ;; Keep any launch prefix and global flags used by the running client.
  (when-let* ((program (cl-position-if
                        (lambda (arg)
                          (and (stringp arg)
                               (member (file-name-base arg) '("opencode" "opencode-private"))))
                        command))
              (index (cl-position "acp" command :start (1+ program) :test #'equal)))
    (append (seq-take command index) '("api") (nthcdr (1+ index) command))))

(defun agent-shell-opencode--set-session-name (request)
  "Save the title in REQUEST through the active OpenCode profile.
Prefer ACP when advertised.  Otherwise run the CLI's session.update
operation asynchronously, without sending a prompt to the model."
  (let* ((state (map-elt request :state))
         (client (map-elt state :client))
         (id (map-elt request :session-id))
         (title (map-elt request :name))
         (success (map-elt request :on-success))
         (failure (map-elt request :on-failure)))
    (if (map-elt state :supports-session-set-title)
        (acp-send-request
         :client client :buffer (map-elt state :buffer)
         :request (acp-make-session-set-title-request :session-id id :title title)
         :on-success (lambda (_response) (funcall success))
         :on-failure (lambda (err &rest _)
                       (funcall failure (or (map-elt err 'message) "OpenCode rejected the title"))))
      (let* ((command (agent-shell-opencode--api-command
                       (cons (map-elt client :command) (map-elt client :command-params))))
             (process-environment (append (map-elt client :environment-variables) process-environment))
             (default-directory (buffer-local-value 'default-directory (map-elt state :buffer)))
             process timer finished)
        (unless command
          (user-error "This client does not use the OpenCode CLI"))
        (setq process
              (make-process
               :name "agent-shell-opencode-rename"
               :command (append command
                                (list "session.update" "--param" (concat "sessionID=" id)
                                      "--data" (json-serialize `((title . ,title)))))
               :noquery t :connection-type 'pipe :file-handler (file-remote-p default-directory)
               :filter #'ignore
               :sentinel
               (lambda (proc _event)
                 (when (and (not finished) (memq (process-status proc) '(exit signal failed)))
                   (setq finished t)
                   (when timer (cancel-timer timer))
                   (if (and (eq (process-status proc) 'exit) (zerop (process-exit-status proc)))
                       (funcall success)
                     (funcall failure "OpenCode session.update failed. Check the session and CLI version"))))))
        (unless finished
          (setq timer (run-at-time
                       30 nil
                       (lambda ()
                         (unless finished
                           (setq finished t)
                           (unwind-protect
                               (when (process-live-p process) (delete-process process))
                             (funcall failure "OpenCode did not confirm the title within 30 seconds")))))))))))

(defun agent-shell-opencode-make-agent-config ()
  "Create an OpenCode agent configuration.

Returns an agent configuration alist using `agent-shell-make-agent-config'."
  (agent-shell-make-agent-config
   :identifier 'opencode
   :session-name-handler (when (agent-shell-opencode--api-command agent-shell-opencode-acp-command)
                           #'agent-shell-opencode--set-session-name)
   :notification-handler #'agent-shell-opencode--observe-notification
   :mode-line-name "OpenCode"
   :buffer-name "OpenCode"
   :shell-prompt "OpenCode> "
   :shell-prompt-regexp "OpenCode> "
   :welcome-function #'agent-shell-opencode--welcome-message
   :icon-name "opencode.png"
   :client-maker (lambda (buffer)
                   (agent-shell-opencode-make-client :buffer buffer))
   :default-model-id (lambda () agent-shell-opencode-default-model-id)
   :default-session-mode-id (lambda () agent-shell-opencode-default-session-mode-id)
   :default-config-options (lambda () agent-shell-opencode-default-config-options)
   :install-instructions "See https://opencode.ai/docs for installation."))

(defun agent-shell-opencode--decorate-request (event)
  "Negotiate isolated child notifications in an initialize request EVENT.
OpenCode's dedicated child stream includes text and lifecycle updates.
Keep compaction markers until the shell supports ACP's preview updates."
  (let ((request (map-elt event :acp-request)))
    (when (and (equal (map-elt request :method) "initialize")
               (memq (map-nested-elt event '(:state :agent-config :identifier)) '(opencode deepseek)))
      (setq request (copy-tree request))
      (let* ((params (map-elt request :params))
             (capabilities (map-elt params 'clientCapabilities))
             (meta (map-elt capabilities '_meta)))
        (setf (map-elt meta 'opencode/child-session-updates) t)
        (setf (map-elt capabilities '_meta) meta)
        (setf (map-elt params 'clientCapabilities) capabilities)
        (setf (map-elt request :params) params)))
    request))

(add-hook 'agent-shell-outgoing-request-decorator-functions #'agent-shell-opencode--decorate-request)

(defun agent-shell-opencode--observe-notification (event)
  "Observe OpenCode retry, compaction and child session EVENT.
Consume dedicated child notifications so they cannot change the parent
conversation.  Leave ordinary session updates to the shell."
  (if (equal (map-nested-elt event '(:acp-notification method))
             "opencode/session/child_update")
      (progn
        (agent-shell-opencode--observe-child event)
        t)
    (agent-shell-opencode--observe-goal event)
    (agent-shell-opencode--observe-status event)
    nil))

(defun agent-shell-opencode--make-goal (goal)
  "Convert OpenCode's GOAL object to the shell's goal alist, or nil."
  (when (consp goal)
    (list (cons :status (map-elt goal 'status))
          (cons :objective (map-elt goal 'objective))
          (cons :reason (map-elt goal 'reason)))))

(defun agent-shell-opencode--observe-goal (event)
  "Record the goal carried by a session information update in EVENT.
OpenCode sends it whenever the goal changes, including each round it
starts by itself: status \"active\" while it keeps working, then
\"paused\" or \"complete\", or null once cleared.

It is not sent when a session is loaded.  Do not read it through
`opencode api' instead: that reaches another server than the one
`opencode acp' runs, and a server pauses goals started by others."
  (let ((params (map-nested-elt event '(:acp-notification params)))
        (buffer (map-nested-elt event '(:state :buffer))))
    (when-let* (((equal (map-nested-elt params '(update sessionUpdate)) "session_info_update"))
                (goal (assq 'opencode/goal (map-nested-elt params '(update _meta))))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (agent-shell-status-display--set-goal
         (map-elt params 'sessionId)
         (agent-shell-opencode--make-goal (cdr goal)))))))

(defun agent-shell-opencode--observe-status (event)
  "Report retry and compaction markers in EVENT without provider errors."
  (let* ((notification (map-elt event :acp-notification))
         (update (map-nested-elt notification '(params update)))
         (meta (map-elt update '_meta)))
    (when (and (equal (map-elt notification 'method) "session/update")
               (equal (map-elt update 'sessionUpdate) "session_info_update")
               (not (map-nested-elt event '(:state :pending-restore))))
      (let ((source (concat (agent-shell-ui--question-source
                             (map-nested-elt event '(:state :buffer))
                             (or (map-nested-elt event '(:state :agent-config :mode-line-name)) "OpenCode"))
                            (when-let* ((title (map-nested-elt meta '(opencode/child-session title))))
                              (format " (%s)" title))
                            ":")))
        ;; Don't echo provider error bodies or trigger another retry.
        (when-let* ((retry (map-elt meta 'opencode/retry)))
          (message "%s scheduled retry %s at %s" source
                   (map-elt retry 'attempt) (map-elt retry 'nextRetryAt)))
        (when-let* ((status (map-nested-elt meta '(opencode/compaction status))))
          (message "%s context compaction %s" source status))))))

(defun agent-shell-opencode--children (state)
  "Return STATE's bounded child cache for its current session."
  (unless (assq :opencode-children state)
    (nconc state (list (cons :opencode-children nil))))
  (let ((cache (map-elt state :opencode-children))
        (session-id (map-nested-elt state '(:session :id))))
    (unless (and cache (equal (map-elt cache :session-id) session-id))
      (setq cache (list (cons :session-id session-id)
                        (cons :children nil)
                        (cons :overview (map-elt cache :overview))
                        (cons :detail (map-elt cache :detail))))
      (map-put! state :opencode-children cache))
    cache))

(defun agent-shell-opencode--child-status (value)
  "Convert the external lifecycle VALUE into an internal status symbol."
  (pcase value
    ("created" 'created)
    ("running" 'running)
    ("completed" 'completed)
    ("failed" 'failed)
    ("interrupted" 'interrupted)))

(defun agent-shell-opencode--history-append (child text)
  "Append TEXT to CHILD's bounded recent history."
  (when (and (stringp text) (not (string-empty-p text)))
    (let* ((old (map-elt child :history))
           (room (- agent-shell-opencode--history-limit (length text))))
      (when (< room (length old))
        (map-put! child :truncated t))
      (map-put! child :history
                (if (<= room 0)
                    (substring-no-properties text (- room))
                  (concat (if (> (length old) room) (substring old (- room)) old)
                          (substring-no-properties text)))))))

(defun agent-shell-opencode--record-child-update (child update)
  "Record a safe display subset of UPDATE in CHILD.
Tool input, output, attachments and provider error objects are not retained."
  (let ((kind (map-elt update 'sessionUpdate)))
    (pcase kind
      ((or "agent_message_chunk" "agent_thought_chunk" "user_message_chunk")
       (when (equal (map-nested-elt update '(content type)) "text")
         (let ((message-key (cons kind (map-elt update 'messageId))))
           (unless (equal message-key (map-elt child :message-key))
             (agent-shell-opencode--history-append
              child (format "\n\n%s:\n" (pcase kind
                                           ("agent_message_chunk" "Assistant")
                                           ("agent_thought_chunk" "Thought")
                                           (_ "User"))))
             (map-put! child :message-key message-key))
           (agent-shell-opencode--history-append child (map-nested-elt update '(content text))))))
      ((or "tool_call" "tool_call_update")
       (map-put! child :message-key nil)
       (agent-shell-opencode--history-append
        child (format "\nTool %s: %s [%s]\n"
                      (or (map-elt update 'toolCallId) "")
                      (or (map-elt update 'title) "update")
                      (or (map-elt update 'status) "pending"))))
      ("session_info_update"
       (when-let* ((status (map-nested-elt update '(_meta opencode/compaction status))))
         (agent-shell-opencode--history-append child (format "\nContext compaction: %s\n" status)))
       (when-let* ((retry (map-nested-elt update '(_meta opencode/retry))))
         (agent-shell-opencode--history-append
          child (format "\nRetry %s scheduled at %s\n"
                        (map-elt retry 'attempt) (map-elt retry 'nextRetryAt))))))))

(defun agent-shell-opencode--observe-child (event)
  "Record a dedicated child EVENT belonging to the shell's active session."
  (let* ((state (map-elt event :state))
         (params (map-nested-elt event '(:acp-notification params)))
         (root-id (map-elt params 'rootSessionId))
         (id (map-elt params 'childSessionId)))
    (when (and (stringp root-id) (stringp id)
               (equal root-id (map-nested-elt state '(:session :id)))
               (not (equal root-id id))
               (not (map-elt state :pending-restore)))
      (let* ((cache (agent-shell-opencode--children state))
             (children (map-elt cache :children))
             (child (or (map-elt children id)
                        (list (cons :id id) (cons :parent-id nil) (cons :depth nil)
                              (cons :title nil) (cons :status 'created) (cons :history "")
                              (cons :message-key nil) (cons :truncated nil)))))
        (map-put! child :parent-id (map-elt params 'parentSessionId))
        (map-put! child :depth (map-elt params 'depth))
        (when-let* ((title (map-elt params 'title))
                    ((stringp title)))
          (map-put! child :title (substring-no-properties title 0 (min 512 (length title)))))
        (pcase (map-elt params 'type)
          ("status"
           (when-let* ((status (agent-shell-opencode--child-status (map-elt params 'status))))
             (map-put! child :status status)
             (agent-shell-opencode--history-append child (format "\nStatus: %s\n" status))))
          ("update"
           (let* ((update (map-elt params 'update))
                  (tool-id (map-elt update 'toolCallId))
                  (status (map-elt update 'status)))
             (agent-shell-opencode--record-child-update child update)
             ;; Permission requests still enter the parent shell.  Settle
             ;; their existing tool records so end-of-turn cleanup can
             ;; discard them, without rendering child activity there.
             (when (and (member (map-elt update 'sessionUpdate) '("tool_call" "tool_call_update"))
                        (member status '("completed" "failed"))
                        (stringp tool-id) (string-prefix-p (concat id ":") tool-id)
                        (map-nested-elt state (list :tool-calls tool-id)))
               (agent-shell--save-tool-call state tool-id (list (cons :status status)))))))
        (map-put! cache :children
                  (seq-take (cons (cons id child)
                                  (seq-remove (lambda (entry) (equal (car entry) id)) children))
                            agent-shell-opencode--child-limit))
        (dolist (buffer (list (map-elt cache :overview) (map-elt cache :detail)))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (and (derived-mode-p 'agent-shell-opencode-children-mode)
                         (eq agent-shell-opencode--view-state state))
                (agent-shell-opencode--refresh-view (equal (map-elt params 'type) "status"))))))))))

(defvar-local agent-shell-opencode--refresh-timer nil)

(defun agent-shell-opencode--refresh-view (immediate)
  "Coalesce streamed redraws in this view unless IMMEDIATE is non-nil."
  (cond
   (immediate (agent-shell-opencode-refresh-children))
   ((not agent-shell-opencode--refresh-timer)
    (let ((view (current-buffer)))
      (setq agent-shell-opencode--refresh-timer
            (run-at-time 0.15 nil
                         (lambda ()
                           (when (buffer-live-p view)
                             (with-current-buffer view
                               (when (derived-mode-p 'agent-shell-opencode-children-mode)
                                 (agent-shell-opencode-refresh-children)))))))))))

(defun agent-shell-opencode--close-views (state)
  "Release child views that would otherwise retain the closed shell's STATE."
  (let ((cache (map-elt state :opencode-children)))
    (dolist (key '(:overview :detail))
      (when-let* ((view (map-elt cache key))
                  ((buffer-live-p view))
                  ((eq (buffer-local-value 'agent-shell-opencode--view-state view) state)))
        (kill-buffer view)))))

(defvar agent-shell-opencode-children-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'agent-shell-opencode-refresh-children)
    map)
  "Keymap for OpenCode child views.")

(define-derived-mode agent-shell-opencode-children-mode special-mode "Agent Children"
  "Display observed OpenCode child sessions without changing the parent.
Use RET on a child to inspect its history, and g to refresh the cache view."
  (buffer-disable-undo))

(defun agent-shell-opencode-refresh-children ()
  "Refresh the current child view from its shell's bounded in-memory history."
  (interactive)
  (unless agent-shell-opencode--view-state
    (user-error "Not an OpenCode child view"))
  (when agent-shell-opencode--refresh-timer
    (cancel-timer agent-shell-opencode--refresh-timer)
    (setq agent-shell-opencode--refresh-timer nil))
  (let* ((state agent-shell-opencode--view-state)
         (children (map-elt (agent-shell-opencode--children state) :children))
         (child (map-elt children agent-shell-opencode--view-child-id))
         (saved-point (point))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (format "Child sessions for %s\nSession: %s\n\n"
                    (or (buffer-name (map-elt state :buffer)) "closed shell")
                    (map-nested-elt state '(:session :id))))
    (if agent-shell-opencode--view-child-id
        (if child
            (insert (format "%s\nID: %s\nParent: %s\nDepth: %s\nStatus: %s\n\n%s%s"
                            (or (map-elt child :title) "Untitled child")
                            (map-elt child :id) (map-elt child :parent-id)
                            (map-elt child :depth) (map-elt child :status)
                            (if (map-elt child :truncated) "[Earlier history discarded]\n" "")
                            (map-elt child :history)))
          (insert "This child is no longer in the recent history cache.\n"))
      (insert "Select a child to see its recent history.\n\n")
      (dolist (entry children)
        (let ((id (car entry)) (info (cdr entry)))
          (insert-text-button
           (format "%s [%s] (depth %s)" (or (map-elt info :title) id)
                   (map-elt info :status) (map-elt info :depth))
           'follow-link t
           'action (lambda (_button) (agent-shell-opencode--show-child-view state id)))
          (insert (format "\n  %s\n" id))))
      (unless children (insert "No child updates observed in this session.\n")))
    (insert "\nHistory includes only recent updates received by this shell.\n")
    (goto-char (min saved-point (point-max)))
    (set-buffer-modified-p nil)))

(defun agent-shell-opencode--show-child-view (state &optional child-id)
  "Display STATE's child overview, or the history of CHILD-ID."
  (let* ((cache (agent-shell-opencode--children state))
         (key (if child-id :detail :overview))
         (buffer (map-elt cache key)))
    (unless (or (buffer-live-p (map-elt cache :overview)) (buffer-live-p (map-elt cache :detail)))
      (with-current-buffer (map-elt state :buffer)
        (add-hook 'kill-buffer-hook (lambda () (agent-shell-opencode--close-views state)) nil t)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer
                    (format "*%s %s*" (buffer-name (map-elt state :buffer))
                            (if child-id "Child History" "Children"))))
      (map-put! cache key buffer))
    (with-current-buffer buffer
      (unless (derived-mode-p 'agent-shell-opencode-children-mode)
        (agent-shell-opencode-children-mode))
      (setq agent-shell-opencode--view-state state
            agent-shell-opencode--view-child-id child-id)
      (agent-shell-opencode-refresh-children))
    (pop-to-buffer buffer)))

(defun agent-shell-opencode--shell-state ()
  "Return the current OpenCode or DeepSeek shell state, or signal an error."
  (let* ((buffer (or (and agent-shell-opencode--view-state
                          (map-elt agent-shell-opencode--view-state :buffer))
                     (agent-shell-shell-buffer :no-create t)))
         (state (and (buffer-live-p buffer)
                     (with-current-buffer buffer (agent-shell--state)))))
    (unless (memq (map-nested-elt state '(:agent-config :identifier)) '(opencode deepseek))
      (user-error "Select an OpenCode or DeepSeek shell"))
    state))

;;;###autoload
(defun agent-shell-opencode-show-children ()
  "Show live child progress and recent history for OpenCode or DeepSeek.
The view retains up to 32 recently observed children and 32768 history
characters per child.  It never loads or resumes a child session."
  (interactive)
  (agent-shell-opencode--show-child-view (agent-shell-opencode--shell-state)))

;;;###autoload
(defun agent-shell-opencode-compact ()
  "Manually compact the current OpenCode or DeepSeek session.
Submit the server's advertised /compact command through the normal prompt
lifecycle.  Refuse active turns and nonempty drafts."
  (interactive)
  (let* ((state (agent-shell-opencode--shell-state))
         (buffer (map-elt state :buffer)))
    (with-current-buffer buffer
      (unless (agent-shell-initialized-p)
        (user-error "Starting agent, please wait"))
      (when (shell-maker-busy)
        (user-error "Wait for the current turn before compacting"))
      (unless (seq-some (lambda (command) (equal (map-elt command 'name) "compact"))
                        (map-elt state :available-commands))
        (user-error "This server has not advertised /compact"))
      (when (agent-shell--prompt-input)
        (user-error "Submit or clear the current draft before compacting"))
      (agent-shell-insert :text "/compact" :submit t :no-focus t :shell-buffer buffer))))

;;;###autoload
(defun agent-shell-opencode-start-agent ()
  "Start an interactive OpenCode agent shell."
  (interactive)
  (agent-shell--dwim :config (agent-shell-opencode-make-agent-config)
                     :new-shell t))

(cl-defun agent-shell-opencode-make-client (&key buffer)
  "Create an OpenCode client using BUFFER as context.

Uses `agent-shell-opencode-authentication' for authentication configuration."
  (unless buffer
    (error "Missing required argument: :buffer"))
  (when (and (boundp 'agent-shell-opencode-command) agent-shell-opencode-command)
    (user-error "Please migrate to use agent-shell-opencode-acp-command and eval (setq agent-shell-opencode-command nil)"))
  (let ((api-key (agent-shell-opencode-key)))
    (agent-shell--make-acp-client :command (car agent-shell-opencode-acp-command)
                                  :command-params (cdr agent-shell-opencode-acp-command)
                                  :environment-variables (append (cond ((map-elt agent-shell-opencode-authentication :none)
                                                                        nil)
                                                                       (api-key
                                                                        (list (format "OPENCODE_API_KEY=%s" api-key)))
                                                                       (t
                                                                        (error "Missing OpenCode authentication (see agent-shell-opencode-authentication)")))
                                                                 agent-shell-opencode-environment)
                                  :context-buffer buffer)))

(defun agent-shell-opencode-key ()
  "Get the OpenCode API key."
  (cond ((stringp (map-elt agent-shell-opencode-authentication :api-key))
         (map-elt agent-shell-opencode-authentication :api-key))
        ((functionp (map-elt agent-shell-opencode-authentication :api-key))
         (condition-case _err
             (funcall (map-elt agent-shell-opencode-authentication :api-key))
           (error
            (error "API key not found.  Check out `agent-shell-opencode-authentication'"))))
        (t
         nil)))

(defun agent-shell-opencode--welcome-message (config)
  "Return OpenCode welcome message using `shell-maker' CONFIG."
  (let ((art (agent-shell--indent-string 4 (agent-shell-opencode--ascii-art)))
        (message (agent-shell-welcome-message config)))
    (concat "\n\n"
            art
            "\n\n"
            message)))

(defun agent-shell-opencode--ascii-art ()
  "OpenCode ASCII art."
  (let* ((is-dark (eq (frame-parameter nil 'background-mode) 'dark))
         (text (string-trim "
                                  ▄
 █▀▀█ █▀▀█ █▀▀█ █▀▀▄ █▀▀▀ █▀▀█ █▀▀█ █▀▀█
 █░░█ █░░█ █▀▀▀ █░░█ █░░░ █░░█ █░░█ █▀▀▀
 ▀▀▀▀ █▀▀▀ ▀▀▀▀ ▀  ▀ ▀▀▀▀ ▀▀▀▀ ▀▀▀▀ ▀▀▀▀
" "\n")))
    (propertize text 'font-lock-face (if is-dark
                                         '(:foreground "#4a9eff" :inherit fixed-pitch)
                                       '(:foreground "#2563eb" :inherit fixed-pitch)))))

(provide 'agent-shell-opencode)

;;; agent-shell-opencode.el ends here
