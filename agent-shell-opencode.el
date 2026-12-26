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
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function agent-shell--prompt-input "agent-shell")
(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell--sync-status "agent-shell")
(declare-function agent-shell--save-tool-call "agent-shell")
(declare-function agent-shell--active-input-accepted "agent-shell")
(declare-function agent-shell--active-requests-p "agent-shell")
(declare-function agent-shell--build-content-blocks "agent-shell")
(declare-function agent-shell--dot-subdir "agent-shell")
(declare-function agent-shell--dot-subdir-in-repo "agent-shell")
(declare-function agent-shell--insert-to-shell-buffer "agent-shell")
(declare-function agent-shell--mcp-servers "agent-shell")
(declare-function agent-shell--prompt-queue-enqueue "agent-shell-prompt-queue")
(declare-function agent-shell--list-sessions "agent-shell")
(declare-function agent-shell--live-input-prompt-p "agent-shell-prompt")
(declare-function agent-shell--put-state "agent-shell")
(declare-function agent-shell--resolve-environment-variables "agent-shell")
(declare-function agent-shell--resolve-path "agent-shell")
(declare-function agent-shell--save-config-options "agent-shell")
(declare-function agent-shell--system-prompt "agent-shell")
(declare-function agent-shell--submit-preserving-draft "agent-shell-prompt-queue")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-cwd "agent-shell-project")
(declare-function agent-shell-status-display--goal "agent-shell-status-display")
(declare-function agent-shell-status-display--goal-active-p "agent-shell-status-display")
(declare-function agent-shell-status-display--refresh "agent-shell-status-display")
(declare-function agent-shell-status-display--set-goal "agent-shell-status-display")
(declare-function comint-add-to-input-history "comint")
(declare-function term-char-mode "term")
(declare-function term-mode "term")

(defvar agent-shell-dot-subdir-function)
(defvar agent-shell--state)
(defvar agent-shell-persistent-prompt-enabled)
(defvar comint-input-ring)
(defvar comint-last-prompt)
(defvar shell-maker-finish-output-hook)

(defvar agent-shell-outgoing-request-decorator-functions)

(defconst agent-shell-opencode--child-limit 32
  "Maximum number of recently observed children retained per shell.")

(defconst agent-shell-opencode--history-limit 32768
  "Maximum number of recent history characters retained per child.")

(defconst agent-shell-opencode--silence-limit (* 31 60)
  "Seconds without updates after which unfinished work is not trusted.
OpenCode pauses a goal that sat idle for 30 minutes and reports it, so
an active goal silent for longer was paused by another process.")

(defconst agent-shell-opencode--quiet-limit 30
  "Seconds without output after which work outside a prompt has ended.
OpenCode reports no end for such work.")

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

(defcustom agent-shell-opencode-additional-directories nil
  "Directories outside the project that OpenCode may access without asking.
A list of directories, or a function called in the shell buffer that
returns one.  OpenCode's own read, edit and shell rules still apply.
Sent whenever a session is started, resumed or forked, replacing the
directories the session had."
  :type '(choice (repeat directory) function)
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
                                ;; Leave no background service running.
                                (list "session.update" "--standalone" "--param" (concat "sessionID=" id)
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
   :busy-prompt-handler #'agent-shell-opencode--handle-busy-prompt
   :background-work-function #'agent-shell-opencode--background-work
   :interrupt-function #'agent-shell-opencode--interrupt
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

(defun agent-shell-opencode--shell-p (state)
  "Return non-nil if STATE belongs to a shell using this adapter.
Unlike the identifier, this also holds for configurations derived from
`agent-shell-opencode-make-agent-config'."
  (eq (map-nested-elt state '(:agent-config :notification-handler))
      #'agent-shell-opencode--observe-notification))

(defun agent-shell-opencode--decorate-request (event)
  "Add OpenCode's client capabilities or directories to the request in EVENT."
  (let ((request (map-elt event :acp-request))
        (state (map-elt event :state)))
    (if (not (agent-shell-opencode--shell-p state))
        request
      (pcase (map-elt request :method)
        ("initialize" (agent-shell-opencode--negotiate request))
        ((or "session/new" "session/load" "session/resume" "session/fork")
         (agent-shell-opencode--add-directories request))
        ("session/prompt"
         ;; Nor that a prompt ended with its retry still scheduled.
         (unless (agent-shell-status-display--goal-active-p)
           (agent-shell--put-state state :opencode-retry nil))
         (agent-shell-opencode--update-prompt-note state)
         (agent-shell-opencode--shorten-goal request))
        (_ request)))))

(defconst agent-shell-opencode--goal-limit 4000
  "Longest goal OpenCode accepts, in UTF-16 units.  It has no setting for this.")

(defun agent-shell-opencode--shorten-goal (request)
  "Return the prompt REQUEST, moving a goal too long for OpenCode to a file.
The goal sent instead starts the same way and names the file.  OpenCode
repeats it each round, so the file stays known after a compaction.
For example:

  /goal Port the parser...

  => /goal Port the ... [Cut short.  The complete objective is in the
     file /project/.agent-shell/goals/20261225-072337-120.md. ...]"
  (let* ((case-fold-search nil)
         (size (lambda (text) (/ (length (encode-coding-string text 'utf-16le)) 2)))
         (blocks (append (map-nested-elt request '(:params prompt)) nil))
         (text-p (lambda (block) (equal (map-elt block 'type) "text")))
         (text (mapconcat (lambda (block) (or (map-elt block 'text) ""))
                          (seq-filter text-p blocks) "\n"))
         (space (rx (any " \t\n\r\f\v" #xa0 #x1680 (#x2000 . #x200a)
                         #x2028 #x2029 #x202f #x205f #x3000 #xfeff)))
         (objective (when (string-match (concat "\\`" space "*/goal" space "+") text)
                      (string-trim (substring text (match-end 0)))))
         ;; OpenCode joins the words of a command with single spaces.
         (joined (when objective (string-join (split-string objective space t) " "))))
    (if (or (not joined) (<= (funcall size joined) agent-shell-opencode--goal-limit))
        request
      (let* ((directory-function agent-shell-dot-subdir-function)
             ;; The agent reads the file, so it must be on the agent's host.
             (agent-shell-dot-subdir-function
              (if (equal (file-remote-p (funcall directory-function "goals"))
                         (file-remote-p (agent-shell-cwd)))
                  directory-function
                #'agent-shell--dot-subdir-in-repo))
             (file (concat (make-temp-name
                            (expand-file-name (format-time-string "%Y%m%d-%H%M%S-")
                                              (agent-shell--dot-subdir "goals")))
                           ".md"))
             (note (format "... [Cut short.  The complete objective is in the file %s.  Read all of that file before you start, and again whenever its contents are no longer in the conversation.  The objective is met only when everything in that file is done.]"
                           (file-local-name (agent-shell--resolve-path file))))
             (room (- agent-shell-opencode--goal-limit (funcall size note)))
             (start (if (> room 0)
                        (substring joined 0 (min room (length joined)))
                      (user-error "The goal file path exceeds OpenCode's limit")))
             (coding-system-for-write 'utf-8-unix))
        ;; Characters outside the basic plane take two units each.
        (while (> (funcall size start) room)
          (setq start (substring start 0 (- (/ (1+ (- (funcall size start) room)) 2)))))
        (write-region (concat objective "\n") nil file nil 'silent nil 'excl)
        (message "OpenCode limits a goal to %d characters, so the whole goal is in %s"
                 agent-shell-opencode--goal-limit file)
        (setq request (copy-tree request))
        (setf (map-elt (map-elt request :params) 'prompt)
              (vconcat (list `((type . "text") (text . ,(concat "/goal " start note))))
                       (seq-remove text-p blocks)))
        request))))

(defun agent-shell-opencode--negotiate (request)
  "Return the initialize REQUEST asking for child sessions and compaction.
OpenCode's dedicated child stream includes text and lifecycle updates."
  (setq request (copy-tree request))
  (let* ((params (map-elt request :params))
         (capabilities (map-elt params 'clientCapabilities))
         (session (map-elt capabilities 'session))
         (meta (map-elt capabilities '_meta)))
    (setf (map-elt meta 'opencode/child-session-updates) t)
    (setf (map-elt capabilities '_meta) meta)
    ;; Serializes to {}.
    (setf (map-elt session 'compaction) nil)
    (setf (map-elt capabilities 'session) session)
    (setf (map-elt params 'clientCapabilities) capabilities)
    (setf (map-elt request :params) params))
  request)

(defun agent-shell-opencode--add-directories (request)
  "Return REQUEST with `agent-shell-opencode-additional-directories'."
  (if-let* ((directories (if (functionp agent-shell-opencode-additional-directories)
                             (funcall agent-shell-opencode-additional-directories)
                           agent-shell-opencode-additional-directories)))
      (progn
        (setq request (copy-tree request))
        (let ((params (map-elt request :params)))
          (setf (map-elt params 'additionalDirectories)
                (vconcat (mapcar (lambda (directory)
                                   (directory-file-name (file-local-name (expand-file-name directory))))
                                 directories)))
          (setf (map-elt request :params) params))
        request)
    request))

(defun agent-shell-opencode--on-turn-end ()
  "Refresh the prompt note once a turn ends, since work may outlive it."
  (when (and (bound-and-true-p agent-shell--state)
             (agent-shell-opencode--shell-p agent-shell--state))
    (agent-shell-opencode--update-prompt-note agent-shell--state)))

(add-hook 'agent-shell-outgoing-request-decorator-functions #'agent-shell-opencode--decorate-request)
(add-hook 'shell-maker-finish-output-hook #'agent-shell-opencode--on-turn-end)

(defun agent-shell-opencode--observe-notification (event)
  "Observe OpenCode goal, retry, compaction, activity and child session EVENT.
Consume dedicated child notifications so they cannot change the parent
conversation.  Leave ordinary session updates to the shell."
  (let* ((state (map-elt event :state))
         (notification (map-elt event :acp-notification))
         (method (map-elt notification 'method))
         (session (map-nested-elt state '(:session :id)))
         (source (map-nested-elt notification '(params sessionId))))
    (cond
     ((equal method "opencode/session/child_update")
      (agent-shell-opencode--observe-child event)
      t)
     ((not (equal method "session/update")) nil)
     ;; A session being loaded replays under its own id before the shell has it.
     ((map-elt state :pending-restore) nil)
     ((and session source (not (equal session source))) t)
     (t
      (agent-shell-opencode--observe-process event)
      (agent-shell-opencode--observe-goal event)
      (agent-shell-opencode--observe-status event)
      ;; Schedule the recheck after recording the first goal or retry.
      (agent-shell-opencode--observe-activity event)
      (agent-shell-opencode--update-prompt-note state)
      nil))))

(defvar-local agent-shell-opencode--prompt-note nil
  "Overlay above the input prompt while OpenCode works without a prompt.")

(defun agent-shell-opencode--update-prompt-note (state)
  "Say above STATE's input prompt what OpenCode works on by itself, if anything.
The prompt is live between turns, which alone would read as finished.
For example:

  Working on the goal, round 2 of 50.  Type to add a message, C-c C-c to stop.
  OpenCode>"
  (when (and (buffer-live-p (map-elt state :buffer))
             (eq state (buffer-local-value 'agent-shell--state (map-elt state :buffer))))
    (with-current-buffer (map-elt state :buffer)
      (if-let* (((agent-shell--live-input-prompt-p comint-last-prompt))
                ((not (shell-maker-busy)))
                (work (if (agent-shell-status-display--goal-active-p)
                          (let ((goal (agent-shell-status-display--goal)))
                            (concat "Working on the goal"
                                    (when (and (map-elt goal :round) (map-elt goal :max-rounds))
                                      (format ", round %s of %s" (map-elt goal :round)
                                              (map-elt goal :max-rounds)))))
                        (when-let* ((work (agent-shell-opencode--background-work state nil)))
                          (truncate-string-to-width
                           (replace-regexp-in-string "[\n\r]+" " " (string-join work ", "))
                           120 nil nil "..."))))
                (start (marker-position (car comint-last-prompt)))
                (end (marker-position (cdr comint-last-prompt)))
                (note (propertize
                       (concat work (substitute-command-keys
                                     ".  Type to add a message, \\<agent-shell-mode-map>\\[agent-shell-interrupt] to stop.\n"))
                       'face 'agent-shell-secondary)))
          (progn
            (unless (overlayp agent-shell-opencode--prompt-note)
              ;; Output lands before the prompt, so keep it out of the overlay.
              (setq agent-shell-opencode--prompt-note (make-overlay start end nil t)))
            ;; Runs for every update, so avoid needless redisplay.
            (unless (and (eq (overlay-buffer agent-shell-opencode--prompt-note) (current-buffer))
                         (eql (overlay-start agent-shell-opencode--prompt-note) start)
                         (eql (overlay-end agent-shell-opencode--prompt-note) end))
              (move-overlay agent-shell-opencode--prompt-note start end (current-buffer)))
            (unless (equal (overlay-get agent-shell-opencode--prompt-note 'before-string) note)
              (overlay-put agent-shell-opencode--prompt-note 'before-string note)))
        (when (overlayp agent-shell-opencode--prompt-note)
          (delete-overlay agent-shell-opencode--prompt-note)
          (setq agent-shell-opencode--prompt-note nil))))))

(defun agent-shell-opencode--make-goal (goal)
  "Convert OpenCode's GOAL object to the shell's goal alist, or nil."
  (when (consp goal)
    (list (cons :status (map-elt goal 'status))
          (cons :objective (map-elt goal 'objective))
          (cons :updated-at (map-elt goal 'updatedAt))
          (cons :reason (map-elt goal 'reason))
          (cons :round (map-elt goal 'rounds))
          (cons :max-rounds (map-elt goal 'maxRounds)))))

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
        (let* ((next (agent-shell-opencode--make-goal (cdr goal)))
               (new (map-elt next :updated-at))
               (old (map-elt (agent-shell-status-display--goal) :updated-at)))
          (unless (and (numberp new) (numberp old) (< new old))
            (when (and (agent-shell-status-display--goal-active-p)
                       (not (equal (map-elt next :status) "active")))
              (agent-shell--put-state agent-shell--state :opencode-worked-at nil)
              (agent-shell--put-state agent-shell--state :opencode-retry nil))
            (agent-shell-status-display--set-goal (map-elt params 'sessionId) next)))))))

(defun agent-shell-opencode--pause-goal (reason)
  "Show the current shell's active goal as paused because of REASON.
If OpenCode still pursues it, the next round's update corrects this."
  (when (agent-shell-status-display--goal-active-p)
    (let ((goal (copy-alist (agent-shell-status-display--goal))))
      (setf (map-elt goal :status) "paused"
            (map-elt goal :reason) reason)
      (agent-shell-status-display--set-goal (map-elt goal :session-id)
                                            (assq-delete-all :session-id goal))
      t)))

(defun agent-shell-opencode--observe-process (event)
  "Show goals paused by the OpenCode process that EVENT comes from.
Each `opencode acp' runs its own server.  A server opening its first
session pauses every goal another one left active in their shared
database, and does not tell the process that was pursuing it."
  (let* ((state (map-elt event :state))
         (client (map-elt state :client))
         (known (map-elt state :opencode-client)))
    (when (and client (not (eq client known))
               (equal (map-nested-elt event '(:acp-notification params update sessionUpdate))
                      "available_commands_update"))
      (agent-shell--put-state state :opencode-client client)
      (let (paused)
        (dolist (buffer (agent-shell-buffers))
          (with-current-buffer buffer
            (when (and (or known (not (eq buffer (map-elt state :buffer))))
                       (agent-shell-opencode--same-database-p state agent-shell--state)
                       (agent-shell-opencode--pause-goal
                        "A new OpenCode process started.  Use /goal resume to continue"))
              (agent-shell-opencode--update-prompt-note agent-shell--state)
              (push (buffer-name) paused))))
        (when paused
          (message "Starting OpenCode paused the goal in %s.  Use /goal resume there"
                   (string-join paused ", ")))))))

(defun agent-shell-opencode--same-database-p (state other)
  "Return non-nil if the agents of STATE and OTHER likely share a database.
That is, both start the same command on the same host."
  (let ((key (lambda (state)
               (list (map-nested-elt state '(:agent-config :identifier))
                     (map-nested-elt state '(:client :command))
                     (map-nested-elt state '(:client :environment-variables))
                     (file-remote-p (buffer-local-value 'default-directory
                                                        (map-elt state :buffer)))))))
    (and (agent-shell-opencode--shell-p other)
         (equal (funcall key state) (funcall key other)))))

(defun agent-shell-opencode--observe-activity (event)
  "Note in the shell state when EVENT arrived and whether a prompt owns it.
A slash command's prompt returns at once, and finished background work
wakes a session, so OpenCode also works while no prompt is running."
  (let* ((state (map-elt event :state))
         (buffer (map-elt state :buffer))
         (kind (map-nested-elt event '(:acp-notification params update sessionUpdate))))
    (when (and (buffer-live-p buffer) (not (map-elt state :pending-restore)))
      (with-current-buffer buffer
        (agent-shell--put-state state :opencode-heard-at (float-time))
        (when (and (equal (map-nested-elt event '(:acp-notification method)) "session/update")
                   (or (member kind '("agent_message_chunk" "agent_thought_chunk"
                                      "tool_call" "tool_call_update"
                                      "compaction_summary_chunk"))
                       (and (equal kind "compaction_update")
                            (equal (map-nested-elt event '(:acp-notification params update status))
                                   "in_progress"))))
          (let ((working (map-elt state :opencode-worked-at)))
            (agent-shell--put-state state :opencode-worked-at
                                    (unless (seq-some (lambda (request)
                                                        (equal (map-elt request :method) "session/prompt"))
                                                      (map-elt state :active-requests))
                                      (float-time)))
            (when (and (map-elt state :opencode-worked-at) (not working))
              (agent-shell-status-display--refresh))))
        (agent-shell-opencode--watch state)))))

(defun agent-shell-opencode--recent-p (time limit)
  "Return non-nil if TIME is less than LIMIT seconds ago."
  (and time (< (- (float-time) time) limit)))

(defun agent-shell-opencode--running-tool-p (state)
  "Return non-nil if STATE has a tool call that has not finished."
  (seq-some (lambda (entry) (member (map-elt (cdr entry) :status) '("pending" "in_progress")))
            (map-elt state :tool-calls)))

(defun agent-shell-opencode--running-children (state)
  "Return the titles of STATE's child sessions that are still running."
  (seq-keep (lambda (entry)
              (let ((child (cdr entry)))
                (when (and (memq (map-elt child :status) '(created running))
                           (agent-shell-opencode--recent-p
                            (map-elt child :updated-at) agent-shell-opencode--silence-limit))
                  (or (map-elt child :title) (car entry)))))
            (let ((cache (map-elt state :opencode-children)))
              (when (equal (map-elt cache :session-id) (map-nested-elt state '(:session :id)))
                (map-elt cache :children)))))

(defun agent-shell-opencode--background-work (state busy)
  "Return descriptions of work in STATE outside a prompt, or nil.
While BUSY with a prompt, OpenCode's work is part of that prompt, and
only a scheduled provider retry counts, since it holds the prompt up."
  (when-let* ((process (map-nested-elt state '(:client :process)))
              ((process-live-p process)))
    (or (when-let* (((or busy (agent-shell-status-display--goal-active-p)))
                    (retry (map-elt state :opencode-retry))
                    ;; An interrupt drops the retry without reporting it.
                    ((< (float-time) (+ (map-elt retry :at) 60))))
          (list (map-elt retry :description)))
        (unless busy (agent-shell-opencode--running-children state))
        (when-let* (((not busy))
                    (worked-at (map-elt state :opencode-worked-at))
                    ;; A goal has its own label and counts as active.
                    ((not (agent-shell-status-display--goal-active-p)))
                    ((agent-shell-opencode--recent-p
                      worked-at (if (agent-shell-opencode--running-tool-p state)
                                    agent-shell-opencode--silence-limit
                                  agent-shell-opencode--quiet-limit))))
          (list "Working outside a prompt")))))

(defun agent-shell-opencode--watch (state)
  "Recheck STATE's unfinished work later, as its end may not be reported."
  (when (and (not (map-elt state :opencode-watch-timer))
             (or (agent-shell-status-display--goal-active-p)
                 (agent-shell-opencode--background-work state nil)
                 ;; A retry also holds up a running prompt.
                 (agent-shell-opencode--background-work state t)))
    (agent-shell--put-state state :opencode-watched-at (float-time))
    (agent-shell--put-state state :opencode-watch-timer
                            (run-at-time 10 nil #'agent-shell-opencode--recheck state))))

(defun agent-shell-opencode--recheck (state)
  "Update the status of STATE's shell from how long OpenCode was silent."
  (agent-shell--put-state state :opencode-watch-timer nil)
  (when (and (buffer-live-p (map-elt state :buffer))
             (eq state (buffer-local-value 'agent-shell--state (map-elt state :buffer))))
    (with-current-buffer (map-elt state :buffer)
      ;; Time the computer slept does not count as silence.
      (unless (agent-shell-opencode--recent-p (map-elt state :opencode-watched-at) 120)
        (agent-shell--put-state state :opencode-heard-at (float-time)))
      (unless (or (shell-maker-busy)
                  (agent-shell-opencode--running-tool-p state)
                  (agent-shell-opencode--background-work state t)
                  (agent-shell-opencode--running-children state)
                  (agent-shell-opencode--recent-p (map-elt state :opencode-heard-at)
                                                  agent-shell-opencode--silence-limit))
        (agent-shell-opencode--pause-goal
         "No update for 31 minutes, so another OpenCode process likely paused it"))
      (agent-shell-status-display--refresh)
      (agent-shell--sync-status)
      (agent-shell-opencode--update-prompt-note state)
      (agent-shell-opencode--watch state))))

(defun agent-shell-opencode--command-name (state prompt)
  "Return the command PROMPT runs in STATE's session, or nil.
Ignore case, and skip skills, which OpenCode also accepts while it
works.  It lists them after the built-in compact command."
  (when (string-match (rx string-start (* (any space "\n\r")) "/" (group (+ (not (any space "\n\r"))))) prompt)
    (let* ((typed (match-string 1 prompt))
           (names (mapcar (lambda (command) (map-elt command 'name))
                          (map-elt state :available-commands)))
           (end (seq-position names "compact")))
      (seq-find (lambda (name) (string-equal-ignore-case name typed))
                (if end (seq-take names (1+ end)) names)))))

(defun agent-shell-opencode--current-p (state client session)
  "Return non-nil if STATE still owns CLIENT and SESSION in its live buffer."
  (let ((buffer (map-elt state :buffer)))
    (and (buffer-live-p buffer)
         (eq state (buffer-local-value 'agent-shell--state buffer))
         (eq client (map-elt state :client))
         (equal session (map-nested-elt state '(:session :id))))))

(defvar-local agent-shell-opencode--stop-writing-goal nil
  "Cancel collection before a steer can change the reply.")

(defun agent-shell-opencode--handle-busy-prompt (event)
  "Send busy-prompt EVENT into the running turn, or queue it if a command.
OpenCode takes a command steered into a turn for ordinary text."
  (let* ((state (map-elt event :state))
         (prompt (map-elt event :prompt))
         (fallback (map-elt event :fallback))
         (on-success (map-elt event :on-success))
         (buffer (map-elt state :buffer))
         (command (agent-shell-opencode--command-name state prompt))
         (client (map-elt state :client))
         (session (map-nested-elt state '(:session :id))))
    (cond
     ;; A caller awaiting delivery must not be told that this was sent.
     ((or (not (map-elt state :supports-steering)) (and command on-success))
      (funcall fallback)
      t)
     (command
      (agent-shell--prompt-queue-enqueue
       :prompt (replace-regexp-in-string
                (rx string-start (* (any space "\n\r")) "/" (+ (not (any space "\n\r"))))
                (concat "/" command) prompt t t))
      (message "OpenCode runs /%s once the current turn ends" command)
      'queued)
     (t
      (when agent-shell-opencode--stop-writing-goal
        (funcall agent-shell-opencode--stop-writing-goal))
      (when (and (not on-success) (bound-and-true-p comint-input-ring))
        (comint-add-to-input-history (substring-no-properties prompt)))
      (acp-send-request
       :client (map-elt state :client)
       :buffer buffer
       :request `((:method . "_session/steering")
                  (:params . ((sessionId . ,(map-nested-elt state '(:session :id)))
                              (prompt . ,(vconcat (agent-shell--build-content-blocks prompt))))))
       :on-success
       (lambda (response)
         (if (not (agent-shell-opencode--current-p state client session))
             (if on-success (funcall fallback)
               (message "OpenCode session changed before steering was confirmed"))
           (with-current-buffer buffer
             (cond
              ((equal (map-elt response 'outcome) "injected")
               (agent-shell--active-input-accepted event)
               (when on-success (funcall on-success)))
              ;; The turn ended first, so nothing would process a queue.
              ((and (equal (map-elt response 'outcome) "promptRequired")
                    (not on-success) (not (shell-maker-busy)))
               (agent-shell--submit-preserving-draft prompt))
              (t (funcall fallback))))))
       :on-failure
       (lambda (&rest _)
         (cond
          (on-success (funcall fallback))
          ((not (agent-shell-opencode--current-p state client session))
           (message "OpenCode session changed before steering was confirmed"))
          ((with-current-buffer buffer (shell-maker-busy)) (funcall fallback))
          (t (with-current-buffer buffer (agent-shell--submit-preserving-draft prompt))))))
      t))))

(defun agent-shell-opencode--send-interrupt-request (release &rest args)
  "Send ARGS to ACP and RELEASE the interrupt guard on synchronous failure."
  (let (sent)
    (unwind-protect
        (progn (apply #'acp-send-request args) (setq sent t))
      (unless sent (funcall release)))))

(defun agent-shell-opencode--interrupt (state)
  "Stop work in STATE's session that outlived its prompt.
Return nil when there is none, leaving a running prompt to the usual
`session/cancel', which OpenCode ignores otherwise.  Closing a session
interrupts it and detaches it from the client, so attach it again."
  (when agent-shell-opencode--stop-writing-goal
    (funcall agent-shell-opencode--stop-writing-goal))
  ;; OpenCode does not report that an interrupt dropped a scheduled retry.
  (when (map-elt state :opencode-retry)
    (agent-shell--put-state state :opencode-retry nil)
    (agent-shell-status-display--refresh))
  (cond
   ;; Work outside a prompt is already being stopped; a prompt sent since
   ;; then still takes the usual cancel.
   ((and (map-elt state :opencode-interrupting) (not (shell-maker-busy)))
    t)
   ((and (not (shell-maker-busy))
         (not (agent-shell--active-requests-p state))
         (or (agent-shell-status-display--goal-active-p)
             (agent-shell-opencode--background-work state nil)))
    (let* ((client (map-elt state :client))
           (buffer (map-elt state :buffer))
           (session-id (map-nested-elt state '(:session :id)))
           (token (list client session-id))
           (release (lambda ()
                      (when (eq token (map-elt state :opencode-interrupting))
                        (agent-shell--put-state state :opencode-interrupting nil)
                        (agent-shell-opencode--current-p state client session-id))))
           (fail (lambda (acp-error &rest _)
                   (when (funcall release)
                     (message "%s could not stop OpenCode: %s" (buffer-name buffer)
                              (or (map-elt acp-error 'message) "unknown error"))))))
      (agent-shell--put-state state :opencode-interrupting token)
      (agent-shell-opencode--send-interrupt-request
       release
       :client client :buffer buffer
       :request `((:method . "session/close") (:params . ((sessionId . ,session-id))))
       :on-failure fail
       :on-success
       (lambda (_)
         (if (not (and (eq token (map-elt state :opencode-interrupting))
                       (agent-shell-opencode--current-p state client session-id)))
             (funcall release)
           (with-current-buffer buffer
             (agent-shell--put-state state :opencode-worked-at nil)
             (agent-shell--put-state state :opencode-retry nil)
             ;; Tool calls from the closed attachment never report completion.
             (map-put! state :tool-calls
                       (seq-filter (lambda (entry)
                                     (map-elt (cdr entry) :permission-request-id))
                                   (map-elt state :tool-calls)))
             ;; Their updates stop with the old attachment.
             (dolist (entry (map-elt (agent-shell-opencode--children state) :children))
               (when (memq (map-elt (cdr entry) :status) '(created running))
                 (setf (map-elt (cdr entry) :status) 'detached)))
             (agent-shell-opencode--pause-goal "Stopped by the user")
             (agent-shell-status-display--refresh)
             (agent-shell-opencode--update-prompt-note state)
             (agent-shell-opencode--send-interrupt-request
              release :client client :buffer buffer
              :request (acp-make-session-resume-request
                        :session-id session-id
                        :cwd (agent-shell--resolve-path (agent-shell-cwd))
                        :mcp-servers (agent-shell--mcp-servers)
                        :meta (map-nested-elt state '(:agent-config :session-meta))
                        :system-prompt (agent-shell--system-prompt))
              :on-failure (lambda (acp-error &rest _)
                            (when (funcall release)
                              (message "%s stopped, but could not reattach (%s).  Reload the shell to continue"
                                       (buffer-name buffer) (map-elt acp-error 'message))))
              :on-success (lambda (response)
                            (when (funcall release)
                              (agent-shell--save-config-options
                               :state state :acp-config-options (map-elt response 'configOptions))
                              (message "%s stopped" (buffer-name buffer))))))))))
    t)))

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
        (when (and (assq 'opencode/retry meta) (not (map-elt meta 'opencode/child-session)))
          (agent-shell-opencode--note-retry (map-elt event :state) (map-elt meta 'opencode/retry)))
        ;; Don't echo provider error bodies or trigger another retry.
        (when-let* ((retry (map-elt meta 'opencode/retry)))
          (message "%s scheduled retry %s at %s%s" source
                   (map-elt retry 'attempt) (or (map-elt retry 'nextRetryAt) "unknown time")
                   (if-let* ((type (map-nested-elt retry '(error type)))) (format " (%s)" type) "")))
        (when-let* ((status (map-nested-elt meta '(opencode/compaction status))))
          (message "%s context compaction %s" source status))))))

(defun agent-shell-opencode--note-retry (state retry)
  "Show in STATE's shell that OpenCode waits for RETRY, or stopped if nil."
  (when (buffer-live-p (map-elt state :buffer))
    (with-current-buffer (map-elt state :buffer)
      (agent-shell--put-state
       state :opencode-retry
       (when-let* ((timestamp (map-elt retry 'nextRetryAt))
                   ((stringp timestamp))
                   (at (ignore-errors (float-time (date-to-time timestamp)))))
         (list (cons :at at)
               (cons :description
                     (format "Provider retry %s at %s (%s)" (map-elt retry 'attempt)
                             (format-time-string "%T" at)
                             (or (map-nested-elt retry '(error type)) "unknown error"))))))
      (agent-shell-status-display--refresh))))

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
      ("compaction_update"
       (map-put! child :message-key nil)
       (when-let* ((status (map-elt update 'status)))
         (agent-shell-opencode--history-append
          child (format "\nContext compaction: %s\n" (string-replace "_" " " status)))))
      ("session_info_update"
       (when-let* ((status (map-nested-elt update '(_meta opencode/compaction status))))
         (agent-shell-opencode--history-append child (format "\nContext compaction: %s\n" status)))
       (when-let* ((retry (map-nested-elt update '(_meta opencode/retry))))
         (agent-shell-opencode--history-append
          child (format "\nRetry %s scheduled at %s\n"
                        (map-elt retry 'attempt) (or (map-elt retry 'nextRetryAt) "unknown time"))))))))

(defun agent-shell-opencode--observe-child (event)
  "Record a dedicated child EVENT belonging to the shell's active session."
  (let* ((state (map-elt event :state))
         (params (map-nested-elt event '(:acp-notification params)))
         (root-id (map-elt params 'rootSessionId))
         (id (map-elt params 'childSessionId)))
    (when (and (stringp root-id) (stringp id)
               (equal root-id (map-nested-elt state '(:session :id)))
               (not (equal root-id id))
               (pcase (map-elt params 'type)
                 ("status" (agent-shell-opencode--child-status (map-elt params 'status)))
                 ("update" (member (map-nested-elt params '(update sessionUpdate))
                                   '("agent_message_chunk" "agent_thought_chunk" "user_message_chunk"
                                     "tool_call" "tool_call_update" "compaction_update"
                                     "compaction_summary_chunk" "session_info_update"))))
               (not (map-elt state :pending-restore)))
      (let* ((cache (agent-shell-opencode--children state))
             (children (map-elt cache :children))
             (child (or (map-elt children id)
                        (list (cons :id id) (cons :parent-id nil) (cons :depth nil)
                              (cons :title nil) (cons :status 'created) (cons :history "")
                              (cons :message-key nil) (cons :truncated nil)))))
        (map-put! child :parent-id (map-elt params 'parentSessionId))
        (map-put! child :depth (map-elt params 'depth))
        (setf (map-elt child :updated-at) (float-time))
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
        (when (and (buffer-live-p (map-elt state :buffer))
                   (or (equal (map-elt params 'type) "status") (not (map-elt children id))))
          (with-current-buffer (map-elt state :buffer)
            (when (and (derived-mode-p 'agent-shell-mode) (eq state agent-shell--state))
              (agent-shell-status-display--refresh)
              (agent-shell-opencode--update-prompt-note state)
              (agent-shell-opencode--watch state))))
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
    (unless (agent-shell-opencode--shell-p state)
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
  (agent-shell-opencode--submit-command "compact"))

(defun agent-shell-opencode--command-buffer (name)
  "Return the current shell's buffer if the command NAME can be submitted now.
Signal the reason otherwise."
  (let* ((state (agent-shell-opencode--shell-state))
         (buffer (map-elt state :buffer)))
    (with-current-buffer buffer
      (unless (agent-shell-initialized-p)
        (user-error "Starting agent, please wait"))
      (when (or (shell-maker-busy) (map-elt state :pending-restore)
                (map-elt state :opencode-interrupting))
        (user-error "Wait for the current turn or session change to end"))
      (unless (seq-some (lambda (command) (equal (map-elt command 'name) name))
                        (map-elt state :available-commands))
        (user-error "This server has not advertised /%s" name))
      (when (agent-shell--prompt-input)
        (user-error "Submit or clear the current draft first")))
    buffer))

(defun agent-shell-opencode--submit-command (name &optional arguments)
  "Submit the advertised command NAME with ARGUMENTS in the current shell."
  (agent-shell-insert :text (string-join (delq nil (list (concat "/" name) arguments)) " ")
                      :submit t :no-focus t
                      :shell-buffer (agent-shell-opencode--command-buffer name)))

;;;###autoload
(defun agent-shell-opencode-goal (action)
  "Set, pause, resume or clear the current session's goal.
ACTION is \"pause\", \"resume\", \"clear\" or the objective to pursue.
An objective can have any length (see `agent-shell-opencode--shorten-goal').
If it is blank, have the agent write one with `agent-shell-opencode-write-goal'."
  (interactive
   (let* ((state (agent-shell-opencode--shell-state))
          (goal (with-current-buffer (map-elt state :buffer) (agent-shell-status-display--goal)))
          (choice (completing-read
                   (format "Goal (%s): " (or (map-elt goal :status) "none reported"))
                   '("set" "pause" "resume" "clear") nil t nil nil
                   (pcase (map-elt goal :status) ("active" "pause") ("paused" "resume") (_ "set")))))
     (list (if (equal choice "set")
               (read-string "Objective (empty to have the agent write it): ")
             choice))))
  (if (string-blank-p action)
      (agent-shell-opencode-write-goal)
    (agent-shell-opencode--submit-command "goal" action)))

(defconst agent-shell-opencode--write-goal-prompt
  "Write an ambitious goal for this effort. You will then pursue it unattended, round after round, and a reviewer will check after each round whether it is met.

State the outcome, the scope and constraints, and how to verify that it is complete. Include the context you need or name the files that hold it, because this conversation may be compacted. Keep to the scope and permissions I have given you. Prefer at most 4000 characters, but use more if something important would be lost.

Do not start on the goal in this turn. End your reply with the complete goal between <goal> and </goal> tags. It is set automatically when this turn ends."
  "Prompt with which `agent-shell-opencode-write-goal' asks for a goal.")

(defun agent-shell-opencode--written-goal (reply)
  "Return the goal between the last <goal> tags in REPLY, or nil.
For example:

  \"Here it is: <goal>Ship it</goal>\" => \"Ship it\""
  (with-temp-buffer
    (insert reply)
    (when-let* ((end (search-backward "</goal>" nil t))
                ((search-backward "<goal>" nil t))
                (goal (string-trim (buffer-substring (match-end 0) end)))
                ((not (string-empty-p goal)))
                ;; Quoted controls also change the current goal.
                ((not (string-match-p
                       (rx string-start (* (any 34 39 #x201c #x2018 space))
                           (or "pause" "resume" "clear")
                           (* (any 34 39 #x201d #x2019 space)) string-end)
                       (downcase goal)))))
      goal)))

;;;###autoload
(defun agent-shell-opencode-write-goal (&optional focus)
  "Have the agent write a goal for the current work, then set it.
FOCUS says what the goal should cover, if not the conversation so far.
Interrupting the turn in which the agent writes the goal sets none."
  (interactive (list (read-string "What should the goal cover? (default: the work so far) ")))
  (let ((buffer (agent-shell-opencode--command-buffer "goal"))
        (prompt (concat agent-shell-opencode--write-goal-prompt
                        (unless (string-blank-p (or focus ""))
                          (concat "\n\nThe goal should cover: " (string-trim focus))))))
    (with-current-buffer buffer
      (let* ((state agent-shell--state)
             (client (map-elt state :client))
             (session (map-nested-elt state '(:session :id)))
             request chunks token
             (stop (lambda ()
                     (when token
                       (agent-shell-unsubscribe :subscription token)
                       (setq token nil agent-shell-opencode--stop-writing-goal nil)))))
        (when (or (not session) (agent-shell--active-requests-p state)
                  (agent-shell-status-display--goal-active-p)
                  (agent-shell-opencode--background-work state nil))
          (user-error "Wait for an idle session before asking for a goal"))
        (when agent-shell-opencode--stop-writing-goal
          (funcall agent-shell-opencode--stop-writing-goal))
        (setq agent-shell-opencode--stop-writing-goal stop
              token (agent-shell-subscribe-to
               :shell-buffer buffer
               :on-event
               (lambda (event)
                 (let ((data (map-elt event :data)))
                   (cond
                    ((not (and token (eq state agent-shell--state)
                               (eq client (map-elt state :client))
                               (equal session (map-nested-elt state '(:session :id)))
                               (not (map-elt state :pending-restore))))
                     (funcall stop))
                    (t
                     (pcase (map-elt event :event)
                       ('input-submitted
                        ;; A second submission, including a steer, changes the task.
                        (if (or request (not (equal prompt (map-elt data :prompt))))
                            (funcall stop)
                          (setq request (map-elt data :request))))
                       ('agent-message-chunk
                        (when (and request (memq request (map-elt state :active-requests))
                                   (stringp (map-elt data :text-chunk)))
                          (push (map-elt data :text-chunk) chunks)))
                       ('turn-complete
                        (funcall stop)
                        (when (and request (eq request (map-elt data :request))
                                   (equal (map-elt data :stop-reason) "end_turn"))
                          (if-let* ((goal (agent-shell-opencode--written-goal
                                           (mapconcat #'identity (nreverse chunks) ""))))
                              (agent-shell--prompt-queue-enqueue :prompt (concat "/goal " goal))
                            (message "%s: no usable objective between <goal> tags"
                                     (buffer-name buffer)))))
                       ((or 'turn-failed 'clean-up 'error 'init-started 'session-selected 'session-restored)
                        (funcall stop)))))))))
        (let (submitted)
          (unwind-protect
              (setq submitted (agent-shell-insert :shell-buffer buffer :text prompt
                                                  :submit t :no-focus t))
            (unless (and submitted request)
              (funcall stop))))))))

;;;###autoload
(defun agent-shell-opencode-delete-session ()
  "Permanently delete a saved OpenCode or DeepSeek session of this project.
Sessions open in a shell are not offered."
  (interactive)
  (let* ((state (agent-shell-opencode--shell-state))
         (buffer (map-elt state :buffer))
         (client (map-elt state :client))
         (fail (lambda (acp-error &rest _)
                 (message "OpenCode did not delete a session: %s"
                          (or (map-elt acp-error 'message) "unknown error")))))
    (with-current-buffer buffer
      (unless (agent-shell-initialized-p)
        (user-error "Starting agent, please wait"))
      (agent-shell--list-sessions
       :state state :buffer buffer
       :cwd (agent-shell--resolve-path (agent-shell-cwd))
       :on-failure fail
       :on-success
       (lambda (sessions)
         ;; Runs inside acp.el's response handler, which catches errors;
         ;; report user-facing refusals via `message' so they stay visible.
         (let* ((open (mapcar (lambda (shell)
                                (map-nested-elt (buffer-local-value 'agent-shell--state shell)
                                                '(:session :id)))
                              (agent-shell-buffers)))
                (choices (seq-keep (lambda (session)
                                     (when-let* ((id (map-elt session 'sessionId))
                                                 ((stringp id)) ((not (string-blank-p id)))
                                                 ((not (member id open))))
                                       (cons (format "%s  %s  %s"
                                                     (or (map-elt session 'title) "(untitled)")
                                                     (or (map-elt session 'updatedAt) "")
                                                     id)
                                             id)))
                                   sessions)))
           (if (not choices)
               (message "No saved sessions to delete")
             (let ((choice (completing-read "Delete session: " choices nil t)))
               (when (yes-or-no-p (format "Permanently delete %s? " choice))
                 (let ((id (cdr (assoc choice choices))))
                   ;; The list was taken before the confirmation.
                   (cond
                    ((not (and id (buffer-live-p buffer)
                               (eq state (buffer-local-value 'agent-shell--state buffer))
                               (eq client (map-elt state :client))))
                     (message "Session selection or shell changed. Nothing was deleted"))
                    ((seq-some (lambda (shell)
                                 (equal id (map-nested-elt
                                            (buffer-local-value 'agent-shell--state shell)
                                            '(:session :id))))
                               (agent-shell-buffers))
                     (message "That session is open in a shell"))
                    (t
                     (acp-send-request
                      :client client :buffer buffer
                      :request (acp-make-session-delete-request :session-id id)
                      :on-success (lambda (_) (message "Deleted %s" choice))
                      :on-failure fail)))))))))))))

;;;###autoload
(defun agent-shell-opencode-login ()
  "Sign in to a model provider through `opencode auth login' in a terminal.
Uses the command and environment of `agent-shell-opencode-acp-command'."
  (interactive)
  (when (file-remote-p default-directory)
    (user-error "Sign in from a terminal on the remote host"))
  (let* ((index (cl-position "acp" agent-shell-opencode-acp-command :test #'equal))
         (_ (unless (and index (> index 0))
              (user-error "`agent-shell-opencode-acp-command' does not run `opencode acp'")))
         (command (seq-take agent-shell-opencode-acp-command index))
         (process-environment
          (append (agent-shell--resolve-environment-variables
                   :environment-variables agent-shell-opencode-environment)
                  process-environment))
         (buffer (apply #'make-term "opencode login" (car command) nil
                        (append (cdr command) '("auth" "login")))))
    (with-current-buffer buffer
      (term-mode)
      (term-char-mode))
    (pop-to-buffer buffer)))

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
