;;; agent-shell-anthropic.el --- Anthropic agent configurations -*- lexical-binding: t; -*-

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
;; This file includes Anthropic-specific configurations.
;;

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'seq)
(require 'shell-maker)
(require 'acp)

(declare-function agent-shell--build-content-blocks "agent-shell")
(declare-function agent-shell--active-input-accepted "agent-shell")
(declare-function agent-shell--indent-string "agent-shell")
(declare-function agent-shell-welcome-message "agent-shell")
(declare-function agent-shell--make-acp-client "agent-shell")
(declare-function agent-shell-make-agent-config "agent-shell")
(autoload 'agent-shell-make-agent-config "agent-shell")
(declare-function agent-shell--dwim "agent-shell")
(declare-function agent-shell-anthropic-cli-make-client "agent-shell-anthropic-cli")
(declare-function agent-shell-anthropic-cli-handle-busy-prompt "agent-shell-anthropic-cli")
(autoload 'agent-shell-anthropic-cli-make-client "agent-shell-anthropic-cli")
(autoload 'agent-shell-anthropic-cli-handle-busy-prompt "agent-shell-anthropic-cli")
(autoload 'agent-shell-anthropic-cli-set-session-name "agent-shell-anthropic-cli")

(cl-defun agent-shell-anthropic-make-authentication (&key api-key login oauth)
  "Create anthropic authentication configuration.

API-KEY is the Anthropic API key string or a function returning one.
LOGIN when non-nil indicates to use login-based authentication.
OAUTH is an OAuth token string or a function returning one.

Only one of API-KEY, LOGIN, or OAUTH should be provided, never more than one."
  (when (and api-key login)
    (error "Cannot specify both :api-key and :login - choose one"))
  (when (and oauth login)
    (error "Cannot specify both :oauth and :login - choose one"))
  (when (and api-key oauth)
    (error "Cannot specify both :api-key and :oauth - choose one"))
  (unless (or api-key login oauth)
    (error "Must specify either :api-key, :login, or :oauth"))
  (cond
   (oauth `((:oauth . ,oauth)))
   (api-key `((:api-key . ,api-key)))
   (login `((:login . t)))))

(defcustom agent-shell-anthropic-authentication
  (agent-shell-anthropic-make-authentication :login t)
  "Configuration for Anthropic authentication.
For subscription/login (default):

  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))

For api key:

  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :api-key \"your-key\"))

  or

  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :api-key (lambda () ... )))

For OAuth token:

  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :oauth \"your-token\"))

  or

  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :oauth (lambda () ... )))"
  :type 'alist
  :group 'agent-shell)

(defcustom agent-shell-anthropic-default-model-id
  nil
  "Default Anthropic model ID.

Must be one of the model ID's displayed under \"Available models\"
when starting a new shell.

Can be set to either a string or a function that returns a string."
  :type '(choice (const nil) string function)
  :group 'agent-shell)

(defcustom agent-shell-anthropic-default-session-mode-id
  nil
  "Default Anthropic session mode ID.

Must be one of the mode ID's displayed under \"Available modes\"
when starting a new shell."
  :type '(choice (const nil) string)
  :group 'agent-shell)

(defcustom agent-shell-anthropic-claude-acp-command
  '("claude-agent-acp")
  "Command and parameters for the Anthropic Claude client.

The first element is the command name, and the rest are command parameters."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-anthropic-claude-acp-update-command
  '("sh" "-c" "set -e
echo \"claude-agent-acp version: $(claude-agent-acp --version)\"
npm install -g @agentclientprotocol/claude-agent-acp@latest
echo \"claude-agent-acp version: $(claude-agent-acp --version)\"
if command -v claude >/dev/null; then
  echo \"claude version: $(claude --version)\"
  claude update
  echo \"claude version: $(claude --version)\"
fi")
  "Command and parameters to update the Anthropic Claude client.

Run by `agent-shell-update-agent'.  The first element is the command
name, and the rest are command parameters.

The default script updates the client, then the standalone Claude Code
CLI when installed, printing their versions around each update.  The client
runs the CLI it bundles (unless CLAUDE_CODE_EXECUTABLE points it at
another), but the standalone one is commonly used to sign in."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-anthropic-claude-transport 'acp
  "How Agent Shell talks to Claude.

`acp' runs the claude-agent-acp adapter.  `cli' drives the installed
Claude Code command directly over its stream-json protocol, so the
shell works with whichever Claude Code version is installed; see
`agent-shell-anthropic-claude-cli-command'."
  :type '(choice (const :tag "ACP adapter (claude-agent-acp)" acp)
                 (const :tag "Installed Claude Code CLI" cli))
  :group 'agent-shell)

(defcustom agent-shell-anthropic-claude-cli-command
  '("claude")
  "Command and extra parameters for the Claude Code CLI transport.

The first element is the command name, and the rest are added after the
stream-json options Agent Shell supplies."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-anthropic-claude-environment
  nil
  "Environment variables for the Anthropic Claude client.

This should be a list of environment variables to be used when
starting the Claude client process.

A value given as a function is resolved each time the agent starts,
rather than when this variable is set.  See
`agent-shell-make-environment-variables'.

Example usage to set a custom Anthropic API base URL:

  (setq agent-shell-anthropic-claude-environment
        (`agent-shell-make-environment-variables'
         \"ANTHROPIC_BASE_URL\" \"https://api.moonshot.cn/anthropic/\"
         \"ANTHROPIC_MODEL\" \"moonshot-v1-auto\"))"
  :type '(repeat (choice (string :tag "NAME=VALUE")
                         (cons :tag "Resolved at agent start"
                               (string :tag "Name")
                               (function :tag "Value function"))))
  :group 'agent-shell)

(defun agent-shell-anthropic--notification-handler (args)
  "Return non-nil when the notification in ARGS needs no handling.

`_auth/status_update' is Claude's extension predating ACP's
`auth/status_update', which the agent sends alongside it."
  (equal (map-nested-elt args '(:acp-notification method))
         "_auth/status_update"))

(defun agent-shell-anthropic-make-claude-code-config ()
  "Create a Claude Agent configuration.

Returns an agent configuration alist using `agent-shell-make-agent-config'."
  (agent-shell-make-agent-config
   :identifier 'claude-code
   :mode-line-name "Claude"
   :buffer-name "Claude"
   :shell-prompt "Claude> "
   :shell-prompt-regexp "Claude> "
   :icon-name "claudecode.png"
   :welcome-function #'agent-shell-anthropic--claude-code-welcome-message
   :client-maker (lambda (buffer)
                   (agent-shell-anthropic-make-claude-client :buffer buffer))
   :default-model-id (lambda () (if (functionp agent-shell-anthropic-default-model-id)
                                    (funcall agent-shell-anthropic-default-model-id)
                                  agent-shell-anthropic-default-model-id))
   :default-session-mode-id (lambda () agent-shell-anthropic-default-session-mode-id)
   :busy-prompt-handler (if (eq agent-shell-anthropic-claude-transport 'cli)
                            #'agent-shell-anthropic-cli-handle-busy-prompt
                          #'agent-shell-anthropic--handle-busy-prompt)
   :session-name-handler (when (eq agent-shell-anthropic-claude-transport 'cli)
                           #'agent-shell-anthropic-cli-set-session-name)
   ;; Recent Claude models default `thinking.display' to "omitted", which
   ;; streams signature-only thinking blocks with no visible text.  Request
   ;; "summarized" so thinking is shown.  This is orthogonal to the effort /
   ;; thought level, which the agent advertises as a config option.
   :session-meta '((claudeCode
                    . ((options
                        . ((thinking
                            . ((type . "adaptive")
                               (display . "summarized"))))))))
   :notification-handler #'agent-shell-anthropic--notification-handler
   :install-instructions (if (eq agent-shell-anthropic-claude-transport 'cli)
                             "Install Claude Code and ensure `claude' is on PATH."
                           "See https://github.com/agentclientprotocol/claude-agent-acp for installation.")
   :update-command (lambda ()
                     (if (eq agent-shell-anthropic-claude-transport 'cli)
                         (list (or (car agent-shell-anthropic-claude-cli-command)
                                   (user-error "Set `agent-shell-anthropic-claude-cli-command' to update Claude Code"))
                               "update")
                       (or agent-shell-anthropic-claude-acp-update-command
                           (user-error "Set `agent-shell-anthropic-claude-acp-update-command' to update Claude"))))))

(defun agent-shell-anthropic--active-prompt-p (state)
  "Return non-nil when STATE has a Claude `session/prompt' in flight."
  (seq-find (lambda (request)
              (equal (map-elt request :method) "session/prompt"))
            (map-elt state :active-requests)))

(defun agent-shell-anthropic--handle-busy-prompt (event)
  "Send busy-prompt EVENT to Claude as active-turn steering."
  (when-let* ((state (map-elt event :state))
              ((agent-shell-anthropic--active-prompt-p state))
              (client (map-elt state :client))
              (session-id (map-nested-elt state '(:session :id)))
              (prompt (map-elt event :prompt))
              (fallback (map-elt event :fallback)))
    (condition-case nil
        (progn
          (acp-send-request
           :client client
           :request `((:method . "_session/steering")
                      (:params . ((sessionId . ,session-id)
                                  (prompt . ,(vconcat
                                              (agent-shell--build-content-blocks
                                               prompt)))
                                  (_meta . ((steering
                                             . ((idleBehavior
                                                 . "promptRequired"))))))))
           :buffer (map-elt state :buffer)
           :on-success (lambda (result)
                         (if (or (equal (map-elt result 'outcome) "promptRequired")
                                 (and (map-elt event :on-success)
                                      (not (equal (map-elt result 'outcome) "injected"))))
                             (funcall fallback)
                           (agent-shell--active-input-accepted event)
                           (when-let* ((on-success (map-elt event :on-success)))
                             (funcall on-success))))
           :on-failure (lambda (&rest _)
                         (funcall fallback)))
          t)
      (error nil))))

(defun agent-shell-anthropic-start-claude-code ()
  "Start an interactive Claude Agent shell."
  (interactive)
  (agent-shell--dwim :config (agent-shell-anthropic-make-claude-code-config)
                     :new-shell t))

(cl-defun agent-shell-anthropic-make-claude-client (&key buffer)
  "Create a Claude Agent ACP client with BUFFER as context.

See `agent-shell-anthropic-authentication' for authentication
and optionally `agent-shell-anthropic-claude-environment' for
additional environment variables."
  (unless buffer
    (error "Missing required argument: :buffer"))
  (when (and (boundp 'agent-shell-anthropic-key) agent-shell-anthropic-key)
    (user-error "Please migrate to use agent-shell-anthropic-authentication and eval (setq agent-shell-anthropic-key nil)"))
  (when (and (boundp 'agent-shell-anthropic-claude-command) agent-shell-anthropic-claude-command)
    (user-error "Please migrate to use agent-shell-anthropic-claude-acp-command and eval (setq agent-shell-anthropic-claude-command nil)"))
  (let ((env-vars-overrides (cond
                             ((map-elt agent-shell-anthropic-authentication :api-key)
                              (list (format "ANTHROPIC_API_KEY=%s"
                                            (agent-shell-anthropic-key))))
                             ((map-elt agent-shell-anthropic-authentication :login)
                              (list "ANTHROPIC_API_KEY="))
                             ((map-elt agent-shell-anthropic-authentication :oauth)
                              (list (format "CLAUDE_CODE_OAUTH_TOKEN=%s"
                                            (agent-shell-anthropic-oauth-token))))
                             (t
                              (error "Invalid authentication configuration")))))
    (pcase agent-shell-anthropic-claude-transport
      ('cli
       (agent-shell-anthropic-cli-make-client
        :command (car agent-shell-anthropic-claude-cli-command)
        :command-params (cdr agent-shell-anthropic-claude-cli-command)
        :environment-variables (append env-vars-overrides
                                       agent-shell-anthropic-claude-environment)
        :context-buffer buffer))
      ('acp
       (agent-shell--make-acp-client :command (car agent-shell-anthropic-claude-acp-command)
                                     :command-params (cdr agent-shell-anthropic-claude-acp-command)
                                     :environment-variables (append env-vars-overrides
                                                                    agent-shell-anthropic-claude-environment)
                                     :context-buffer buffer))
      (transport (error "Unsupported Claude transport: %s" transport)))))

(defun agent-shell-anthropic-key ()
  "Get the Anthropic API key."
  (cond ((stringp (map-elt agent-shell-anthropic-authentication :api-key))
         (map-elt agent-shell-anthropic-authentication :api-key))
        ((functionp (map-elt agent-shell-anthropic-authentication :api-key))
         (condition-case _err
             (funcall (map-elt agent-shell-anthropic-authentication :api-key))
           (error
            "Api key not found.  Check out `agent-shell-anthropic-authentication'")))
        (t
         nil)))

(defun agent-shell-anthropic-oauth-token ()
  "Get the Anthropic OAuth token."
  (cond ((stringp (map-elt agent-shell-anthropic-authentication :oauth))
         (map-elt agent-shell-anthropic-authentication :oauth))
        ((functionp (map-elt agent-shell-anthropic-authentication :oauth))
         (condition-case _err
             (funcall (map-elt agent-shell-anthropic-authentication :oauth))
           (error
            "OAuth token not found.  Check out `agent-shell-anthropic-authentication'")))
        (t
         nil)))

(defun agent-shell-anthropic--claude-code-welcome-message (config)
  "Return Claude Agent ASCII art as per own repo using `shell-maker' CONFIG."
  (let ((art (agent-shell--indent-string 4 (agent-shell-anthropic--claude-code-ascii-art)))
        (message (agent-shell-welcome-message config)))
    (concat "\n\n"
            art
            "\n\n"
            message)))

(defun agent-shell-anthropic--claude-code-ascii-art ()
  "Claude Agent ASCII art.

Generated by https://github.com/shinshin86/oh-my-logo."
  (let* ((is-dark (eq (frame-parameter nil 'background-mode) 'dark))
         (text (string-trim "
  ██████╗ ██╗       █████╗  ██╗   ██╗ ██████╗  ███████╗
 ██╔════╝ ██║      ██╔══██╗ ██║   ██║ ██╔══██╗ ██╔════╝
 ██║      ██║      ███████║ ██║   ██║ ██║  ██║ █████╗
 ██║      ██║      ██╔══██║ ██║   ██║ ██║  ██║ ██╔══╝
 ╚██████╗ ███████╗ ██║  ██║ ╚██████╔╝ ██████╔╝ ███████╗
  ╚═════╝ ╚══════╝ ╚═╝  ╚═╝  ╚═════╝  ╚═════╝  ╚══════╝
  ██████╗  ██████╗  ██████╗  ███████╗
 ██╔════╝ ██╔═══██╗ ██╔══██╗ ██╔════╝
 ██║      ██║   ██║ ██║  ██║ █████╗
 ██║      ██║   ██║ ██║  ██║ ██╔══╝
 ╚██████╗ ╚██████╔╝ ██████╔╝ ███████╗
  ╚═════╝  ╚═════╝  ╚═════╝  ╚══════╝
" "\n")))
    (propertize text 'font-lock-face (if is-dark
                                         '(:foreground "#d26043" :inherit fixed-pitch)
                                       '(:foreground "#b8431f" :inherit fixed-pitch)))))

(provide 'agent-shell-anthropic)

;;; agent-shell-anthropic.el ends here
