;;; agent-shell-antigravity.el --- Antigravity agent configurations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 tycho garen <garen@tychoish.com>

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
;; This file includes Google Antigravity-specific configurations.
;;
;; Antigravity's CLI ("agy") includes an ACP server via "agy acp".
;; See https://antigravity.google/docs/ide/extensions/acp
;;

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'shell-maker)
(require 'acp)

(declare-function agent-shell--indent-string "agent-shell")
(declare-function agent-shell-welcome-message "agent-shell")
(declare-function agent-shell--make-acp-client "agent-shell")
(declare-function agent-shell-make-agent-config "agent-shell")
(autoload 'agent-shell-make-agent-config "agent-shell")
(declare-function agent-shell--dwim "agent-shell")
(declare-function agent-shell--active-input-accepted "agent-shell")
(declare-function agent-shell--build-content-blocks "agent-shell")
(declare-function agent-shell--prompt-content-blocks "agent-shell")
(declare-function agent-shell--expand-truncated-regions "agent-shell")
(declare-function agent-shell--permission-pending-p "agent-shell")
(declare-function agent-shell-elicitation--pending-p "agent-shell-elicitation")
(declare-function agent-shell--prompt-queue-process-next "agent-shell-prompt-queue")
(declare-function shell-maker-busy "shell-maker")

(defcustom agent-shell-antigravity-acp-command
  '("agy" "acp")
  "Command and parameters for the Antigravity ACP server.

The first element is the command name, and the rest are command
parameters.  Set the command to an absolute path if \"agy\" isn't on
variable `exec-path'."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-antigravity-environment
  nil
  "Environment variables for the Antigravity ACP server.

This should be a list of environment variables to be used when
starting the Antigravity agent process.

A value given as a function is resolved each time the agent starts,
rather than when this variable is set.  See
`agent-shell-make-environment-variables'."
  :type '(repeat (choice (string :tag "NAME=VALUE")
                         (cons :tag "Resolved at agent start"
                               (string :tag "Name")
                               (function :tag "Value function"))))
  :group 'agent-shell)

(cl-defun agent-shell-antigravity-make-authentication (&key login api-key agent-platform none)
  "Create Antigravity authentication configuration.

LOGIN when non-nil indicates to use unified Google account authentication
for personal and Gemini Enterprise accounts (oauth-personal).
API-KEY is the Gemini API key string or function that returns it.
AGENT-PLATFORM when non-nil indicates to use Gemini Enterprise Agent
Platform authentication.
NONE when non-nil indicates no authentication method is used (when
authentication is managed externally).

Only one of LOGIN, API-KEY, AGENT-PLATFORM, or NONE should be provided."
  (when (> (seq-count #'identity (list login api-key agent-platform none)) 1)
    (error "Cannot specify multiple authentication methods - choose one"))
  (cond
   (api-key `((:api-key . ,api-key)))
   (agent-platform `((:agent-platform . t)))
   (none `((:none . t)))
   (t `((:login . t)))))

(defcustom agent-shell-antigravity-authentication
  (agent-shell-antigravity-make-authentication :login t)
  "Configuration for Antigravity authentication.

For login-based authentication (personal or Gemini Enterprise account):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :login t))

For API key (string):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :api-key \"your-key\"))

For API key (function):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :api-key (lambda () ...)))

For Gemini Enterprise Agent Platform authentication:

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :agent-platform t))

For no authentication (when managed externally):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :none t))"
  :type 'alist
  :group 'agent-shell)

(defun agent-shell-antigravity-key ()
  "Get the Gemini API key."
  (cond ((stringp (map-elt agent-shell-antigravity-authentication :api-key))
         (map-elt agent-shell-antigravity-authentication :api-key))
        ((functionp (map-elt agent-shell-antigravity-authentication :api-key))
         (condition-case _err
             (funcall (map-elt agent-shell-antigravity-authentication :api-key))
           (error
            (error "Gemini API key not found.  Check out `agent-shell-antigravity-authentication'"))))
        (t
         nil)))

(defcustom agent-shell-antigravity-default-config-options
  nil
  "Default Antigravity config options, applied at session start.

An alist of (OPTION . VALUE).  Both are the ids listed under
\"Available config options\" when starting a new shell, so whatever
Antigravity advertises can be set here without further `agent-shell'
changes.  OPTION also accepts the ACP category names (\"model\",
\"mode\") for options carrying one.

For example:

  (setq agent-shell-antigravity-default-config-options
        \\='((\"model\" . \"gemini-2.5-pro\")
          (\"mode\" . \"auto\")))

Options are applied in the order listed.  An option or value
Antigravity does not offer is reported and skipped."
  :type '(alist :key-type string :value-type string)
  :group 'agent-shell)

(defun agent-shell-antigravity-make-agent-config ()
  "Create an Antigravity agent configuration.

Returns an agent configuration alist using `agent-shell-make-agent-config'."
  (agent-shell-make-agent-config
   :identifier 'antigravity
   :mode-line-name "Antigravity"
   :buffer-name "Antigravity"
   :shell-prompt "Antigravity> "
   :shell-prompt-regexp "Antigravity> "
   :welcome-function #'agent-shell-antigravity--welcome-message
   :icon-name "antigravity.png"
   :needs-authentication (not (map-elt agent-shell-antigravity-authentication :none))
   :authenticate-request-maker #'agent-shell-antigravity--authenticate-request
   :client-maker (lambda (buffer)
                   (agent-shell-antigravity-make-client :buffer buffer))
   :default-config-options (lambda () agent-shell-antigravity-default-config-options)
   ;; Antigravity steers a prompt sent during a turn into that turn, and
   ;; asks its questions with elicitation forms.
   :busy-prompt-handler #'agent-shell-antigravity--handle-busy-prompt
   :install-instructions "See https://antigravity.google/docs/ide/extensions/acp for installation."))

(defvar agent-shell-antigravity--unconfirmed-steers (make-hash-table :test #'eq :weakness 'key)
  "Clients with a steer sent but not yet joined to the running turn.")

(defun agent-shell-antigravity--active-prompt (client session-id)
  "Return CLIENT's newest in-flight `session/prompt' entry for SESSION-ID, or nil."
  (seq-some (lambda (pending)
              (let ((request (map-elt (cdr pending) :request)))
                (and (equal (map-elt request 'method) "session/prompt")
                     (equal (map-nested-elt request '(params sessionId)) session-id)
                     (cdr pending))))
            (map-elt client :pending-requests)))

(defun agent-shell-antigravity--detached-p (result)
  "Return non-nil when RESULT answers a prompt that a newer one took over.
Antigravity ends such a prompt with `end_turn' and no usage, while a
turn that really ended reports its usage."
  (and (equal (map-elt result 'stopReason) "end_turn")
       (not (map-elt result 'usage))))

(defun agent-shell-antigravity--content-blocks (buffer prompt)
  "Return ACP content blocks for PROMPT typed in shell BUFFER."
  (with-current-buffer buffer
    (condition-case nil
        (agent-shell--prompt-content-blocks (agent-shell--expand-truncated-regions prompt))
      (error (agent-shell--build-content-blocks prompt)))))

(defun agent-shell-antigravity--handle-busy-prompt (event)
  "Steer busy-prompt EVENT into Antigravity's running turn.

Antigravity attaches a `session/prompt' sent during a turn to that
turn: it answers the running prompt at once, without usage, and the new
one when the turn ends.  So the running prompt's callbacks move to the
new prompt, and the shell stays busy until the turn really ends.

Return non-nil when the prompt was sent.  It is accepted once the
running prompt detaches or the new one completes.  A refused prompt is
queued for the next turn, or submitted at once if the turn has ended,
unless the turn was cancelled.  One steer is in flight at a time, and
none while a permission or form waits for the user."
  (when-let* ((state (map-elt event :state))
              (client (map-elt state :client))
              (buffer (map-elt state :buffer))
              ((buffer-live-p buffer))
              (session-id (map-nested-elt state '(:session :id)))
              (prompt (map-elt event :prompt))
              ((stringp prompt))
              ((not (string-empty-p (string-trim prompt))))
              (fallback (map-elt event :fallback))
              ((not (gethash client agent-shell-antigravity--unconfirmed-steers)))
              ((not (with-current-buffer buffer
                      (or (agent-shell--permission-pending-p)
                          (agent-shell-elicitation--pending-p)))))
              (running (agent-shell-antigravity--active-prompt client session-id)))
    (let* ((on-success (map-elt running :on-success))
           (on-failure (map-elt running :on-failure))
           (accepted nil)
           ;; How the running prompt ended, when it did not detach:
           ;; (success RESULT) or (failure ERROR RAW).
           (outcome nil)
           (accept (lambda ()
                     (remhash client agent-shell-antigravity--unconfirmed-steers)
                     (unless accepted
                       (setq accepted t)
                       (agent-shell--active-input-accepted event)
                       (when-let* ((callback (map-elt event :on-success)))
                         (funcall callback)))))
           (refuse (lambda ()
                     (remhash client agent-shell-antigravity--unconfirmed-steers)
                     (unless (and (eq (car outcome) 'success)
                                  (equal (map-elt (cadr outcome) 'stopReason) "cancelled"))
                       (funcall fallback)
                       (when (and (buffer-live-p buffer)
                                  (not (with-current-buffer buffer (shell-maker-busy))))
                         (with-current-buffer buffer
                           (agent-shell--prompt-queue-process-next))))))
           (finish-running (lambda ()
                             (pcase outcome
                               (`(success ,result) (when on-success (funcall on-success result)))
                               (`(failure ,error ,raw) (when on-failure (funcall on-failure error raw))))))
           (blocks (agent-shell-antigravity--content-blocks buffer prompt))
           (steer-success (lambda (result)
                            (funcall accept)
                            (when on-success (funcall on-success result)))))
      (puthash client t agent-shell-antigravity--unconfirmed-steers)
      ;; The running prompt now ends with the steered one, unless it ended
      ;; on its own before the steer joined it.
      (map-put! running :on-success
                (lambda (result)
                  (if (agent-shell-antigravity--detached-p result)
                      (funcall accept)
                    (setq outcome (list 'success result)))))
      (map-put! running :on-failure
                (lambda (error raw) (setq outcome (list 'failure error raw))))
      (condition-case nil
          (progn
            (acp-send-request
             :client client
             :request `((:method . "session/prompt")
                        (:params . ((sessionId . ,session-id)
                                    (prompt . ,(vconcat blocks)))))
             :buffer buffer
             :on-success steer-success
             :on-failure (lambda (error raw)
                           (cond
                            (accepted (when on-failure (funcall on-failure error raw)))
                            ;; The running prompt ended first: report how.
                            (outcome (funcall finish-running) (funcall refuse))
                            ;; Still running: it keeps its own callbacks.
                            (t (map-put! running :on-success on-success)
                               (map-put! running :on-failure on-failure)
                               (funcall refuse)))))
            t)
        (error
         ;; ACP registers requests before writing them to the process.
         (map-put! client :pending-requests
                   (seq-remove (lambda (pending)
                                 (eq (map-elt (cdr pending) :on-success) steer-success))
                               (map-elt client :pending-requests)))
         (remhash client agent-shell-antigravity--unconfirmed-steers)
         (map-put! running :on-success on-success)
         (map-put! running :on-failure on-failure)
         ;; The running prompt can end while the steer is being written.
         (funcall finish-running)
         nil)))))

(defun agent-shell-antigravity--authenticate-request ()
  "Return the `authenticate' request for the configured method.

Method resolution follows `agent-shell-antigravity-authentication'."
  ;; TODO: Save authentication methods from initialization and resolve
  ;; :method-id to :method which came from the agent.
  (cond ((map-elt agent-shell-antigravity-authentication :api-key)
         (acp-make-authenticate-request
          :method-id "gemini-api-key"
          :method '((id . "gemini-api-key")
                    (name . "Gemini API key")
                    (description . "Use an API key with Gemini Developer API"))))
        ((map-elt agent-shell-antigravity-authentication :agent-platform)
         (acp-make-authenticate-request
          :method-id "agent-platform"
          :method '((id . "agent-platform")
                    (name . "Gemini Enterprise Agent Platform")
                    (description . "Use Gemini Enterprise Agent Platform (formerly Vertex AI)"))))
        ((map-elt agent-shell-antigravity-authentication :none)
         nil)
        (t
         (acp-make-authenticate-request
          :method-id "oauth-personal"
          :method '((id . "oauth-personal")
                    (name . "Continue with Google")
                    (description . "Log in with your Google account"))))))

;;;###autoload
(defun agent-shell-antigravity-start-agent ()
  "Start an interactive Antigravity agent shell."
  (interactive)
  (agent-shell--dwim :config (agent-shell-antigravity-make-agent-config)
                     :new-shell t))

(defun agent-shell-antigravity--system-prompt-to-meta (request)
  "Return session REQUEST with its `systemPrompt' moved where Antigravity reads it.
Antigravity appends `_meta.antigravity.systemPrompt.append' to its own
system prompt rather than taking the standard `systemPrompt' param."
  (let ((params (map-elt request :params)))
    (if-let* (((member (map-elt request :method) '("session/new" "session/load" "session/resume" "session/fork")))
              (system-prompt (map-elt params 'systemPrompt))
              (text (mapconcat (lambda (block) (or (map-elt block 'text) ""))
                               (map-elt system-prompt 'content) "\n\n")))
        (let* ((meta (map-elt params '_meta))
               (antigravity (map-elt meta 'antigravity)))
          (map-insert request :params
                      (map-insert (map-delete (copy-alist params) 'systemPrompt)
                                  '_meta
                                  (map-insert (copy-alist meta) 'antigravity
                                              (map-insert (copy-alist antigravity) 'systemPrompt
                                                          (map-insert (copy-alist (map-elt antigravity 'systemPrompt))
                                                                      'append text))))))
      request)))

(cl-defun agent-shell-antigravity-make-client (&key buffer)
  "Create an Antigravity ACP client with BUFFER as context.

Uses `agent-shell-antigravity-authentication' for authentication configuration."
  (unless buffer
    (error "Missing required argument: :buffer"))
  (let* ((client (agent-shell--make-acp-client :command (car agent-shell-antigravity-acp-command)
					       :command-params (cdr agent-shell-antigravity-acp-command)
					       :environment-variables (append (when-let* ((api-key (agent-shell-antigravity-key)))
										(list (format "GEMINI_API_KEY=%s" api-key)))
									      agent-shell-antigravity-environment)
					       :context-buffer buffer))
         (decorator (map-elt client :outgoing-request-decorator)))
    ;; Antigravity takes the system prompt in `_meta', composed with any
    ;; decorator the user configured.
    (map-put! client :outgoing-request-decorator
              (lambda (request)
                (agent-shell-antigravity--system-prompt-to-meta
                 (if decorator (funcall decorator request) request))))
    client))

(defun agent-shell-antigravity--welcome-message (config)
  "Return Antigravity ASCII art using `shell-maker' CONFIG."
  (let ((art (agent-shell--indent-string 4 (agent-shell-antigravity--ascii-art)))
        (message (agent-shell-welcome-message config)))
    (concat "\n\n"
            art
            "\n\n"
            message)))

(defun agent-shell-antigravity--ascii-art ()
  "Antigravity ASCII art."
  (let* ((is-dark (eq (frame-parameter nil 'background-mode) 'dark))
         (text (string-trim "
 █████╗ ███╗   ██╗████████╗██╗
██╔══██╗████╗  ██║╚══██╔══╝██║
███████║██╔██╗ ██║   ██║   ██║
██╔══██║██║╚██╗██║   ██║   ██║
██║  ██║██║ ╚████║   ██║   ██║
╚═╝  ╚═╝╚═╝  ╚═══╝   ╚═╝   ╚═╝
 ██████╗ ██████╗  █████╗ ██╗   ██╗██╗████████╗██╗   ██╗
██╔════╝ ██╔══██╗██╔══██╗██║   ██║██║╚══██╔══╝╚██╗ ██╔╝
██║  ███╗██████╔╝███████║██║   ██║██║   ██║    ╚████╔╝
██║   ██║██╔══██╗██╔══██║╚██╗ ██╔╝██║   ██║     ╚██╔╝
╚██████╔╝██║  ██║██║  ██║ ╚████╔╝ ██║   ██║      ██║
 ╚═════╝ ╚═╝  ╚═╝╚═╝  ╚═╝  ╚═══╝  ╚═╝   ╚═╝      ╚═╝
" "\n")))
    (propertize text 'font-lock-face (if is-dark
                                         '(:foreground "#8E75FF" :inherit fixed-pitch)
                                       '(:foreground "#5B3FD9" :inherit fixed-pitch)))))

(provide 'agent-shell-antigravity)

;;; agent-shell-antigravity.el ends here
