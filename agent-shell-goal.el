;;; agent-shell-goal.el --- Goals that an agent pursues by itself -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Christian Smith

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
;; Set a goal for the current session, or have the agent write one for
;; the work so far.  Codex sets goals through its app server.  Other
;; agents have a /goal command, which takes different controls in each.
;;

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-status-display)

(declare-function agent-shell--active-requests-p "agent-shell")
(declare-function agent-shell--dot-subdir "agent-shell")
(declare-function agent-shell--dot-subdir-in-repo "agent-shell")
(declare-function agent-shell--prompt-input "agent-shell")
(declare-function agent-shell--prompt-queue-enqueue "agent-shell-prompt-queue")
(declare-function agent-shell--resolve-path "agent-shell")
(declare-function agent-shell-anthropic-cli-client-p "agent-shell-anthropic-cli")
(declare-function agent-shell-codex-app-server--change-goal "agent-shell-codex-app-server")
(declare-function agent-shell-codex-app-server-client-p "agent-shell-codex-app-server")
(declare-function agent-shell-codex-app-server-goal "agent-shell-codex-app-server")
(declare-function agent-shell-cwd "agent-shell-project")
(declare-function agent-shell-initialized-p "agent-shell")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-opencode--background-work "agent-shell-opencode")
(declare-function agent-shell-opencode--shell-p "agent-shell-opencode")
(declare-function agent-shell-shell-buffer "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function shell-maker-busy "shell-maker")

(defvar agent-shell--state)
(defvar agent-shell-dot-subdir-function)

(defvar-local agent-shell-goal--stop-writing nil
  "Function that stops waiting for a goal the agent is writing, or nil.
Takes a reason to show, if any.")

(defun agent-shell-goal--agent ()
  "Return how the current shell's agent handles goals.
:actions lists what it supports.  :limit is the longest objective it
accepts, in UTF-16 units, if Agent Shell has to shorten longer ones.
Another agent's `/goal pause' could set the goal \"pause\", so only offer
controls known to work."
  (let ((client (map-elt agent-shell--state :client)))
    (cond
     ((and (fboundp 'agent-shell-codex-app-server-client-p)
           (agent-shell-codex-app-server-client-p client))
      ;; Its /goal turns on Persistent mode instead.
      '((:name . codex) (:limit . 4000)
        (:actions . ("set" "pause" "resume" "clear" "manage"))))
     ((or (and (fboundp 'agent-shell-anthropic-cli-client-p)
               (agent-shell-anthropic-cli-client-p client))
          (eq (map-nested-elt agent-shell--state '(:agent-config :identifier)) 'claude-code))
      '((:name . claude) (:limit . 8000) (:actions . ("set" "clear"))))
     ((and (fboundp 'agent-shell-opencode--shell-p)
           (agent-shell-opencode--shell-p agent-shell--state))
      ;; It shortens the request instead, which covers a typed /goal.
      '((:name . opencode) (:actions . ("set" "pause" "resume" "clear"))))
     (t '((:name . other) (:actions . ("set")))))))

(defun agent-shell-goal--shell-buffer ()
  "Return the shell buffer to change the goal of, or signal an error."
  (let ((buffer (agent-shell-shell-buffer :no-create t)))
    (unless (buffer-live-p buffer)
      (user-error "Select an agent shell"))
    buffer))

(defun agent-shell-goal--check (agent &optional prompting)
  "Signal an error unless the current shell's AGENT can change its goal now.
PROMPTING means that this takes a prompt, which needs an idle shell."
  (unless (agent-shell-initialized-p)
    (user-error "Starting agent, please wait"))
  (when (map-elt agent-shell--state :pending-restore)
    (user-error "Wait for the session change to end"))
  (unless (or (eq (map-elt agent :name) 'codex)
              (seq-some (lambda (command) (equal (map-elt command 'name) "goal"))
                        (map-elt agent-shell--state :available-commands)))
    (user-error "This agent has no /goal command"))
  (when prompting
    (when (or (shell-maker-busy)
              (map-elt agent-shell--state :opencode-interrupting))
      ;; Claude pursues its goal within one long turn.
      (user-error "Interrupt the current turn first, or wait for it to end"))
    (when (agent-shell--prompt-input)
      (user-error "Submit or clear the current draft first"))))

(cl-defun agent-shell-goal--fit (&key objective text limit)
  "Return TEXT, or its start and a file with OBJECTIVE if it exceeds LIMIT.
TEXT is OBJECTIVE as the agent counts it, and defaults to it.  LIMIT is
in UTF-16 units.  Agents repeat the goal as they pursue it, so the file
stays known after a compaction.  For example:

  Port the parser...

  => Port the ... [Cut short.  The complete objective is in the
     file /project/.agent-shell/goals/20261225-072337-120.md. ...]"
  (let ((text (or text objective))
        (size (lambda (string) (/ (length (encode-coding-string string 'utf-16le)) 2))))
    (if (<= (funcall size text) limit)
        text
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
             (room (- limit (funcall size note)))
             (start (if (> room 0)
                        (substring text 0 (min room (length text)))
                      (user-error "The goal file path exceeds the agent's limit")))
             (coding-system-for-write 'utf-8-unix))
        ;; Characters outside the basic plane take two units each.
        (while (> (funcall size start) room)
          (setq start (substring start 0 (- (/ (1+ (- (funcall size start) room)) 2)))))
        (write-region (concat objective "\n") nil file nil 'silent nil 'excl)
        (message "The agent limits a goal to %d characters, so the whole goal is in %s"
                 limit file)
        (concat start note)))))

;;;###autoload
(defun agent-shell-goal (action)
  "Set, pause, resume or clear the goal of the current session.
ACTION is \"pause\", \"resume\", \"clear\", \"manage\" or the objective to
pursue.  Agents support different actions (see `agent-shell-goal--agent').
An objective can have any length (see `agent-shell-goal--fit').  If it is
blank, have the agent write one with `agent-shell-write-goal'."
  (interactive
   (with-current-buffer (agent-shell-goal--shell-buffer)
     (let* ((agent (agent-shell-goal--agent))
            (_ (agent-shell-goal--check agent))
            (goal (agent-shell-status-display--goal))
            (actions (map-elt agent :actions))
            (default (pcase (map-elt goal :status) ("active" "pause") ("paused" "resume") (_ "set")))
            (choice (if (cdr actions)
                        (completing-read
                         (if-let* ((status (map-elt goal :status))) (format "Goal (%s): " status) "Goal: ")
                         actions nil t nil nil default)
                      "set")))
       (list (if (equal choice "set")
                 (read-string "Objective (empty to have the agent write it): ")
               choice)))))
  (if (string-blank-p action)
      (agent-shell-write-goal)
    (with-current-buffer (agent-shell-goal--shell-buffer)
      (let* ((agent (agent-shell-goal--agent))
             (codex (eq (map-elt agent :name) 'codex))
             (control (car (member action '("pause" "resume" "clear" "manage")))))
        (when (and control (not (member control (map-elt agent :actions))))
          (user-error "This agent cannot %s a goal" control))
        (agent-shell-goal--check agent (not codex))
        (cond
         ((equal control "manage") (call-interactively #'agent-shell-codex-app-server-goal))
         (codex (agent-shell-codex-app-server--change-goal
                 (or control (agent-shell-goal--fit :objective (string-trim action)
                                                    :limit (map-elt agent :limit)))
                 control))
         (t (agent-shell-insert
             :text (agent-shell-goal--command agent action control)
             :submit t :no-focus t :shell-buffer (current-buffer))))))))

(defun agent-shell-goal--command (agent action &optional control)
  "Return the prompt that has AGENT perform ACTION.
ACTION is an objective unless CONTROL is non-nil."
  (let ((limit (map-elt agent :limit)))
    (concat "/goal "
            (if (or control (not limit))
                action
              (agent-shell-goal--fit :objective (string-trim action) :limit limit)))))

;;; Goals written by the agent

(defconst agent-shell-goal--write-prompt
  "Write an ambitious goal for this effort. You will then pursue it unattended, turn after turn, until it is verifiably met.

State the outcome, the scope and constraints, and how to verify that it is complete. Include the context you need or name the files that hold it, because this conversation may be compacted. Keep to the scope and permissions I have given you. Prefer at most 4000 characters, but use more if something important would be lost.

Do not start on the goal in this turn, and do not set it with a tool. End your reply with the complete goal between <goal> and </goal> tags. It is set automatically when this turn ends."
  "Prompt with which `agent-shell-write-goal' asks for a goal.")

(defun agent-shell-goal--written (reply)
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
                           (or "pause" "resume" "clear" "stop" "off" "reset" "none" "cancel")
                           (* (any 34 39 #x201d #x2019 space)) string-end)
                       (downcase goal)))))
      goal)))

(defun agent-shell-goal--stop-writing (&optional reason)
  "Set no goal from the reply the current shell's agent is writing, if any.
Show REASON if given."
  (when agent-shell-goal--stop-writing
    (funcall agent-shell-goal--stop-writing reason)))

(defun agent-shell-goal--set-written (goal)
  "Have the current shell's agent pursue the GOAL that it wrote."
  (let ((agent (agent-shell-goal--agent)))
    (if (eq (map-elt agent :name) 'codex)
        (agent-shell-codex-app-server--change-goal
         (agent-shell-goal--fit :objective goal :limit (map-elt agent :limit)))
      (agent-shell--prompt-queue-enqueue :prompt (agent-shell-goal--command agent goal)))))

;;;###autoload
(defun agent-shell-write-goal (&optional focus)
  "Have the agent write a goal for the current work, then set it.
FOCUS says what the goal should cover, if not the conversation so far.
Steering or interrupting the turn in which the agent writes the goal
sets none."
  (interactive (list (read-string "What should the goal cover? (default: the work so far) ")))
  (let ((buffer (agent-shell-goal--shell-buffer))
        (prompt (concat agent-shell-goal--write-prompt
                        (unless (string-blank-p (or focus ""))
                          (concat "\n\nThe goal should cover: " (string-trim focus))))))
    (with-current-buffer buffer
      (agent-shell-goal--check (agent-shell-goal--agent) t)
      (let* ((state agent-shell--state)
             (client (map-elt state :client))
             (session (map-nested-elt state '(:session :id)))
             request chunks token
             (stop (lambda (&optional reason)
                     (when token
                       (agent-shell-unsubscribe :subscription token)
                       (setq token nil agent-shell-goal--stop-writing nil)
                       (when reason
                         (message "%s: %s, so no goal is set" (buffer-name buffer) reason))))))
        (when (or (not session) (agent-shell--active-requests-p state)
                  (agent-shell-status-display--goal-active-p)
                  ;; Codex reports turns that it started by itself here.
                  (map-elt client :codex-status)
                  (and (fboundp 'agent-shell-opencode--shell-p)
                       (agent-shell-opencode--shell-p state)
                       (agent-shell-opencode--background-work state nil)))
          (user-error "Wait for an idle session before asking for a goal"))
        (agent-shell-goal--stop-writing)
        (setq agent-shell-goal--stop-writing stop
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
                     (funcall stop "the session changed"))
                    (t
                     (pcase (map-elt event :event)
                       ('input-submitted
                        ;; A second submission, including a steer, changes the task.
                        (if (or request (not (equal prompt (map-elt data :prompt))))
                            (funcall stop "the turn got other input")
                          (setq request (map-elt data :request))))
                       ('agent-message-chunk
                        (when (and request (memq request (map-elt state :active-requests))
                                   (stringp (map-elt data :text-chunk)))
                          (push (map-elt data :text-chunk) chunks)))
                       ('turn-complete
                        (funcall stop)
                        (when (and request (eq request (map-elt data :request))
                                   (equal (map-elt data :stop-reason) "end_turn"))
                          (if-let* ((goal (agent-shell-goal--written
                                           (mapconcat #'identity (nreverse chunks) ""))))
                              (agent-shell-goal--set-written goal)
                            (message "%s: no usable objective between <goal> tags"
                                     (buffer-name buffer)))))
                       ((or 'turn-failed 'clean-up 'error 'init-started 'session-selected 'session-restored)
                        (funcall stop "the turn failed")))))))))
        (let (submitted)
          (unwind-protect
              (setq submitted (agent-shell-insert :shell-buffer buffer :text prompt
                                                  :submit t :no-focus t))
            (unless (and submitted request)
              (funcall stop))))))))

(provide 'agent-shell-goal)

;;; agent-shell-goal.el ends here
