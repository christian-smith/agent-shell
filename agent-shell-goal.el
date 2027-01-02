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

(eval-when-compile (require 'cl-lib))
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

(defvar agent-shell-codex-app-server--goal-client)
(defvar agent-shell-opencode--view-state)

(defvar-local agent-shell-goal--stop-writing nil
  "Function that stops waiting for a goal the agent is writing, or nil.
Takes a reason to show, if any.")

(defconst agent-shell-goal--controls
  '("pause" "resume" "clear" "stop" "off" "reset" "none" "cancel")
  "Words that some agent's /goal takes as a control instead of an objective.")

(defun agent-shell-goal--agent ()
  "Return how the current shell's agent handles goals.
:actions lists what it supports.  :limit is the longest objective it
accepts, as measured by :size, if Agent Shell has to shorten longer
ones.  Another agent's `/goal pause' could set the goal \"pause\", so
only offer controls known to work.

Configurations derived from an adapter can have another identifier, but
keep its handlers."
  (let ((client (map-elt agent-shell--state :client))
        (config (map-elt agent-shell--state :agent-config)))
    (cond
     ((and (fboundp 'agent-shell-codex-app-server-client-p)
           (agent-shell-codex-app-server-client-p client))
      ;; Its /goal turns on Persistent mode instead.
      '((:name . codex) (:limit . 4000) (:size . length)
        (:actions . ("set" "pause" "resume" "clear" "manage"))))
     ((or (and (fboundp 'agent-shell-anthropic-cli-client-p)
               (agent-shell-anthropic-cli-client-p client))
          (eq (map-elt config :identifier) 'claude-code)
          (memq (map-elt config :busy-prompt-handler)
                '(agent-shell-anthropic--handle-busy-prompt
                  agent-shell-anthropic-cli-handle-busy-prompt)))
      '((:name . claude) (:limit . 8000) (:actions . ("set" "clear"))))
     ((and (fboundp 'agent-shell-opencode--shell-p)
           (agent-shell-opencode--shell-p agent-shell--state))
      ;; It shortens the request instead, which covers a typed /goal.
      '((:name . opencode) (:actions . ("set" "pause" "resume" "clear"))))
     (t '((:name . other) (:actions . ("set")))))))

(defun agent-shell-goal--target ()
  "Return the session whose goal to change from the current buffer.
Read it before prompting, since the session can change meanwhile."
  (let* ((view (cond
                ((bound-and-true-p agent-shell-opencode--view-state)
                 (cons t (map-elt agent-shell-opencode--view-state :buffer)))
                ((bound-and-true-p agent-shell-codex-app-server--goal-client)
                 (cons t (map-elt agent-shell-codex-app-server--goal-client :context-buffer)))))
         ;; A view of a closed shell must not select another one.
         (buffer (if view (cdr view) (agent-shell-shell-buffer :no-create t))))
    (unless (buffer-live-p buffer)
      (user-error "Select an agent shell"))
    (with-current-buffer buffer
      (let ((state agent-shell--state))
        (list (cons :buffer buffer) (cons :state state)
              (cons :client (map-elt state :client))
              (cons :session (map-nested-elt state '(:session :id))))))))

(defun agent-shell-goal--target-current-p (target)
  "Return non-nil while the shell of TARGET still has its session."
  (and (buffer-live-p (map-elt target :buffer))
       (with-current-buffer (map-elt target :buffer)
         (and (eq agent-shell--state (map-elt target :state))
              (map-elt target :session)
              (eq (map-elt target :client) (map-elt agent-shell--state :client))
              (equal (map-elt target :session) (map-nested-elt agent-shell--state '(:session :id)))
              (not (map-elt agent-shell--state :pending-restore))))))

(cl-defun agent-shell-goal--check (&key target agent prompting)
  "Signal an error unless AGENT can change the goal of TARGET now.
PROMPTING means that this takes a prompt, which needs an idle shell."
  (unless (agent-shell-initialized-p)
    (user-error "Starting agent, please wait"))
  (unless (agent-shell-goal--target-current-p target)
    (user-error "The session changed, so its goal was left alone"))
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

(defun agent-shell-goal--control-p (objective)
  "Return non-nil when OBJECTIVE, even if quoted, reads as a control."
  (member (string-trim (downcase objective)
                       (rx (+ (any 34 39 #x201c #x2018 space "\n")))
                       (rx (+ (any 34 39 #x201d #x2019 space "\n"))))
          agent-shell-goal--controls))

(defun agent-shell-goal--utf-16-size (string)
  "Return the length of STRING in UTF-16 units, as JavaScript counts it."
  (/ (length (encode-coding-string string 'utf-16le)) 2))

(cl-defun agent-shell-goal--fit (&key objective text limit size)
  "Return TEXT, or its start and a file with OBJECTIVE if over LIMIT.
TEXT is OBJECTIVE as the agent counts it, and defaults to it.  LIMIT is
in units of the function SIZE, by default UTF-16.  Agents repeat the
goal as they pursue it, so the file stays known after a compaction.
For example:

  Port the parser...

  => Port the ... [Cut short.  The complete objective is in the
     file /project/.agent-shell/goals/20261225-072337-120.md. ...]"
  (let ((text (or text objective))
        (size (or size #'agent-shell-goal--utf-16-size)))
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
        ;; A character can take two units.
        (while (> (funcall size start) room)
          (setq start (substring start 0 (- (/ (1+ (- (funcall size start) room)) 2)))))
        (write-region (concat objective "\n") nil file nil 'silent nil 'excl)
        (message "The agent limits a goal to %d characters, so the whole goal is in %s"
                 limit file)
        (concat start note)))))

;;;###autoload
(defun agent-shell-goal (action &optional objective target)
  "Set, pause, resume or clear the goal of the current session.
ACTION is \"set\", \"pause\", \"resume\", \"clear\" or \"manage\".  Agents
support different ones (see `agent-shell-goal--agent').  \"set\" pursues
OBJECTIVE, which can have any length (see `agent-shell-goal--fit').  If
it is blank, have the agent write one with `agent-shell-write-goal'.
TARGET is the session to change, by default that of the current buffer."
  ;; The command history would keep the whole state of the shell.
  (declare (interactive-args (target nil)))
  (interactive
   (let ((target (agent-shell-goal--target)))
     (with-current-buffer (map-elt target :buffer)
       (let* ((agent (agent-shell-goal--agent))
              (_ (agent-shell-goal--check :target target :agent agent))
              (status (map-elt (agent-shell-status-display--goal) :status))
              (actions (map-elt agent :actions))
              (action (if (cdr actions)
                          (completing-read
                           (if status (format "Goal (%s): " status) "Goal: ")
                           actions nil t nil nil
                           (pcase status ("active" "pause") ("paused" "resume") (_ "set")))
                        "set")))
         (list action
               (when (equal action "set")
                 (read-string "Objective (empty to have the agent write it): "))
               target)))))
  (let ((target (or target (agent-shell-goal--target))))
    (if (and (equal action "set") (string-blank-p (or objective "")))
        (agent-shell-write-goal nil target)
      (unless (buffer-live-p (map-elt target :buffer))
        (user-error "The shell was closed"))
      (with-current-buffer (map-elt target :buffer)
        (let* ((agent (agent-shell-goal--agent))
               (codex (eq (map-elt agent :name) 'codex)))
          (unless (member action (map-elt agent :actions))
            (user-error "This agent cannot %s a goal" action))
          (agent-shell-goal--check :target target :agent agent :prompting (not codex))
          (if (equal action "manage")
              (call-interactively #'agent-shell-codex-app-server-goal)
            ;; The user's own decision outranks a goal still being written.
            (agent-shell-goal--stop-writing "you changed the goal")
            (agent-shell-goal--perform
             :target target :agent agent :action action
             :objective (string-trim (or objective ""))
             :submit (lambda (prompt)
                       (agent-shell-insert :text prompt :submit t :no-focus t
                                           :shell-buffer (current-buffer))))))))))

(cl-defun agent-shell-goal--perform (&key target agent action objective submit)
  "Have AGENT perform ACTION on the goal of TARGET, whose shell is current.
Pass a slash command to SUBMIT, if the agent takes one.  OBJECTIVE is
the goal for the action \"set\"."
  (let* ((codex (eq (map-elt agent :name) 'codex))
         (set (equal action "set"))
         (limit (map-elt agent :limit))
         (fitted (when set
                   (when (and (not codex) (agent-shell-goal--control-p objective))
                     (user-error "The agent would not take \"%s\" as an objective" objective))
                   (if limit
                       (agent-shell-goal--fit
                        :objective objective :limit limit
                        :size (map-elt agent :size))
                     objective))))
    ;; Saving a long goal on another host can let the session change.
    (agent-shell-goal--check :target target :agent agent)
    (if codex
        (agent-shell-codex-app-server--change-goal action fitted)
      (funcall submit (concat "/goal " (or fitted action))))))

;;; Goals written by the agent

(defconst agent-shell-goal--write-prompt
  "Write an ambitious goal for this effort. You will then pursue it unattended, turn after turn, until it is verifiably met.

State the outcome, the scope and constraints, and how to verify that it is complete. Include the context you need or name the files that hold it, because this conversation may be compacted. Keep to the scope and permissions I have given you. Prefer at most 4000 characters, but use more if something important would be lost.

Do not start on the goal in this turn, and do not set it with a tool. End your reply with the complete goal between <goal> and </goal> tags, with nothing after them. It is set automatically when this turn ends."
  "Prompt with which `agent-shell-write-goal' asks for a goal.")

(defun agent-shell-goal--written (reply)
  "Return the goal in the <goal> tags that end REPLY, or nil.
Text after them can withdraw the goal.  Of several opening tags, only
one that alone starts a line is certain to be the start.  For example:

  \"Here it is: <goal>Ship it</goal>\" => \"Ship it\"
  \"<goal>Ship it</goal> Please wait.\" => nil"
  (when-let* ((text (string-trim-right reply))
              ((string-suffix-p "</goal>" text))
              (parts (split-string (string-remove-suffix "</goal>" text) "</goal>"))
              (openings (split-string (car (last parts)) "<goal>"))
              ((cdr openings))
              (start (if (= (length openings) 2) 1
                       (let ((starts (seq-filter
                                      (lambda (index)
                                        (string-match-p "\\(?:\\`\\|\n\\)[ \t]*\\'" (nth (1- index) openings)))
                                      (number-sequence 1 (1- (length openings))))))
                         (unless (cdr starts) (car starts)))))
              (goal (string-trim (string-join (nthcdr start openings) "<goal>")))
              ((not (string-empty-p goal)))
              ((not (agent-shell-goal--control-p goal))))
    goal))

(defun agent-shell-goal--stop-writing (&optional reason)
  "Set no goal from the reply the current shell's agent is writing, if any.
Show REASON if given."
  (when agent-shell-goal--stop-writing
    (funcall agent-shell-goal--stop-writing reason)))

(defun agent-shell-goal--set-written (target goal)
  "Have the agent of TARGET, whose shell is current, pursue the GOAL it wrote."
  (if (seq-some (lambda (prompt) (string-match-p "\\`[[:space:]]*/goal\\(?:[[:space:]]\\|\\'\\)" prompt))
                (map-elt agent-shell--state :pending-prompts))
      (message "%s: you queued a goal command, so the written goal is not set" (buffer-name))
    (condition-case err
        (agent-shell-goal--perform
         :target target :agent (agent-shell-goal--agent) :action "set" :objective goal
         :submit (lambda (prompt) (agent-shell--prompt-queue-enqueue :prompt prompt)))
      (error (message "%s: the written goal is not set: %s"
                      (buffer-name) (error-message-string err))))))

;;;###autoload
(defun agent-shell-write-goal (&optional focus target)
  "Have the agent write a goal for the current work, then set it.
FOCUS says what the goal should cover, if not the conversation so far.
TARGET is the session to change, by default that of the current buffer.
Steering or interrupting the turn in which the agent writes the goal, or
changing the goal meanwhile, sets none."
  ;; The command history would keep the whole state of the shell.
  (declare (interactive-args (target nil)))
  (interactive
   (let ((target (agent-shell-goal--target)))
     (list (read-string "What should the goal cover? (default: the work so far) ") target)))
  (let* ((target (or target (agent-shell-goal--target)))
         (buffer (map-elt target :buffer))
         (prompt (concat agent-shell-goal--write-prompt
                         (unless (string-blank-p (or focus ""))
                           (concat "\n\nThe goal should cover: " (string-trim focus))))))
    (unless (buffer-live-p buffer)
      (user-error "The shell was closed"))
    (with-current-buffer buffer
      (agent-shell-goal--check :target target :agent (agent-shell-goal--agent) :prompting t)
      (let* ((state (map-elt target :state))
             request chunks token
             (stop (lambda (&optional reason)
                     (when token
                       (agent-shell-unsubscribe :subscription token)
                       (setq token nil agent-shell-goal--stop-writing nil)
                       (when reason
                         (message "%s: %s, so no goal is set" (buffer-name buffer) reason))))))
        (when (or (agent-shell--active-requests-p state)
                  (agent-shell-status-display--goal-active-p)
                  ;; Codex reports turns that it started by itself here.
                  (map-nested-elt state '(:client :codex-status))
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
                    ((not (and token (agent-shell-goal--target-current-p target)))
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
                              (agent-shell-goal--set-written target goal)
                            (message "%s: the reply did not end with a goal in <goal> tags, so none is set"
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
