;;; agent-shell-status-display.el --- Shell status colors and completion scrolling -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Christian Smith
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Color the mode-line name without changing buffer or session identity.

;;; Code:

(require 'map)
(require 'seq)
(require 'shell-maker)
(require 'agent-shell-faces)
(require 'tabulated-list)

(defvar agent-shell--state)
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell--permission-pending-p "agent-shell")
(declare-function agent-shell--cancel-idle-timer "agent-shell")
(declare-function agent-shell--sync-status "agent-shell")
(declare-function agent-shell--put-state "agent-shell")
(declare-function agent-shell--start-idle-timer "agent-shell")
(declare-function agent-shell-elicitation--pending-p "agent-shell-elicitation")
(declare-function agent-shell-elicitation-jump-to-latest-form "agent-shell-elicitation")
(declare-function agent-shell-jump-to-latest-permission-button-row "agent-shell")
(declare-function agent-shell--live-input-prompt-p "agent-shell-prompt")
(declare-function agent-shell-viewport--shell-buffer "agent-shell-viewport")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-anthropic-cli-background-work "agent-shell-anthropic-cli")
(declare-function agent-shell-anthropic-cli-client-p "agent-shell-anthropic-cli")
(declare-function agent-shell-codex-app-server-background-work "agent-shell-codex-app-server")
(declare-function agent-shell-codex-app-server-client-p "agent-shell-codex-app-server")

(defvar agent-shell-status-display--name-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'agent-shell-status-display--click)
    map)
  "Shared mouse binding for the mode-line agent name.")

(defcustom agent-shell-scroll-on-turn-end 'when-following
  "When to reveal the input prompt at the end of an agent turn.
`when-following' scrolls windows already following the buffer end before
completion rendering.  `always' scrolls every window displaying the shell.
Nil preserves all reading positions.  Never display a hidden shell or
select a different window.  Existing draft cursor positions are preserved."
  :type '(choice (const :tag "When following output" when-following)
                 (const :tag "Always" always)
                 (const :tag "Never" nil))
  :group 'agent-shell)

(defface agent-shell-status-active
  '((((class color) (background dark)) :foreground "DeepSkyBlue")
    (((class color) (background light)) :foreground "blue3")
    (t :inherit mode-line-buffer-id))
  "Agent name while the agent is working."
  :group 'agent-shell-faces)

(defcustom agent-shell-status-display-read-idle-seconds 30
  "Seconds without input after which a selected shell no longer counts as read.
A turn that ends in the selected window of a focused frame is seen at
once if Emacs was used within this many seconds; otherwise its shell
stays unread until its window is selected or used."
  :type 'number
  :group 'agent-shell)

(defvar-local agent-shell-status-display--unread nil
  "Non-nil when this shell's last turn ended unseen.")

(defvar agent-shell-status-display-unread-function #'always
  "Function that decides whether an ended turn counts as unseen.
It is called without arguments in the shell.  When it returns nil, for
example because the turn only answered another program, the shell shows as
idle.  Questions and failures always show.")

(defvar-local agent-shell-status-display--last-status nil
  "Display state the mode line last showed, to notice work ending.")

(defvar-local agent-shell-status-display--since nil
  "Time the shell entered its current display state.")

(defface agent-shell-status-seen
  '((((class color) (background dark)) :foreground "#8fbc8f")
    (((class color) (background light)) :foreground "#2e7d32")
    (t :inherit mode-line-buffer-id))
  "Agent name when the shell is ready and its last turn has been seen."
  :group 'agent-shell-faces)

(defface agent-shell-status-ready
  '((((class color) (background dark)) :foreground "white" :background "#165b33")
    (((class color) (background light)) :foreground "white" :background "#006b35")
    (t :inherit mode-line-buffer-id))
  "Agent name when a turn ended that has not been seen yet."
  :group 'agent-shell-faces)

(defface agent-shell-status-waiting
  '((((class color) (background dark)) :foreground "white" :background "#5b2c83")
    (((class color) (background light)) :foreground "white" :background "#6c3483")
    (t :inherit mode-line-buffer-id))
  "Agent name while the agent waits on background work or its own agents.
Claude shows it after a turn whose background tasks still run, Codex
during a turn that waits for its agents."
  :group 'agent-shell-faces)

(defface agent-shell-status-input
  '((((class color)) :foreground "#111111" :background "#f1c40f")
    (t :inherit mode-line-buffer-id))
  "Agent name when a question or approval needs an answer."
  :group 'agent-shell-faces)

(defface agent-shell-status-failed
  '((((class color)) :foreground "white" :background "#8b1a1a")
    (t :inherit mode-line-buffer-id))
  "Agent name after a failed turn, until the next submission."
  :group 'agent-shell-faces)

(defun agent-shell-status-display--question ()
  "Return an outstanding Codex question context, or nil."
  (when-let* ((questions (map-nested-elt agent-shell--state '(:client :async-questions))))
    (catch 'question
      (maphash (lambda (_id context)
                 (when (and (memq (map-elt context :status) '(pending answering))
                            (buffer-live-p (map-elt context :buffer)))
                   (throw 'question context)))
               questions)
      nil)))

(defun agent-shell-status-display--one-line (text)
  "Return the first line of TEXT with content, shortened when long."
  (let* ((lines (split-string (or text "") "[\n\r]+" t "[ \t]+"))
         (line (or (car lines) "")))
    (cond
     ((> (length line) 60) (concat (string-trim-right (substring line 0 57)) "..."))
     ((cdr lines) (concat line " ..."))
     (t line))))

(defun agent-shell-status-display--waiting (&optional busy)
  "Return one-line descriptions of work the agent waits on, or nil.
When BUSY, only work that blocks the running turn counts: Claude's
background tasks do not, while Codex waiting for its agents does."
  (mapcar #'agent-shell-status-display--one-line
          (agent-shell-status-display--background-work busy)))

(defun agent-shell-status-display--background-work (busy)
  "Return full descriptions of work the agent waits on, or nil.
BUSY is as in `agent-shell-status-display--waiting'."
  (let ((function (map-nested-elt agent-shell--state '(:agent-config :background-work-function)))
        (client (map-elt agent-shell--state :client)))
    (cond
     ((functionp function) (funcall function agent-shell--state busy))
     ((null client) nil)
     ((and (fboundp 'agent-shell-anthropic-cli-client-p)
           (agent-shell-anthropic-cli-client-p client))
      (unless busy (agent-shell-anthropic-cli-background-work client)))
     ((and (fboundp 'agent-shell-codex-app-server-client-p)
           (agent-shell-codex-app-server-client-p client))
      (agent-shell-codex-app-server-background-work client)))))

(defun agent-shell-status-display--goal ()
  "Return the current session's goal, or nil when none is known to be set.
The goal is an alist, for example:

  ((:session-id . \"ses_1\") (:status . \"active\")
   (:objective . \"Ship the release\") (:reason . nil))

Requires a live agent process, since a dead one cannot report changes."
  (when-let* ((goal (map-elt agent-shell--state :goal))
              ((map-elt goal :status))
              ((equal (map-elt goal :session-id)
                      (map-nested-elt agent-shell--state '(:session :id))))
              (process (map-nested-elt agent-shell--state '(:client :process)))
              ((process-live-p process)))
    goal))

(defun agent-shell-status-display--goal-active-p ()
  "Return non-nil while the agent pursues the current session's goal.
The agent then works between turns too."
  (equal (map-elt (agent-shell-status-display--goal) :status) "active"))

(defun agent-shell-status-display--set-goal (session-id goal)
  "Record GOAL, as reported by the agent for SESSION-ID.
GOAL is an alist of :status, :objective, :reason, :round and :max-rounds,
or nil once cleared.
A goal ending outside a turn counts as a turn ending."
  (when (equal session-id (map-nested-elt agent-shell--state '(:session :id)))
    (let ((was-active (agent-shell-status-display--goal-active-p)))
      (agent-shell--put-state agent-shell--state :goal
                              (cons (cons :session-id session-id) goal))
      (let ((active (agent-shell-status-display--goal-active-p))
            (blocked (or (agent-shell--permission-pending-p) (agent-shell-elicitation--pending-p))))
        (unless (eq active was-active)
          (agent-shell--sync-status))
        (cond
         ((and active (not was-active) (not blocked))
          (agent-shell--cancel-idle-timer))
         ((and was-active (not active) (not blocked) (not (shell-maker-busy)))
          (agent-shell-status-display--mark-unread)
          (agent-shell--start-idle-timer :event 'turn-complete))))
      (agent-shell-status-display--refresh))))

(defun agent-shell-status-display--refresh ()
  "Note this shell's current state, which hidden shells do not redisplay."
  (agent-shell-status-display--note-status (agent-shell-status-display--status))
  (force-mode-line-update))

(defun agent-shell-status-display--goal-label ()
  "Return the mode-line label of an unfinished goal, or nil.
For example, \" [goal]\" while active and \" [goal paused]\" once paused."
  (when-let* ((goal (agent-shell-status-display--goal))
              (status (map-elt goal :status))
              ((not (equal status "complete"))))
    (propertize (if (equal status "active")
                    " [goal]"
                  (format " [goal %s]" (replace-regexp-in-string "%" "%%" status t t)))
                'help-echo (string-join
                            (delq nil (list (concat "Goal " status)
                                            (when-let* ((round (map-elt goal :round))
                                                        (max (map-elt goal :max-rounds)))
                                              (format "Round %s of %s" round max))
                                            (map-elt goal :objective)
                                            (map-elt goal :reason)))
                            "\n"))))

(defun agent-shell-status-display--status ()
  "Return the display state, independently of work and clock accounting."
  (cond
   ((or (agent-shell-status-display--question)
        (eq (map-nested-elt agent-shell--state '(:client :codex-status)) 'input)
        (agent-shell--permission-pending-p)
        (agent-shell-elicitation--pending-p)) 'input)
   ((shell-maker-busy) (if (agent-shell-status-display--waiting t) 'waiting 'active))
   ((agent-shell-status-display--waiting)
    ;; Tasks that outlive a failed turn do not make up for it.  Codex can
    ;; start another turn by itself.
    (if (and (map-elt agent-shell--state :status-display-failed)
             (not (eq (map-nested-elt agent-shell--state '(:client :codex-status)) 'active)))
        'failed
      'waiting))
   ;; A saved goal can start a turn without a shell-maker prompt.
   ((map-nested-elt agent-shell--state '(:client :codex-status)))
   ((agent-shell-status-display--goal-active-p) 'active)
   ((map-elt agent-shell--state :status-display-failed) 'failed)
   ((map-elt agent-shell--state :init-finished)
    (if agent-shell-status-display--unread 'ready 'seen))
   (t 'active)))

(defun agent-shell-status-display--name ()
  "Return the color-only mode-line name, without renaming the buffer.
For example, display `Codex Agent @ app' as `Codex @ app'."
  (let* ((name (buffer-name))
         (status (agent-shell-status-display--note-status
                  (agent-shell-status-display--status)))
         (face (pcase status
                 ('active 'agent-shell-status-active)
                 ('ready 'agent-shell-status-ready)
                 ('seen 'agent-shell-status-seen)
                 ('waiting 'agent-shell-status-waiting)
                 ('input 'agent-shell-status-input)
                 ('failed 'agent-shell-status-failed))))
    (when (string-match "\\`Codex Agent\\( @.*\\|<[0-9]+>\\|\\)\\'" name)
      (setq name (concat "Codex" (match-string 1 name))))
    (let ((work (and (eq status 'waiting)
                     (agent-shell-status-display--waiting (shell-maker-busy)))))
      (concat
       (propertize (replace-regexp-in-string "%" "%%" name t t) 'face face
                   'help-echo (cond
                               (work (concat "Background work:\n- " (string-join work "\n- ")))
                               ((eq status 'ready)
                                "Turn ended and not seen yet; select the shell to mark it seen")
                               (t "Jump to the pending question or input prompt"))
                   'mouse-face 'mode-line-highlight
                   'local-map agent-shell-status-display--name-map)
       ;; Spelled out, so waiting reads without knowing the colors.
       (when work
         (format " [waiting %d]" (length work)))
       (agent-shell-status-display--goal-label)))))

(defun agent-shell-status-display--shell-of (buffer)
  "Return the shell BUFFER shows: itself, or the shell of its viewport."
  (cond ((not (buffer-live-p buffer)) nil)
        ((buffer-local-value 'agent-shell-status-display--unread buffer) buffer)
        ((fboundp 'agent-shell-viewport--shell-buffer)
         (agent-shell-viewport--shell-buffer buffer))))

(defun agent-shell-status-display--being-read-p ()
  "Return non-nil when the user is looking at the current shell right now.
That is its window, or its viewport's, is selected in a focused frame
and Emacs was used within `agent-shell-status-display-read-idle-seconds'."
  (let* ((window (selected-window))
         (shown (window-buffer window))
         (idle (current-idle-time)))
    (and (or (eq shown (current-buffer))
             (and (fboundp 'agent-shell-viewport--shell-buffer)
                  (eq (agent-shell-viewport--shell-buffer shown) (current-buffer))))
         (frame-focus-state (window-frame window))
         (or (null idle) (< (float-time idle) agent-shell-status-display-read-idle-seconds)))))

(defun agent-shell-status-display--mark-unread ()
  "Mark the current shell's ended turn unseen unless the user is reading it.
`agent-shell-status-display-unread-function' can keep it seen too."
  (setq agent-shell-status-display--unread
        (and (not (agent-shell-status-display--being-read-p))
             (funcall agent-shell-status-display-unread-function)
             t))
  (force-mode-line-update t))

(defun agent-shell-status-display--mark-read (&rest _)
  "Mark the shell in the selected window seen, if it had an unseen turn."
  (when-let* ((window (selected-window))
              ((frame-focus-state (window-frame window)))
              (shell (agent-shell-status-display--shell-of (window-buffer window)))
              ((buffer-local-value 'agent-shell-status-display--unread shell)))
    (with-current-buffer shell
      (setq agent-shell-status-display--unread nil))
    (force-mode-line-update t)))

(defun agent-shell-status-display--note-status (status)
  "Return STATUS, marking the shell unread when its background work ended.
An agent's own work after a turn ends without a turn of its own, so the
end of waiting counts as a turn ending."
  (let ((previous agent-shell-status-display--last-status))
    (unless (eq previous status)
      (setq agent-shell-status-display--since (current-time)))
    (setq agent-shell-status-display--last-status status)
    (if (and (eq previous 'waiting) (eq status 'seen)
             (not (agent-shell-status-display--being-read-p))
             (funcall agent-shell-status-display-unread-function))
        (progn (setq agent-shell-status-display--unread t)
               (setq agent-shell-status-display--last-status 'ready)
               'ready)
      status)))

(defun agent-shell-status-display--install-read-tracking ()
  "Install the global hooks that notice a shell being read."
  (add-hook 'post-command-hook #'agent-shell-status-display--mark-read)
  (add-hook 'window-selection-change-functions #'agent-shell-status-display--mark-read)
  (unless (advice-function-member-p #'agent-shell-status-display--mark-read
                                    after-focus-change-function)
    (add-function :after after-focus-change-function #'agent-shell-status-display--mark-read)))

(defun agent-shell-status-display--click (event)
  "Jump to the question or prompt in the window clicked by EVENT."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (when (window-live-p window)
      (select-window window)
      (agent-shell-jump-to-input))))

(defun agent-shell-jump-to-input ()
  "Jump to the pending question, approval, form, or input prompt."
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Use this command in an Agent Shell buffer"))
  (cond
   ((agent-shell-status-display--question)
    (pop-to-buffer (map-elt (agent-shell-status-display--question) :buffer)))
   ((agent-shell--permission-pending-p)
    (agent-shell-jump-to-latest-permission-button-row))
   ((agent-shell-elicitation--pending-p)
    (agent-shell-elicitation-jump-to-latest-form))
   (t (goto-char (point-max)) (recenter -1))))

(defun agent-shell-status-display--on-event (event)
  "Update display-only failure state after shell EVENT."
  (pcase (map-elt event :event)
    ('input-submitted
     (setq agent-shell-status-display--unread nil)
     (agent-shell-status-display--put :status-display-failed nil))
    ('turn-failed
     (agent-shell-status-display--mark-unread)
     (agent-shell-status-display--put :status-display-failed t))
    ('turn-complete
     (agent-shell-status-display--mark-unread)
     (agent-shell-status-display--put
      :status-display-failed
      (not (member (map-nested-elt event '(:data :stop-reason))
                   '("end_turn" "cancelled"))))))
  (when (memq (map-elt event :event)
              '(input-submitted turn-complete turn-failed permission-request
                permission-response elicitation-request elicitation-response init-finished))
    ;; Hidden shells redisplay no mode line, so note the change here.
    (ignore-errors
      (agent-shell-status-display--note-status (agent-shell-status-display--status)))
    (force-mode-line-update)))

(defun agent-shell-status-display--setup ()
  "Install display-only status without changing shell identity or events."
  (setq-local mode-line-buffer-identification
              '((:eval (agent-shell-status-display--name))))
  (agent-shell-status-display--install-read-tracking)
  (unless (map-elt agent-shell--state :status-display-subscription)
    (map-put! agent-shell--state :status-display-subscription
              (agent-shell-subscribe-to :shell-buffer (current-buffer)
                                        :on-event #'agent-shell-status-display--on-event))))

(defun agent-shell-status-display--put (key value)
  "Set KEY to VALUE in `agent-shell--state' when the state has that slot.
States are updated in place, which cannot add a slot; a state built
without status slots simply keeps no status."
  (when (assq key agent-shell--state)
    (map-put! agent-shell--state key value)))

(defun agent-shell-status-display--prepare-completion (&optional failed)
  "Remember following windows before rendering, recording FAILED if non-nil."
  (when failed (agent-shell-status-display--put :status-display-failed t))
  (save-restriction
    (widen)
    (agent-shell-status-display--put
     :completion-followers
     (cons t
           (seq-filter (lambda (window)
                         (and (= (window-point window) (point-max))
                              (pos-visible-in-window-p (point-max) window)))
                       (get-buffer-window-list (current-buffer) nil t))))))

(defun agent-shell-status-display--take-completion ()
  "Take ownership of the pending completion snapshot before finish hooks run."
  (let ((followers (map-elt agent-shell--state :completion-followers)))
    (when followers (agent-shell-status-display--put :completion-followers nil))
    followers))

(defun agent-shell-status-display--finish-completion (followers)
  "Reveal the settled prompt for FOLLOWERS without stealing focus.
Keep destinations outside the original buffer restriction inaccessible."
  (when followers
    (let ((minimum (point-min)) (maximum (point-max)))
      (save-restriction
        (widen)
        (dolist (window (pcase agent-shell-scroll-on-turn-end
                          ('always (get-buffer-window-list (current-buffer) nil t))
                          ('when-following (cdr followers))))
          (when (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
            (let* ((prompt-end (and (agent-shell--live-input-prompt-p comint-last-prompt)
                                    (marker-position (cdr comint-last-prompt))))
                   (destination (if (and prompt-end (>= (window-point window) prompt-end))
                                    (window-point window)
                                  (point-max))))
              (when (<= minimum destination maximum)
                (set-window-point window destination)
                (with-selected-window window (recenter -1))))))))))

(defconst agent-shell-status-display--labels
  '((input . "needs input") (failed . "failed") (ready . "finished, unseen")
    (waiting . "waiting") (active . "working") (seen . "idle"))
  "Overview label of each display state, most urgent first.")

(defun agent-shell-status-display--age (time)
  "Return how long ago TIME was, briefly, for example \"12m\"."
  (if (null time)
      ""
    (let ((seconds (float-time (time-subtract nil time))))
      (cond ((< seconds 60) (format "%ds" seconds))
            ((< seconds 3600) (format "%dm" (/ seconds 60)))
            ((< seconds 86400) (format "%dh" (/ seconds 3600)))
            (t (format "%dd" (/ seconds 86400)))))))

(defun agent-shell-status-display--overview-entries ()
  "Return `tabulated-list-entries' for every agent shell, most urgent first."
  (let ((rank (lambda (status)
                (or (seq-position (mapcar #'car agent-shell-status-display--labels) status) 99)))
        rows)
    (dolist (buffer (agent-shell-buffers))
      (with-current-buffer buffer
        (when-let* ((status (ignore-errors
                              (agent-shell-status-display--note-status
                               (agent-shell-status-display--status)))))
          (let ((face (intern (format "agent-shell-status-%s" status)))
                (details (pcase status
                           ('waiting (string-join (agent-shell-status-display--waiting
                                                   (shell-maker-busy))
                                                  "; "))
                           ('input "question, approval or form")
                           (_ ""))))
            (push (list buffer
                        (vector (buffer-name)
                                (propertize (alist-get status agent-shell-status-display--labels)
                                            'face face)
                                (agent-shell-status-display--age agent-shell-status-display--since)
                                (or details ""))
                        (funcall rank status)
                        agent-shell-status-display--since)
                  rows)))))
    (mapcar (lambda (row) (list (nth 0 row) (nth 1 row)))
            (sort rows (lambda (a b)
                         (if (= (nth 2 a) (nth 2 b))
                             (time-less-p (or (nth 3 b) 0) (or (nth 3 a) 0))
                           (< (nth 2 a) (nth 2 b))))))))

(defvar agent-shell-status-overview-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'agent-shell-status-overview-visit)
    map)
  "Keymap for `agent-shell-status-overview-mode'.")

(define-derived-mode agent-shell-status-overview-mode tabulated-list-mode "Agent Status"
  "List agent shells by what they need: input, review, waiting or nothing."
  (setq tabulated-list-format [("Shell" 40 t) ("State" 17 t) ("For" 5 nil) ("Details" 0 nil)]
        tabulated-list-padding 1)
  (add-hook 'tabulated-list-revert-hook
            (lambda () (setq tabulated-list-entries (agent-shell-status-display--overview-entries)))
            nil t)
  (tabulated-list-init-header))

(defun agent-shell-status-overview-visit ()
  "Visit the agent shell on this line in the overview's window."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id))
              ((buffer-live-p buffer)))
    (pop-to-buffer-same-window buffer)))

;;;###autoload
(defun agent-shell-status-overview ()
  "Show every agent shell in the selected window: state, for how long, and why.
Shells needing input come first, then failed and unseen finished
turns, then those waiting on background work, working, and idle."
  (interactive)
  (let ((buffer (get-buffer-create "*Agent Shell Status*")))
    (with-current-buffer buffer
      (agent-shell-status-overview-mode)
      (setq tabulated-list-entries (agent-shell-status-display--overview-entries))
      (tabulated-list-print))
    (pop-to-buffer-same-window buffer)))

(provide 'agent-shell-status-display)

;;; agent-shell-status-display.el ends here
