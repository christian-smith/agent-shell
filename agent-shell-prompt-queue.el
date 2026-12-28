;;; agent-shell-prompt-queue.el --- Prompt queueing for agent-shell. -*- lexical-binding: t; -*-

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
;; Queue prompts while an `agent-shell' is busy and manage the pending
;; queue (submit, view, resume, remove).
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(require 'map)
(require 'json)
(require 'ring)
(require 'agent-shell-faces)
(require 'agent-shell-prompt)
(require 'cl-lib)

(declare-function agent-shell-goal--stop-writing "agent-shell-goal")
(declare-function agent-shell-codex-app-server-local-command "agent-shell-codex-app-server")
(declare-function agent-shell-codex-app-server-client-p "agent-shell-codex-app-server")
(declare-function agent-shell--insert-to-shell-buffer "agent-shell")
(declare-function agent-shell--expand-truncated-regions "agent-shell")
(declare-function agent-shell--update-fragment "agent-shell")
(declare-function agent-shell--shell-buffer "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell--display-buffer "agent-shell")
(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell--echo "agent-shell")
(declare-function agent-shell-status "agent-shell")
(declare-function agent-shell-steering-supported-p "agent-shell")
(declare-function agent-shell-experimental--send-steering "agent-shell-experimental")
(declare-function agent-shell-completion--setup-minibuffer "agent-shell-completion")
(declare-function shell-maker-busy "shell-maker")
(declare-function yas-minor-mode "yasnippet")

(defvar agent-shell--state)
(defvar comint-input-ring)
(defvar yas-extra-modes)
(defvar agent-shell-a2a--dispatch-buffer)

;; The queueing commands were renamed to the `agent-shell-prompt-queue'
;; namespace.  A package upgrade reloads this file into a running session
;; (see `package--reload-previously-loaded'), which redefines the new
;; names but leaves the old ones bound to stale definitions.  Unbind them
;; so they no longer show up in `M-x' or run outdated code.
;; TODO: Remove after 2026-08-28.
(dolist (command '(agent-shell-queue-request
                   agent-shell-resume-pending-requests
                   agent-shell-remove-pending-request))
  (fmakunbound command))

(defun agent-shell--prompt-queue-migrate ()
  "Migrate the obsolete `:pending-requests' state key to `:pending-prompts'.

Preserves queued prompts in live shells created before the key was
renamed (e.g. across a mid-session package upgrade).

TODO: Remove after 2026-08-28."
  (when (and (assq :pending-requests agent-shell--state)
             (not (assq :pending-prompts agent-shell--state)))
    (nconc agent-shell--state
           (list (cons :pending-prompts
                       (map-elt agent-shell--state :pending-requests))))))

(defcustom agent-shell-prompt-queue-merge t
  "Whether queued prompts are sent together as a single prompt.

Prompts queued while a turn runs are typically follow-ups to the same
instruction.  When non-nil, they are joined (separated by blank lines)
and sent as one turn.  Commands always run separately, in order.
When nil, prompts are sent one turn each, in the order they were queued."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-prompt-queue-persist nil
  "Keep unsent user prompts in private files under `user-emacs-directory'.
Queues are local to a provider, working directory and session.  The
files contain plain text, including the full text of pasted excerpts.
Steers, gateway messages and attempts already sent are never saved.
On reopening the session use `agent-shell-prompt-queue-edit',
`agent-shell-prompt-queue-remove' or `agent-shell-prompt-queue-resume'.
Restored prompts stay paused until you explicitly resume them."
  :type 'boolean
  :group 'agent-shell)

(defvar-local agent-shell--prompt-queue-saved nil
  "Pair of the session file and the exact queue entries saved in it.")

(defvar-local agent-shell--prompt-queue-session nil
  "The live session's ID cell and its value when the queue was attached.")

(defvar-local agent-shell--prompt-queue-paused nil
  "Non-nil while the queue awaits explicit resumption.")

(defun agent-shell--prompt-queue-file (&optional session-id)
  "Return the local file for SESSION-ID or this shell's confirmed session."
  (when-let* ((id (or session-id (map-nested-elt agent-shell--state '(:session :id))))
              ((stringp id)) ((not (string-empty-p id)))
              (provider (map-nested-elt agent-shell--state '(:agent-config :identifier))))
    (let ((key (json-serialize (vector (format "%s" provider) default-directory id))))
      (expand-file-name
       (concat "agent-shell/queues/" (secure-hash 'sha256 (encode-coding-string key 'utf-8)) ".json")
       user-emacs-directory))))

(defun agent-shell--prompt-queue-load (file)
  "Return the vector of plain text prompts saved in FILE."
  (when (or (file-remote-p file) (file-symlink-p file))
    (error "Expected a local queue file"))
  (if (not (file-exists-p file)) []
    (unless (and (file-regular-p file) (= (file-modes file) #o600)
                 (equal (file-attribute-user-id (file-attributes file)) (user-uid)))
      (error "Expected a private queue file: %s" file))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents file))
      (let ((entries (json-parse-string (buffer-string))))
        (unless (and (vectorp entries)
                     (seq-every-p (lambda (s) (and (stringp s) (not (string-blank-p s)))) entries))
          (error "Invalid prompt queue: %s" file))
        entries))))

(defun agent-shell--prompt-queue-text (prompts)
  "Return PROMPTS as plain strings without display properties."
  (vconcat (mapcar (lambda (s) (substring-no-properties (agent-shell--expand-truncated-regions s)))
                   prompts)))

(defun agent-shell--prompt-queue-locked (file old operation)
  "Run OPERATION while FILE is locked and still holds OLD prompts."
  (let ((dir (file-name-directory file))
        (create-lockfiles t))
    (when (file-remote-p file) (error "Expected a local queue file"))
    (unless (file-directory-p dir)
      (make-directory dir t)
      (set-file-modes dir #o700))
    (when (file-locked-p file) (user-error "Prompt queue is in use"))
    (lock-file file)
    (unwind-protect
        (progn
          (unless (eq t (file-locked-p file)) (error "Could not lock prompt queue"))
          ;; Another shell may already have sent or edited this queue.
          (unless (equal (agent-shell--prompt-queue-load file)
                         (agent-shell--prompt-queue-text old))
            (user-error "Prompt queue changed in another shell"))
          (funcall operation))
      (unlock-file file))))

(defun agent-shell--prompt-queue-write (file old new)
  "Replace OLD prompts with NEW in FILE before allowing submission."
  (agent-shell--prompt-queue-locked
   file old
   (lambda ()
     (if (not new)
         (delete-file file)
       (let ((temp (make-temp-file (expand-file-name ".queue-" (file-name-directory file))))
             (coding-system-for-write 'utf-8-unix))
         (unwind-protect
             (progn
               (set-file-modes temp #o600)
               (write-region (json-serialize (agent-shell--prompt-queue-text new)) nil temp nil 'silent)
               (rename-file temp file t)
               (setq temp nil))
           (when temp (delete-file temp))))))))

(defun agent-shell--prompt-queue-attach ()
  "Remember which session owns this buffer's pending prompts."
  (let ((cell (assq :id (map-elt agent-shell--state :session))))
    (setq agent-shell--prompt-queue-session
          (and (stringp (cdr cell)) (not (string-empty-p (cdr cell)))
               (cons cell (cdr cell))))))

(defun agent-shell--prompt-queue-follow (file)
  "Move the queue to FILE only for an in-place session ID change."
  (let ((previous (car agent-shell--prompt-queue-saved))
        (owner agent-shell--prompt-queue-session))
    ;; A live /clear mutates the ID.  Selecting or reopening a session
    ;; installs a fresh record, even if the transport client is reused.
    (unless (and file owner
                 (eq (car owner) (assq :id (map-elt agent-shell--state :session)))
                 (equal previous (agent-shell--prompt-queue-file (cdr owner))))
      (user-error "The queued prompts belong to another session"))
    ;; Move before retiring any entry.  A crash must never leave two
    ;; recoverable copies, and neither another writer nor a stale shell
    ;; can replace the destination.
    (agent-shell--prompt-queue-locked
     previous (cdr agent-shell--prompt-queue-saved)
     (lambda ()
       (agent-shell--prompt-queue-locked file nil (lambda () (rename-file previous file)))))
    (setcar agent-shell--prompt-queue-saved file)
    (agent-shell--prompt-queue-attach)))

(defun agent-shell--prompt-queue-replace (pending &optional remember)
  "Set PENDING prompts, saving only previously saved entries and REMEMBER.
Each queued string is distinct, even when two prompts have identical text."
  (let ((inhibit-quit t))
    (when (or agent-shell--prompt-queue-saved
              (and agent-shell-prompt-queue-persist remember))
      (let* ((file (agent-shell--prompt-queue-file))
             (previous (car agent-shell--prompt-queue-saved))
             (old (cdr agent-shell--prompt-queue-saved))
             (new (seq-filter (lambda (s) (or (eq s remember) (memq s old))) pending)))
        (when (and previous (not (equal file previous)))
          (agent-shell--prompt-queue-follow file))
        ;; Until an ID is known the early prompts exist only in memory.
        (when (and file (not (equal-including-properties (and previous old) new)))
          (agent-shell--prompt-queue-write file (and previous old) new))
        (setq agent-shell--prompt-queue-saved (and new (cons file new)))))
    (when agent-shell-prompt-queue-persist (agent-shell--prompt-queue-attach))
    (map-put! agent-shell--state :pending-prompts pending)
    (unless pending (setq agent-shell--prompt-queue-paused nil))))

(defun agent-shell--prompt-queue-sync ()
  "Follow a live session change even when automatic sending is paused."
  (when (and agent-shell--prompt-queue-saved
             (not (equal (cdr agent-shell--prompt-queue-session)
                         (map-nested-elt agent-shell--state '(:session :id)))))
    (condition-case err
        (agent-shell--prompt-queue-replace (map-elt agent-shell--state :pending-prompts))
      (error
       (setq agent-shell--prompt-queue-paused t)
       (message "Queue paused: %s" (error-message-string err))))))

(defun agent-shell--prompt-queue-restore ()
  "Attach saved user prompts to the initialized session, paused."
  (when-let* ((file (and agent-shell-prompt-queue-persist (agent-shell--prompt-queue-file))))
    (when-let* ((previous (or (car agent-shell--prompt-queue-saved)
                              (and agent-shell--prompt-queue-session
                                   (agent-shell--prompt-queue-file
                                    (cdr agent-shell--prompt-queue-session)))))
                ((not (equal file previous))))
      ;; Leave the old file with its session.  Some entries (e.g.
      ;; steering fallbacks) may only exist in this buffer.
      (when-let* ((pending (map-elt agent-shell--state :pending-prompts)))
        (let ((interprogram-cut-function nil))
          (kill-new (string-join (append (agent-shell--prompt-queue-text pending) nil) "\n\n")))
        (message "Session changed. Previous queued prompts copied to the kill ring"))
      (setq agent-shell--prompt-queue-saved nil agent-shell--prompt-queue-paused nil)
      (map-put! agent-shell--state :pending-prompts nil))
    (agent-shell--prompt-queue-attach)
    (unless (equal file (car agent-shell--prompt-queue-saved))
      (let* ((restored (append (agent-shell--prompt-queue-load file) nil))
             (pending (map-elt agent-shell--state :pending-prompts))
             (early (cdr agent-shell--prompt-queue-saved)))
        ;; A first turn can get follow-ups before a session ID is assigned.
        (when early (agent-shell--prompt-queue-write file restored (append restored early)))
        (when (or early restored)
          (setq agent-shell--prompt-queue-saved (cons file (append restored early)))
          (map-put! agent-shell--state :pending-prompts (append restored pending))
          (when restored
            (setq agent-shell--prompt-queue-paused t)
            (agent-shell--prompt-queue-display)))))))

(defun agent-shell--local-command-p (prompt)
  "Return non-nil if PROMPT controls this shell without starting a model turn."
  (and (fboundp 'agent-shell-codex-app-server-local-command)
       (agent-shell-codex-app-server-local-command (map-elt agent-shell--state :client) prompt)))

(defun agent-shell--runs-alone-p (prompt)
  "Return non-nil if PROMPT is a command, which other text would change.
Merged after another prompt, a slash command is only text; merged before
one, it takes that prompt as its arguments.
Codex local commands are commands only when bare, so an advertised Codex
name with further text stays ordinary input and may merge."
  (or (agent-shell--local-command-p prompt)
      (and (not (and (fboundp 'agent-shell-codex-app-server-client-p)
                     (agent-shell-codex-app-server-client-p
                      (map-elt agent-shell--state :client))))
           (string-match (rx string-start (* (any space "\n\r")) "/" (group (+ (not (any space "\n\r"))))) prompt)
           (let ((name (match-string 1 prompt)))
             (seq-some (lambda (command) (equal (map-elt command 'name) name))
                       (map-elt agent-shell--state :available-commands))))))

(cl-defun agent-shell--prompt-queue-process-next ()
  "Submit the next pending prompt, or all of them merged into one.

With `agent-shell-prompt-queue-merge' merge adjacent prompts up to
the next command.  Submit a command by itself so that it takes effect
before later prompts.  Otherwise take just the first.

For example, given:

  :pending-prompts (\"just the filenames\" \"sorted by size\")

submits:

  just the filenames

  sorted by size

and leaves :pending-prompts empty.  With merging off, submits
\"just the filenames\" and leaves (\"sorted by size\") pending."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (agent-shell--prompt-queue-migrate)
  (when-let* (((not agent-shell--prompt-queue-paused))
              (pending (map-elt agent-shell--state :pending-prompts))
              (count (if agent-shell-prompt-queue-merge
                         (max 1 (or (cl-position-if #'agent-shell--runs-alone-p pending)
                                    (length pending)))
                       1)))
    (let ((state agent-shell--state)
          (persisted agent-shell--prompt-queue-saved)
          (request (map-elt agent-shell--state :request-count))
          submitted)
      ;; Dequeue before submission, which can finish synchronously.
      (condition-case err
          (agent-shell--prompt-queue-replace (seq-drop pending count))
        (error
         (setq agent-shell--prompt-queue-paused t)
         (message "Queue paused: %s" (error-message-string err))
         (cl-return-from agent-shell--prompt-queue-process-next nil)))
      (unwind-protect
          (progn
            (agent-shell--submit-preserving-draft (string-join (seq-take pending count) "\n\n"))
            (setq submitted t))
        ;; Once retired from disk a delivery may be uncertain, even
        ;; without a new request count.  Never put it back on disk.
        (when (and (not submitted) (not persisted)
                   (equal request (map-elt state :request-count)))
          (map-put! state :pending-prompts
                    (append (seq-take pending count) (map-elt state :pending-prompts))))))))

(defun agent-shell--submit-preserving-draft (prompt)
  "Submit PROMPT without including or trimming a persistent input draft."
  (let* ((start (agent-shell--prompt-input-start))
         (draft (and start (< start (point-max)) (buffer-substring start (point-max))))
         (offset (and draft (>= (point) start) (- (point) start))))
    (when draft (delete-region start (point-max)))
    (unwind-protect
        (agent-shell--insert-to-shell-buffer :shell-buffer (current-buffer)
                                             :text prompt :submit t :no-focus t)
      (when draft
        (goto-char (point-max))
        (let ((new-start (point)))
          (insert draft)
          (when offset (goto-char (+ new-start offset))))))))

(defun agent-shell--prompt-queue-summary ()
  "Return the pending prompts as a numbered list, headed by their count.

Each prompt is shown by its first line, truncated to 80 columns.

For example, given:

  :pending-prompts (\"just the filenames\" \"sorted by size\")

returns:

  Pending prompts: 2

    1: \"just the filenames\"
    2: \"sorted by size\""
  (agent-shell--prompt-queue-migrate)
  (format "Pending prompts: %d

%s"
          (seq-length (map-elt agent-shell--state :pending-prompts))
          (mapconcat
           (lambda (idx-prompt)
             (let ((idx (cdr idx-prompt))
                   (first-line (car (split-string
                                     (substring-no-properties (car idx-prompt))
                                     "\n" t))))
               (format "  %d: \"%s\""
                       (1+ idx)
                       (truncate-string-to-width first-line 80 nil nil "..."))))
           (seq-map-indexed #'cons (map-elt agent-shell--state :pending-prompts))
           "\n")))

(cl-defun agent-shell--prompt-queue-display (&key skip-summary)
  "Display how to manage pending prompts in the shell buffer, if any.

Lists the pending prompts (see `agent-shell--prompt-queue-summary') ahead
of the commands to resume or remove them, unless SKIP-SUMMARY is non-nil
because the user has just seen that list elsewhere."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (agent-shell--prompt-queue-migrate)
  (unless (seq-empty-p (map-elt agent-shell--state :pending-prompts))
    (agent-shell--update-fragment
     :state (agent-shell--state)
     :block-id (format "%s-pending-prompts"
                       (map-elt (agent-shell--state) :request-count))
     :body (concat (when agent-shell--prompt-queue-paused "Queue paused\n")
                   (unless skip-summary
                     (concat (agent-shell--prompt-queue-summary) "\n\n"))
                   "Edit: M-x agent-shell-prompt-queue-edit
Resume: M-x agent-shell-prompt-queue-resume
Remove: M-x agent-shell-prompt-queue-remove
")
     :create-new t
     :above-last-prompt (not (shell-maker-busy)))))

(cl-defun agent-shell--prompt-queue-echo (&key active-prompt pending-prompts)
  "Message the in-progress prompt and PENDING-PROMPTS to the echo area.

ACTIVE-PROMPT is the prompt currently running, or nil if none.

PENDING-PROMPTS is a list of pending prompt strings, in the same form as
the :pending-prompts entry in variable `agent-shell--state'.

Each prompt is shown on a single line, prefixed by a status column
\(\"active\" or \"queued\"), and truncated to fit the frame width so it
never wraps.

For example, given:

  :active-prompt \"Find that nasty bug\"
  :pending-prompts (\"Next prompt text\" \"Second prompt\")

messages:

  active  Find that nasty bug
  queued  Next prompt text
  queued  Second prompt"
  (if (and (not active-prompt) (seq-empty-p pending-prompts))
      (agent-shell--echo "No pending prompts")
    (let ((available (- (frame-width) 8)))
      (agent-shell--echo
       "%s"
       (mapconcat
        (lambda (row)
          (concat
           (propertize (string-pad (map-elt row :status) 6)
                       'face (map-elt row :face))
           "  "
           (truncate-string-to-width
            (or (car (split-string
                      (substring-no-properties (map-elt row :prompt))
                      "\n" t)) "")
            available nil nil t)))
        (append
         (when active-prompt
           (list `((:status . "active")
                   (:face . success)
                   (:prompt . ,active-prompt))))
         (seq-map (lambda (prompt)
                    `((:status . "queued")
                      (:face . agent-shell-secondary)
                      (:prompt . ,prompt)))
                  pending-prompts))
        "\n")))))

(cl-defun agent-shell--prompt-queue-enqueue (&key prompt remember)
  "Add PROMPT to the pending prompts queue and echo the resulting queue.
REMEMBER marks an explicit user queue operation, never a steering fallback.

The running prompt (the most recent `comint-input-ring' entry) is shown
as \"active\" and the queued prompts, PROMPT included, as \"queued\".

Signals a `user-error' when PROMPT is blank, as there is nothing to send."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (when (string-empty-p (string-trim prompt))
    (user-error "No prompt given"))
  (agent-shell--prompt-queue-migrate)
  (let ((entry (copy-sequence prompt)))
    (agent-shell--prompt-queue-replace
     (append (map-elt agent-shell--state :pending-prompts) (list entry))
     (and remember agent-shell-prompt-queue-persist
          (not (eq (current-buffer) (bound-and-true-p agent-shell-a2a--dispatch-buffer)))
          entry)))
  (agent-shell--prompt-queue-echo
   :active-prompt (when (and (bound-and-true-p comint-input-ring)
                             (not (ring-empty-p comint-input-ring)))
                    (ring-ref comint-input-ring 0))
   :pending-prompts (map-elt agent-shell--state :pending-prompts)))

(defun agent-shell--prompt-queue-handle-busy (prompt)
  "Let the current agent handle busy PROMPT, returning non-nil if claimed.

The optional agent handler receives `:state', `:prompt', and a
`:fallback' function.  Calling the fallback adds PROMPT to the normal
next-turn queue, which preserves the input when an in-flight protocol
request loses a race with turn completion.  A handler that queued the
input itself returns `queued'."
  (when-let* ((handler (map-nested-elt agent-shell--state
                                       '(:agent-config :busy-prompt-handler)))
              ((functionp handler)))
    (let ((buffer (current-buffer))
          fallback-called)
      ;; Even input that arrives too late to steer the turn changes the task.
      (agent-shell-goal--stop-writing "the turn got other input")
      (let ((fallback (lambda ()
                        (unless fallback-called
                          (setq fallback-called t)
                          (when (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (agent-shell--prompt-queue-enqueue
                               :prompt prompt)))))))
        (condition-case err
            (let ((handled (funcall handler
                                    `((:state . ,agent-shell--state)
                                      (:prompt . ,prompt)
                                      (:fallback . ,fallback)))))
              (cond
               (fallback-called t)
               (handled
                (unless (eq handled 'queued)
                  (agent-shell--echo "Sent to active turn"))
                t)))
          (error
           (unless fallback-called
             (message "Active-turn input failed: %s"
                      (error-message-string err)))
           fallback-called))))))

(defvar agent-shell-prompt-queue-setup-minibuffer-functions nil
  "Abnormal hook run while reading a queued prompt from the minibuffer.

Each function is called with a single alist containing:

  :shell-buffer - the shell the prompt is bound for

and runs with the minibuffer current, so it can decorate or extend the
prompt the way that shell renders its own.  The shell is carried rather
than looked up: it is resolved for the project, so it need not be the
buffer the minibuffer was entered from.")

(defun agent-shell--prompt-queue-setup-yasnippet (event)
  "Enable the shell's Yasnippet tables for queued-prompt EVENT.

EVENT identifies the source shell through `:shell-buffer'.  Leave the
minibuffer unchanged when Yasnippet is unavailable."
  (when-let* (((fboundp 'yas-minor-mode))
              (shell-buffer (map-elt event :shell-buffer))
              ((buffer-live-p shell-buffer)))
    (let ((shell-modes
           (with-current-buffer shell-buffer
             (cons major-mode
                   (when (boundp 'yas-extra-modes) yas-extra-modes)))))
      (setq-local yas-extra-modes
                  (delete-dups
                   (append shell-modes
                           (when (boundp 'yas-extra-modes) yas-extra-modes))))
      (yas-minor-mode 1))))

(defun agent-shell--prompt-queue-setup-newline (_event)
  "Bind Shift-Return to insert a newline in a queued-prompt minibuffer."
  (use-local-map (copy-keymap (current-local-map)))
  (keymap-set (current-local-map) "S-<return>" #'newline))

(add-hook 'agent-shell-prompt-queue-setup-minibuffer-functions
          #'agent-shell--prompt-queue-setup-yasnippet)
(add-hook 'agent-shell-prompt-queue-setup-minibuffer-functions
          #'agent-shell--prompt-queue-setup-newline)

(cl-defun agent-shell--prompt-queue-read (&key initial)
  "Read a queue prompt from the minibuffer.

When INITIAL is non-nil, prefill the minibuffer with it and leave
point at the end (ready to type below the prefill).

While reading, @ completes project files and / completes available
agent commands when the agent has reported them."
  (let ((shell-buffer (current-buffer)))
    (minibuffer-with-setup-hook
        (lambda ()
          (run-hook-with-args 'agent-shell-prompt-queue-setup-minibuffer-functions
                              `((:shell-buffer . ,shell-buffer)))
          (when initial
            (insert initial)))
      (read-string (or (map-nested-elt (agent-shell--state) '(:agent-config :shell-prompt))
                       "Enqueue prompt: ")))))

(defun agent-shell-prompt-steer (&optional prompt)
  "Steer PROMPT into the turn the agent is currently running.

Unlike `agent-shell-prompt-queue', the prompt reaches the agent while
it's already working on a submitted prompt, so it can change course
instead of finishing first.  Signals a `user-error' when a turn is running
and the agent cannot steer -- use `agent-shell-prompt-queue' for that one.

With no turn running there is nothing to steer into, so PROMPT is simply
submitted and starts the next turn.

Steering is not additive: an agent that interrupts what it is generating
may drop the instruction it was working on, so what the agent was already
doing can be lost.  Whether that happens is the agent's choice, not ours.

When the agent declines the steer, the running turn is interrupted rather
than left to carry on in a direction you believe you already corrected.

Steering a shell awaiting a permission answer asks for confirmation
first: no implementation defines what an agent does with a prompt
injected while a tool sits on that question, and a declined steer
interrupts the turn, which rejects that permission along with it.

While reading, @ completes project files and / completes available agent
commands when the agent has reported them."
  (interactive)
  (with-current-buffer (agent-shell--shell-buffer :no-create t)
    (if (not (shell-maker-busy))
        ;; No turn to join, so submit PROMPT as usual.
        (progn
          (setq prompt (or prompt (agent-shell--prompt-queue-read)))
          (when (string-empty-p (string-trim prompt))
            (user-error "No prompt given"))
          (agent-shell--insert-to-shell-buffer :text prompt :submit t :no-focus t))
      ;; Refused before reading so it costs no typing.  Support is settled at
      ;; initialize time and cannot change while the prompt is written.
      (unless (agent-shell-steering-supported-p)
        (user-error "This agent does not support steering"))
      (when (eq (agent-shell-status) 'blocked)
        (unless (y-or-n-p
                 "Shell is pending user action (Steering may cancel work).  Steer anyway?")
          (user-error "Steering cancelled")))
      (setq prompt (or prompt (agent-shell--prompt-queue-read)))
      (when (string-empty-p (string-trim prompt))
        (user-error "No prompt given"))
      (agent-shell--send-steering prompt))))

(defun agent-shell--send-steering (prompt)
  "Send PROMPT through the current agent's steering implementation."
  (if (functionp (map-nested-elt agent-shell--state
                                '(:agent-config :busy-prompt-handler)))
      (unless (agent-shell--prompt-queue-handle-busy prompt)
        (user-error "The agent could not accept active-turn input"))
    (agent-shell-experimental--send-steering
     :state (agent-shell--state)
     :prompt prompt)))

(defcustom agent-shell-busy-submit-default-function
  #'agent-shell-busy-submit-queue
  "Function deciding what submitting while the agent is working does.

Called with one argument, the prompt string.  Applies wherever a prompt
is submitted mid-turn: the shell prompt and the viewport's compose
buffer alike.

`agent-shell-busy-submit-override-function' is what
\\[agent-shell-submit-override] reaches for instead, so setting one of
these to each function makes both available without choosing."
  :type '(choice (const :tag "Queue until the turn ends" agent-shell-busy-submit-queue)
                 (const :tag "Steer into the running turn" agent-shell-busy-submit-steer)
                 (function :tag "Custom function"))
  :group 'agent-shell)

(defcustom agent-shell-busy-submit-override-function
  #'agent-shell-busy-submit-steer
  "Function \\[agent-shell-submit-override] submits through.

Called with one argument, the prompt string, and only when the agent is
working.  Overrides `agent-shell-busy-submit-default-function' for that
one submission.

Reached from both surfaces: \\[agent-shell-submit-override] at the shell
prompt, and \\[agent-shell-viewport-compose-send-override] in the
viewport's compose buffer, which keeps its own prefix for keeping that
buffer open."
  :type '(choice (const :tag "Queue until the turn ends" agent-shell-busy-submit-queue)
                 (const :tag "Steer into the running turn" agent-shell-busy-submit-steer)
                 (function :tag "Custom function"))
  :group 'agent-shell)

(defun agent-shell-busy-submit-queue (prompt)
  "Queue PROMPT and send it when the running turn ends.

One of the functions `agent-shell-busy-submit-default-function' and
`agent-shell-busy-submit-override-function' choose between."
  (agent-shell--prompt-queue-enqueue :prompt prompt :remember t))

(defun agent-shell-busy-submit-steer (prompt)
  "Hand PROMPT to the running turn so the agent can change course.

One of the functions `agent-shell-busy-submit-default-function' and
`agent-shell-busy-submit-override-function' choose between.

Queues PROMPT instead when the agent cannot steer, which not all can
\(see `agent-shell-steering-supported-p'), so choosing this does not mean
an error every turn.  `agent-shell-prompt-steer' is the command that
refuses outright.

Steering is not additive: see `agent-shell-prompt-steer' for what the
agent may drop in order to change course."
  (if (agent-shell-steering-supported-p)
      (agent-shell--send-steering prompt)
    (agent-shell--prompt-queue-enqueue :prompt prompt)))

(cl-defun agent-shell--busy-submit (&key prompt override)
  "Submit PROMPT into the running turn, however the user has asked for.

Routes through `agent-shell-busy-submit-override-function' when OVERRIDE,
otherwise `agent-shell-busy-submit-default-function'.  Callers check that
a turn is running: with none, there is nothing to queue behind or steer
into, and the prompt is just submitted.

Signals whatever the chosen function signals, so callers holding text the
user typed can put it back."
  (funcall (if override
               agent-shell-busy-submit-override-function
             agent-shell-busy-submit-default-function)
           prompt))

(defvar agent-shell-busy-submit-reroute-function
  #'agent-shell-busy-submit-reroute-queue-to-steer
  "Function \\[agent-shell-submit-override] calls at an empty prompt mid-turn.

Sends a prompt already submitted while the agent is working some other
way, typically one queued with \\[agent-shell-submit] when a steer was
meant.  Taking a submission back depends on where
`agent-shell-busy-submit-default-function' sent it, and sending it
instead on `agent-shell-busy-submit-override-function', so only a
function written for a given pair of them can do it.

Called with no arguments and the shell buffer current, as the functions
it reroutes between are, and does nothing for a pair it does not handle.
Nil disables rerouting.")

(defun agent-shell-busy-submit-reroute-queue-to-steer ()
  "Steer the most recently queued prompt instead, once confirmed.

Only handles `agent-shell-busy-submit-default-function' queueing and
`agent-shell-busy-submit-override-function' steering, and does nothing
for any other pair, as how other functions submit is unknown here.

For example, given:

  :pending-prompts (\"just the filenames\" \"sorted by size\")

asks:

  Steer \"sorted by size\" instead? (y or n)

and when confirmed, steers it and leaves (\"just the filenames\")
pending.  With persistence disabled a failed steer goes back in the
queue.  A saved prompt is retired before attempting the steer.

The default `agent-shell-busy-submit-reroute-function'."
  (when (and (eq agent-shell-busy-submit-default-function
                 #'agent-shell-busy-submit-queue)
             (eq agent-shell-busy-submit-override-function
                 #'agent-shell-busy-submit-steer))
    (agent-shell--prompt-queue-migrate)
    (let ((prompt (car (last (map-elt agent-shell--state :pending-prompts))))
          (persisted agent-shell--prompt-queue-saved)
          (sent nil))
      (unless prompt
        (user-error "No queued prompt"))
      ;; `agent-shell-busy-submit-steer' would queue it right back.
      (unless (agent-shell-steering-supported-p)
        (user-error "This agent does not support steering"))
      (unless (y-or-n-p
               (format "Steer \"%s\" instead?"
                       (truncate-string-to-width
                        (car (split-string (substring-no-properties prompt) "\n" t))
                        40 nil nil "...")))
        (user-error "Steering cancelled"))
      ;; The turn may have ended while the question was up, sending the
      ;; queue along with it.
      (unless (eq prompt (car (last (map-elt agent-shell--state :pending-prompts))))
        (user-error "Queued prompt already sent"))
      (unless (shell-maker-busy)
        (user-error "No running turn to steer into"))
      (agent-shell--prompt-queue-replace (butlast (map-elt agent-shell--state :pending-prompts)))
      (unwind-protect
          (progn
            (agent-shell-busy-submit-steer prompt)
            (setq sent t))
        (unless (or sent persisted)
          (map-put! agent-shell--state :pending-prompts
                    (append (map-elt agent-shell--state :pending-prompts)
                            (list prompt))))))))

(defun agent-shell-prompt-queue (prompt)
  "Queue or immediately send a prompt depending on shell busy state.

Read PROMPT from the minibuffer and act on the current project's shell,
resolving it via `agent-shell--shell-buffer' so this works even when
invoked outside a shell buffer.  If the shell is busy, add PROMPT to the
pending prompts queue.  Otherwise, submit it immediately.  Queued prompts
are automatically sent when the current prompt completes, merged into a
single prompt unless `agent-shell-prompt-queue-merge' is nil.  When it is
cancelled instead, you are asked whether to continue with them.

Always queues, ignoring `agent-shell-busy-submit-default-function'.

To hand PROMPT to the agent mid-turn instead of waiting, see
`agent-shell-prompt-send-immediately' or `agent-shell-prompt-steer'.

While reading, @ completes project files and / completes available agent
commands when the agent has reported them."
  (interactive
   (list (with-current-buffer (agent-shell--shell-buffer :no-create t)
           (agent-shell--prompt-queue-read))))
  (when (string-empty-p (string-trim prompt))
    (user-error "No prompt given"))
  (with-current-buffer (agent-shell--shell-buffer :no-create t)
    (if (shell-maker-busy)
        (agent-shell--prompt-queue-enqueue :prompt prompt :remember t)
      (agent-shell--insert-to-shell-buffer :text prompt :submit t :no-focus t))))

(defun agent-shell-prompt-send-immediately (prompt)
  "Send PROMPT immediately to the current project's agent.

Read PROMPT from the minibuffer, including outside a shell buffer.
When busy, use the agent's active-turn handler or advertised ACP
steering.  Keep undelivered input in the pending queue.  When idle,
submit PROMPT as a new turn.  For example, sending \"Use the other file\"
while Codex is working delivers that instruction through `turn/steer'.

While reading, @ completes project files and / completes available agent
commands when the agent has reported them."
  (interactive
   (list (with-current-buffer (agent-shell--shell-buffer :no-create t)
           (agent-shell--prompt-queue-read))))
  (when (string-empty-p (string-trim prompt))
    (user-error "No prompt given"))
  (with-current-buffer (agent-shell--shell-buffer :no-create t)
    (cond
     ((not (shell-maker-busy))
      (agent-shell--insert-to-shell-buffer :text prompt :submit t :no-focus t))
     ((functionp (map-nested-elt agent-shell--state '(:agent-config :busy-prompt-handler)))
      (unless (agent-shell--prompt-queue-handle-busy prompt)
        (agent-shell--prompt-queue-enqueue :prompt prompt)))
     ((and (map-elt agent-shell--state :supports-steering)
           (not (eq (agent-shell-status) 'blocked)))
      (agent-shell-experimental--send-steering
       :state agent-shell--state :prompt prompt
       :on-declined (lambda () (agent-shell--prompt-queue-enqueue :prompt prompt))))
     (t (agent-shell--prompt-queue-enqueue :prompt prompt)))))

(defun agent-shell-prompt-queue-resume ()
  "Resume processing pending prompts in the queue.

Acts on the current project's shell, resolving it via
`agent-shell--shell-buffer' so this works even when invoked outside a
shell buffer."
  (interactive)
  (with-current-buffer (agent-shell--shell-buffer :no-create t)
    (agent-shell--prompt-queue-migrate)
    (when (seq-empty-p (map-elt agent-shell--state :pending-prompts))
      (user-error "No pending prompts"))
    (setq agent-shell--prompt-queue-paused nil)
    (if (shell-maker-busy)
        (message "Shell is busy, prompts will auto-resume when ready")
      (agent-shell--prompt-queue-process-next))))

(defun agent-shell--prompt-queue-select (pending &optional remove)
  "Choose an index in PENDING, or all entries if REMOVE is non-nil."
  (unless pending (user-error "No pending prompts"))
  (let ((choices (seq-map-indexed
                  (lambda (prompt idx)
                    (cons (format "%d: %s" (1+ idx)
                                  (truncate-string-to-width
                                   (substring-no-properties prompt) 60 nil nil "..."))
                          idx))
                  pending)))
    (when remove (push '("Remove all" . nil) choices))
    (cdr (or (assoc (completing-read (if remove "Remove: " "Edit: ") choices nil t) choices)
             (user-error "No prompt selected")))))

(defun agent-shell-prompt-queue-edit ()
  "Edit a pending prompt without resuming the queue."
  (interactive)
  (with-current-buffer (agent-shell--shell-buffer :no-create t)
    (agent-shell--prompt-queue-migrate)
    (let* ((pending (map-elt agent-shell--state :pending-prompts))
           (index (agent-shell--prompt-queue-select pending))
           (old (nth index pending))
           (text (copy-sequence
                  (agent-shell--prompt-queue-read :initial (agent-shell--expand-truncated-regions old)))))
      (unless (eq pending (map-elt agent-shell--state :pending-prompts))
        (user-error "Queue changed while editing"))
      (when (string-blank-p text) (user-error "No prompt given"))
      (agent-shell--prompt-queue-replace
       (append (seq-take pending index) (list text) (seq-drop pending (1+ index)))
       (and (memq old (cdr agent-shell--prompt-queue-saved)) text))
      (agent-shell--prompt-queue-display))))

(defun agent-shell-prompt-queue-remove (&optional remove-index)
  "Remove all pending prompts or a specific prompt by REMOVE-INDEX.

Acts on the current project's shell, resolving it via
`agent-shell--shell-buffer' so this works even when invoked outside a
shell buffer.  When called interactively with pending prompts, prompt to
either remove all or select a specific prompt to remove."
  (interactive)
  (with-current-buffer (agent-shell--shell-buffer :no-create t)
    (agent-shell--prompt-queue-migrate)
    (let* ((pending (map-elt agent-shell--state :pending-prompts))
           (index (if (called-interactively-p 'interactive)
                      (agent-shell--prompt-queue-select pending t)
                    remove-index)))
      (when (y-or-n-p (if index (format "Remove \"%s\"?" (nth index pending))
                        (format "Remove %d pending prompts?" (length pending))))
        (unless (eq pending (map-elt agent-shell--state :pending-prompts))
          (user-error "Queue changed while selecting"))
        (agent-shell--prompt-queue-replace
         (and index (append (seq-take pending index) (seq-drop pending (1+ index)))))
        (message "Removed (%d remaining)" (length (map-elt agent-shell--state :pending-prompts)))))))

(defun agent-shell--prompt-queue-confirm-kill-buffer ()
  "Return non-nil if the current shell may be killed.

Unless persisted, queued prompts live only in the shell buffer.
Killing the shell loses those prompts.  Asks for
confirmation when any are queued, unless running in batch mode.

For example, given:

  :pending-prompts (\"just the filenames\" \"sorted by size\")

asks:

  2 prompts queued.  Kill anyway? (y or n)

and with a single prompt queued:

  1 prompt queued.  Kill anyway? (y or n)

Added to `kill-buffer-query-functions' in shell buffers."
  (let ((count (seq-length (map-elt agent-shell--state :pending-prompts))))
    (or noninteractive
        (zerop count)
        (y-or-n-p (format "%d prompt%s queued.  Kill anyway?"
                          count (if (= count 1) "" "s"))))))

(defun agent-shell--prompt-queue-confirm-kill-emacs ()
  "Return non-nil if Emacs may exit, given any shells with queued prompts.

Asks once, however many shells hold queued prompts, unless running in
batch mode.  The question names `agent-shell', as the user may not be
looking at a shell when exiting, and a window lists the shells holding
queued prompts while it is asked, much like `save-buffers-kill-emacs'
does for live processes.  Declining keeps the window, where RET or a
click on a shell name switches to that shell and \\`q' closes it.

For example, given a shell named \"Claude @ proj\" with one queued
prompt, lists:

  Claude @ proj

  Pending prompts: 1

    1: \"just the filenames\"

and asks:

  agent-shell: Queued prompts not sent yet.  Exit anyway? (y or n)

Added to `kill-emacs-query-functions' when a shell starts."
  (let ((shells (seq-filter (lambda (shell-buffer)
                              (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                                       :pending-prompts))
                            (agent-shell-buffers))))
    (or noninteractive
        (not shells)
        (with-current-buffer-window
         (get-buffer-create "*agent-shell queued prompts*")
         '(display-buffer-at-bottom
           (dedicated . t)
           (window-height . fit-window-to-buffer)
           (preserve-size . (nil . t)))
         (lambda (window _value)
           (let ((exit (with-selected-window window
                         (y-or-n-p "agent-shell: Queued prompts not sent yet.  Exit anyway?"))))
             ;; Kept on decline, so its shell names can be followed.
             (when (and exit (window-live-p window))
               (quit-restore-window window 'kill))
             exit))
         (special-mode)
         (let ((inhibit-read-only t))
           (insert (mapconcat (lambda (shell-buffer)
                                (format "%s

%s"
                                        (buttonize (buffer-name shell-buffer)
                                                   (lambda (_)
                                                     (agent-shell--display-buffer shell-buffer))
                                                   nil
                                                   "Switch to shell")
                                        (with-current-buffer shell-buffer
                                          (agent-shell--prompt-queue-summary))))
                              shells
                              "\n\n")))))))

(provide 'agent-shell-prompt-queue)

;;; agent-shell-prompt-queue.el ends here
