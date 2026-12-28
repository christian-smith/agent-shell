;;; agent-shell-side-question.el --- Ask beside the running work -*- lexical-binding: t; -*-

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
;; Ask about a session without adding to it.  The agent answers from the
;; conversation so far in a separate buffer, also while a turn runs, and
;; the turn never learns about it.  Claude Code answers side questions
;; itself.  Codex answers them in a temporary, read-only fork.
;;

;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function agent-shell-anthropic-cli--side-question "agent-shell-anthropic-cli")
(declare-function agent-shell-anthropic-cli-client-p "agent-shell-anthropic-cli")
(declare-function agent-shell-codex-app-server--side-question "agent-shell-codex-app-server")
(declare-function agent-shell-codex-app-server-client-p "agent-shell-codex-app-server")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-markdown-convert "agent-shell-markdown")
(declare-function agent-shell-shell-buffer "agent-shell")

(defvar agent-shell--state)

(defvar-local agent-shell-side-question--shell nil
  "Shell buffer that this buffer's questions are about.")

(defvar-local agent-shell-side-question--session nil
  "ID of the session that this buffer's questions are about.")

(defvar-local agent-shell-side-question--exchanges nil
  "Questions asked here, oldest first.
Each is an alist with :question, :answer and :error.")

(defvar-keymap agent-shell-side-question-mode-map
  :doc "Keymap for answers to side questions."
  :parent special-mode-map
  "a" #'agent-shell-side-question-follow-up
  "i" #'agent-shell-side-question-insert
  "w" #'agent-shell-side-question-copy)

(define-derived-mode agent-shell-side-question-mode special-mode "Side Question"
  "Answers to questions asked beside an agent's work.

\\{agent-shell-side-question-mode-map}"
  (buffer-disable-undo)
  (setq-local revert-buffer-function (lambda (&rest _) (agent-shell-side-question--render)))
  (setq header-line-format
        (substitute-command-keys
         "\\<agent-shell-side-question-mode-map>\\[agent-shell-side-question-follow-up] ask more, \
\\[agent-shell-side-question-insert] insert the answer into the prompt, \
\\[agent-shell-side-question-copy] copy it, \\[quit-window] close")))

(defun agent-shell-side-question--asker (shell)
  "Return the function that asks SHELL's agent a side question."
  (let ((client (map-elt (buffer-local-value 'agent-shell--state shell) :client)))
    (cond
     ((and (fboundp 'agent-shell-anthropic-cli-client-p)
           (agent-shell-anthropic-cli-client-p client))
      (apply-partially #'agent-shell-anthropic-cli--side-question client))
     ((and (fboundp 'agent-shell-codex-app-server-client-p)
           (agent-shell-codex-app-server-client-p client))
      (apply-partially #'agent-shell-codex-app-server--side-question client))
     (t (user-error "This agent does not support side questions")))))

(defun agent-shell-side-question--here ()
  "Return the shell of the current buffer."
  (or (agent-shell-shell-buffer :no-create t :no-error t)
      (user-error "No agent shell here")))

(defun agent-shell-side-question--session-of (shell)
  "Return the ID of SHELL's session."
  (or (map-nested-elt (buffer-local-value 'agent-shell--state shell) '(:session :id))
      (user-error "This agent has no conversation yet")))

(defun agent-shell-side-question--check ()
  "Signal an error unless the shell still has the conversation asked about."
  (unless (buffer-live-p agent-shell-side-question--shell)
    (user-error "The agent's shell is gone"))
  (unless (equal agent-shell-side-question--session
                 (agent-shell-side-question--session-of agent-shell-side-question--shell))
    (user-error "The agent has another conversation now")))

(defun agent-shell-side-question--pending-p ()
  "Return non-nil while an answer is due in the current buffer."
  (seq-some (lambda (exchange) (not (or (map-elt exchange :answer) (map-elt exchange :error))))
            agent-shell-side-question--exchanges))

(defun agent-shell-side-question--prompt (question exchanges)
  "Return QUESTION together with the earlier answered EXCHANGES.
The agent keeps no memory of side questions."
  (if-let* ((answered (seq-filter (lambda (exchange) (map-elt exchange :answer)) exchanges)))
      (concat "Earlier side questions and your answers:\n\n"
              (mapconcat (lambda (exchange)
                           (format "Question: %s\nAnswer: %s"
                                   (map-elt exchange :question) (map-elt exchange :answer)))
                         answered "\n\n")
              "\n\nNew side question: " question)
    question))

(defun agent-shell-side-question--render ()
  "Show the exchanges of the current buffer, with the last question at the top."
  (let ((inhibit-read-only t) last)
    (erase-buffer)
    (dolist (exchange agent-shell-side-question--exchanges)
      (setq last (point))
      (insert (propertize (map-elt exchange :question) 'face 'bold) "\n\n"
              (cond ((map-elt exchange :answer) (agent-shell-markdown-convert (map-elt exchange :answer)))
                    ((map-elt exchange :error) (propertize (map-elt exchange :error) 'face 'error))
                    (t (propertize "Waiting for the answer..." 'face 'shadow)))
              "\n\n"))
    (goto-char (or last (point-min)))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point))
      (set-window-start window (point)))))

(defun agent-shell-side-question--ask (question)
  "Ask QUESTION in the current side question buffer."
  (agent-shell-side-question--check)
  (let* ((buffer (current-buffer))
         (exchange (list (cons :question question) (cons :answer nil) (cons :error nil)))
         (settle (lambda (key text)
                   (setcdr (assq key exchange) text)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when (memq exchange agent-shell-side-question--exchanges)
                         (agent-shell-side-question--render)
                         (unless (get-buffer-window buffer 'visible)
                           (message "Answer ready in %s" (buffer-name buffer)))))))))
    (funcall (agent-shell-side-question--asker agent-shell-side-question--shell)
             (agent-shell-side-question--prompt question agent-shell-side-question--exchanges)
             (lambda (answer) (funcall settle :answer answer))
             (lambda (reason) (funcall settle :error reason)))
    (setq agent-shell-side-question--exchanges
          (append agent-shell-side-question--exchanges (list exchange)))
    (agent-shell-side-question--render)
    (display-buffer buffer)))

(defun agent-shell-side-question--read ()
  "Read a question."
  (let ((question (string-trim (read-string "Side question: "))))
    (when (string-empty-p question) (user-error "No question"))
    question))

;;;###autoload
(defun agent-shell-side-question (question &optional session)
  "Ask this shell's agent QUESTION without adding it to the conversation.
The agent knows the conversation so far, uses no tools that change
anything, and answers in a separate buffer.  A running turn goes on.
SESSION is the ID of the conversation asked about, by default the current one."
  ;; The conversation can change while you type.
  (interactive (let ((session (agent-shell-side-question--session-of
                               (agent-shell-side-question--here))))
                 (list (agent-shell-side-question--read) session)))
  (let* ((shell (agent-shell-side-question--here))
         (current (agent-shell-side-question--session-of shell))
         (session (or session current))
         (name (format "*Side question: %s*" (buffer-name shell)))
         (old (get-buffer name)))
    (unless (equal session current)
      (user-error "The agent has another conversation now"))
    (agent-shell-side-question--asker shell)
    (with-current-buffer (if (and old (with-current-buffer old (agent-shell-side-question--pending-p)))
                             ;; Its answer is still to come.
                             (generate-new-buffer name)
                           (get-buffer-create name))
      (unless (derived-mode-p 'agent-shell-side-question-mode)
        (agent-shell-side-question-mode))
      (setq agent-shell-side-question--shell shell
            agent-shell-side-question--session session
            agent-shell-side-question--exchanges nil)
      (agent-shell-side-question--ask question))))

(defun agent-shell-side-question-follow-up (question)
  "Ask QUESTION with the exchanges in this buffer as context."
  (interactive (list (agent-shell-side-question--read)) agent-shell-side-question-mode)
  (agent-shell-side-question--ask question))

(defun agent-shell-side-question--answer ()
  "Return the last answer in this buffer."
  (or (map-elt (car (last agent-shell-side-question--exchanges)) :answer)
      (user-error "No answer yet")))

(defun agent-shell-side-question-copy ()
  "Copy the last answer as Markdown."
  (interactive nil agent-shell-side-question-mode)
  (kill-new (agent-shell-side-question--answer))
  (message "Copied the answer"))

(defun agent-shell-side-question-insert ()
  "Insert the last question and answer into the shell's prompt, without sending."
  (interactive nil agent-shell-side-question-mode)
  (let ((answer (agent-shell-side-question--answer))
        (question (map-elt (car (last agent-shell-side-question--exchanges)) :question)))
    (agent-shell-side-question--check)
    (agent-shell-insert :text (format "I asked beside this conversation: %s\n\nThe answer was:\n\n%s\n\n"
                                      question answer)
                        :shell-buffer agent-shell-side-question--shell)))

(provide 'agent-shell-side-question)

;;; agent-shell-side-question.el ends here
