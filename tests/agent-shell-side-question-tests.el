;;; agent-shell-side-question-tests.el --- Tests for side questions -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)
(require 'agent-shell-anthropic-cli)
(require 'agent-shell-codex-app-server)
(require 'agent-shell-side-question)

(defmacro agent-shell-side-question-tests--with-codex (&rest body)
  "Run BODY with a Codex `client' whose requests end up in `sent', newest first."
  (declare (indent 0))
  `(let* ((client (list (cons :backend 'codex-app-server) (cons :thread-id "main")
                        (cons :context-buffer (current-buffer))
                        (cons :pending-requests (make-hash-table :test #'equal))))
          sent answer failure)
     (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                (lambda (&rest args) (push args sent))))
       (agent-shell-codex-app-server--side-question
        client "Why?" (lambda (text) (setq answer text)) (lambda (text) (setq failure text)))
       ,@body)))

(defun agent-shell-side-question-tests--notify (client method &rest params)
  "Pass CLIENT the notification METHOD with PARAMS for the side thread."
  (agent-shell-codex-app-server--handle-notification
   client `((method . ,method) (params . ((threadId . "side") ,@params)))))

(ert-deftest agent-shell-side-question-codex-answers-in-a-temporary-fork ()
  (agent-shell-side-question-tests--with-codex
    (let ((fork (car sent)))
      (should (equal (plist-get fork :method) "thread/fork"))
      (should (equal (map-elt (plist-get fork :params) 'threadId) "main"))
      (should (eq (map-elt (plist-get fork :params) 'ephemeral) t))
      (should (equal (map-elt (plist-get fork :params) 'sandbox) "read-only"))
      (funcall (plist-get fork :on-success) '((thread . ((id . "side"))))))
    (should (equal (plist-get (car sent) :method) "turn/start"))
    ;; An interrupt of the main turn must not find this request.
    (should-not (equal (plist-get (car sent) :pending-method) "turn/start"))
    (agent-shell-side-question-tests--notify
     client "item/completed" '(item . ((type . "agentMessage") (text . "Because."))))
    (should-not answer)
    (agent-shell-side-question-tests--notify client "turn/completed" '(turn . ((status . "completed"))))
    (should (equal answer "Because."))
    (should-not failure)
    (should (equal (plist-get (car sent) :method) "thread/unsubscribe"))
    (should (equal (map-elt client :thread-id) "main"))))

(ert-deftest agent-shell-side-question-codex-reports-failures ()
  (agent-shell-side-question-tests--with-codex
    (funcall (plist-get (car sent) :on-success) '((thread . ((id . "side")))))
    (agent-shell-side-question-tests--notify
     client "turn/completed" '(turn . ((status . "failed") (error . ((message . "Limit"))))))
    (should (equal failure "Limit")))
  (agent-shell-side-question-tests--with-codex
    (funcall (plist-get (car sent) :on-success) '((thread . ((id . "side")))))
    (agent-shell-codex-app-server--reject-pending-requests client "Codex stopped")
    (should (equal failure "Codex stopped"))
    (should-not answer)))

(ert-deftest agent-shell-side-question-claude-uses-its-own-request ()
  (let (request handlers answer failure)
    (cl-letf (((symbol-function 'agent-shell-anthropic-cli--started-p) #'always)
              ((symbol-function 'agent-shell-anthropic-cli--control)
               (lambda (_client asked &rest options) (setq request asked handlers options))))
      (agent-shell-anthropic-cli--side-question
       '((:backend . anthropic-cli)) "Why?"
       (lambda (text) (setq answer text)) (lambda (text) (setq failure text))))
    (should (equal request '((subtype . "side_question") (question . "Why?"))))
    (funcall (plist-get handlers :on-success) '((response . "Because.")))
    (should (equal answer "Because."))
    (funcall (plist-get handlers :on-success) '((response . :null)))
    (should failure)))

(ert-deftest agent-shell-side-question-follow-up-repeats-earlier-answers ()
  (let ((shell (generate-new-buffer "side shell")) asked)
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'agent-shell-side-question--asker)
                   (lambda (_shell)
                     (lambda (question on-answer _on-failure)
                       (push question asked)
                       (funcall on-answer (format "Answer %d" (length asked)))))))
          (with-temp-buffer
            (agent-shell-side-question-mode)
            (setq agent-shell-side-question--shell shell)
            (agent-shell-side-question--ask "First?")
            (should (equal (car asked) "First?"))
            (agent-shell-side-question--ask "Second?")
            (should (string-match-p "First\\?\nAnswer: Answer 1" (car asked)))
            (should (string-suffix-p "Second?" (car asked)))
            (should (string-match-p "Answer 2" (buffer-string)))
            (should (looking-at "Second\\?"))))
      (kill-buffer shell))))

(provide 'agent-shell-side-question-tests)
;;; agent-shell-side-question-tests.el ends here
