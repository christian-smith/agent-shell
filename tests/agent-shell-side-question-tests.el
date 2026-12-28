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

(ert-deftest agent-shell-side-question-codex-needs-a-completed-turn ()
  (agent-shell-side-question-tests--with-codex
    (funcall (plist-get (car sent) :on-success) '((thread . ((id . "side")))))
    (agent-shell-side-question-tests--notify
     client "item/completed" '(item . ((type . "agentMessage") (text . "Let me look."))))
    (agent-shell-side-question-tests--notify
     client "turn/completed" '(turn . ((status . "interrupted"))))
    (should-not answer)
    (should failure))
  ;; The request can fail before it is sent.
  (agent-shell-side-question-tests--with-codex
    (let ((forked (plist-get (car sent) :on-success)))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest _) (error "Codex stopped"))))
        (funcall forked '((thread . ((id . "side")))))))
    (should (equal failure "Codex stopped"))))

(ert-deftest agent-shell-side-question-codex-gives-up-without-replies ()
  "A server that never answers leaves nothing that counts as work."
  (dolist (forks '(nil t))
    (let* ((requests (make-hash-table :test #'equal)) (id 0) timers failure
           (client (list (cons :backend 'codex-app-server) (cons :thread-id "main")
                         (cons :context-buffer (current-buffer)) (cons :pending-requests requests))))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--stopped-p) #'ignore)
                ((symbol-function 'agent-shell-codex-app-server--ensure-started) #'ignore)
                ((symbol-function 'agent-shell-codex-app-server--next-request-id) (lambda (_) (cl-incf id)))
                ((symbol-function 'agent-shell-codex-app-server--write-message) #'ignore)
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest args) (push (cons function args) timers))))
        (puthash "main" '((:method . "turn/start")) requests)
        (agent-shell-codex-app-server--side-question client "Why?" #'ignore (lambda (text) (push text failure)))
        (when forks
          (agent-shell-codex-app-server--handle-response
           client '((id . 1) (result . ((thread . ((id . "side"))))))))
        (should (= (hash-table-count requests) 2))
        (apply (caar timers) (cdar timers))
        (should (equal failure '("Codex did not answer in time")))
        (should (equal (hash-table-keys requests) '("main")))))))

(ert-deftest agent-shell-side-question-codex-never-asks-through-the-main-thread ()
  (agent-shell-side-question-tests--with-codex
    (funcall (plist-get (car sent) :on-success) '((thread . ((id . "side")))))
    (let (declined asked)
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-error)
                 (lambda (&rest args) (push (plist-get args :request-id) declined)))
                ((symbol-function 'agent-shell-codex-app-server--send-mcp-elicitation-result)
                 (lambda (_client request &rest _) (push (map-elt request 'id) declined)))
                ((symbol-function 'agent-shell-codex-app-server--handle-user-input-request)
                 (lambda (&rest _) (setq asked t))))
        (dolist (request '((1 . "item/tool/requestUserInput") (2 . "mcpServer/elicitation/request")))
          (agent-shell-codex-app-server--route-message
           client `((id . ,(car request)) (method . ,(cdr request)) (params . ((threadId . "side"))))))
        ;; Also once the question is settled.
        (agent-shell-side-question-tests--notify client "turn/completed" '(turn . ((status . "failed"))))
        (agent-shell-codex-app-server--route-message
         client '((id . 3) (method . "item/tool/requestUserInput") (params . ((threadId . "side")))))
        (should (equal declined '(3 2 1)))
        (should-not asked)
        (agent-shell-codex-app-server--route-message
         client '((id . 4) (method . "item/tool/requestUserInput") (params . ((threadId . "main")))))
        (should asked)))))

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
  (let ((shell (generate-new-buffer "side shell")) asked answers)
    (with-current-buffer shell
      (setq-local agent-shell--state (list (cons :session (list (cons :id "one"))))))
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'agent-shell-shell-buffer) (lambda (&rest _) shell))
                  ((symbol-function 'agent-shell-side-question--asker)
                   (lambda (_shell)
                     (lambda (question on-answer _on-failure)
                       (push question asked)
                       (push on-answer answers)))))
          (agent-shell-side-question "First?")
          (with-current-buffer "*Side question: side shell*"
            (funcall (car answers) "Answer 1")
            (agent-shell-side-question--ask "Second?")
            (should (string-match-p "First\\?\nAnswer: Answer 1" (car asked)))
            (should (string-suffix-p "Second?" (car asked)))
            (should (looking-at "Second\\?"))
            ;; A new question does not replace one that waits for its answer.
            (agent-shell-side-question "Third?")
            (funcall (cadr answers) "Answer 2")
            (should (string-match-p "Answer 2" (buffer-string))))
          (with-current-buffer "*Side question: side shell*<2>"
            (funcall (car answers) "Answer 3")
            (should-not (string-match-p "First" (car asked)))
            ;; Another conversation must not get this one's answers.
            (map-put! (map-elt (buffer-local-value 'agent-shell--state shell) :session) :id "two")
            (should-error (agent-shell-side-question--ask "Fourth?") :type 'user-error)
            (should-error (agent-shell-side-question-insert) :type 'user-error)))
      (dolist (buffer (buffer-list))
        (when (string-prefix-p "*Side question: side shell" (buffer-name buffer)) (kill-buffer buffer)))
      (kill-buffer shell))))

(ert-deftest agent-shell-side-question-keeps-the-conversation-it-started-in ()
  "The session can change while the question is typed."
  (let ((shell (generate-new-buffer "side shell")) asked)
    (with-current-buffer shell
      (setq-local agent-shell--state (list (cons :session (list (cons :id "one"))))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-shell-buffer) (lambda (&rest _) shell))
                  ((symbol-function 'agent-shell-side-question--asker)
                   (lambda (_shell) (lambda (&rest _) (setq asked t))))
                  ((symbol-function 'read-string)
                   (lambda (&rest _)
                     (map-put! (map-elt (buffer-local-value 'agent-shell--state shell) :session) :id "two")
                     "Why?")))
          (should-error (call-interactively #'agent-shell-side-question) :type 'user-error)
          (should-not asked)
          (should-not (get-buffer "*Side question: side shell*")))
      (kill-buffer shell))))

(provide 'agent-shell-side-question-tests)
;;; agent-shell-side-question-tests.el ends here
