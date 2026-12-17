;;; agent-shell-opencode-tests.el --- Tests for agent-shell-opencode -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-opencode)
(require 'agent-shell-deepseek)

;;; Code:

(ert-deftest agent-shell-opencode-default-model-id-test ()
  "Test that OpenCode config exposes default model id."
  (let ((default-model-id-fn
         (map-elt (agent-shell-opencode-make-agent-config) :default-model-id)))

    (let ((agent-shell-opencode-default-model-id nil))
      (should (null (funcall default-model-id-fn))))

    (let ((agent-shell-opencode-default-model-id "anthropic/claude-opus-4-5"))
      (should (string= (funcall default-model-id-fn) "anthropic/claude-opus-4-5")))))

(ert-deftest agent-shell-opencode-default-config-options-test ()
  "Test that OpenCode config exposes default config options."
  (let ((default-config-options-fn
         (map-elt (agent-shell-opencode-make-agent-config) :default-config-options)))

    (let ((agent-shell-opencode-default-config-options nil))
      (should (null (funcall default-config-options-fn))))

    (let ((agent-shell-opencode-default-config-options
           '(("model" . "anthropic/claude-opus-4-5")
             ("effort" . "high"))))
      (should (equal (funcall default-config-options-fn)
                     '(("model" . "anthropic/claude-opus-4-5")
                       ("effort" . "high")))))))

(ert-deftest agent-shell-opencode-default-session-mode-id-test ()
  "Test that OpenCode config exposes default session mode id."
  (let ((default-session-mode-id-fn
         (map-elt (agent-shell-opencode-make-agent-config) :default-session-mode-id)))

    (let ((agent-shell-opencode-default-session-mode-id nil))
      (should (null (funcall default-session-mode-id-fn))))

    (let ((agent-shell-opencode-default-session-mode-id "plan"))
      (should (string= (funcall default-session-mode-id-fn) "plan")))))

(ert-deftest agent-shell-opencode-forms-and-status-test ()
  "Both OpenCode profiles negotiate questions and show retry metadata."
  (dolist (config (list (agent-shell-opencode-make-agent-config)
                        (agent-shell-deepseek-make-agent-config)))
    (with-temp-buffer
      (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
             (handler (map-elt config :notification-handler))
             sent notices)
        (map-put! agent-shell--state :agent-config config)
        (cl-letf (((symbol-function 'agent-shell--update-bootstrapping-fragment) #'ignore)
                  ((symbol-function 'agent-shell--send-request)
                   (lambda (&rest args) (setq sent (plist-get args :request))))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) notices))))
          (agent-shell--initiate-handshake :shell-buffer (current-buffer) :on-initiated #'ignore)
          (should (equal (json-serialize (map-nested-elt sent '(:params clientCapabilities elicitation)))
                         "{\"form\":{}}"))
          (dolist (meta '(((opencode/retry (attempt . 2) (nextRetryAt . "12:00Z")
                                          (error (response (body . "private")))))
                          ((opencode/retry . nil))
                          ((opencode/child-session (title . "Research"))
                           (opencode/compaction (status . "completed")))))
            (should-not
             (funcall handler
                      `((:state . ,agent-shell--state)
                        (:acp-notification
                         (method . "session/update")
                         (params (update (sessionUpdate . "session_info_update") (_meta . ,meta)))))))))
        ;; Name the shell, since it need not be the one with focus.
        (let ((source (agent-shell-ui--question-source (current-buffer) (map-elt config :mode-line-name))))
          (should (string-prefix-p (map-elt config :mode-line-name) source))
          (should (equal notices (list (concat source " (Research): context compaction completed")
                                       (concat source ": scheduled retry 2 at 12:00Z")))))))))

(provide 'agent-shell-opencode-tests)
;;; agent-shell-opencode-tests.el ends here
