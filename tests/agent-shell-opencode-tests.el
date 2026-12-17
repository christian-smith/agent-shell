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

(ert-deftest agent-shell-opencode-child-capability-test ()
  "Both profiles request the dedicated stream without losing ACP capabilities."
  (dolist (config (list (agent-shell-opencode-make-agent-config)
                        (agent-shell-deepseek-make-agent-config)))
    (with-temp-buffer
      (let* ((agent-shell--state
              (agent-shell--make-state :agent-config config :buffer (current-buffer)
                                       :outgoing-request-decorator
                                       (lambda (request)
                                         (setf (map-elt request :test-decoration) t)
                                         request)))
             (request (acp-make-initialize-request
                       :protocol-version 1 :read-text-file-capability t
                       :elicitation-form-capability t))
             (original (copy-tree request))
             (decorated (agent-shell--decorate-outgoing-request
                         :shell-buffer (current-buffer) :acp-request request))
             (capabilities (map-nested-elt decorated '(:params clientCapabilities))))
        (should (eq (map-nested-elt capabilities '(_meta opencode/child-session-updates)) t))
        (should (eq (map-nested-elt capabilities '(fs readTextFile)) t))
        (should (equal (json-serialize (map-elt capabilities 'elicitation)) "{\"form\":{}}"))
        (should-not (map-nested-elt capabilities '(session compaction)))
        (should (map-elt decorated :test-decoration))
        (should (equal request original))
        (let ((prompt (acp-make-session-prompt-request :session-id "root" :prompt [])))
          (should (eq prompt (agent-shell-opencode--decorate-request
                              `((:state . ,agent-shell--state) (:acp-request . ,prompt))))))
        (map-put! agent-shell--state :agent-config '((:identifier . other)))
        (should (eq request (agent-shell-opencode--decorate-request
                             `((:state . ,agent-shell--state) (:acp-request . ,request)))))))))

(defun agent-shell-opencode-tests--child-event (state id type &optional value root)
  "Return a dedicated event for STATE and child ID of TYPE.
VALUE is the status or update; ROOT defaults to root."
  `((:state . ,state)
    (:acp-notification
     (method . "opencode/session/child_update")
     (params (rootSessionId . ,(or root "root"))
             (childSessionId . ,id) (parentSessionId . "root")
             (depth . 1) (title . "Explore sources")
             (type . ,type)
             ,(cons (if (equal type "status") 'status 'update) value)))))

(ert-deftest agent-shell-opencode-child-notifications-and-views-test ()
  "Dedicated child text and lifecycle never enter the parent conversation."
  (with-temp-buffer
    (insert "Parent conversation and draft")
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (state agent-shell--state)
           (config (agent-shell-opencode-make-agent-config))
           (agent-shell-incoming-notification-functions nil)
           callback core-updates overview detail)
      (map-put! state :agent-config config)
      (map-put! state :session '((:id . "root") (:title . "Parent")))
      (map-put! state :tool-calls '(("parent-tool" (:status . "in_progress"))
                                   ("child:read" (:status . "pending"))))
      (unwind-protect
          (cl-letf (((symbol-function 'acp-subscribe-to-errors) #'ignore)
                    ((symbol-function 'acp-subscribe-to-requests) #'ignore)
                    ((symbol-function 'acp-subscribe-to-notifications)
                     (lambda (&rest args) (setq callback (plist-get args :on-notification))))
                    ((symbol-function 'agent-shell--on-notification)
                     (lambda (&rest args) (push args core-updates)))
                    ((symbol-function 'pop-to-buffer) #'ignore))
            (agent-shell--subscribe-to-client-events :state state)
            (dolist (status '("created" "running"))
              (funcall callback
                       (map-elt (agent-shell-opencode-tests--child-event state "child" "status" status)
                                :acp-notification)))
            (dolist (update '(((sessionUpdate . "agent_message_chunk") (messageId . "msg")
                              (content (type . "text") (text . "Found ")))
                             ((sessionUpdate . "agent_message_chunk") (messageId . "msg")
                              (content (type . "text") (text . "the entry point.")))
                             ((sessionUpdate . "tool_call") (toolCallId . "child:read")
                              (title . "Read source") (status . "completed")
                              (rawInput (api_key . "private-input"))
                              (rawOutput . "private-output"))
                             ((sessionUpdate . "session_info_update")
                              (_meta (opencode/retry (attempt . 2) (nextRetryAt . "12:00Z")
                                                     (error (response (body . "private-error"))))))))
              (funcall callback
                       (map-elt (agent-shell-opencode-tests--child-event state "child" "update" update)
                                :acp-notification)))
            (let ((child (map-nested-elt (agent-shell-opencode--children state) '(:children "child"))))
              ;; A completed tool does not mean the child finished.
              (should (eq (map-elt child :status) 'running))
              (should (string-match-p "Found the entry point" (map-elt child :history)))
              (should-not (string-match-p "private-" (map-elt child :history))))
            (agent-shell-opencode--show-child-view state)
            (setq overview (map-elt (agent-shell-opencode--children state) :overview))
            (with-current-buffer overview
              (should buffer-read-only)
              (goto-char (point-min))
              (search-forward "Explore sources")
              (button-activate (button-at (1- (point)))))
            (setq detail (map-elt (agent-shell-opencode--children state) :detail))
            (funcall callback
                     (map-elt (agent-shell-opencode-tests--child-event state "child" "status" "completed")
                              :acp-notification))
            (with-current-buffer detail
              (should buffer-read-only)
              (should (string-match-p "Status: completed" (buffer-string)))
              (should (string-match-p "Found the entry point" (buffer-string)))
              (should (string-match-p "Read source" (buffer-string)))
              (should-not (string-match-p "private-" (buffer-string))))
            (should-not core-updates)
            (should (equal (map-nested-elt state '(:tool-calls "parent-tool" :status)) "in_progress"))
            (should (equal (map-nested-elt state '(:tool-calls "child:read" :status)) "completed"))
            (should (equal (map-keys (agent-shell--unfinished-tool-calls
                                     :tool-calls (map-elt state :tool-calls)))
                           '("parent-tool")))
            (should (equal (map-elt state :session) '((:id . "root") (:title . "Parent"))))
            (should (equal (buffer-string) "Parent conversation and draft"))
            (funcall callback '((method . "session/update")
                                (params (sessionId . "root") (update (sessionUpdate . "agent_message_chunk")))))
            (should (= (length core-updates) 1)))
        (when (buffer-live-p overview) (kill-buffer overview))
        (when (buffer-live-p detail) (kill-buffer detail))))))

(ert-deftest agent-shell-opencode-child-history-bounds-and-isolation-test ()
  "Child history is bounded and ignores stale roots, restores and other shells."
  (with-temp-buffer
    (let* ((state (agent-shell--make-state :buffer (current-buffer)))
           (other (agent-shell--make-state :buffer (current-buffer)))
           (agent-shell-opencode--child-limit 2)
           (agent-shell-opencode--history-limit 64))
      (map-put! state :session '((:id . "root")))
      (map-put! other :session '((:id . "root")))
      (dolist (id '("first" "second" "third"))
        (agent-shell-opencode--observe-notification
         (agent-shell-opencode-tests--child-event state id "status" "running")))
      (should (equal (map-keys (map-elt (agent-shell-opencode--children state) :children))
                     '("third" "second")))
      (agent-shell-opencode--observe-notification
       (agent-shell-opencode-tests--child-event
        state "third" "update"
        `((sessionUpdate . "agent_message_chunk")
          (content (type . "text") (text . ,(concat (make-string 80 ?x) "recent"))))))
      (let ((child (map-nested-elt (agent-shell-opencode--children state) '(:children "third"))))
        (should (= (length (map-elt child :history)) 64))
        (should (string-suffix-p "recent" (map-elt child :history)))
        (should (map-elt child :truncated)))
      (should-not (string-match-p "recent" (map-nested-elt
                                            (agent-shell-opencode--children state)
                                            '(:children "second" :history))))
      (agent-shell-opencode--observe-notification
       (agent-shell-opencode-tests--child-event state "foreign" "status" "created" "different-root"))
      (map-put! state :pending-restore t)
      (agent-shell-opencode--observe-notification
       (agent-shell-opencode-tests--child-event state "restore" "status" "created"))
      (should (= (length (map-elt (agent-shell-opencode--children state) :children)) 2))
      (should-not (map-elt (agent-shell-opencode--children other) :children))
      (map-put! state :session '((:id . "new-root")))
      (should-not (map-elt (agent-shell-opencode--children state) :children)))))

(ert-deftest agent-shell-opencode-children-close-with-shell ()
  "The child buffers do not retain a dead shell or unbounded undo lists."
  (let (overview detail)
    ;; `with-temp-buffer' inhibits kill hooks, unlike a shell.
    (let ((shell (generate-new-buffer " *OpenCode test*")))
      (unwind-protect
          (with-current-buffer shell
            (let ((state (agent-shell--make-state :buffer (current-buffer))))
              (map-put! state :session '((:id . "root")))
              (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                (agent-shell-opencode--show-child-view state)
                (agent-shell-opencode--show-child-view state "child"))
              (setq overview (map-elt (agent-shell-opencode--children state) :overview)
                    detail (map-elt (agent-shell-opencode--children state) :detail))
              (agent-shell-opencode--observe-notification
               (agent-shell-opencode-tests--child-event state "child" "update"
                                                       '((sessionUpdate . "agent_message_chunk")
                                                         (content (type . "text") (text . "Streaming")))))
              (dolist (view (list overview detail))
                (with-current-buffer view
                  (should (eq buffer-undo-list t))
                  (agent-shell-opencode-refresh-children)))
              (should (string-match-p "Streaming" (with-current-buffer detail (buffer-string))))))
        (kill-buffer shell)))
    (should-not (buffer-live-p overview))
    (should-not (buffer-live-p detail))))

(ert-deftest agent-shell-opencode-manual-compaction-test ()
  "Only an initialized, idle shell with /compact and no draft submits it."
  (dolist (config (list (agent-shell-opencode-make-agent-config)
                        (agent-shell-deepseek-make-agent-config)))
    (with-temp-buffer
      (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
             (state agent-shell--state)
             (ready t) busy draft sent)
        (map-put! state :agent-config config)
        (map-put! state :available-commands '[((name . "compact"))])
        (cl-letf (((symbol-function 'agent-shell-shell-buffer) (lambda (&rest _) (current-buffer)))
                  ((symbol-function 'agent-shell--state) (lambda () state))
                  ((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) ready))
                  ((symbol-function 'shell-maker-busy) (lambda () busy))
                  ((symbol-function 'agent-shell--prompt-input) (lambda () draft))
                  ((symbol-function 'agent-shell-insert) (lambda (&rest args) (push args sent))))
          (setq ready nil)
          (should-error (agent-shell-opencode-compact) :type 'user-error)
          (setq ready t busy t)
          (should-error (agent-shell-opencode-compact) :type 'user-error)
          (setq busy nil draft "Keep my draft")
          (should-error (agent-shell-opencode-compact) :type 'user-error)
          (setq draft nil)
          (map-put! state :available-commands nil)
          (should-error (agent-shell-opencode-compact) :type 'user-error)
          (should-not sent)
          (map-put! state :available-commands '[((name . "compact"))])
          (agent-shell-opencode-compact)
          (should (= (length sent) 1))
          (should (equal (car sent)
                         (list :text "/compact" :submit t :no-focus t :shell-buffer (current-buffer)))))))))

(provide 'agent-shell-opencode-tests)
;;; agent-shell-opencode-tests.el ends here
