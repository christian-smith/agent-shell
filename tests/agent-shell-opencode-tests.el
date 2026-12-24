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

(defun agent-shell-opencode-tests--call-with-goal-shell (body)
  "Call BODY in an idle shell on session root with a live agent process.
BODY receives a function reporting a session's goal and the process."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state
                                :buffer (current-buffer)
                                :agent-config (agent-shell-opencode-make-agent-config)))
           (process (start-process "fake-opencode" nil "cat"))
           (shell-maker--config (make-shell-maker-config :name "agent"))
           (shell-maker--busy nil))
      (set-process-query-on-exit-flag process nil)
      (map-put! agent-shell--state :init-finished t)
      (map-put! agent-shell--state :client
                (list (cons :process process)))
      (map-put! (map-elt agent-shell--state :session) :id "root")
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-status-display--being-read-p) #'ignore))
            (funcall body
                     (lambda (session-id value)
                       (should-not
                        (agent-shell-opencode--observe-notification
                         `((:state . ,agent-shell--state)
                           (:acp-notification
                            (method . "session/update")
                            (params (sessionId . ,session-id)
                                    (update (sessionUpdate . "session_info_update")
                                            (_meta (opencode/goal . ,value)))))))))
                     process))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest agent-shell-opencode-goal-counts-as-active-test ()
  "A goal keeps the shell active between turns until OpenCode ends it."
  (dolist (end '((((status . "paused") (reason . "Out of rounds")) . " [goal paused]")
                 (((status . "complete")))
                 (nil)))
    (agent-shell-opencode-tests--call-with-goal-shell
     (lambda (report process)
       (let ((label (lambda ()
                      (let ((name (agent-shell-status-display--name)))
                        (when (string-match " \\[goal.*\\'" name) (match-string 0 name)))))
             idle)
         (cl-letf (((symbol-function 'agent-shell--start-idle-timer)
                    (lambda (&rest args) (push (plist-get args :event) idle))))
           ;; A shell started before the slot existed gains it.
           (setq agent-shell--state (assq-delete-all :goal agent-shell--state))
           (funcall report "other" '((status . "active")))
           (should (eq (agent-shell-status-display--status) 'seen))
           (should-not (funcall label))
           (funcall report "root" '((status . "active") (objective . "Ship 100%") (rounds . 0)))
           (should (eq (agent-shell-status-display--status) 'active))
           (should (equal (substring-no-properties (funcall label)) " [goal]"))
           (should (string-search "Ship 100%" (get-text-property 1 'help-echo (funcall label))))
           ;; Metadata without a goal leaves it alone.
           (agent-shell-opencode--observe-notification
            `((:state . ,agent-shell--state)
              (:acp-notification
               (method . "session/update")
               (params (sessionId . "root")
                       (update (sessionUpdate . "session_info_update") (title . "Goal"))))))
           (should (eq (agent-shell-status-display--status) 'active))
           (should-not idle)
           (funcall report "root" (car end))
           (should (eq (agent-shell-status-display--status) 'ready))
           (should (equal (when-let* ((text (funcall label))) (substring-no-properties text))
                          (cdr end)))
           (should (equal idle '(turn-complete)))
           ;; A dead agent cannot report the end of its goal.
           (funcall report "root" '((status . "active")))
           (delete-process process)
           (should-not (agent-shell-status-display--goal-active-p))
           (should-not (funcall label))))))))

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

(ert-deftest agent-shell-opencode-title-handler-matches-profile ()
  "DeepSeek Harness and unrelated ACP clients must not run OpenCode commands."
  (dolist (agent-shell-deepseek-acp-command '(("dsh" "--profile" "acp")
                                             ("another" "acp")))
    (should-not (map-elt (agent-shell-deepseek-make-agent-config) :session-name-handler)))
  (let ((agent-shell-opencode-acp-command '("opencode" "acp"))
        (agent-shell-deepseek-acp-command '("/profiles/opencode-private" "acp")))
    (dolist (config (list (agent-shell-opencode-make-agent-config)
                          (agent-shell-deepseek-make-agent-config)))
      (should (eq (map-elt config :session-name-handler)
                  #'agent-shell-opencode--set-session-name)))))

(ert-deftest agent-shell-opencode-rename-active-and-saved ()
  "Use the launched profile and wait for confirmation before updating labels."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((shell (current-buffer))
           (shell-maker--config (make-shell-maker-config :name "DeepSeek"))
           (agent-shell-deepseek-acp-command '("opencode" "acp"))
           (agent-shell--state (agent-shell--make-state
                                :buffer shell :agent-config (agent-shell-deepseek-make-agent-config)))
           (client '((:command . "/profiles/opencode-private")
                     (:command-params "acp")
                     (:environment-variables "XDG_DATA_HOME=/example/profile")))
           (title "Review \"one\" $HOME & two")
           (original (buffer-name))
           argv sentinel profile)
      (map-put! agent-shell--state :client client)
      (map-put! (map-elt agent-shell--state :session) :id "ses_active")
      (insert "Draft")
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) (list shell)))
                ((symbol-function 'agent-shell-cwd) (lambda (&rest _) "/example/project/"))
                ((symbol-function 'agent-shell--update-header-and-mode-line) #'ignore)
                ((symbol-function 'acp-send-request) (lambda (&rest _) (ert-fail "Unexpected ACP request")))
                ((symbol-function 'make-process)
                 (lambda (&rest args)
                   (setq argv (plist-get args :command)
                         profile (getenv "XDG_DATA_HOME")
                         sentinel (plist-get args :sentinel))
                   'fake))
                ((symbol-function 'process-status) (lambda (_) 'exit))
                ((symbol-function 'process-exit-status) (lambda (_) 0)))
        (agent-shell-rename-session title)
        (should (equal profile "/example/profile"))
        (should (equal (butlast argv) '("/profiles/opencode-private" "api" "session.update"
                                        "--param" "sessionID=ses_active" "--data")))
        (should (equal (gethash "title" (json-parse-string (car (last argv)))) title))
        (should (equal original (buffer-name)))
        (should-error (agent-shell-rename-session "duplicate") :type 'user-error)
        (with-temp-buffer (funcall sentinel 'fake "finished"))
        (should (equal (buffer-name) (concat "DeepSeek @ project / " title)))
        (should (equal (map-nested-elt agent-shell--state '(:session :title)) title))
        (agent-shell-session-name--request "ses_other" "Saved")
        (should (member "sessionID=ses_other" argv))
        (funcall sentinel 'fake "finished")
        (should (equal (map-nested-elt agent-shell--state '(:session :title)) title))
        (should (equal "Draft" (buffer-string)))))))

(ert-deftest agent-shell-opencode-rename-failure-and-timeout ()
  "A failed command or timeout releases the request once, even on late exit."
  (dolist (result '(error timeout))
    (with-temp-buffer
      (let* ((state (agent-shell--make-state :buffer (current-buffer)))
             (client '((:command . "env") (:command-params "VAR=value" "opencode" "--log-level" "warn" "acp")))
             timeout sentinel stopped events)
        (map-put! state :client client)
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest args)
                     (should (equal (seq-take (plist-get args :command) 6)
                                    '("env" "VAR=value" "opencode" "--log-level" "warn" "api")))
                     (setq sentinel (plist-get args :sentinel))
                     'fake))
                  ((symbol-function 'process-status) (lambda (_) 'exit))
                  ((symbol-function 'process-exit-status) (lambda (_) (if (eq result 'error) 1 0)))
                  ((symbol-function 'run-at-time)
                   (lambda (_ _ callback) (setq timeout callback) (timer-create)))
                  ((symbol-function 'process-live-p) (lambda (_) t))
                  ((symbol-function 'delete-process) (lambda (_) (setq stopped t))))
          (agent-shell-opencode--set-session-name
           `((:state . ,state) (:session-id . "ses_other") (:name . "Other")
             (:on-success . ,(lambda () (push 'success events)))
             (:on-failure . ,(lambda (_) (push 'failed events)))))
          (when (eq result 'timeout) (funcall timeout))
          (funcall sentinel 'fake "finished")
          (funcall timeout)
          (should (eq stopped (eq result 'timeout)))
          (should (equal events '(failed))))))))

(ert-deftest agent-shell-opencode-rename-prefers-advertised-acp ()
  "Use the ACP session title method if the server advertises it."
  (let (sent ok)
    (cl-letf (((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (setq sent (plist-get args :request))
                 (funcall (plist-get args :on-success) nil))))
      (agent-shell-opencode--set-session-name
       `((:state (:supports-session-set-title . t))
         (:session-id . "ses_current") (:name . "New")
         (:on-success . ,(lambda () (setq ok t)))))
      (should (equal sent (acp-make-session-set-title-request :session-id "ses_current" :title "New")))
      (should ok))))

(provide 'agent-shell-opencode-tests)
;;; agent-shell-opencode-tests.el ends here
