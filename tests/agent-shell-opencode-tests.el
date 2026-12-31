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
                  ((symbol-function 'agent-shell-status-display--refresh) #'ignore)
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
      (map-put! agent-shell--state :supports-session-close t)
      (map-put! agent-shell--state :supports-session-resume t)
      (map-put! agent-shell--state :supports-session-delete t)
      (map-put! agent-shell--state :client
                (list (cons :process process)))
      (map-put! (map-elt agent-shell--state :session) :id "root")
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-status-display--being-read-p) #'ignore))
            (funcall body
                     (lambda (session-id value)
                       (should (eq (not (equal session-id "root"))
                        (agent-shell-opencode--observe-notification
                         `((:state . ,agent-shell--state)
                           (:acp-notification
                            (method . "session/update")
                            (params (sessionId . ,session-id)
                                    (update (sessionUpdate . "session_info_update")
                                            (_meta (opencode/goal . ,value))))))))))
                     process))
        (when-let* ((timer (map-elt agent-shell--state :opencode-watch-timer))) (cancel-timer timer))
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

(ert-deftest agent-shell-opencode-goal-order-and-watch-test ()
  "A terminal update clears recent output and cannot be undone by an older one."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let ((state agent-shell--state))
       (cl-letf (((symbol-function 'agent-shell--start-idle-timer) #'ignore))
         (funcall report "root" '((status . "active") (updatedAt . 1)))
         (should (timerp (map-elt state :opencode-watch-timer)))
         (should (eq (agent-shell-status) 'busy))
         (should (eq (map-elt state :status) 'busy))
         (map-put! state :tool-calls '(("tool" (:permission-request-id . 0))))
         (should (eq (agent-shell-status) 'blocked))
         (map-put! state :tool-calls nil)
         (agent-shell--put-state state :opencode-worked-at (float-time))
         (funcall report "root" '((status . "complete") (updatedAt . 3)))
         (funcall report "root" '((status . "active") (updatedAt . 2)))
         (should-not (agent-shell-status-display--goal-active-p))
         (should (eq (agent-shell-status) 'ready))
         (should (eq (map-elt state :status) 'ready))
         (should-not (agent-shell-opencode--background-work state nil))
         (let ((agent-shell--state (agent-shell--make-state :buffer (current-buffer))))
           (cl-letf (((symbol-function 'agent-shell-status-display--refresh)
                      (lambda () (ert-fail "Refreshed a newer shell"))))
             (cancel-timer (map-elt state :opencode-watch-timer))
             (agent-shell-opencode--recheck state))))))))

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
        (should (equal (json-serialize (map-elt capabilities 'session)) "{\"compaction\":{}}"))
        (should (map-elt decorated :test-decoration))
        (should (equal request original))
        (let ((prompt (acp-make-session-prompt-request :session-id "root" :prompt [])))
          (should (eq prompt (agent-shell-opencode--decorate-request
                              `((:state . ,agent-shell--state) (:acp-request . ,prompt))))))
        ;; A configuration derived under another identifier still qualifies.
        (map-put! config :identifier 'opencode-remote)
        (should (agent-shell-opencode--shell-p agent-shell--state))
        (map-put! agent-shell--state :agent-config '((:identifier . opencode)))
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

(ert-deftest agent-shell-opencode-additional-directories-test ()
  "Configured directories go with every request that opens a session."
  (with-temp-buffer
    (let* ((state (agent-shell--make-state :buffer (current-buffer)
                                           :agent-config (agent-shell-opencode-make-agent-config)))
           (request (acp-make-session-new-request :cwd "/example"))
           (decorate (lambda () (agent-shell-opencode--decorate-request
                                 `((:state . ,state) (:acp-request . ,request))))))
      (should (eq request (funcall decorate)))
      (let ((agent-shell-opencode-additional-directories '("/example/shared/" "/ssh:host:/data")))
        (should (eq request (funcall decorate)))
        (map-put! state :supports-session-additional-directories t)
        (should (equal (map-nested-elt (funcall decorate) '(:params additionalDirectories))
                       ["/example/shared" "/data"]))
        (should-not (map-nested-elt request '(:params additionalDirectories)))))))

(ert-deftest agent-shell-opencode-goal-paused-by-another-process-test ()
  "A goal stops showing as active once another process must have paused it."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let* ((shell (current-buffer))
            (state agent-shell--state)
            (status (lambda () (map-nested-elt state '(:goal :status))))
            (announce
             (lambda (from)
               (agent-shell-opencode--observe-process
                `((:state . ,from)
                  (:acp-notification
                   (method . "session/update")
                   (params (update (sessionUpdate . "available_commands_update"))))))))
            other)
       (map-put! (map-elt state :client) :process (map-nested-elt state '(:client :process)))
       (with-temp-buffer
         (setq other (agent-shell--make-state :buffer (current-buffer)
                                              :agent-config (copy-alist (map-elt state :agent-config))))
         (map-put! other :client (list (cons :process nil)))
         (setq-local agent-shell--state other)
         (cl-letf (((symbol-function 'agent-shell-buffers)
                    (lambda (&rest _) (list shell (current-buffer))))
                   ((symbol-function 'message) #'ignore)
                   ((symbol-function 'agent-shell--start-idle-timer) #'ignore))
           (funcall announce state)
           (with-current-buffer shell (funcall report "root" '((status . "active"))))
           ;; The same process reporting commands again changes nothing.
           (funcall announce state)
           (should (equal (funcall status) "active"))
           ;; Another agent's process has another database.
           (map-put! (map-elt other :agent-config) :identifier 'opencode-remote)
           (funcall announce other)
           (should (equal (funcall status) "active"))
           (map-put! (map-elt other :agent-config) :identifier 'opencode)
           (map-put! other :client (list (cons :process nil)))
           (funcall announce other)
           (should (equal (funcall status) "paused"))
           ;; Processes this Emacs did not start show only as silence.
           (with-current-buffer shell
             (funcall report "root" '((status . "active")))
             (agent-shell--put-state state :opencode-watched-at (float-time))
             (agent-shell--put-state state :opencode-heard-at (- (float-time) 1700))
             (agent-shell-opencode--recheck state)
             (should (equal (funcall status) "active"))
             (agent-shell--put-state state :opencode-heard-at (- (float-time) 1900))
             (agent-shell--put-state state :tool-calls '(("t" (:status . "in_progress"))))
             (agent-shell-opencode--recheck state)
             (should (equal (funcall status) "active"))
             (agent-shell--put-state state :tool-calls nil)
             (agent-shell-opencode--recheck state)
             (should (equal (funcall status) "paused")))))
       (when-let* ((timer (map-elt state :opencode-watch-timer))) (cancel-timer timer))))))

(ert-deftest agent-shell-opencode-work-outside-a-prompt-test ()
  "Output and children outside a prompt show as waiting until they end."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let* ((state agent-shell--state)
            (update (lambda (kind)
                      (agent-shell-opencode--observe-notification
                       `((:state . ,state)
                         (:acp-notification
                          (method . "session/update")
                          (params (sessionId . "root") (update (sessionUpdate . ,kind))))))))
            (child (lambda (status)
                     (agent-shell-opencode--observe-notification
                      (agent-shell-opencode-tests--child-event state "child" "status" status)))))
       (funcall update "usage_update")
       (should (eq (agent-shell-status-display--status) 'seen))
       ;; A prompt owns its output.
       (map-put! state :active-requests '(((:method . "session/prompt"))))
       (funcall update "agent_message_chunk")
       (map-put! state :active-requests nil)
       (should (eq (agent-shell-status-display--status) 'seen))
       (funcall update "agent_message_chunk")
       (should (eq (agent-shell-status-display--status) 'waiting))
       (map-put! state :opencode-worked-at (- (float-time) 60))
       (map-put! state :tool-calls '(("t" (:status . "in_progress"))))
       (should (eq (agent-shell-status-display--status) 'waiting))
       (map-put! state :tool-calls nil)
       (agent-shell-opencode--recheck state)
       (should (eq (agent-shell-status-display--status) 'ready))
       (funcall child "running")
       (should (equal (agent-shell-opencode--background-work state nil) '("Explore sources")))
       (should-not (agent-shell-opencode--background-work state t))
       (funcall child "completed")
       (should (eq (agent-shell-status-display--status) 'ready))
       (when-let* ((timer (map-elt state :opencode-watch-timer))) (cancel-timer timer))))))

(ert-deftest agent-shell-opencode-interrupt-between-turns-test ()
  "Interrupting outside a prompt closes and reattaches the session."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let ((state agent-shell--state) (agent-shell-confirm-interrupt nil) sent cancelled)
       (cl-letf (((symbol-function 'acp-send-request) (lambda (&rest args) (push args sent)))
                 ((symbol-function 'acp-send-notification) (lambda (&rest _) (setq cancelled t)))
                 ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                 ((symbol-function 'message) #'ignore))
         ;; An idle session is left alone: OpenCode deletes an unused one on close.
         (agent-shell-interrupt)
         (should cancelled)
         (should-not sent)
         (setq cancelled nil)
         (funcall report "root" '((status . "active")))
         (agent-shell-interrupt)
         (should-not cancelled)
         (should (equal (map-nested-elt (plist-get (car sent) :request) '(:method)) "session/close"))
         (funcall (plist-get (car sent) :on-success) nil)
         (should (equal (map-nested-elt state '(:goal :status)) "paused"))
         (should (equal (map-nested-elt (plist-get (car sent) :request) '(:method)) "session/resume"))
         (should (equal (map-nested-elt (plist-get (car sent) :request) '(:params sessionId)) "root"))
         ;; A running prompt is cancelled as usual.
         (funcall report "root" '((status . "active")))
         (setq sent nil)
         (map-put! state :opencode-retry
                   (list (cons :at (+ (float-time) 30))
                         (cons :description "Provider retry 1")))
         (let ((shell-maker--busy t)) (agent-shell-interrupt))
         (should cancelled)
         (should-not sent)
         (should-not (map-elt state :opencode-retry)))
       (when-let* ((timer (map-elt state :opencode-watch-timer))) (cancel-timer timer))))))

(ert-deftest agent-shell-opencode-commands-wait-for-the-turn-test ()
  "Commands are queued under their own name instead of steered as text."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let ((state agent-shell--state) sent submitted)
       (map-put! state :supports-steering t)
       (map-put! state :available-commands
                 '(((name . "goal")) ((name . "compact")) ((name . "review-skill"))))
       (cl-letf (((symbol-function 'acp-send-request) (lambda (&rest args) (push args sent)))
                 ((symbol-function 'shell-maker-busy) (lambda (&rest _) t))
                 ((symbol-function 'message) #'ignore)
                 ((symbol-function 'agent-shell--insert-to-shell-buffer)
                  (lambda (&rest args) (push (plist-get args :text) submitted))))
         (agent-shell--prompt-queue-enqueue :prompt "first")
         (should (agent-shell--prompt-queue-handle-busy "/Goal Ship /it"))
         (agent-shell--prompt-queue-enqueue :prompt "last")
         (should-not sent)
         (should (equal (map-elt state :pending-prompts) '("first" "/goal Ship /it" "last")))
         ;; OpenCode attaches skills to steered input, so these go at once.
         (should (agent-shell--prompt-queue-handle-busy "/review-skill now"))
         (should (agent-shell--prompt-queue-handle-busy "/etc/hosts is wrong"))
         (should (= (length sent) 2))
         (dotimes (_ 3) (agent-shell--prompt-queue-process-next))
         (should (equal (nreverse submitted) '("first" "/goal Ship /it" "last"))))))))

(ert-deftest agent-shell-opencode-goal-command-test ()
  "The goal command submits /goal, or asks the agent for a goal if given none."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let (submitted)
       (map-put! agent-shell--state :available-commands '(((name . "goal"))))
       (cl-letf (((symbol-function 'agent-shell-shell-buffer) (lambda (&rest _) (current-buffer)))
                 ((symbol-function 'agent-shell-initialized-p) #'always)
                 ((symbol-function 'agent-shell--prompt-input) #'ignore)
                 ((symbol-function 'agent-shell-insert)
                  (lambda (&rest args) (push (plist-get args :text) submitted))))
         (agent-shell-goal "set" "Ship it")
         (agent-shell-goal "pause")
         (should (equal submitted '("/goal pause" "/goal Ship it")))
         (agent-shell-goal "set" " ")
         (should (equal (car submitted) agent-shell-goal--write-prompt)))))))

(ert-deftest agent-shell-opencode-compaction-and-session-list-test ()
  "Compactions share one fragment, and subagent sessions are not offered."
  (with-temp-buffer
    (let ((state (agent-shell--make-state :buffer (current-buffer))) rendered sessions)
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args)
                   (push (list (plist-get args :block-id) (plist-get args :body) (plist-get args :append))
                         rendered)))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (funcall (plist-get args :on-success)
                            '((sessions . [((sessionId . "child")
                                            (_meta (opencode/child-session (id . "child"))))
                                           ((sessionId . "root"))]))))))
        (dolist (update '(((sessionUpdate . "compaction_update") (compactionId . "c") (status . "in_progress"))
                          ((sessionUpdate . "compaction_summary_chunk") (compactionId . "c")
                           (content (type . "text") (text . "Sum")))
                          ((sessionUpdate . "compaction_update") (compactionId . "c") (status . "completed")
                           (summary . [((type . "text") (text . "Summary"))]))
                          ((sessionUpdate . "compaction_update") (compactionId . "d") (status . "failed")
                           (summary . nil) (error . "Too large"))
                          ((sessionUpdate . "compaction_summary_chunk") (compactionId . "e")
                           (content (type . "text") (text . "Partial")))
                          ((sessionUpdate . "compaction_update") (compactionId . "e") (status . "cancelled")
                           (summary . nil))
                          ;; Without a summary, the streamed text stays.
                          ((sessionUpdate . "compaction_update") (compactionId . "f") (status . "completed"))))
          (agent-shell--on-notification
           :state state :acp-notification `((method . "session/update") (params (update . ,update)))))
        (should (equal (nreverse rendered)
                       '(("c" nil nil) ("c" "Sum" t) ("c" "Summary" nil) ("d" "Too large" nil)
                         ("e" "Partial" t) ("e" "No summary was saved." nil) ("f" nil nil))))
        (agent-shell--list-sessions :state state :cwd "/example" :on-success (lambda (found) (setq sessions found)))
        (should (equal sessions '(((sessionId . "root")))))))))

;; OpenCode withdraws a question once it is settled elsewhere, and lets one
;; asked by a subagent outlast the prompt.
(ert-deftest agent-shell-opencode-withdrawn-and-lasting-questions-test ()
  "Withdrawn questions settle, and a turn's end keeps unanswered ones."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let ((state agent-shell--state) sent
           (withdraw (lambda (id)
                       (agent-shell--on-notification
                        :state agent-shell--state
                        :acp-notification `((method . "$/cancel_request")
                                            (params (requestId . ,id)))))))
       (cl-letf (((symbol-function 'acp-send-response)
                  (lambda (&rest args) (push (plist-get args :response) sent)))
                 ((symbol-function 'agent-shell--update-fragment) #'ignore)
                 ((symbol-function 'agent-shell--delete-fragment) #'ignore)
                 ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                 ((symbol-function 'agent-shell--jump-to-latest-pending-prompt-in-all-buffers) #'ignore)
                 ((symbol-function 'agent-shell-elicitation--jump-in-all-buffers) #'ignore))
         (map-put! state :tool-calls '(("a" (:permission-request-id . 0) (:status . "pending"))
                                       ("b" (:permission-request-id . 1) (:status . "pending"))))
         (funcall withdraw 0)
         (should (equal (map-nested-elt (car sent) '(:result outcome outcome)) "cancelled"))
         (should-not (agent-shell--permission-pending-p :tool-call-id "a"))
         (should (agent-shell--permission-pending-p :tool-call-id "b"))
         (map-put! state :tool-calls nil)
         (agent-shell--on-request
          :state state
          :acp-request '((id . 2) (method . "elicitation/create")
                         (params (mode . "form") (message . "Which?")
                                 (requestedSchema (type . "object")
                                                  (properties (pick (type . "string")))))))
         (agent-shell-elicitation--clear :state state)
         (should (agent-shell-elicitation--pending-p))
         (should-not (agent-shell--active-requests-p state))
         (funcall withdraw 2)
         (should (equal (map-nested-elt (car sent) '(:result action)) "cancel"))
         (should-not (agent-shell-elicitation--pending-p))
         (agent-shell-elicitation--clear :state state)
         (should-not (map-elt state :elicitations))
         ;; A request already answered needs nothing more.
         (setq sent nil)
         (funcall withdraw 2)
         (should-not sent)
         ;; A missing id must not match a tool call whose permission was answered.
         (map-put! state :tool-calls '(("a" (:status . "completed"))))
         (agent-shell--on-notification
          :state state
          :acp-notification '((method . "$/cancel_request") (params)))
         (should-not sent)
         ;; Answering again after the withdrawal sends nothing further.
         (map-put! state :tool-calls '(("b" (:permission-request-id . 1) (:status . "pending"))))
         (funcall withdraw 1)
         (should (= (length sent) 1))
         (agent-shell--send-permission-response
          :client nil :request-id 1 :cancelled t :state state :tool-call-id "b")
         (should (= (length sent) 1)))))))

(ert-deftest agent-shell-opencode-response-reentry-test ()
  "A failed write is retryable and a withdrawal inside the write sends once."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let ((state agent-shell--state) sent fail)
       (cl-letf (((symbol-function 'acp-send-response)
                  (lambda (&rest args)
                    (when fail (error "Write refused"))
                    (let ((id (map-elt (plist-get args :response) :request-id)))
                      (push id sent)
                      (when (= (length sent) 1)
                        (agent-shell--withdraw-request state id)))))
                 ((symbol-function 'agent-shell--update-fragment) #'ignore)
                 ((symbol-function 'agent-shell--delete-fragment) #'ignore)
                 ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                 ((symbol-function 'agent-shell--jump-to-latest-pending-prompt-in-all-buffers) #'ignore)
                 ((symbol-function 'agent-shell-elicitation--jump-in-all-buffers) #'ignore))
         (map-put! state :tool-calls (copy-tree '(("a" (:permission-request-id . 0)))))
         (agent-shell--on-request
          :state state
          :acp-request '((id . 1) (method . "session/request_permission") (params (toolCall (toolCallId . "a")))))
         (should (equal sent '(1)))
         (setq sent nil fail t)
         (should-error (agent-shell--withdraw-request state 0))
         (should (agent-shell--permission-pending-p :tool-call-id "a"))
         (setq fail nil)
         (agent-shell--withdraw-request state 0)
         (should (equal sent '(0)))
         (should-not (agent-shell--permission-pending-p :tool-call-id "a"))
         (setq sent nil)
         (agent-shell--on-request
          :state state
          :acp-request '((id . 3) (method . "elicitation/create")
                         (params (mode . "form") (message . "Which?")
                                 (requestedSchema (type . "object")
                                                  (properties (pick (type . "string")))))))
         (agent-shell--withdraw-request state 3)
         (should (equal sent '(3)))
         (should-not (agent-shell-elicitation--pending-p)))))))

(ert-deftest agent-shell-opencode-retry-and-prompt-note-test ()
  "A scheduled retry shows as waiting, and the prompt tells of a running goal."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let* ((state agent-shell--state)
            (retry (lambda (value)
                     (agent-shell-opencode--observe-notification
                      `((:state . ,state)
                        (:acp-notification
                         (method . "session/update")
                         (params (sessionId . "root")
                                 (update (sessionUpdate . "session_info_update")
                                         (_meta (opencode/retry . ,value)))))))))
            (note (lambda ()
                    (when (overlayp agent-shell-opencode--prompt-note)
                      (substring-no-properties
                       (overlay-get agent-shell-opencode--prompt-note 'before-string)))))
            (inhibit-message t))
       (insert "OpenCode> ")
       (setq-local comint-last-prompt (cons (copy-marker (point-min)) (copy-marker (point-max))))
       (funcall report "root" '((status . "active") (rounds . 2) (maxRounds . 50)))
       (should (string-prefix-p "Working on the goal, round 2 of 50.  Type" (funcall note)))
       (let ((shell-maker--busy t))
         (funcall retry `((attempt . 2) (error (type . "provider.internal"))
                          (nextRetryAt . ,(format-time-string "%FT%T.000Z" (time-add nil 30) t))))
         (should-not (funcall note))
         (should (eq (agent-shell-status-display--status) 'waiting))
         (should (string-match-p "Provider retry 2 at .* (provider.internal)"
                                 (car (agent-shell-opencode--background-work state t))))
         (funcall retry nil)
         (should (eq (agent-shell-status-display--status) 'active)))
       (cl-letf (((symbol-function 'agent-shell--start-idle-timer) #'ignore))
         (funcall report "root" '((status . "complete"))))
       (should-not (funcall note))
       (when-let* ((timer (map-elt state :opencode-watch-timer))) (cancel-timer timer))))))

(ert-deftest agent-shell-opencode-delete-session-test ()
  "Deleting offers saved sessions that no shell has open."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let (sent offered (inhibit-message t))
       (cl-letf (((symbol-function 'agent-shell-opencode--shell-state) (lambda () agent-shell--state))
                 ((symbol-function 'agent-shell-initialized-p) (lambda () t))
                 ((symbol-function 'agent-shell-buffers) (lambda () (list (current-buffer))))
                 ((symbol-function 'agent-shell-cwd) (lambda () "/tmp"))
                 ((symbol-function 'agent-shell--list-sessions)
                  (lambda (&rest args)
                    (funcall (plist-get args :on-success)
                             '(((sessionId . "root") (title . "Open"))
                               ((sessionId . "old") (title . "Saved"))))))
                 ((symbol-function 'completing-read)
                  (lambda (_prompt choices &rest _) (setq offered choices) (caar choices)))
                 ((symbol-function 'yes-or-no-p) (lambda (_) t))
                 ((symbol-function 'acp-send-request)
                  (lambda (&rest args) (setq sent (plist-get args :request)))))
         (agent-shell-opencode-delete-session)
         (should (equal (mapcar #'cdr offered) '("old")))
         (should (equal (map-elt sent :method) "session/delete"))
         (should (equal (map-nested-elt sent '(:params sessionId)) "old"))
         (setq sent nil)
         (cl-letf (((symbol-function 'yes-or-no-p)
                    (lambda (_)
                      (map-put! agent-shell--state :client (copy-alist (map-elt agent-shell--state :client)))
                      t)))
           (agent-shell-opencode-delete-session)
           (should-not sent)))))))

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
                    ((symbol-function 'agent-shell-status-display--refresh) #'ignore)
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
      (cl-letf (((symbol-function 'agent-shell-status-display--refresh) #'ignore))
        (dolist (id '("first" "second" "third"))
          (agent-shell-opencode--observe-notification
           (agent-shell-opencode-tests--child-event state id "status" "running"))))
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

(ert-deftest agent-shell-opencode-official-cli-aliases-test ()
  "Session naming keeps the selected executable and its launch arguments."
  (dolist (program '("opencode" "opencode2" "opencode-native"))
    (let ((command (list "env" "PROFILE=work" (concat "/bin/" program) "--log-level" "warn" "acp")))
      (should (equal (agent-shell-opencode--api-command command)
                     (append (butlast command) '("api")))))))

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
        (should (equal (butlast argv) '("/profiles/opencode-private" "api" "session.update" "--standalone"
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

(ert-deftest agent-shell-opencode-prompt-note-lifecycle-test ()
  "The prompt note clears on submit, returns on turn end, and updates on child status."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let* ((state agent-shell--state)
            (note (lambda ()
                    (when (overlayp agent-shell-opencode--prompt-note)
                      (substring-no-properties
                       (overlay-get agent-shell-opencode--prompt-note 'before-string))))))
       (insert "OpenCode> half-typed draft")
       (setq-local comint-last-prompt (cons (copy-marker 1) (copy-marker 11)))
       (funcall report "root" '((status . "active") (rounds . 1) (maxRounds . 10)))
       (should (string-prefix-p "Working on the goal, round 1 of 10." (funcall note)))
       ;; Output landing above the prompt leaves note on the prompt and draft intact.
       (let ((agent-shell-persistent-prompt-enabled t))
         (agent-shell--with-buffer-narrowed-to (car comint-last-prompt)
           (goto-char (point-max))
           (insert "Agent output\n")))
       (should (equal (buffer-string) "Agent output\nOpenCode> half-typed draft"))
       (should (= (overlay-start agent-shell-opencode--prompt-note)
                  (marker-position (car comint-last-prompt))))
       (should (= (overlay-end agent-shell-opencode--prompt-note)
                  (marker-position (cdr comint-last-prompt))))
       ;; Submitting a prompt clears the note immediately instead of stranding it.
       (let ((shell-maker--busy t))
         (agent-shell-opencode--decorate-request
          `((:state . ,state) (:acp-request . ((:method . "session/prompt"))))))
       (should-not (funcall note))
       ;; Finishing the turn restores the note immediately while the goal is active.
       (agent-shell-opencode--on-turn-end)
       (should (string-prefix-p "Working on the goal, round 1 of 10." (funcall note)))
       ;; Child status updates refresh the note immediately outside a goal.
       (cl-letf (((symbol-function 'agent-shell--start-idle-timer) #'ignore))
         (funcall report "root" '((status . "complete"))))
       (should-not (funcall note))
       (agent-shell-opencode--observe-notification
        (agent-shell-opencode-tests--child-event state "child" "status" "running"))
       (should (string-prefix-p "Explore sources." (funcall note)))
       (agent-shell-opencode--observe-notification
        (agent-shell-opencode-tests--child-event state "child" "status" "completed"))
       (should-not (funcall note))
       (when-let* ((timer (map-elt state :opencode-watch-timer))) (cancel-timer timer))))))

(ert-deftest agent-shell-opencode-cross-turn-elicitation-namespace-test ()
  "An elicitation that outlasts its turn re-renders in its original namespace."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let ((state agent-shell--state) namespaces)
       (map-put! state :request-count 1)
       (cl-letf (((symbol-function 'acp-send-response) #'ignore)
                 ((symbol-function 'agent-shell--update-fragment)
                  (lambda (&rest args) (push (plist-get args :namespace-id) namespaces)))
                 ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                 ((symbol-function 'agent-shell--jump-to-latest-pending-prompt-in-all-buffers) #'ignore)
                 ((symbol-function 'agent-shell-elicitation--jump-in-all-buffers) #'ignore))
         (agent-shell--on-request
          :state state
          :acp-request '((id . 0) (method . "elicitation/create")
                         (params (mode . "form") (message . "Continue?")
                                 (requestedSchema (type . "object")
                                                  (properties (ok (type . "boolean")))))))
         (agent-shell-elicitation--clear :state state)
         ;; A later turn advances :request-count; settling still targets namespace 1.
         (map-put! state :request-count 2)
         (agent-shell--on-notification
          :state state
          :acp-notification '((method . "$/cancel_request") (params (requestId . 0))))
         (should (equal namespaces '(1 1))))))))

(ert-deftest agent-shell-opencode-write-goal-test ()
  "The goal the agent writes is queued once its turn ends, and only then."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (map-put! agent-shell--state :available-commands '(((name . "goal"))))
     (let* (submitted fail request
            (run (lambda (chunks event data)
                   (map-put! agent-shell--state :pending-prompts nil)
                   (agent-shell-write-goal "the parser")
                   (dolist (chunk chunks)
                     (agent-shell--emit-event :event 'agent-message-chunk
                                              :data `((:text-chunk . ,chunk))))
                   (should-not (map-elt agent-shell--state :pending-prompts))
                   (map-put! agent-shell--state :active-requests nil)
                   (agent-shell--emit-event :event event :data (cons (cons :request request) data))
                   (should-not (map-elt agent-shell--state :event-subscriptions))
                   (map-elt agent-shell--state :pending-prompts)))
            (done '((:stop-reason . "end_turn"))))
       (cl-letf (((symbol-function 'agent-shell--prompt-input) #'ignore)
                 ((symbol-function 'message) #'ignore)
                 ((symbol-function 'agent-shell-insert)
                  (lambda (&rest args)
                    (when fail (error "Not sent"))
                    (setq submitted (plist-get args :text)
                          request (list (cons :method "session/prompt")))
                    (agent-shell--emit-event :event 'input-submitted
                                             :data (list (cons :prompt submitted) (cons :request request)))
                    (map-put! agent-shell--state :active-requests (list request))
                    t)))
         (should (equal (funcall run '("I put it in <goal> tags.\n<go" "al>\nShip it\n\nTest it" "\n</goal>") 'turn-complete done)
                        '("/goal Ship it\n\nTest it")))
         (should (string-suffix-p "The goal should cover: the parser" submitted))
         (should-not (funcall run '("No goal") 'turn-complete done))
         (should-not (funcall run '("<goal>Ship it</goal>") 'turn-complete '((:stop-reason . "cancelled"))))
         (should-not (funcall run '("<goal>Ship it</goal>") 'turn-failed nil))
         (should-not (funcall run '("<goal>Clear</goal>") 'turn-complete done))
         (dolist (scenario '(steer error replay stale wrong-turn))
           (agent-shell-write-goal)
           (agent-shell--emit-event :event 'agent-message-chunk
                                    :data '((:text-chunk . "<goal>Other</goal>")))
           (pcase scenario
             ('steer (agent-shell--emit-event :event 'input-submitted :data '((:prompt . "change"))))
             ('error (agent-shell--emit-event :event 'error))
             ('replay (agent-shell--emit-event :event 'session-restored))
             ('stale (map-put! (map-elt agent-shell--state :session) :id "other"))
             ('wrong-turn (setq request (copy-tree request))))
           (map-put! agent-shell--state :active-requests nil)
           (dotimes (_ 2)
             (agent-shell--emit-event :event 'turn-complete :data (cons (cons :request request) done)))
           (map-put! (map-elt agent-shell--state :session) :id "root")
           (should-not (map-elt agent-shell--state :event-subscriptions))
           (should-not (map-elt agent-shell--state :pending-prompts)))
         (setq fail t)
         (should-error (agent-shell-write-goal))
         (should-not (map-elt agent-shell--state :event-subscriptions)))))))

(ert-deftest agent-shell-opencode-same-prompt-ownership-test ()
  "Equal concurrent requests release only themselves, including on error."
  (let ((state (agent-shell--make-state :buffer (current-buffer)))
        (prompt '((:method . "session/prompt")))
        callbacks results)
    (cl-letf (((symbol-function 'acp-send-request)
               (lambda (&rest args) (push (plist-get args :on-success) callbacks))))
      (dotimes (_ 2)
        (agent-shell--send-request :state state :request (copy-tree prompt)
                                   :on-success (lambda (value) (push value results))))
      (funcall (car callbacks) 'second)
      (funcall (car callbacks) 'duplicate)
      (should (equal (map-elt state :active-requests) (list prompt)))
      (funcall (cadr callbacks) 'first)
      (should (equal results '(first second))))
    (cl-letf (((symbol-function 'acp-send-request) (lambda (&rest _) (error "Offline"))))
      (should-error (agent-shell--send-request :state state :request prompt))
      (should-not (map-elt state :active-requests)))))

(ert-deftest agent-shell-opencode-goal-real-turn-events-test ()
  "Use the shell's actual request bookkeeping, events and queue drain."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let ((agent-shell--transcript-file nil)
           (agent-shell-show-usage-at-turn-end nil)
           (agent-shell-show-busy-indicator nil)
           (agent-shell-persistent-prompt-enabled nil)
           sent done)
       (map-put! agent-shell--state :available-commands '(((name . "goal"))))
       (cl-letf (((symbol-function 'agent-shell--prompt-input) #'ignore)
                 ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                 ((symbol-function 'agent-shell--finish-output) #'ignore)
                 ((symbol-function 'agent-shell--update-streamed-fragment) #'ignore)
                 ((symbol-function 'agent-shell--insert-to-shell-buffer)
                  (lambda (&rest args) (push (plist-get args :text) sent)))
                 ((symbol-function 'acp-send-request)
                  (lambda (&rest args) (setq done (plist-get args :on-success))))
                 ((symbol-function 'agent-shell-insert)
                  (lambda (&rest args)
                    (agent-shell--send-command :prompt (plist-get args :text)
                                               :shell-buffer (current-buffer))
                    t)))
         (agent-shell-goal "set" "")
         (should (agent-shell--active-requests-p agent-shell--state))
         (agent-shell--on-notification
          :state agent-shell--state
          :acp-notification '((method . "session/update")
                              (params (sessionId . "root")
                                      (update (sessionUpdate . "agent_message_chunk")
                                              (content (type . "text") (text . "<goal>Ship it</goal>"))))))
         (funcall done '((stopReason . "end_turn")))
         (should (equal sent '("/goal Ship it")))
         (should-not (map-elt agent-shell--state :pending-prompts))
         (should-not (map-elt agent-shell--state :event-subscriptions)))))))

(ert-deftest agent-shell-opencode-long-goal-test ()
  "A goal over OpenCode's limit is saved whole, and the goal sent names the file."
  (let* ((directory (make-temp-file "agent-shell-goals-" t))
         (agent-shell-dot-subdir-function (lambda (subdir) (expand-file-name subdir directory)))
         (attachment '((type . "resource_link") (name . "a") (uri . "file:///a")))
         (shorten (lambda (text)
                    (append (map-nested-elt
                             (agent-shell-opencode--shorten-goal
                              `((:method . "session/prompt")
                                (:params (sessionId . "s")
                                         (prompt . [((type . "text") (text . ,text)) ,attachment]))))
                             '(:params prompt))
                            nil)))
         (size (lambda (text) (/ (length (encode-coding-string text 'utf-16le)) 2))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () directory))
                  ((symbol-function 'message) #'ignore))
          ;; Whatever OpenCode accepts goes out unchanged, as do other prompts.
          (dolist (text (list "/goal pause"
                              (concat "/goal " (make-string 4000 ?x))
                              (concat "/goal a" (make-string 5000 ?\n) "b")
                              (concat "/goals " (make-string 5000 ?x))
                              (make-string 5000 ?x)))
            (should (equal (map-elt (car (funcall shorten text)) 'text) text)))
          (should-not (file-exists-p (expand-file-name "goals" directory)))
          (dolist (objective (list (concat "First line\nSecond line\n" (make-string 5000 ?x))
                                   (concat "One emoji " (string #x1f600) (make-string 5000 ?x))
                                   (make-string 3000 #x1f600)))
            (let* ((blocks (funcall shorten (concat "/goal " objective)))
                   (sent (string-remove-prefix "/goal " (map-elt (car blocks) 'text)))
                   (file (and (string-match "in the file \\(.+?\\.md\\)\\." sent)
                              (match-string 1 sent))))
              (should (<= 3999 (funcall size sent) 4000))
              (should (string-prefix-p (substring objective 0 10) sent))
              (should (equal (cdr blocks) (list attachment)))
              (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                             (concat objective "\n")))))
          ;; A directory on another host than the agent's is not used.
          (let ((agent-shell-dot-subdir-function (lambda (_) "/ssh:elsewhere:/goals"))
                (fallback (expand-file-name "fallback" directory)))
            (cl-letf (((symbol-function 'agent-shell--dot-subdir-in-repo) (lambda (_) fallback)))
              (funcall shorten (concat "/goal " (make-string 5000 ?x)))
              (should (directory-files fallback nil "\\.md\\'")))))
      (delete-directory directory t))))

(ert-deftest agent-shell-opencode-interrupt-late-close-test ()
  "A rejected write releases the guard and late close cannot resume another client."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let ((state agent-shell--state) sent)
       (funcall report "root" '((status . "active")))
       (cl-letf (((symbol-function 'acp-send-request) (lambda (&rest _) (error "Offline"))))
         (should-error (agent-shell-opencode--interrupt state))
         (should-not (map-elt state :opencode-interrupting)))
       (cl-letf (((symbol-function 'acp-send-request) (lambda (&rest args) (push args sent))))
         (agent-shell-opencode--interrupt state)
         (map-put! state :client (copy-alist (map-elt state :client)))
         (funcall (plist-get (car sent) :on-success) nil)
         (should (= 1 (length sent)))
         (should (agent-shell-status-display--goal-active-p))
         (should-not (map-elt state :opencode-interrupting)))))))

(ert-deftest agent-shell-opencode-double-interrupt-and-tool-cleanup-test ()
  "A second interrupt while closing is ignored, and closed tools are cleared."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let ((state agent-shell--state) (agent-shell-confirm-interrupt nil) sent)
       (map-put! state :tool-calls '(("t1" (:status . "in_progress"))
                                     ("t2" (:status . "pending") (:permission-request-id . 5))))
       (cl-letf (((symbol-function 'acp-send-request) (lambda (&rest args) (push args sent)))
                 ((symbol-function 'acp-send-response) #'ignore)
                 ((symbol-function 'agent-shell--delete-fragment) #'ignore)
                 ((symbol-function 'agent-shell--jump-to-latest-pending-prompt-in-all-buffers) #'ignore)
                 ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                 ((symbol-function 'message) #'ignore))
         (funcall report "root" '((status . "active")))
         (agent-shell-interrupt)
         (agent-shell-interrupt)
         (should (= (length sent) 1))
         (should (equal (map-elt (plist-get (car sent) :request) :method) "session/close"))
         (funcall (plist-get (car sent) :on-success) nil)
         (should-not (agent-shell-opencode--running-tool-p state))
         (funcall (plist-get (car sent) :on-success) '((configOptions . [])))
         (should-not (map-elt state :opencode-interrupting)))
       (when-let* ((timer (map-elt state :opencode-watch-timer))) (cancel-timer timer))))))

(ert-deftest agent-shell-opencode-delete-session-edge-cases-test ()
  "Refusals report messages instead of signalling inside async response handlers."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (_report _process)
     (let (sent notices)
       (cl-letf (((symbol-function 'agent-shell-opencode--shell-state) (lambda () agent-shell--state))
                 ((symbol-function 'agent-shell-initialized-p) (lambda () t))
                 ((symbol-function 'agent-shell-buffers) (lambda () (list (current-buffer))))
                 ((symbol-function 'agent-shell-cwd) (lambda () "/tmp"))
                 ((symbol-function 'agent-shell--list-sessions)
                  (lambda (&rest args)
                    (funcall (plist-get args :on-success)
                             '(((sessionId . "root") (title . "Open"))))))
                 ((symbol-function 'acp-send-request)
                  (lambda (&rest args) (push args sent)))
                 ((symbol-function 'message)
                  (lambda (fmt &rest args) (push (apply #'format fmt args) notices))))
         (agent-shell-opencode-delete-session)
         (should-not sent)
         (should (equal notices '("No saved sessions to delete"))))))))

(ert-deftest agent-shell-opencode-child-standard-compaction-and-empty-summary-test ()
  "Child standard compaction updates and empty summary arrays are handled."
  (with-temp-buffer
    (let ((state (agent-shell--make-state :buffer (current-buffer))) rendered)
      (map-put! state :session '((:id . "root")))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) rendered))))
        (agent-shell-opencode--observe-notification
         (agent-shell-opencode-tests--child-event
          state "child" "update"
          '((sessionUpdate . "compaction_update") (compactionId . "c1") (status . "completed"))))
        (let ((child (map-nested-elt (agent-shell-opencode--children state) '(:children "child"))))
          (should (string-match-p "Context compaction: completed" (map-elt child :history))))
        (agent-shell--on-notification
         :state state
         :acp-notification '((method . "session/update")
                             (params (update (sessionUpdate . "compaction_update")
                                             (compactionId . "c2")
                                             (status . "completed")
                                             (summary . [])))))
        (should (equal rendered '("No summary was saved.")))))))

(ert-deftest agent-shell-opencode-session-capability-gates-test ()
  "Unadvertised lifecycle operations preserve the usual cancellation path."
  (agent-shell-opencode-tests--call-with-goal-shell
   (lambda (report _process)
     (let ((state agent-shell--state) (agent-shell-confirm-interrupt nil) cancelled)
       (cl-letf (((symbol-function 'acp-send-request)
                  (lambda (&rest _) (ert-fail "Unadvertised session request")))
                 ((symbol-function 'acp-send-notification)
                  (lambda (&rest args)
                    (push (map-elt (plist-get args :notification) :method) cancelled)))
                 ((symbol-function 'agent-shell-opencode--shell-state) (lambda () state))
                 ((symbol-function 'agent-shell-initialized-p) (lambda () t))
                 ((symbol-function 'agent-shell--list-sessions)
                  (lambda (&rest _) (ert-fail "Listed sessions without deletion support")))
                 ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                 ((symbol-function 'message) #'ignore))
         (funcall report "root" '((status . "active")))
         (dolist (missing '(:supports-session-close :supports-session-resume))
           (map-put! state missing nil)
           (agent-shell-interrupt)
           (map-put! state missing t))
         (should (equal cancelled '("session/cancel" "session/cancel")))
         (map-put! state :supports-session-delete nil)
         (should-error (agent-shell-opencode-delete-session) :type 'user-error))))))

(ert-deftest agent-shell-opencode-child-compaction-summary-test ()
  "Child compaction summaries remain inspectable without duplicate final text."
  (with-temp-buffer
    (let ((state (agent-shell--make-state :buffer (current-buffer))))
      (map-put! state :session '((:id . "root")))
      (dolist (update '(((sessionUpdate . "compaction_summary_chunk") (compactionId . "c1")
                         (content (type . "text") (text . "Keep ")))
                        ((sessionUpdate . "compaction_summary_chunk") (compactionId . "c1")
                         (content (type . "text") (text . "the invariant.")))
                        ((sessionUpdate . "compaction_update") (compactionId . "c1") (status . "completed")
                         (summary . [((type . "text") (text . "Keep the invariant."))]))
                        ((sessionUpdate . "compaction_update") (compactionId . "c2") (status . "completed")
                         (summary . [((type . "text") (text . "A saved summary."))]))))
        (should (agent-shell-opencode--observe-notification
                 (agent-shell-opencode-tests--child-event state "child" "update" update))))
      (let ((history (map-nested-elt (agent-shell-opencode--children state) '(:children "child" :history))))
        (should (string-match-p "Compaction summary:\nKeep the invariant\\." history))
        (with-temp-buffer
          (insert history)
          (should (= 1 (how-many "Keep the invariant\\." (point-min) (point-max)))))
        (should (string-match-p "A saved summary\\." history))))))

(provide 'agent-shell-opencode-tests)
;;; agent-shell-opencode-tests.el ends here
