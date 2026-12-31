;;; agent-shell-xai-tests.el --- Tests for agent-shell-xai -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-xai)

;;; Code:

(ert-deftest agent-shell-xai-session-meta-follows-disabled-global-fs-test ()
  "Test `agent-shell-xai--session-meta' disables ACP filesystem access."
  (let ((agent-shell-xai-yolo-mode nil)
        (agent-shell-xai-auto-mode nil)
        (agent-shell-text-file-capabilities nil)
        (agent-shell-xai-default-model-id nil))
    (should (equal (agent-shell-xai--session-meta)
                   '((clientFsRead . :false)
                     (clientFsWrite . :false)
                     (clientStatusLine . t))))))

(ert-deftest agent-shell-xai-session-meta-can-enable-fs-test ()
  "Test Grok session metadata can enable ACP filesystem access."
  (let ((agent-shell-xai-yolo-mode nil)
        (agent-shell-xai-auto-mode nil)
        (agent-shell-text-file-capabilities t)
        (agent-shell-xai-default-model-id nil))
    (should (equal (agent-shell-xai--session-meta)
                   '((clientFsRead . t)
                     (clientFsWrite . t)
                     (clientStatusLine . t))))))

(ert-deftest agent-shell-xai-session-meta-yolo-and-model-test ()
  "Test `agent-shell-xai--session-meta' includes yoloMode and modelId."
  (let ((agent-shell-xai-yolo-mode t)
        (agent-shell-xai-auto-mode t)
        (agent-shell-text-file-capabilities nil)
        (agent-shell-xai-default-model-id "grok-build"))
    (should (equal (agent-shell-xai--session-meta)
                   '((clientFsRead . :false)
                     (clientFsWrite . :false)
                     (clientStatusLine . t)
                     (yoloMode . t)
                     (modelId . "grok-build"))))))

(ert-deftest agent-shell-xai-session-meta-auto-mode-test ()
  "Test `agent-shell-xai--session-meta' sends autoMode when yolo is off."
  (let ((agent-shell-xai-yolo-mode nil)
        (agent-shell-xai-auto-mode t)
        (agent-shell-text-file-capabilities nil)
        (agent-shell-xai-default-model-id nil))
    (should (equal (agent-shell-xai--session-meta)
                   '((clientFsRead . :false)
                     (clientFsWrite . :false)
                     (clientStatusLine . t)
                     (autoMode . t))))))

(ert-deftest agent-shell-xai-session-meta-model-function-test ()
  "Test `agent-shell-xai--session-meta' calls a function default model."
  (let ((agent-shell-xai-yolo-mode nil)
        (agent-shell-xai-auto-mode nil)
        (agent-shell-text-file-capabilities nil)
        (agent-shell-xai-default-model-id (lambda () "dynamic-model")))
    (should (equal (agent-shell-xai--session-meta)
                   '((clientFsRead . :false)
                     (clientFsWrite . :false)
                     (clientStatusLine . t)
                     (modelId . "dynamic-model"))))))

(ert-deftest agent-shell-xai-config-wires-hooks-test ()
  "Test Grok config installs session meta and adapters."
  (let ((agent-shell-xai-yolo-mode t)
        (agent-shell-xai-auto-mode nil)
        (agent-shell-text-file-capabilities nil)
        (agent-shell-xai-default-model-id "grok-build"))
    (let ((config (agent-shell-xai-make-grok-config)))
      (should (equal (map-elt config :session-meta)
                     '((clientFsRead . :false)
                       (clientFsWrite . :false)
                       (clientStatusLine . t)
                       (yoloMode . t)
                       (modelId . "grok-build"))))
      (should (functionp (map-elt config :notification-adapter)))
      (should (functionp (map-elt config :outgoing-request-decorator)))
      (should (functionp (map-elt config :session-response-adapter)))
      (should (functionp (map-elt config :request-handler)))
      (should (functionp (map-elt config :prompt-response-adapter)))
      (should (functionp (map-elt config :busy-prompt-handler)))
      (should (equal (map-nested-elt (acp-make-session-new-request
                                      :cwd "/tmp"
                                      :meta (map-elt config :session-meta))
                                     '(:params _meta))
                     (map-elt config :session-meta))))))

(ert-deftest agent-shell-xai-authentication-honors-advertised-default-test ()
  "Use Grok's credential preference even when advertised order differs."
  (dolist (preferred '("cached_token" "xai.api_key"))
    (let ((agent-shell--state
           `((:auth-methods . [((id . "xai.api_key")) ((id . "cached_token"))])
             (:default-auth-method-id . ,preferred))))
      (should (equal (map-nested-elt (agent-shell-xai--make-authenticate-request)
                                    '(:params methodId))
                     preferred)))))

(ert-deftest agent-shell-xai-authentication-requires-safe-advertised-method-test ()
  "Do not replace an unavailable preference with unrelated sign-in."
  (dolist (state '(((:auth-methods . [((id . "xai.api_key"))])
                   (:default-auth-method-id . "cached_token"))
                  ((:auth-methods . [((id . "oidc"))])
                   (:default-auth-method-id . "oidc"))
                  ((:auth-methods . [((id . "grok.com"))]))
                  ((:auth-methods . []))))
    (let ((agent-shell--state state))
      (should-error (agent-shell-xai--make-authenticate-request) :type 'user-error))))

(ert-deftest agent-shell-xai-authentication-without-default-selects-credentials-test ()
  "An absent preference uses only advertised existing-credential methods."
  (dolist (case '(([((id . "grok.com")) ((id . "xai.api_key"))] . "xai.api_key")
                  ([((id . "xai.api_key")) ((id . "cached_token"))] . "cached_token")))
    (let ((agent-shell--state `((:auth-methods . ,(car case)))))
      (should (equal (map-nested-elt (agent-shell-xai--make-authenticate-request)
                                    '(:params methodId))
                     (cdr case))))))

(ert-deftest agent-shell-xai-busy-prompt-interjects-active-turn-test ()
  "Busy Grok input should use the `x.ai/interject' extension."
  (let* ((client 'test-client)
         (state `((:buffer . ,(current-buffer))
                  (:client . ,client)
                  (:session . ((:id . "session-1")))
                  (:active-requests . (((:method . "session/prompt"))))))
         request-args
         fallback-called
         accepted
         completed)
    (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
               (lambda (_prompt)
                 '(((type . "text") (text . "look here")))))
              ((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (setq request-args args)))
              ((symbol-function 'agent-shell--active-input-accepted)
               (lambda (_event) (setq accepted t))))
      (should
       (agent-shell-xai--handle-busy-prompt
        `((:state . ,state)
          (:prompt . "look here")
          (:on-success . ,(lambda () (setq completed t)))
          (:fallback . ,(lambda ()
                          (setq fallback-called t))))))
      (should (eq (plist-get request-args :client) client))
      (should (equal (map-elt (plist-get request-args :request) :method)
                     "_x.ai/interject"))
      (should (equal (map-nested-elt (plist-get request-args :request)
                                     '(:params sessionId))
                     "session-1"))
      (should (equal (map-nested-elt (plist-get request-args :request)
                                     '(:params text))
                     "look here"))
      (should (string-prefix-p
               "agent-shell-"
               (map-nested-elt (plist-get request-args :request)
                               '(:params interjectionId))))
      (should-not (map-nested-elt (plist-get request-args :request)
                                  '(:params content)))
      ;; Grok wraps extension replies: {"result": {"result": {"status": ...}}}.
      (funcall (plist-get request-args :on-success)
               '((result . ((status . "queued")))))
      (should accepted)
      (should completed)
      (should-not fallback-called))))

(ert-deftest agent-shell-xai-interjection-reply-shapes-test ()
  "Only an acknowledgement in Grok's extension result counts."
  (should (agent-shell-xai--interjection-queued-p '((result . ((status . "queued"))))))
  (dolist (reply '(nil ((status . "queued")) ((result . nil)) ((result . ((status . "dropped"))))
                       ((result . nil) (error . ((message . "no turn"))))))
    (should-not (agent-shell-xai--interjection-queued-p reply))))

(ert-deftest agent-shell-xai-busy-prompt-queues-unacknowledged-interjection-test ()
  "An unacknowledged Grok interjection should fall back to the next turn."
  (let* ((state `((:buffer . ,(current-buffer))
                  (:client . test-client)
                  (:session . ((:id . "session-1")))
                  (:active-requests . (((:method . "session/prompt"))))))
         request-args
         fallback-called)
    (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
               (lambda (_prompt) nil))
              ((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (setq request-args args))))
      (should
       (agent-shell-xai--handle-busy-prompt
        `((:state . ,state)
          (:prompt . "do this next")
          (:fallback . ,(lambda ()
                          (setq fallback-called t))))))
      (funcall (plist-get request-args :on-success) '((status . "ignored")))
      (should fallback-called))))

(ert-deftest agent-shell-xai-busy-prompt-preserves-image-content-test ()
  "A Grok interjection retains image data and rewritten text blocks."
  (let* ((state `((:buffer . ,(current-buffer))
                  (:client . test-client)
                  (:session . ((:id . "session-1")))
                  (:active-requests . (((:method . "session/prompt"))))))
         (content '(((type . "text") (text . "look at [Image #1]"))
                    ((type . "image") (data . "aGVsbG8=")
                     (mimeType . "image/png"))))
         request)
    (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
               (lambda (_prompt) content))
              ((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (setq request (plist-get args :request)))))
      (should
       (agent-shell-xai--handle-busy-prompt
        `((:state . ,state)
          (:prompt . "look at [Image #1: /tmp/example.png]")
          (:fallback . ,#'ignore)))))
    (should (equal (map-nested-elt request '(:params content))
                   (vconcat content)))))

(ert-deftest agent-shell-xai-busy-prompt-requires-text-test ()
  "A non-text busy prompt must remain available to the normal queue."
  (let ((state '((:client . test-client)
                 (:session . ((:id . "session-1")))
                 (:active-requests . (((:method . "session/prompt")))))))
    (should-not
     (agent-shell-xai--handle-busy-prompt
      `((:state . ,state)
        (:prompt . (:not "text"))
        (:fallback . ,#'ignore))))))

(ert-deftest agent-shell-xai-busy-prompt-requires-active-turn-test ()
  "Grok interjection should not claim input without an active prompt."
  (let ((state '((:client . test-client)
                 (:session . ((:id . "session-1")))
                 (:active-requests . nil))))
    (should-not
     (agent-shell-xai--handle-busy-prompt
      `((:state . ,state)
        (:prompt . "next turn")
        (:fallback . ,#'ignore))))))

(ert-deftest agent-shell-xai-notification-adapter-hides-synthetic-user-echo-test ()
  "Test Grok user echoes marked hidden do not reach scrollback."
  (should-not
   (agent-shell-xai--notification-adapter
    :acp-notification
    '((method . "session/update")
      (params . ((update . ((sessionUpdate . "user_message_chunk")
                            (content . ((type . "text")
                                        (text . "<system-reminder>done</system-reminder>")))
                            (_meta . ((hideFromScrollback . t)))))))))))

(ert-deftest agent-shell-xai-notification-adapter-keeps-visible-updates-test ()
  "Test Grok updates without a true hide marker remain visible."
  (dolist (notification
           '(((method . "session/update")
              (params . ((update . ((sessionUpdate . "user_message_chunk")
                                    (_meta . ((hideFromScrollback . :false))))))))
             ((method . "session/update")
              (params . ((update . ((sessionUpdate . "agent_message_chunk")
                                    (_meta . ((hideFromScrollback . t))))))))))
    (should (eq (agent-shell-xai--notification-adapter
                 :acp-notification notification)
                notification))))

(ert-deftest agent-shell-xai-session-status-updates-context-and-cost-test ()
  "Map Grok status snapshots into the common usage state."
  (let* ((notification
          '((method . "_x.ai/session_notification")
            (params . ((sessionId . "s1")
                       (_meta . ((targetClientId . "client")))
                       (update . ((sessionUpdate . "session_status")
                                  (_meta . ((eventId . "s1-3")))
                                  (context_window . ((context_tokens . 1200)
                                                     (context_window_size . 200000)))
                                  (cost . ((total_cost_usd . 0.42)))))))))
         (state (agent-shell--make-state))
         (adapted (agent-shell-xai--notification-adapter :acp-notification notification)))
    (should (equal (map-elt adapted 'method) "session/update"))
    (should (equal (map-nested-elt adapted '(params sessionId)) "s1"))
    (should (equal (map-nested-elt adapted '(params _meta targetClientId)) "client"))
    (should (equal (map-nested-elt adapted '(params update _meta eventId)) "s1-3"))
    (should (equal (map-nested-elt notification '(params update sessionUpdate)) "session_status"))
    (agent-shell--update-usage-from-notification
     :state state :acp-update (map-nested-elt adapted '(params update)))
    (should (= (map-nested-elt state '(:usage :context-used)) 1200))
    (should (= (map-nested-elt state '(:usage :context-size)) 200000))
    (should (= (map-nested-elt state '(:usage :cost-amount)) 0.42))
    (should (equal (map-nested-elt state '(:usage :cost-currency)) "USD"))))

(ert-deftest agent-shell-xai-session-status-distinguishes-zero-and-unknown-test ()
  "Keep absent Grok usage unknown while preserving reported zeroes."
  (let ((unknown (agent-shell-xai--adapt-session-update
                  '((sessionUpdate . "session_status")
                    (context_window . ((context_tokens . :null)))
                    (cost . ((total_cost_usd . :null))))))
        (zero (agent-shell-xai--adapt-session-update
               '((sessionUpdate . "session_status")
                 (context_window . ((context_tokens . 0) (context_window_size . 200000)))
                 (cost . ((total_cost_usd . 0)))))))
    (should-not (map-contains-key unknown 'used))
    (should-not (map-contains-key unknown 'size))
    (should-not (map-contains-key unknown 'cost))
    (should (equal (map-elt zero 'used) 0))
    (should (equal (map-nested-elt zero '(cost amount)) 0))))

(ert-deftest agent-shell-xai-compaction-notifications-render-lifecycle-test ()
  "Render Grok compaction progress, summaries, failures, and cancellation."
  (let (fragments)
    (cl-letf (((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args) (push args fragments)))
              ((symbol-function 'agent-shell--active-requests-p) (lambda (_) nil)))
      (dolist (update '(((sessionUpdate . "auto_compact_started") (reason . "threshold"))
                        ((sessionUpdate . "auto_compact_completed") (summary_preview . "Saved context"))
                        ((sessionUpdate . "auto_compact_failed") (error . "Could not compact"))
                        ((sessionUpdate . "auto_compact_cancelled") (reason . "user_cancelled"))))
        (let ((adapted (agent-shell-xai--notification-adapter
                        :acp-notification
                        `((method . "x.ai/session_notification")
                          (params . ((sessionId . "s1") (update . ,update)))))))
          (should (equal (map-nested-elt adapted '(params sessionId)) "s1"))
          (agent-shell--render-compaction nil (map-nested-elt adapted '(params update)))))
      (setq fragments (nreverse fragments))
      (should (equal (mapcar (lambda (fragment)
                              (substring-no-properties (plist-get fragment :label-right)))
                            fragments)
                     '("in progress" "completed" "failed" "cancelled")))
      (should (equal (mapcar (lambda (fragment) (plist-get fragment :body)) fragments)
                     '(nil "Saved context" "Could not compact" "user_cancelled"))))))

(ert-deftest agent-shell-xai-compaction-without-summary-clears-previous-summary-test ()
  "A completed Grok compaction without a preview has no stale summary."
  (let ((update (agent-shell-xai--adapt-session-update
                 '((sessionUpdate . "auto_compact_completed") (summary_preview . :null)))))
    (should (equal (map-elt update 'summary) []))))

(ert-deftest agent-shell-xai-subagent-session-events-stay-out-of-parent-test ()
  "Only the shell's own session changes its usage and compaction entries."
  (let ((state (agent-shell--make-state)))
    (map-put! state :session '((:id . "parent")))
    (dolist (case '(("parent" nil) (nil nil) ("child" t)))
      (dolist (update '(((sessionUpdate . "session_status")
                         (context_window . ((context_tokens . 5))))
                        ((sessionUpdate . "auto_compact_started"))))
        (should (eq (cadr case)
                    (and (agent-shell-xai--observe-notification
                          `((:state . ,state)
                            (:acp-notification
                             . ,(agent-shell-xai--notification-adapter
                                 :acp-notification
                                 `((method . "_x.ai/session_notification")
                                   (params . (,@(when (car case) `((sessionId . ,(car case))))
                                              (update . ,update))))))))
                         t)))))
    ;; A subagent's ordinary output is not affected.
    (should-not (agent-shell-xai--observe-notification
                 `((:state . ,state)
                   (:acp-notification . ((method . "session/update")
                                         (params . ((sessionId . "child")
                                                    (update . ((sessionUpdate . "tool_call"))))))))))))

(ert-deftest agent-shell-xai-unrecognized-session-notifications-pass-through-test ()
  "Keep other Grok notifications available to their existing observers."
  (let ((notification '((method . "_x.ai/session_notification")
                        (params . ((update . ((sessionUpdate . "background_tasks") (tasks . []))))))))
    (should (eq (agent-shell-xai--notification-adapter :acp-notification notification)
                notification))))

(ert-deftest agent-shell-xai-decorate-initialize-adds-client-identifier-test ()
  "Test initialize requests get `_meta.clientIdentifier'."
  (let ((decorated (agent-shell-xai--outgoing-request-decorator
                    '((:method . "initialize")
                      (:params . ((protocolVersion . 1)))))))
    (should (equal (map-nested-elt decorated '(:params _meta clientIdentifier))
                   "agent-shell"))
    (should (equal (map-nested-elt decorated '(:params protocolVersion)) 1))))

(ert-deftest agent-shell-xai-initialize-advertises-status-line-test ()
  "Request status snapshots while preserving other Grok capabilities."
  (let* ((request '((:method . "initialize")
                    (:params . ((clientCapabilities . ((_meta . ((existing . t)))))))))
         (adapted (agent-shell-xai--outgoing-request-decorator request)))
    (should (eq (map-nested-elt adapted '(:params clientCapabilities _meta x.ai/statusLine)) t))
    (should (eq (map-nested-elt adapted '(:params clientCapabilities _meta existing)) t))
    (should-not (map-nested-elt request '(:params clientCapabilities _meta x.ai/statusLine)))))

(ert-deftest agent-shell-xai-decorate-initialize-keeps-existing-meta-test ()
  "Test initialize decorator preserves existing `_meta' keys."
  (let ((decorated (agent-shell-xai--outgoing-request-decorator
                    '((:method . "initialize")
                      (:params . ((protocolVersion . 1)
                                  (_meta . ((foo . "bar")))))))))
    (should (equal (map-nested-elt decorated '(:params _meta clientIdentifier))
                   "agent-shell"))
    (should (equal (map-nested-elt decorated '(:params _meta foo)) "bar"))))

(ert-deftest agent-shell-xai-decorate-initialize-disables-fs-capabilities-test ()
  "Test initialize does not advertise Emacs file-buffer capabilities."
  (let* ((agent-shell-text-file-capabilities nil)
         (request '((:method . "initialize")
                    (:params . ((protocolVersion . 1)
                                (clientCapabilities
                                 (fs (readTextFile . t)
                                     (writeTextFile . t)))))))
         (decorated (agent-shell-xai--outgoing-request-decorator request)))
      (should (eq (map-nested-elt decorated
                                  '(:params clientCapabilities fs readTextFile))
                  :false))
      (should (eq (map-nested-elt decorated
                                  '(:params clientCapabilities fs writeTextFile))
                  :false))
      (should (eq (map-nested-elt request
                                  '(:params clientCapabilities fs readTextFile))
                  t))
      (should-not agent-shell-text-file-capabilities)))

(ert-deftest agent-shell-xai-decorate-initialize-can-enable-fs-capabilities-test ()
  "Test initialize can opt back into Emacs file-buffer capabilities."
  (let ((agent-shell-text-file-capabilities t))
    (let ((decorated (agent-shell-xai--outgoing-request-decorator
                      '((:method . "initialize")
                        (:params . ((protocolVersion . 1)
                                    (clientCapabilities
                                     (fs (readTextFile . :false)
                                         (writeTextFile . :false)))))))))
      (should (eq (map-nested-elt decorated
                                  '(:params clientCapabilities fs readTextFile))
                  t))
      (should (eq (map-nested-elt decorated
                                  '(:params clientCapabilities fs writeTextFile))
                  t)))))

(ert-deftest agent-shell-xai-session-modes-test ()
  "Test Grok session modes are default, plan, and ask."
  (let ((modes (agent-shell-xai--session-modes)))
    (should (equal (mapcar (lambda (mode) (map-elt mode 'id)) modes)
                   '("default" "plan" "ask")))))

(ert-deftest agent-shell-xai-adapt-session-response-seeds-modes-test ()
  "Test session response adapter seeds modes when the agent omitted them."
  (let ((adapted (agent-shell-xai--adapt-session-response
                  :acp-response '((sessionId . "s1")
                                  (models (currentModelId . "grok-build"))))))
    (should (equal (map-nested-elt adapted '(modes currentModeId)) "default"))
    (should (equal (mapcar (lambda (mode) (map-elt mode 'id))
                           (map-nested-elt adapted '(modes availableModes)))
                   '("default" "plan" "ask")))))

(ert-deftest agent-shell-xai-adapt-session-response-keeps-existing-modes-test ()
  "Test session response adapter does not overwrite advertised modes."
  (let ((adapted (agent-shell-xai--adapt-session-response
                  :acp-response '((modes (currentModeId . "plan")
                                         (availableModes . (((id . "plan")
                                                             (name . "Plan")))))))))
    (should (equal (map-nested-elt adapted '(modes currentModeId)) "plan"))
    (should (equal (mapcar (lambda (mode) (map-elt mode 'id))
                           (map-nested-elt adapted '(modes availableModes)))
                   '("plan")))))

(ert-deftest agent-shell-xai-native-effort-is-preserved-test ()
  "Native effort configuration takes precedence over synthetic metadata."
  (let* ((option '((id . "reasoning_effort") (category . "thought_level")
                   (type . "select") (currentValue . "high")
                   (options . (((value . "high") (name . "High"))))))
         (response `((configOptions . (,option))
                     (_meta (x.ai/sessionConfig
                             (options . (((id . "low") (category . "mode")
                                          (label . "Low") (selected . t))))))))
         (request '((:method . "session/set_config_option")
                    (:params . ((sessionId . "s1") (configId . "reasoning_effort")
                                (value . "high"))))))
    (should (equal (map-elt (agent-shell-xai--adapt-session-response :acp-response response)
                           'configOptions)
                   (list option)))
    (should (equal (agent-shell-xai--outgoing-request-decorator request) request))))

(ert-deftest agent-shell-xai-usage-from-prompt-response-test ()
  "Test PromptResponse `_meta' maps onto ACP usage fields."
  (should (equal (agent-shell-xai--usage-from-prompt-response
                  '((stopReason . "end_turn")
                    (_meta (totalTokens . 1200)
                           (inputTokens . 900)
                           (outputTokens . 200)
                           (reasoningTokens . 100)
                           (cachedReadTokens . 50))))
                 '((totalTokens . 1200)
                   (inputTokens . 900)
                   (outputTokens . 200)
                   (thoughtTokens . 100)
                   (cachedReadTokens . 50))))
  (should-not (agent-shell-xai--usage-from-prompt-response
               '((stopReason . "end_turn")))))

(ert-deftest agent-shell-xai-usage-prefers-whole-prompt-aggregate-test ()
  "Test Grok's `_meta.usage' aggregate wins over last-call counters."
  (should
   (equal
    (agent-shell-xai--usage-from-prompt-response
     '((_meta (totalTokens . 10)
              (inputTokens . 8)
              (usage (totalTokens . 100)
                     (inputTokens . 80)
                     (outputTokens . 20)
                     (reasoningTokens . 7)
                     (cachedReadTokens . 40)
                     (cacheCreationTokens . 3)))))
    '((totalTokens . 100)
      (inputTokens . 80)
      (outputTokens . 20)
      (thoughtTokens . 7)
      (cachedReadTokens . 40)
      (cachedWriteTokens . 3)))))

(ert-deftest agent-shell-xai-ext-method-normalizes-underscore-prefix-test ()
  "Test `_x.ai/...' reverse-request methods unwrap to `x.ai/...'."
  (should (equal (agent-shell-xai--ext-method
                  '((method . "_x.ai/ask_user_question")))
                 "x.ai/ask_user_question"))
  (should (equal (agent-shell-xai--ext-method
                  '((method . "x.ai/exit_plan_mode")))
                 "x.ai/exit_plan_mode")))

(ert-deftest agent-shell-xai-request-params-unwraps-nested-test ()
  "Test nested gateway params unwrap to the inner payload."
  (should (equal (agent-shell-xai--request-params
                  '((method . "_x.ai/ask_user_question")
                    (params (method . "x.ai/ask_user_question")
                            (params (sessionId . "s1")
                                    (toolCallId . "tc-1")))))
                 '((sessionId . "s1")
                   (toolCallId . "tc-1"))))
  (should (equal (agent-shell-xai--request-params
                  '((method . "x.ai/exit_plan_mode")
                    (params (sessionId . "s1")
                            (planContent . "# Plan"))))
                 '((sessionId . "s1")
                   (planContent . "# Plan")))))

(ert-deftest agent-shell-xai-ask-user-question-accepted-result-test ()
  "Test accepted answers serialize in Grok's ext-method shape.

Asserts on JSON rather than the alist because `acp-send-response' hands
the result to `json-serialize', which rejects string alist keys.  Grok
keys answers by question text, so this is the shape that actually has to
survive the wire."
  (should (equal (json-serialize
                  (agent-shell-xai--ask-user-question-result
                   :outcome 'accepted
                   :answers '(("Which database?" . ("Redis")))))
                 "{\"outcome\":\"accepted\",\"answers\":{\"Which database?\":[\"Redis\"]}}"))
  ;; Multi-select answers stay arrays.
  (should (equal (json-serialize
                  (agent-shell-xai--ask-user-question-result
                   :outcome 'accepted
                   :answers '(("Pick some?" . ("A" "B")))))
                 "{\"outcome\":\"accepted\",\"answers\":{\"Pick some?\":[\"A\",\"B\"]}}"))
  ;; `answers' is required by Grok's serde, so it must be {} and never null.
  (should (equal (json-serialize
                  (agent-shell-xai--ask-user-question-result
                   :outcome 'accepted
                   :answers nil))
                 "{\"outcome\":\"accepted\",\"answers\":{}}"))
  (should (equal (json-serialize
                  (agent-shell-xai--ask-user-question-result
                   :outcome 'accepted
                   :answers '(("Which database?" . ("Other")))
                   :annotations '(("Which database?" . ((notes . "SQLite"))))))
                 "{\"outcome\":\"accepted\",\"answers\":{\"Which database?\":[\"Other\"]},\"annotations\":{\"Which database?\":{\"notes\":\"SQLite\"}}}")))

(ert-deftest agent-shell-xai-read-question-respects-json-boolean-selection-test ()
  "JSON false and null keep Grok questions single-select."
  (dolist (key '(multiSelect multi_select))
    (dolist (flag '(t :false :null nil))
      (let (multiple)
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Redis"))
                  ((symbol-function 'completing-read-multiple)
                   (lambda (&rest _) (setq multiple t) '("Redis"))))
          (should (equal (map-elt (agent-shell-xai--read-question
                                  `((question . "Which database?")
                                    (options . [((label . "Redis"))])
                                    (,key . ,flag)))
                                 :labels)
                         '("Redis")))
          (should (eq multiple (eq flag t))))))))

(ert-deftest agent-shell-xai-read-question-supports-other-test ()
  "Test Grok's implicit Other option captures a free-form annotation."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _) "Other"))
            ((symbol-function 'read-string)
             (lambda (&rest _) "SQLite")))
    (should (equal (agent-shell-xai--read-question
                    '((question . "Which database?")
                      (options . (((label . "Redis"))))))
                   '((:text . "Which database?")
                     (:labels . ("Other"))
                     (:annotation . ((notes . "SQLite"))))))))

(ert-deftest agent-shell-xai-read-question-preserves-preview-test ()
  "Test a single-select answer returns its option preview annotation."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _) "Redis")))
    (should (equal (agent-shell-xai--read-question
                    '((question . "Which database?")
                      (options . (((label . "Redis")
                                   (preview . "Fast cache"))))))
                   '((:text . "Which database?")
                     (:labels . ("Redis"))
                     (:annotation . ((preview . "Fast cache"))))))))

(ert-deftest agent-shell-xai-read-question-shows-choice-descriptions-test ()
  "Question choices expose their descriptions before an answer is selected."
  (dolist (multi-select '(nil t))
    (let (annotation)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _)
                   (setq annotation
                         (funcall (plist-get completion-extra-properties
                                             :annotation-function)
                                  "Redis"))
                   "Redis"))
                ((symbol-function 'completing-read-multiple)
                 (lambda (&rest _)
                   (setq annotation
                         (funcall (plist-get completion-extra-properties
                                             :annotation-function)
                                  "Redis"))
                   '("Redis"))))
        (should
         (equal (map-elt (agent-shell-xai--read-question
                         `((question . "Which database?")
                           (multiSelect . ,multi-select)
                           (options . (((label . "Redis")
                                        (description . "In-memory store"))))))
                        :labels)
                '("Redis"))))
      (should (equal annotation "  In-memory store")))))

(ert-deftest agent-shell-xai-ask-user-question-plan-outcomes-test ()
  "Test plan-mode outcomes serialize without answers."
  (should (equal (json-serialize (agent-shell-xai--ask-user-question-result
                                  :outcome 'chat-about-this))
                 "{\"outcome\":\"chat_about_this\",\"partial_answers\":{}}"))
  (should (equal (json-serialize (agent-shell-xai--ask-user-question-result
                                  :outcome 'skip-interview))
                 "{\"outcome\":\"skip_interview\",\"partial_answers\":{}}"))
  (should (equal (json-serialize (agent-shell-xai--ask-user-question-result
                                  :outcome 'cancelled))
                 "{\"outcome\":\"cancelled\"}")))

(ert-deftest agent-shell-xai-exit-plan-mode-result-test ()
  "Test plan-approval outcomes serialize in Grok's ext-method shape."
  (should (equal (json-serialize (agent-shell-xai--exit-plan-mode-result
                                  :outcome "approved"))
                 "{\"outcome\":\"approved\"}"))
  (should (equal (json-serialize (agent-shell-xai--exit-plan-mode-result
                                  :outcome "cancelled"
                                  :feedback "Add tests"))
                 "{\"outcome\":\"cancelled\",\"feedback\":\"Add tests\"}"))
  ;; Grok omits feedback rather than sending null.
  (should (equal (json-serialize (agent-shell-xai--exit-plan-mode-result
                                  :outcome "cancelled"
                                  :feedback ""))
                 "{\"outcome\":\"cancelled\"}")))

(ert-deftest agent-shell-xai-questions-label-the-sender-only-in-the-ui ()
  "Show the origin when another shell has focus and preserve Grok's answer key."
  (with-temp-buffer
    (rename-buffer "Grok @ dashboard / charts" t)
    (let ((state (list (cons :buffer (current-buffer)) (cons :client 'fake)))
          prompt sent)
      (with-temp-buffer
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (label &rest _) (setq prompt label) "Blue"))
                  ((symbol-function 'acp-send-response)
                   (lambda (&rest args) (setq sent (plist-get args :response)))))
          (agent-shell-xai--on-request
           :state state
           :acp-request '((id . 7) (method . "_x.ai/ask_user_question")
                          (params (questions . (((question . "Color?")
                                                 (options . (((label . "Blue"))))))))))))
      (should (equal prompt (format "[%s] Color?: " (buffer-name))))
      (should (equal (json-serialize (map-nested-elt sent '(:result answers)))
                     "{\"Color?\":[\"Blue\"]}")))))

(ert-deftest agent-shell-xai-on-request-handles-ask-user-question-test ()
  "Test `agent-shell-xai--on-request' answers ask_user_question."
  (let ((sent nil)
        (state '((:client . test-client)
                 (:buffer . nil))))
    (cl-letf (((symbol-function 'agent-shell-xai--read-ask-user-question)
               (lambda (&rest _)
                 (agent-shell-xai--ask-user-question-result
                  :outcome 'accepted
                  :answers '(("Which database?" . ("Redis"))))))
              ((symbol-function 'acp-send-response)
               (lambda (&rest args)
                 (setq sent args))))
      (should (agent-shell-xai--on-request
               :state state
               :acp-request '((id . "req-1")
                              (method . "x.ai/ask_user_question")
                              (params (sessionId . "s1")
                                      (toolCallId . "tc-1")
                                      (questions . (((question . "Which database?")
                                                     (options . (((label . "Redis")))))))
                                      (mode . "default")))))
      (should (equal (plist-get sent :client) 'test-client))
      (should (equal (map-elt (plist-get sent :response) :request-id) "req-1"))
      (should (equal (map-nested-elt (plist-get sent :response)
                                     '(:result outcome))
                     "accepted")))))

(ert-deftest agent-shell-xai-on-request-handles-exit-plan-mode-test ()
  "Test `agent-shell-xai--on-request' answers exit_plan_mode."
  (let ((sent nil)
        (state '((:client . test-client)
                 (:buffer . nil))))
    (cl-letf (((symbol-function 'agent-shell-xai--read-exit-plan-mode)
               (lambda (&rest _)
                 (agent-shell-xai--exit-plan-mode-result :outcome "approved")))
              ((symbol-function 'acp-send-response)
               (lambda (&rest args)
                 (setq sent args))))
      (should (agent-shell-xai--on-request
               :state state
               :acp-request '((id . 7)
                              (method . "_x.ai/exit_plan_mode")
                              (params (method . "x.ai/exit_plan_mode")
                                      (params (sessionId . "s1")
                                              (toolCallId . "tc-2")
                                              (planContent . "# Plan"))))))
      (should (equal (map-elt (plist-get sent :response) :request-id) 7))
      (should (equal (map-nested-elt (plist-get sent :response)
                                     '(:result outcome))
                     "approved")))))

(ert-deftest agent-shell-xai-on-request-handles-mcp-elicitation-test ()
  "Test `agent-shell-xai--on-request' answers MCP elicitations."
  (let (sent)
    (cl-letf (((symbol-function 'agent-shell-xai--read-mcp-elicitation)
               (lambda (&rest _)
                 (agent-shell-xai--mcp-elicitation-result
                  :outcome "accept"
                  :content (agent-shell-xai--json-object
                            '(("email" . "user@example.com"))))))
              ((symbol-function 'acp-send-response)
               (lambda (&rest args)
                 (setq sent args))))
      (should
       (agent-shell-xai--on-request
        :state '((:client . test-client))
        :acp-request '((id . "req-3")
                       (method . "_x.ai/mcp/elicit")
                       (params (method . "x.ai/mcp/elicit")
                               (params (sessionId . "s1")
                                       (toolCallId . "mcp-elicit-1")
                                       (serverName . "docs")
                                       (mode . "form")))))))
    (should
     (equal
      (json-serialize (map-elt (plist-get sent :response) :result))
      "{\"outcome\":\"accept\",\"content\":{\"email\":\"user@example.com\"}}"))))

(ert-deftest agent-shell-xai-mcp-elicitation-quit-cancels-test ()
  "Test quitting a Grok MCP elicitation releases the blocking request."
  (cl-letf (((symbol-function 'agent-shell-xai--read-mcp-elicitation)
             (lambda (&rest _) (signal 'quit nil))))
    (should
     (equal
      (agent-shell-xai--handle-mcp-elicitation
       :acp-request '((params (mode . "form"))))
      '((outcome . "cancel"))))))

(ert-deftest agent-shell-xai-mcp-form-collects-typed-content-test ()
  "Test Grok MCP forms preserve typed values and omit optional fields."
  (let ((answers '("Ada" "" "No")))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _)
                 (prog1 (car answers)
                   (setq answers (cdr answers)))))
              ((symbol-function 'completing-read)
               (lambda (&rest _)
                 (prog1 (car answers)
                   (setq answers (cdr answers))))))
      (should
       (equal
        (json-serialize
         (agent-shell-xai--read-mcp-form
          '((serverName . "docs")
            (requestedSchema
             (type . "object")
             (required . ("name" "enabled"))
             (properties
              (name (type . "string"))
              (note (type . "string"))
              (enabled (type . "boolean")))))))
        "{\"name\":\"Ada\",\"enabled\":false}")))))

(ert-deftest agent-shell-xai-mcp-form-required-choices-cannot-be-omitted-test ()
  "Blank input retries required enum and boolean fields instead of omitting."
  (let ((answers '("" "Redis" "" "No")))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (unless answers
                   (ert-fail "Unexpected extra completion prompt"))
                 (prog1 (car answers)
                   (setq answers (cdr answers))))))
      (should
       (equal
        (json-serialize
         (agent-shell-xai--read-mcp-form
          '((requestedSchema
             (type . "object")
             (required . ["database" "enabled"])
             (properties
              (database (type . "string") (enum . ["Redis" "Postgres"]))
              (enabled (type . "boolean")))))))
        "{\"database\":\"Redis\",\"enabled\":false}")))
    (should-not answers)))

(ert-deftest agent-shell-xai-mcp-url-rejects-embedded-credentials-test ()
  "Test Grok URL elicitations reject credential-bearing URLs."
  (let (prompted opened)
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _)
                 (setq prompted t)))
              ((symbol-function 'browse-url)
               (lambda (&rest _)
                 (setq opened t))))
      (should
       (equal
        (agent-shell-xai--read-mcp-elicitation
         :params '((mode . "url")
                   (url . "https://user:secret@example.com/authorize")))
        '((outcome . "decline"))))
      (should-not prompted)
      (should-not opened))))

(ert-deftest agent-shell-xai-on-request-ignores-other-methods-test ()
  "Test `agent-shell-xai--on-request' returns nil for unrelated methods."
  (should-not (agent-shell-xai--on-request
               :state '((:client . test-client))
               :acp-request '((id . "req-1")
                              (method . "session/request_permission")))))

(ert-deftest agent-shell-xai-on-request-answers-serializable-result-test ()
  "Test a handled reverse-request produces a payload `acp.el' can send.

The result travels through `json-serialize', so a shape that only looks
right as an alist would still hang Grok on the wire."
  (let (payload)
    (cl-letf (((symbol-function 'agent-shell-xai--read-ask-user-question)
               (lambda (&rest _)
                 (agent-shell-xai--ask-user-question-result
                  :outcome 'accepted
                  :answers '(("Which database?" . ("Redis"))))))
              ((symbol-function 'acp-send-response)
               (lambda (&rest args)
                 (setq payload (map-elt (plist-get args :response) :result)))))
      (should (agent-shell-xai--on-request
               :state '((:client . test-client))
               :acp-request '((id . "req-1")
                              (method . "x.ai/ask_user_question")
                              (params (sessionId . "s1"))))))
    (should (equal (json-serialize payload)
                   "{\"outcome\":\"accepted\",\"answers\":{\"Which database?\":[\"Redis\"]}}"))))

(ert-deftest agent-shell-xai-on-request-quit-cancels-instead-of-hanging-test ()
  "Test `keyboard-quit' at a prompt still answers the reverse-request.

Grok blocks its tool call on the reply, so an unanswered request hangs
the turn forever."
  (let (results)
    (cl-letf (((symbol-function 'agent-shell-xai--read-ask-user-question)
               (lambda (&rest _) (signal 'quit nil)))
              ((symbol-function 'agent-shell-xai--read-exit-plan-mode)
               (lambda (&rest _) (signal 'quit nil)))
              ((symbol-function 'acp-send-response)
               (lambda (&rest args)
                 (push (map-elt (plist-get args :response) :result) results))))
      (should (agent-shell-xai--on-request
               :state '((:client . test-client))
               :acp-request '((id . "req-1")
                              (method . "x.ai/ask_user_question")
                              (params (sessionId . "s1")))))
      (should (agent-shell-xai--on-request
               :state '((:client . test-client))
               :acp-request '((id . "req-2")
                              (method . "x.ai/exit_plan_mode")
                              (params (sessionId . "s1"))))))
    (should (equal (mapcar (lambda (result) (map-elt result 'outcome))
                           (nreverse results))
                   '("cancelled" "abandoned")))))

(ert-deftest agent-shell-xai-on-request-error-sends-jsonrpc-error-test ()
  "Test a failing reverse-request handler answers with a JSON-RPC error."
  (let (response)
    (cl-letf (((symbol-function 'agent-shell-xai--read-exit-plan-mode)
               (lambda (&rest _) (error "Boom")))
              ((symbol-function 'acp-send-response)
               (lambda (&rest args)
                 (setq response (plist-get args :response)))))
      (should (agent-shell-xai--on-request
               :state '((:client . test-client))
               :acp-request '((id . 9)
                              (method . "x.ai/exit_plan_mode")
                              (params (sessionId . "s1"))))))
    (should (equal (map-elt response :request-id) 9))
    (should-not (map-elt response :result))
    (should (string-match-p "Boom" (map-nested-elt response '(:error message))))))

(ert-deftest agent-shell-xai-non-thought-level-config-writes-pass-through-test ()
  "Test unrelated config-option writes are left alone by the decorator."
  (let* ((agent-shell--state '((:session (:id . "s1"))))
         (request '((:method . "session/set_config_option")
                    (:params . ((sessionId . "s1")
                                (configId . "mode")
                                (value . "plan"))))))
    (should (equal (agent-shell-xai--outgoing-request-decorator request) request))))

(ert-deftest agent-shell-xai-renames-with-grok-extension ()
  "Renaming persists the title with `x.ai/session/rename'."
  (let (sent done failure)
    (cl-letf (((symbol-function 'acp-send-request)
               (cl-function (lambda (&key request on-success &allow-other-keys)
                              (setq sent request)
                              (funcall on-success '((success . t)))))))
      (agent-shell-xai--set-session-name
       `((:state . ((:client . fake) (:buffer . nil)))
         (:session-id . "s1") (:name . "Release prep")
         (:on-success . ,(lambda () (setq done t)))
         (:on-failure . ,(lambda (reason) (setq failure reason))))))
    (should (equal (map-elt sent :method) "_x.ai/session/rename"))
    (should (equal (map-elt sent :params) '((sessionId . "s1") (title . "Release prep"))))
    (should done)
    (should-not failure)))

(defun agent-shell-xai-tests--tasks (state &rest tasks)
  "Feed STATE a Grok `background_tasks' notification listing TASKS."
  (agent-shell-xai--observe-notification
   (list (cons :state state)
         (cons :acp-notification
               (list (cons 'method "_x.ai/session_notification")
                     (cons 'params
                           (list (cons 'sessionId "s1")
                                 (cons 'update (list (cons 'sessionUpdate "background_tasks")
                                                     (cons 'tasks tasks))))))))))

(defun agent-shell-xai-tests--activity (state activity)
  "Feed STATE a Grok `sessions/changed' notification with ACTIVITY."
  (agent-shell-xai--observe-notification
   (list (cons :state state)
         (cons :acp-notification
               (list (cons 'method "_x.ai/sessions/changed")
                     (cons 'params
                           (list (cons 'upserted
                                       (list '((sessionId . "other") (activity . "idle"))
                                             (list (cons 'sessionId "s1")
                                                   (cons 'activity activity)))))))))))

(ert-deftest agent-shell-xai-tracks-background-work ()
  "Running background tasks and Grok's own turns show as waiting work."
  (let ((state (list (cons :session '((:id . "s1"))) (cons :buffer nil))))
    (should-not (agent-shell-xai-tests--tasks
                 state
                 '((task_id . "t1") (status . "running") (description . "Run tests"))
                 '((task_id . "t0") (status . "completed") (description . "Old"))))
    (should (equal (agent-shell-xai--background-work state nil) '("Run tests")))
    ;; A running prompt owns its own work.
    (should-not (agent-shell-xai--background-work state t))
    (agent-shell-xai-tests--tasks state '((task_id . "t1") (status . "completed")))
    (should-not (agent-shell-xai--background-work state nil))
    ;; Grok answers the finished task with a turn of its own.
    (agent-shell-xai-tests--activity state "working")
    (should (agent-shell-xai--background-work state nil))
    (agent-shell-xai-tests--activity state "idle")
    (should-not (agent-shell-xai--background-work state nil))))

(ert-deftest agent-shell-xai-filters-tool-error-notices ()
  "Grok's log of a failed tool call is dropped; other errors are shown."
  (let ((state `((:agent-config . ,(agent-shell-xai-make-grok-config))))
        (agent-shell-notice-filter-function nil))
    (should-not (agent-shell--filter-notice
                 :state state
                 :text "2026-12-02T09:45:56Z ERROR tool_error: tool_output_error session_id=s tool_name=\"read_file\"\n"))
    (should (equal (agent-shell--filter-notice :state state :text "2026-12-02T09:45:56Z ERROR auth failed\n")
                   "2026-12-02T09:45:56Z ERROR auth failed\n"))
    ;; The global filter still applies after the agent's.
    (let ((agent-shell-notice-filter-function (lambda (notice) (upcase (map-elt notice :text)))))
      (should (equal (agent-shell--filter-notice :state state :text "rate limited\n") "RATE LIMITED\n")))))

(provide 'agent-shell-xai-tests)
;;; agent-shell-xai-tests.el ends here
