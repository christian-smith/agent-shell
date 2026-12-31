;;; agent-shell-codex-app-server-tests.el --- Tests for Codex app-server ACP bridge -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'acp)
(require 'agent-shell-codex-app-server)

(defvar agent-shell--version)
(defvar agent-shell--state)
(defvar agent-shell--stream-render-interval)
(defvar agent-shell--transcript-file)
(defvar agent-shell-inhibit-system-sleep)
(defvar agent-shell-persistent-prompt-enabled)
(defvar agent-shell-prompt-queue-merge)
(defvar agent-shell-show-busy-indicator)
(declare-function agent-shell--permission-title "agent-shell")
(declare-function agent-shell--prompt-queue-process-next "agent-shell-prompt-queue")
(declare-function agent-shell--send-command "agent-shell")
(declare-function agent-shell--build-content-blocks "agent-shell")
(declare-function agent-shell--flush-stream-render "agent-shell")
(declare-function agent-shell--make-state "agent-shell")
(declare-function agent-shell--on-notification "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")

(ert-deftest agent-shell-codex-app-server-decode-message-preserves-json-values ()
  "Protocol objects use symbol keys, lists, and nil for false and null."
  (let ((json-object-type 'hash-table)
        (json-array-type 'vector)
        (json-key-type 'string)
        (json-false :false)
        (json-null :null))
    (should
     (equal (agent-shell-codex-app-server--decode-message
             "{\"id\":7,\"result\":{\"enabled\":true,\"disabled\":false,\"missing\":null,\"empty\":[],\"object\":{},\"items\":[{\"text\":\"hello\\nworld\"},2,0.5]}}")
            '((id . 7)
              (result (enabled . t) (disabled) (missing) (empty) (object)
                      (items ((text . "hello\nworld")) 2 0.5)))))))

(ert-deftest agent-shell-codex-app-server-decode-message-rejects-invalid-json ()
  "Malformed protocol messages signal errors instead of being enqueued."
  (dolist (line '("{" "{\"id\":}" "{\"id\":1} trailing"))
    (should-error (agent-shell-codex-app-server--decode-message line))))

(ert-deftest agent-shell-codex-app-server-process-filter-skips-blank-records ()
  "Blank records are ignored without dropping the following JSON message."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        messages)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--enqueue-message)
               (lambda (_client message) (push message messages))))
      (agent-shell-codex-app-server--process-filter
       client " \t\r\n\n{\"id\":1}\n"))
    (should (equal messages '(((id . 1)))))
    (should (equal (map-elt client :partial-output) ""))))

(ert-deftest agent-shell-codex-app-server-translates-media-inputs ()
  "ACP media inputs preserve local paths, URLs, and inline data."
  (dolist (example '((((type . "image") (uri . "file:///tmp/image%20one.png"))
                      ((type . "localImage") (path . "/tmp/image one.png")))
                     (((type . "image") (uri . "https://example.com/image.png"))
                      ((type . "image") (url . "https://example.com/image.png")))
                     (((type . "image") (data . "aW1hZ2U=") (mimeType . "image/png"))
                      ((type . "image") (url . "data:image/png;base64,aW1hZ2U=")))
                     (((type . "audio") (uri . "file:///tmp/audio.wav"))
                      ((type . "localAudio") (path . "/tmp/audio.wav")))
                     (((type . "audio") (uri . "file:///tmp/a.flac") (mimeType . "audio/flac"))
                      ((type . "mention") (name . "a.flac") (path . "/tmp/a.flac")))
                     (((type . "audio") (uri . "https://example.com/audio.wav"))
                      ((type . "audio") (url . "https://example.com/audio.wav")))
                     (((type . "audio") (data . "YXVkaW8=") (mimeType . "audio/wav"))
                      ((type . "audio") (url . "data:audio/wav;base64,YXVkaW8=")))))
    (should (equal (agent-shell-codex-app-server--translate-prompt-block (car example))
                   (cadr example))))
  (dolist (input '(((type . "image"))
                   ((type . "audio") (data . "YXVkaW8="))
                   ((type . "image") (data . "aW1hZ2U=") (mimeType . "audio/wav"))))
    (should-error (agent-shell-codex-app-server--translate-prompt-block input) :type 'user-error)))

(ert-deftest agent-shell-codex-app-server-audio-file-mentions-use-capability ()
  "Negotiated audio blocks become Codex audio only for supported formats."
  (require 'agent-shell)
  (let ((agent-shell--state '((:prompt-capabilities . ((:audio . t) (:image . t))))))
    (cl-letf (((symbol-function 'agent-shell--parse-file-mentions)
               (lambda (_) '(((:start . 7) (:end . 18) (:path . "sample.wav")))))
              ((symbol-function 'agent-shell-cwd) (lambda () "/tmp/"))
              ((symbol-function 'agent-shell--resolve-path) #'identity)
              ((symbol-function 'file-regular-p) #'always)
              ((symbol-function 'file-readable-p) (lambda (_) t))
              ((symbol-function 'agent-shell--read-file-content)
               (lambda (&rest _) '((:base64-p . t) (:mime-type . "audio/x-wav")
                                   (:content . "YXVkaW8=") (:size . 8)))))
      (let ((media (cadr (agent-shell--build-content-blocks "Listen @sample.wav"))))
        (should (equal (map-elt media 'type) "audio"))
        (should (equal (agent-shell-codex-app-server--translate-prompt-block media)
                       '((type . "localAudio") (path . "/tmp/sample.wav")))))))
  (dolist (example '(("file:///tmp/a.ogg" "application/octet-stream" "localAudio")
                     ("file:///tmp/a.M4A" nil "localAudio")
                     ("file:///tmp/a.flac" "audio/flac" "mention")
                     ("file:///tmp/a.webm" "video/webm" "mention")))
    (should (equal (map-elt (agent-shell-codex-app-server--translate-prompt-block
                             `((type . "resource_link") (uri . ,(car example))
                               (mimeType . ,(cadr example))))
                            'type)
                   (nth 2 example)))))

(ert-deftest agent-shell-codex-app-server-initialize-advertises-audio ()
  "The app-server adapter advertises the media inputs it can translate."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        response)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-notification) #'ignore)
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (should (equal (plist-get args :method) "initialize"))
                 (funcall (plist-get args :on-success) nil))))
      (agent-shell-codex-app-server-send-request
       :client client :request '((:method . "initialize"))
       :on-success (lambda (result) (setq response result))))
    (should (eq (map-nested-elt response '(agentCapabilities promptCapabilities audio)) t))
    (should (eq (map-nested-elt response '(agentCapabilities promptCapabilities image)) t))))

(ert-deftest agent-shell-codex-app-server-content-errors-fail-request ()
  "Invalid inputs resolve the request's failure path before contacting Codex."
  (dolist (input '(((type . "image")) ((type . "unknown"))
                   ((type . "resource") (resource . ((blob . "data"))))))
    (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
          failure)
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest _) (ert-fail "Invalid input reached Codex"))))
        (agent-shell-codex-app-server-send-request
         :client client :request `((:method . "session/prompt") (:params . ((prompt . (,input)))))
         :on-failure (lambda (error _raw) (setq failure error))))
      (should (stringp (map-elt failure 'message)))
      (should-not (map-elt client :pending-prompt)))))

(ert-deftest agent-shell-codex-app-server-preserves-non-file-context ()
  "Text resources and remote links must not turn into empty input blocks."
  (should (equal (map-elt (agent-shell-codex-app-server--translate-prompt-block
                           '((type . "resource") (resource . ((uri . "memory://context") (text . "Context")))))
                          'text)
                 "Context"))
  (should (equal (map-elt (agent-shell-codex-app-server--translate-prompt-block
                           '((type . "resource_link") (uri . "https://example.com") (name . "Documentation")))
                          'text)
                 "Documentation: https://example.com")))

(ert-deftest agent-shell-codex-app-server-session-catalog-failure-is-terminal ()
  "Catalog errors fail session creation/resume/fork without using stale models."
  (dolist (method '("session/new" "session/resume" "session/load" "session/fork"))
    (dolist (phase '(first-page later-page))
      (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
            (error '((message . "Provider requirements changed; restart Codex")
                     (data . ((code . -32600)))))
            requests success failure)
        (map-put! client :available-models '(((model . "existing"))))
        (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args)
                     (push (plist-get args :method) requests)
                     (should (equal (plist-get args :method) "model/list"))
                     (if (and (eq phase 'later-page)
                              (not (map-elt (plist-get args :params) 'cursor)))
                         (funcall (plist-get args :on-success)
                                  '((data . (((model . "partial")))) (nextCursor . "next")))
                       (funcall (plist-get args :on-failure) error nil)))))
          (agent-shell-codex-app-server-send-request
           :client client :request `((:method . ,method)
                                     (:params . ((sessionId . "thread") (cwd . "/tmp"))))
           :on-success (lambda (_) (setq success t))
           :on-failure (lambda (err _raw) (setq failure err))))
        (should (equal failure error))
        (should-not success)
        (should (= (length requests) (if (eq phase 'first-page) 1 2)))
        (should (equal (map-elt client :available-models) '(((model . "existing")))))))))

(ert-deftest agent-shell-codex-app-server-catalog-errors-without-callback-are-reported ()
  "A missing failure callback never converts catalog failure into success."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        success failure)
    (acp-subscribe-to-errors :client client :on-error (lambda (err) (setq failure err)))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (funcall (plist-get args :on-failure) '((message . "Catalog unavailable")) nil))))
      (agent-shell-codex-app-server--fetch-models client (lambda () (setq success t))))
    (should-not success)
    (should (equal (map-elt failure 'message) "Catalog unavailable"))))

(ert-deftest agent-shell-codex-app-server-sub-agent-resolved-model-metadata ()
  "Spawn activity retains the resolved model and effort in the public update."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (acp-subscribe-to-notifications :client client :on-notification (lambda (event) (setq delivered event)))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "item/started")
              (params . ((item . ((id . "spawn") (type . "subAgentActivity") (kind . "started")
                                  (agentPath . "/root/worker") (agentThreadId . "child")
                                  (model . "resolved-model") (reasoningEffort . "high")))))))
    (should (equal (map-nested-elt delivered '(params update rawInput model)) "resolved-model"))
    (should (equal (map-nested-elt delivered '(params update rawInput reasoningEffort)) "high"))))

(ert-deftest agent-shell-codex-app-server-hook-lifecycle-is-visible ()
  "Hooks render progress and terminal output without leaking state or threads."
  (dolist (status '("completed" "failed" "blocked" "stopped"))
    (let ((agent-shell-codex-app-server-show-hook-activity t)
          (client (agent-shell-codex-app-server-make-client :command "sh"))
          notifications)
      (map-put! client :thread-id "root")
      (acp-subscribe-to-notifications :client client
                                      :on-notification (lambda (event) (push event notifications)))
      (dolist (thread '("child" "root"))
        (dolist (method '("hook/started" "hook/completed"))
          (agent-shell-codex-app-server--handle-notification
           client `((method . ,method)
                    (params . ((threadId . ,thread)
                               (run . ((id . "check") (eventName . "PreToolUse") (handlerType . "command")
                                       (executionMode . "sync") (sourcePath . "/tmp/hooks.json")
                                       (status . ,(if (equal method "hook/started") "running" status))
                                       (statusMessage . "Policy check")
                                       (entries . (((kind . "warning") (text . "Warning detail"))))))))))))
      (should (= (length notifications) 2))
      (should (equal (map-nested-elt (cadr notifications) '(params update status)) "in_progress"))
      (should (equal (map-nested-elt (car notifications) '(params update status))
                     (if (equal status "completed") "completed" "failed")))
      (should (string-prefix-p "hook/check/" (map-nested-elt (car notifications) '(params update toolCallId))))
      (should (equal (map-nested-elt (car notifications) '(params update toolCallId))
                     (map-nested-elt (cadr notifications) '(params update toolCallId))))
      (should (equal (map-nested-elt (car notifications) '(params update title)) "Hook: PreToolUse"))
      (should (equal (map-nested-elt (aref (map-nested-elt (car notifications) '(params update content)) 0)
                                     '(content text)) "Policy check\nwarning: Warning detail"))
      (should (= (hash-table-count (map-elt client :tool-items)) 0)))))

(ert-deftest agent-shell-codex-app-server-repeated-hook-runs-stay-distinct ()
  "Runs of one hook definition get separate tool calls, completed in order."
  (let ((agent-shell-codex-app-server-show-hook-activity t)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (acp-subscribe-to-notifications :client client
                                    :on-notification (lambda (event) (push event notifications)))
    (dolist (method '("hook/started" "hook/started" "hook/completed" "hook/completed"))
      (agent-shell-codex-app-server--handle-notification
       client `((method . ,method)
                (params . ((run . ((id . "preToolUse:0:/tmp/hooks.json") (eventName . "preToolUse")
                                   (status . ,(if (equal method "hook/started") "running" "completed"))
                                   (entries . []))))))))
    (let ((ids (mapcar (lambda (event) (map-nested-elt event '(params update toolCallId)))
                       (reverse notifications))))
      (should-not (equal (nth 0 ids) (nth 1 ids)))
      (should (equal (nth 2 ids) (nth 0 ids)))
      (should (equal (nth 3 ids) (nth 1 ids))))
    (should (= (hash-table-count (map-elt client :tool-items)) 0))))

(ert-deftest agent-shell-codex-app-server-hook-order-is-independent-of-hash-order ()
  "Completion chooses the oldest matching run even with reverse table iteration."
  (let ((agent-shell-codex-app-server-show-hook-activity t)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        (maphash-original (symbol-function 'maphash))
        notifications)
    (acp-subscribe-to-notifications :client client
                                    :on-notification (lambda (event) (push event notifications)))
    (dotimes (_ 2)
      (agent-shell-codex-app-server--handle-notification
       client '((method . "hook/started")
                (params . ((turnId . "turn")
                           (run . ((id . "stop:0:/tmp/hooks.json") (eventName . "stop")
                                   (startedAt . 123) (status . "running"))))))))
    (cl-letf (((symbol-function 'maphash)
               (lambda (callback table)
                 (let (entries)
                   (funcall maphash-original (lambda (id entry) (push (cons id entry) entries)) table)
                   (dolist (entry (seq-sort
                                   (lambda (a b) (> (or (map-elt (cdr a) :hook-order) 0)
                                                    (or (map-elt (cdr b) :hook-order) 0)))
                                   entries))
                     (funcall callback (car entry) (cdr entry)))))))
      (agent-shell-codex-app-server--handle-notification
       client '((method . "hook/completed")
                (params . ((turnId . "turn")
                           (run . ((id . "stop:0:/tmp/hooks.json") (eventName . "stop")
                                   (startedAt . 123) (status . "completed"))))))))
    (should (equal (map-nested-elt (car notifications) '(params update toolCallId))
                   (map-nested-elt (nth 2 notifications) '(params update toolCallId))))
    (agent-shell-codex-app-server--clear-tool-state client)))

(ert-deftest agent-shell-codex-app-server-async-hooks-survive-turn-completion ()
  "A late hook completion retains its card and cannot finish a newer turn's hook."
  (let ((agent-shell-codex-app-server-show-hook-activity t)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "root")
    (acp-subscribe-to-notifications :client client
                                    :on-notification (lambda (event) (push event notifications)))
    (dolist (turn '("old" "new"))
      (agent-shell-codex-app-server--handle-notification
       client `((method . "hook/started")
                (params . ((threadId . "root") (turnId . ,turn)
                           (run . ((id . "stop:0:/tmp/hooks.json") (eventName . "stop")
                                   (executionMode . "async") (startedAt . 123) (status . "running")))))))
      (when (equal turn "old")
        (agent-shell-codex-app-server--handle-notification
         client '((method . "turn/completed")
                  (params . ((threadId . "root") (turn . ((id . "old") (status . "completed")))))))
        (should (= (hash-table-count (map-elt client :tool-items)) 1))))
    (dolist (turn '("new" "old"))
      (agent-shell-codex-app-server--handle-notification
       client `((method . "hook/completed")
                (params . ((threadId . "root") (turnId . ,turn)
                           (run . ((id . "stop:0:/tmp/hooks.json") (eventName . "stop")
                                   (executionMode . "async") (startedAt . 123) (status . "completed"))))))))
    (let ((ids (mapcar (lambda (event) (map-nested-elt event '(params update toolCallId)))
                       (reverse notifications))))
      (should (= (length ids) 4))
      (should (equal (nth 0 ids) (nth 3 ids)))
      (should (equal (nth 1 ids) (nth 2 ids))))
    (should (= (hash-table-count (map-elt client :tool-items)) 0))))

(defun agent-shell-codex-app-server-tests--hook (client method id turn started-at &optional status entries)
  "Send hook METHOD for CLIENT's run ID in TURN starting at STARTED-AT.
Use STATUS and ENTRIES when supplied, otherwise send routine activity."
  (agent-shell-codex-app-server--handle-notification
   client `((method . ,method)
            (params . ((threadId . "root") (turnId . ,turn)
                       (run . ((id . ,id) (eventName . "stop") (startedAt . ,started-at)
                               (status . ,(or status (if (equal method "hook/started") "running" "completed")))
                               (entries . ,entries))))))))

(ert-deftest agent-shell-codex-app-server-routine-hooks-are-hidden ()
  "Routine progress, completion, and context output create no shell cards."
  (let ((agent-shell-codex-app-server-show-hook-activity nil)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "root")
    (acp-subscribe-to-notifications :client client
                                    :on-notification (lambda (event) (push event notifications)))
    (dolist (entries '(nil (((kind . "context") (text . "Model instructions")))))
      (agent-shell-codex-app-server-tests--hook client "hook/started" "stop:0:/h" "turn" 123)
      (should (= (hash-table-count (map-elt client :tool-items)) 1))
      (agent-shell-codex-app-server-tests--hook client "hook/completed" "stop:0:/h" "turn" 124
                                               "completed" entries)
      (should-not notifications)
      (should (= (hash-table-count (map-elt client :tool-items)) 0)))
    ;; A routine completion with no start is quiet too.
    (agent-shell-codex-app-server-tests--hook client "hook/completed" "postToolUse:0:/h" "turn" 125)
    (should-not notifications)
    (should (= (hash-table-count (map-elt client :tool-items)) 0))))

(ert-deftest agent-shell-codex-app-server-hook-problems-remain-visible ()
  "A hidden start still produces a complete card for problems and feedback."
  (dolist (example '(("failed") ("blocked") ("stopped") ("futureStatus")
                     ("completed" "warning") ("completed" "error")
                     ("completed" "stop") ("completed" "feedback")
                     ("completed" "futureEntry")))
    (let ((agent-shell-codex-app-server-show-hook-activity nil)
          (client (agent-shell-codex-app-server-make-client :command "sh"))
          notifications)
      (map-put! client :thread-id "root")
      (acp-subscribe-to-notifications :client client
                                      :on-notification (lambda (event) (push event notifications)))
      (agent-shell-codex-app-server-tests--hook client "hook/started" "stop:0:/h" "old" 123)
      (agent-shell-codex-app-server--handle-notification
       client '((method . "turn/completed")
                (params . ((threadId . "root") (turn . ((id . "old") (status . "completed")))))))
      (should-not notifications)
      (agent-shell-codex-app-server-tests--hook
       client "hook/completed" "stop:0:/h" "old" 124 (car example)
       (when (cadr example) `(((kind . ,(cadr example)) (text . "Important detail")))))
      (should (= (length notifications) 2))
      (should (equal (map-nested-elt (cadr notifications) '(params update sessionUpdate)) "tool_call"))
      (should (equal (map-nested-elt (car notifications) '(params update sessionUpdate)) "tool_call_update"))
      (should (equal (map-nested-elt (cadr notifications) '(params update toolCallId))
                     (map-nested-elt (car notifications) '(params update toolCallId))))
      (when (cadr example)
        (should (equal (map-nested-elt (aref (map-nested-elt (car notifications) '(params update content)) 0)
                                       '(content text))
                       (format "%s: Important detail" (cadr example)))))
      (should (= (hash-table-count (map-elt client :tool-items)) 0)))))

(ert-deftest agent-shell-codex-app-server-hook-display-changes-mid-run ()
  "Displayed cards still close after hiding activity; newly enabled cards render."
  (let ((agent-shell-codex-app-server-show-hook-activity t)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "root")
    (acp-subscribe-to-notifications :client client
                                    :on-notification (lambda (event) (push event notifications)))
    (agent-shell-codex-app-server-tests--hook client "hook/started" "stop:0:/h" "turn" 123)
    (setq agent-shell-codex-app-server-show-hook-activity nil)
    (agent-shell-codex-app-server-tests--hook client "hook/completed" "stop:0:/h" "turn" 123)
    (should (= (length notifications) 2))
    (should (equal (map-nested-elt (car notifications) '(params update status)) "completed"))
    (setq notifications nil)
    (agent-shell-codex-app-server-tests--hook client "hook/started" "stop:0:/h" "turn" 124)
    (should-not notifications)
    (setq agent-shell-codex-app-server-show-hook-activity t)
    (agent-shell-codex-app-server-tests--hook client "hook/completed" "stop:0:/h" "turn" 124)
    (should (= (length notifications) 2))
    (should (equal (map-nested-elt (cadr notifications) '(params update sessionUpdate)) "tool_call"))
    (should (= (hash-table-count (map-elt client :tool-items)) 0))))

(ert-deftest agent-shell-codex-app-server-quiet-hooks-cannot-evict-visible-cards ()
  "Retention keeps a displayed run so its late completion still closes the card."
  (let ((agent-shell-codex-app-server-show-hook-activity t)
        (agent-shell-codex-app-server--max-open-hook-runs 1)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "root")
    (acp-subscribe-to-notifications :client client
                                    :on-notification (lambda (event) (push event notifications)))
    (agent-shell-codex-app-server-tests--hook client "hook/started" "visible:0:/h" "turn" 123)
    (setq agent-shell-codex-app-server-show-hook-activity nil)
    (dotimes (index 3)
      (agent-shell-codex-app-server-tests--hook client "hook/started" (format "quiet:%d:/h" index) "turn" 124))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "turn/completed")
              (params . ((threadId . "root") (turn . ((id . "turn") (status . "completed")))))))
    (should (= (hash-table-count (map-elt client :tool-items)) 1))
    (agent-shell-codex-app-server-tests--hook client "hook/completed" "visible:0:/h" "turn" 123)
    (should (= (length notifications) 2))
    (should (equal (map-nested-elt (car notifications) '(params update sessionUpdate)) "tool_call_update"))
    (should (equal (map-nested-elt (car notifications) '(params update toolCallId))
                   (map-nested-elt (cadr notifications) '(params update toolCallId))))
    (should (= (hash-table-count (map-elt client :tool-items)) 0))))

(ert-deftest agent-shell-codex-app-server-hook-lifetimes-are-bounded-and-paired ()
  "Hook completions pair across timestamp seconds and lifecycle scope, and stay bounded."
  (let ((agent-shell-codex-app-server-show-hook-activity t)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "root")
    (acp-subscribe-to-notifications :client client
                                    :on-notification (lambda (event) (push event notifications)))
    (cl-flet ((ids () (mapcar (lambda (event) (map-nested-elt event '(params update toolCallId)))
                              (reverse notifications))))
      ;; Codex may stamp the completed run in the next second.
      (agent-shell-codex-app-server-tests--hook client "hook/started" "stop:0:/h" "turn" 123)
      (agent-shell-codex-app-server-tests--hook client "hook/completed" "stop:0:/h" "turn" 124)
      (should (equal (nth 0 (ids)) (nth 1 (ids))))
      (should (= (hash-table-count (map-elt client :tool-items)) 0))
      ;; A completion without a visible start gets its own card and no state.
      (agent-shell-codex-app-server-tests--hook client "hook/completed" "stop:0:/h" "turn" 125)
      (should-not (member (nth 2 (ids)) (list (nth 0 (ids)))))
      (should (equal (nth 2 (ids)) (nth 3 (ids))))
      (should (= (hash-table-count (map-elt client :tool-items)) 0))
      ;; Thread-scoped lifecycle hooks have no turn and survive turn completion.
      (agent-shell-codex-app-server-tests--hook client "hook/started" "sessionStart:0:/h" nil 126)
      (agent-shell-codex-app-server--handle-notification
       client '((method . "turn/completed")
                (params . ((threadId . "root") (turn . ((id . "turn") (status . "completed")))))))
      (agent-shell-codex-app-server-tests--hook client "hook/completed" "sessionStart:0:/h" nil 126)
      (should (equal (nth 4 (ids)) (nth 5 (ids))))
      (should (= (hash-table-count (map-elt client :tool-items)) 0)))
    ;; Runs whose completion never arrives are retained only up to the limit.
    (let ((agent-shell-codex-app-server--max-open-hook-runs 2))
      (dotimes (index 3)
        (agent-shell-codex-app-server-tests--hook
         client "hook/started" (format "preToolUse:%d:/h" index) "interrupted" 127))
      (agent-shell-codex-app-server--clear-tool-state client t)
      (should (= (hash-table-count (map-elt client :tool-items)) 2))
      (should-not (agent-shell-codex-app-server--oldest-hook-run client '("preToolUse:0:/h"))))
    (agent-shell-codex-app-server--clear-tool-state client)))

(ert-deftest agent-shell-codex-app-server-auth-recovery-does-not-finish-turn ()
  "Authentication recovery notices show progress without resolving the prompt."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications completed)
    (map-put! client :thread-id "root")
    (map-put! client :active-turn-id "turn")
    (map-put! client :pending-prompt `((:turn-id . "turn") (:on-success . ,(lambda (_) (setq completed t)))))
    (acp-subscribe-to-notifications :client client :on-notification (lambda (event) (push event notifications)))
    (dolist (thread '("child" "root"))
      (dolist (method '("modelProvider/authRecoveryStarted" "modelProvider/authRecoveryCompleted"))
        (agent-shell-codex-app-server--handle-notification
         client `((method . ,method)
                  (params . ((threadId . ,thread) (turnId . "turn") (provider . "openai")
                             (message . "Authentication recovery")))))))
    (should (= (length notifications) 2))
    (should (equal (map-nested-elt (car notifications) '(params update content text))
                   "Authentication recovery\n"))
    (should-not completed)
    (should (equal (map-elt client :active-turn-id) "turn"))))

(ert-deftest agent-shell-codex-app-server-terminal-errors-are-reported ()
  "Each terminal error is reported once, including interrupted-only errors."
  (dolist (status '("failed" "interrupted"))
    (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
          failures response)
      (map-put! client :active-turn-id "turn")
      (map-put! client :pending-prompt `((:turn-id . "turn") (:on-success . ,(lambda (result) (setq response result)))))
      (acp-subscribe-to-errors :client client :on-error (lambda (err) (push err failures)))
      (let ((error '((message . "Denial limit reached") (codexErrorInfo . "tooManyDenials"))))
        ;; Codex sends a failed turn's error before completing it.
        (when (equal status "failed")
          (agent-shell-codex-app-server--handle-notification
           client `((method . "error")
                    (params . ((error . ,error) (willRetry . :false) (threadId . "root") (turnId . "turn"))))))
        (agent-shell-codex-app-server--handle-notification
         client `((method . "turn/completed")
                  (params . ((turn . ((id . "turn") (status . ,status) (error . ,error))))))))
      (should (= (length failures) 1))
      (should (equal (map-elt (car failures) 'message) "Denial limit reached"))
      (when (equal status "interrupted")
        (should (equal (map-nested-elt (car failures) '(data codexErrorInfo)) "tooManyDenials")))
      (should (equal (map-elt response 'stopReason) (if (equal status "failed") "refusal" "cancelled")))
      (should-not (map-elt client :pending-prompt)))))

(ert-deftest agent-shell-codex-app-server-auth-recovery-of-dismissed-turn-is-dropped ()
  "A recovery notice from an interrupted turn is not shown in later output."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "root")
    (agent-shell-codex-app-server--dismiss-turn client "old-turn")
    (acp-subscribe-to-notifications :client client :on-notification (lambda (event) (push event notifications)))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "modelProvider/authRecoveryStarted")
              (params . ((threadId . "root") (turnId . "old-turn") (provider . "openai")
                         (message . "Authentication recovery")))))
    (should-not notifications)))

(ert-deftest agent-shell-codex-app-server-routes-acp-send-request ()
  "App-server clients should be handled via the ACP public API."
  (let ((client (agent-shell-codex-app-server-make-client
                 :command "sh"
                 :context-buffer (current-buffer)))
        called)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server-send-request)
               (lambda (&rest args)
                 (setq called args)
                 'ok)))
      (should (eq (acp-send-request
                   :client client
                   :request '((:method . "authenticate")))
                  'ok))
      (should (equal (map-elt (plist-get called :request) :method)
                     "authenticate")))))

(ert-deftest agent-shell-codex-app-server-routes-acp-subscriptions ()
  "App-server subscriptions should use the ACP public API."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (dolist (entry '((acp-subscribe-to-errors
                      agent-shell-codex-app-server-subscribe-to-errors
                      :on-error)
                     (acp-subscribe-to-notifications
                      agent-shell-codex-app-server-subscribe-to-notifications
                      :on-notification)
                     (acp-subscribe-to-requests
                      agent-shell-codex-app-server-subscribe-to-requests
                      :on-request)))
      (let (called)
        (cl-letf (((symbol-function (nth 1 entry))
                   (lambda (&rest args)
                     (setq called args)
                     'subscribed)))
          (should (eq (funcall (nth 0 entry)
                               :client client
                               (nth 2 entry) #'ignore)
                      'subscribed))
          (should (eq (plist-get called :client) client)))))))

(ert-deftest agent-shell-codex-app-server-steers-active-turn-test ()
  "Busy prompt input should use `turn/steer' for the active Codex turn."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (state `((:buffer . ,(current-buffer))
                  (:client . ,client)))
         request-args
         fallback-called)
    (map-put! client :thread-id "thread-1")
    (map-put! client :active-turn-id "turn-1")
    (map-put! client :pending-prompt '((:turn-id . "turn-1")))
    (cl-letf (((symbol-function 'agent-shell--build-content-blocks)
               (lambda (_prompt)
                 '(((type . "text") (text . "steer left")))))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq request-args args))))
      (should
       (agent-shell-codex-app-server-handle-busy-prompt
        `((:state . ,state)
          (:prompt . "steer left")
          (:fallback . ,(lambda ()
                          (setq fallback-called t))))))
      (should (equal (plist-get request-args :method) "turn/steer"))
      (should (equal (map-elt (plist-get request-args :params) 'threadId)
                     "thread-1"))
      (should (equal (map-elt (plist-get request-args :params) 'expectedTurnId)
                     "turn-1"))
      (should (equal (map-elt (seq-first (map-elt (plist-get request-args :params)
                                                  'input))
                              'text)
                     "steer left"))
      (funcall (plist-get request-args :on-success) '((turnId . "turn-1")))
      (should-not fallback-called)
      (funcall (plist-get request-args :on-failure) nil nil)
      (should fallback-called))))

(ert-deftest agent-shell-codex-app-server-does-not-steer-stale-turn-test ()
  "Busy prompt input should queue normally when Codex has no live prompt."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (state `((:buffer . ,(current-buffer))
                  (:client . ,client))))
    (map-put! client :thread-id "thread-1")
    (map-put! client :active-turn-id "turn-1")
    (should-not
     (agent-shell-codex-app-server-handle-busy-prompt
      `((:state . ,state)
        (:prompt . "next turn")
        (:fallback . ,#'ignore))))))

(ert-deftest agent-shell-codex-app-server-initialize-uses-distinct-client-name ()
  "Initialize should report Agent Shell's distinct client name to Codex."
  (let ((agent-shell--version nil)
        (client (agent-shell-codex-app-server-make-client :command "sh"))
        request-args
        notification-args
        response)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq request-args args)
                 (when-let* ((on-success (plist-get args :on-success)))
                   (funcall on-success '()))))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-notification)
               (lambda (&rest args)
                 (setq notification-args args))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "initialize"))
       :on-success (lambda (result)
                     (setq response result)))
      (should (equal (map-nested-elt (plist-get request-args :params)
                                     '(clientInfo name))
                     agent-shell-codex-app-server--client-name))
      (should (equal (map-nested-elt (plist-get request-args :params)
                                     '(clientInfo title))
                     "Emacs Agent Shell"))
      (should (equal (map-nested-elt (plist-get request-args :params)
                                     '(clientInfo version))
                     "unknown"))
      (should (equal (map-elt notification-args :method) "initialized"))
      (should (assq 'fork (map-nested-elt response '(agentCapabilities sessionCapabilities)))))))

(ert-deftest agent-shell-codex-app-server-ensures-session-title-slot ()
  "App-server sessions should have a title slot for core title updates."
  (let* ((target-buffer (generate-new-buffer " *agent-shell-codex-session*"))
         (client (agent-shell-codex-app-server-make-client
                  :command "sh"
                  :context-buffer target-buffer)))
    (unwind-protect
        (with-current-buffer target-buffer
          (setq-local agent-shell--state
                      `((:session . ((:id . "thread-1")
                                     (:mode-id . "reasoning:high")))))
          (agent-shell-codex-app-server--ensure-session-title-slot client)
          (should (assoc :title (map-elt agent-shell--state :session)))
          (map-put! (map-elt agent-shell--state :session) :title "hello")
          (should (equal (map-nested-elt agent-shell--state '(:session :title))
                         "hello")))
      (kill-buffer target-buffer))))

(ert-deftest agent-shell-codex-app-server-thread-name-updates-session-title ()
  "Thread name updates should update the matching shell session title."
  (let* ((target-buffer (generate-new-buffer " *agent-shell-codex-session*"))
         (client (agent-shell-codex-app-server-make-client
                  :command "sh"
                  :context-buffer target-buffer)))
    (unwind-protect
        (progn
          (map-put! client :thread-id "thread-1")
          (with-current-buffer target-buffer
            (setq-local agent-shell--state
                        `((:client . ,client)
                          (:session . ((:id . "thread-1")
                                       (:title . nil))))))
          (agent-shell-codex-app-server--handle-notification
           client
           '((method . "thread/name/updated")
             (params . ((threadId . "other-thread")
                        (threadName . "Wrong title")))))
          (with-current-buffer target-buffer
            (should-not (map-nested-elt agent-shell--state '(:session :title))))
          (agent-shell-codex-app-server--handle-notification
           client
           '((method . "thread/name/updated")
             (params . ((threadId . "thread-1")
                        (threadName . "Useful title")))))
          (with-current-buffer target-buffer
            (should (equal (map-nested-elt agent-shell--state '(:session :title))
                           "Useful title"))))
      (kill-buffer target-buffer))))

(ert-deftest agent-shell-codex-app-server-defers-notification-callbacks ()
  "Translated notifications should be delivered off the process filter stack."
  (let* ((target-buffer (generate-new-buffer " *agent-shell-codex-app-server-test*"))
         (client (agent-shell-codex-app-server-make-client
                  :command "sh"
                  :context-buffer target-buffer))
         delivered
         callback-buffer)
    (unwind-protect
        (progn
          (acp-subscribe-to-notifications
           :client client
           :buffer target-buffer
           :on-notification (lambda (notification)
                              (setq delivered notification
                                    callback-buffer (current-buffer))))
          (agent-shell-codex-app-server--process-filter
           client
           "{\"method\":\"turn/plan/updated\",\"params\":{\"entries\":[]}}\n")
          (should-not delivered)
          (sleep-for 0.01)
          (should (equal (map-elt delivered 'method) "session/update"))
          (should (eq callback-buffer target-buffer)))
      (kill-buffer target-buffer))))

(ert-deftest agent-shell-codex-app-server-plan-updates-normalize-step-content ()
  "Plan updates should expose ACP-style `content' and snake_case statuses.

Codex sends `TurnPlanUpdatedNotification' with the steps directly under
`params.plan', naming the text `step' and using camelCase statuses."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         delivered)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (setq delivered notification)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/plan/updated")
       (params . ((threadId . "thread-1")
                  (turnId . "turn-1")
                  (plan . (((step . "Inspect transport")
                            (status . "completed"))
                           ((step . "Normalize plan entries")
                            (status . "inProgress"))
                           ((step . "Run tests")
                            (status . "pending"))))))))
    (should (equal (map-nested-elt delivered '(params update entries))
                   '(((content . "Inspect transport")
                      (status . "completed"))
                     ((content . "Normalize plan entries")
                      (status . "in_progress"))
                     ((content . "Run tests")
                      (status . "pending")))))))

(ert-deftest agent-shell-codex-app-server-plan-snapshots ()
  "Preserve drafts on interruption, but prefer the server's final plan."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        snapshot)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--running-client)
               (lambda () client))
              ((symbol-function 'agent-shell-codex-app-server--display-report)
               (lambda (_client _title text) (setq snapshot text))))
      (dolist (delta '("first" " draft"))
        (agent-shell-codex-app-server--handle-notification
         client `((method . "item/plan/delta")
                  (params (turnId . "t1") (itemId . "p") (delta . ,delta)))))
      (agent-shell-codex-app-server--handle-notification
       client '((method . "turn/completed") (params (turn (id . "t1") (status . "interrupted")))))
      (agent-shell-codex-app-server-show-proposed-plan)
      (should (equal snapshot "Incomplete draft\n\nfirst draft"))
      (agent-shell-codex-app-server--handle-notification
       client '((method . "turn/started") (params (turn (id . "t2")))))
      (should-error (agent-shell-codex-app-server-show-proposed-plan) :type 'user-error)
      (agent-shell-codex-app-server--handle-notification
       client '((method . "item/plan/delta") (params (turnId . "t2") (itemId . "p2") (delta . "draft"))))
      (agent-shell-codex-app-server--handle-notification
       client '((method . "item/completed")
                (params (turnId . "t2") (item (id . "p2") (type . "plan") (text . "final")))))
      (agent-shell-codex-app-server-show-proposed-plan)
      (should (equal snapshot "final")))))

(ert-deftest agent-shell-codex-app-server-sub-agent-request-source ()
  "Label child approvals and questions even before the agent path arrives."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        (params '((threadId . "child") (command . "make"))))
    (map-put! client :thread-id "parent")
    (should (string-match-p "child" (agent-shell-codex-app-server--request-prefix client params)))
    (puthash "child" "/root/check" (map-elt client :sub-agents))
    (should (equal (map-nested-elt
                    (agent-shell-codex-app-server--translate-request
                     client `((id . 1) (method . "item/commandExecution/requestApproval")
                              (params . ,params)))
                    '(params toolCall title))
                   "[/root/check] make"))))

(ert-deftest agent-shell-codex-app-server-same-batch-withdrawal ()
  "Already resolved requests must never open a minibuffer or receive a reply."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")) events)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--collect-user-input-answers)
               (lambda (_) (push 'question events)))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest _) (push 'response events))))
      (map-put! client :message-queue
                '(((id . 12) (method . "item/tool/requestUserInput") (params (questions)))
                  ((method . "serverRequest/resolved") (params (requestId . 12)))))
      (agent-shell-codex-app-server--drain-message-queue client)
      (should-not events)
      (should-not (map-elt client :message-queue)))))

(ert-deftest agent-shell-codex-app-server-mcp-array-defaults ()
  "Present default labels as editable input and submit their wire values."
  (cl-letf (((symbol-function 'completing-read-multiple)
             (lambda (_prompt _choices _predicate _require-match initial)
               (should (equal initial "One,Two"))
               (split-string initial ","))))
    (should (equal (agent-shell-codex-app-server--read-mcp-form-array
                    "Choose: " '((default "a" "b")
                                 (items (enum "a" "b") (enumNames "One" "Two")))
                    t)
                   ["a" "b"]))))

(ert-deftest agent-shell-codex-app-server-structured-scalar-results ()
  "Empty arrays, objects and false survive JSON-RPC decoding."
  (dolist (value '("false" "[]" "{}"))
    (let* ((line (format "{\"params\":{\"item\":{\"result\":{\"structuredContent\":%s}}}}" value))
           (decoded (agent-shell-codex-app-server--decode-message line)))
      (should (equal (agent-shell-codex-app-server--render-json
                      (map-nested-elt decoded '(params item result structuredContent)))
                     value)))))

(ert-deftest agent-shell-codex-app-server-completed-plan-item-is-visible ()
  "Completed Codex plan items should render as agent text."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (setq delivered notification)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/completed")
       (params . ((threadId . "thread-1")
                  (turnId . "turn-1")
                  (item . ((id . "turn-1-plan")
                           (type . "plan")
                           (text . "# Final plan\n- Inspect\n- Test")))))))
    (should (equal (map-nested-elt delivered '(params update sessionUpdate))
                   "agent_message_chunk"))
    (should (equal (map-nested-elt delivered '(params update messageId))
                   "turn-1-plan"))
    (should (equal (map-nested-elt delivered '(params update content text))
                   "# Final plan\n- Inspect\n- Test"))))

(ert-deftest agent-shell-codex-app-server-dynamic-tool-result-content ()
  "Dynamic tool output preserves text, images, and accessible audio URLs."
  (let* ((item '((id . "dynamic-1") (type . "dynamicToolCall")
                 (contentItems . (((type . "inputText") (text . "Result"))
                                  ((type . "inputImage") (imageUrl . "https://example.org/image.png"))
                                  ((type . "inputAudio") (audioUrl . "https://example.org/audio.wav"))))))
         (content (agent-shell-codex-app-server--tool-content
                   (agent-shell-codex-app-server-make-client :command "sh") item t)))
    (should (= (length content) 3))
    (should (equal (map-nested-elt (elt content 0) '(content text)) "Result"))
    (should (equal (map-nested-elt (elt content 1) '(content type)) "image"))
    (should (equal (map-nested-elt (elt content 1) '(content uri)) "https://example.org/image.png"))
    (should (equal (map-nested-elt (elt content 2) '(content type)) "resource_link"))
    (should (equal (map-nested-elt (elt content 2) '(content uri)) "https://example.org/audio.wav"))))

(ert-deftest agent-shell-codex-app-server-mcp-retains-media-and-structured-result ()
  "MCP content remains typed and additional structured output remains visible."
  (let* ((image '((type . "image") (data . "aW1hZ2U=") (mimeType . "image/png")))
         (resource '((type . "resource") (resource . ((uri . "memo://one") (text . "Memo")))))
         (item `((id . "mcp-1") (type . "mcpToolCall")
                 (result . ((content . (((type . "text") (text . "Found")) ,image ,resource))
                            (structuredContent . ((count . 2)))))))
         (content (agent-shell-codex-app-server--tool-content
                   (agent-shell-codex-app-server-make-client :command "sh") item t)))
    (should (= (length content) 4))
    (should (equal (map-elt (elt content 1) 'content) image))
    (should (equal (map-elt (elt content 2) 'content) resource))
    (should (equal (agent-shell-codex-app-server--decode-message
                    (map-nested-elt (elt content 3) '(content text)))
                   '((count . 2)))))
  (let* ((structured '((count . 2)))
         (item `((type . "mcpToolCall")
                 (result . ((content . (((type . "text")
                                         (text . "{\"count\":2}"))))
                            (structuredContent . ,structured))))))
    (should (= (length (agent-shell-codex-app-server--result-content item)) 1))))

(ert-deftest agent-shell-codex-app-server-image-results-retain-data-identities-and-failures ()
  "Generated images preserve inline data, attachment identities, and failure details."
  (let ((content (agent-shell-codex-app-server--result-content
                  '((type . "imageGeneration") (result . "aW1hZ2U=")))))
    (should (equal (map-elt (car content) 'type) "image"))
    (should (equal (map-elt (car content) 'data) "aW1hZ2U=")))
  (let ((content (agent-shell-codex-app-server--result-content
                  '((type . "imageGeneration") (fileId . "attachment-123") (result . "")))))
    (should (equal (map-elt (car content) 'text) "Image attachment: attachment-123")))
  (let* ((failure '((type . "usageLimitExceeded") (limitId . "image") (resetsAt . 42)))
         (content (agent-shell-codex-app-server--result-content
                   `((type . "imageGeneration") (result . "") (failure . ,failure)))))
    (should (equal (agent-shell-codex-app-server--decode-message
                    (map-elt (car content) 'text)) failure))))

(ert-deftest agent-shell-codex-app-server-completed-function-and-review-items-are-visible ()
  "Completed function outputs and review results each have a visible representation."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification (lambda (value) (push value notifications)))
    (dolist (item '(((id . "function-1") (type . "functionCallOutput")
                     (name . "lookup") (namespace . "tools")
                     (output . (((type . "input_text") (text . "Found"))
                                ((type . "input_image") (image_url . "https://example.org/image.png")))))
                    ((id . "review-1") (type . "exitedReviewMode") (review . "No findings."))))
      (agent-shell-codex-app-server--handle-notification
       client `((method . "item/completed") (params . ((item . ,item))))))
    (should (= (length notifications) 2))
    (let ((tool (map-nested-elt (cadr notifications) '(params update))))
      (should (equal (map-elt tool 'title) "tools/lookup"))
      (should (equal (map-elt tool 'status) "completed"))
      (should (equal (map-nested-elt (elt (map-elt tool 'content) 1) '(content uri))
                     "https://example.org/image.png")))
    (should (equal (map-nested-elt (car notifications) '(params update content text))
                   "No findings."))))

(ert-deftest agent-shell-codex-app-server-reasoning-parts-and-completion-do-not-duplicate ()
  "Reasoning indices have boundaries and completed suffixes appear once."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification (lambda (value) (push value notifications)))
    (dolist (event '(((method . "item/reasoning/summaryTextDelta")
                      (params . ((itemId . "r-1") (summaryIndex . 0) (delta . "Summary"))))
                     ((method . "item/reasoning/textDelta")
                      (params . ((itemId . "r-1") (contentIndex . 0) (delta . "First"))))
                     ((method . "item/reasoning/textDelta")
                      (params . ((itemId . "r-1") (contentIndex . 1) (delta . "Sec"))))
                     ((method . "item/completed")
                      (params . ((item . ((id . "r-1") (type . "reasoning")
                                         (summary . ("Summary")) (content . ("First" "Second")))))))))
      (agent-shell-codex-app-server--handle-notification client event))
    (should (equal (mapconcat (lambda (value)
                               (map-nested-elt value '(params update content text)))
                             (reverse notifications) "")
                   "Summary\n\nFirst\n\nSecond"))
    (should-not (gethash "r-1" (map-elt client :tool-items)))))

(ert-deftest agent-shell-codex-app-server-completed-only-reasoning-is-visible ()
  "A completed reasoning item needs no preceding deltas to be visible."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification (lambda (value) (push value notifications)))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "item/completed")
              (params . ((item . ((id . "reasoning") (type . "reasoning")
                                 (summary . ("A" "B"))))))))
    (should (equal (mapconcat (lambda (value)
                               (map-nested-elt value '(params update content text)))
                             (reverse notifications) "") "A\n\nB"))))

(ert-deftest agent-shell-codex-app-server-completed-message-adds-only-unstreamed-suffix ()
  "Message completion adds missing text without repeating the streamed prefix."
  (dolist (final '("Hello" "Hello world"))
    (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
          notifications)
      (agent-shell-codex-app-server-subscribe-to-notifications
       :client client :on-notification (lambda (value) (push value notifications)))
      (agent-shell-codex-app-server--handle-notification
       client '((method . "item/agentMessage/delta")
                (params . ((itemId . "a-1") (delta . "Hello")))))
      (agent-shell-codex-app-server--handle-notification
       client `((method . "item/completed")
                (params . ((item . ((id . "a-1") (type . "agentMessage") (text . ,final)))))))
      (should (equal (mapconcat (lambda (value)
                                 (map-nested-elt value '(params update content text)))
                               (reverse notifications) "") final)))))

(ert-deftest agent-shell-codex-app-server-completed-message-finishes-buffered-citation ()
  "Completion suffixes resolve a citation split between deltas and final text."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (citation (concat agent-shell-codex-app-server--citation-open
                           "reference" agent-shell-codex-app-server--citation-close))
         (prefix (concat "See " agent-shell-codex-app-server--citation-open))
         notifications)
    (agent-shell-codex-app-server--record-web-search-results
     client '((results . (((ref_id . "reference") (url . "https://example.org"))))))
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification (lambda (value) (push value notifications)))
    (agent-shell-codex-app-server--handle-notification
     client `((method . "item/agentMessage/delta")
              (params . ((itemId . "a-1") (delta . ,prefix)))))
    (agent-shell-codex-app-server--handle-notification
     client `((method . "item/completed")
              (params . ((item . ((id . "a-1") (type . "agentMessage")
                                 (text . ,(concat "See " citation))))))))
    (should (equal (mapconcat (lambda (value)
                               (map-nested-elt value '(params update content text)))
                             (reverse notifications) "")
                   "See [source](<https://example.org>)"))))

(ert-deftest agent-shell-codex-app-server-completion-refreshes-tool-metadata ()
  "Metadata learned at completion replaces the incomplete started snapshot."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification (lambda (value) (setq delivered value)))
    (dolist (event '(((method . "item/started")
                      (params . ((item . ((id . "search") (type . "webSearch") (query . ""))))))
                     ((method . "item/completed")
                      (params . ((item . ((id . "search") (type . "webSearch") (query . "Emacs"))))))))
      (agent-shell-codex-app-server--handle-notification client event))
    (should (equal (map-nested-elt delivered '(params update title)) "Emacs"))))

(ert-deftest agent-shell-codex-app-server-terminal-interaction-hides-stdin ()
  "Terminal interaction marks activity without copying terminal input into output."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification (lambda (value) (setq delivered value)))
    (agent-shell-codex-app-server--save-tool-entry
     client '((id . "cmd") (type . "commandExecution") (command . "read")) "inProgress")
    (agent-shell-codex-app-server--handle-notification
     client '((method . "item/commandExecution/terminalInteraction")
              (params . ((itemId . "cmd") (processId . "process") (stdin . "private input")))))
    (should (equal (map-nested-elt (elt (map-nested-elt delivered '(params update content)) 0)
                                   '(content text))
                   "\n[Sent input to terminal]"))))

(ert-deftest agent-shell-codex-app-server-message-deltas-use-typed-text-content ()
  "Message deltas should translate to ACP typed text content blocks."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((delta . "hello")))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/reasoning/textDelta")
       (params . ((delta . "thinking")))))
    (should (equal (map-nested-elt (cadr notifications)
                                   '(params update sessionUpdate))
                   "agent_message_chunk"))
    (should-not (map-contains-key (map-nested-elt (cadr notifications)
                                                  '(params update))
                                  'messageId))
    (should (equal (map-nested-elt (cadr notifications)
                                   '(params update content type))
                   "text"))
    (should (equal (map-nested-elt (cadr notifications)
                                   '(params update content text))
                   "hello"))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update sessionUpdate))
                   "agent_thought_chunk"))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update content type))
                   "text"))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update content text))
                   "thinking"))))

(ert-deftest agent-shell-codex-app-server-resolves-web-search-citations ()
  "Structured web search results should turn citations into Markdown links."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/completed")
       (params . ((item . ((id . "search-1")
                           (type . "webSearch")
                           (query . "documentation")
                           (status . "completed")
                           (action . ((type . "search")))
                           (results . (((ref_id . "turn1search0")
                                        (url . "https://example.com/one")
                                        (title . "One"))
                                       ((ref_id . "turn1search1")
                                        (url . "https://example.com/two")
                                        (title . "Two"))))))))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-1")
                           (status . "completed")))))))
    (setq notifications nil)
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((itemId . "message-1")
                  (delta . "Claim. citeturn1search0turn1search1")))))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update content text))
                   "Claim. [source 1](<https://example.com/one>) [source 2](<https://example.com/two>)"))))

(ert-deftest agent-shell-codex-app-server-bounds-web-search-citation-cache ()
  "Citation resolution should retain only the newest structured results."
  (let ((agent-shell-codex-app-server--web-search-result-limit 2)
        (client (agent-shell-codex-app-server-make-client :command "sh")))
    (agent-shell-codex-app-server--record-web-search-results
     client
     '((results . (((ref_id . "turn1search0")
                    (url . "https://example.com/zero"))
                   ((ref_id . "turn1search1")
                    (url . "https://example.com/one"))
                   ((ref_id . "turn1search2")
                    (url . "https://example.com/two"))))))
    (should-not (gethash "turn1search0" (map-elt client :web-search-results)))
    (should (gethash "turn1search1" (map-elt client :web-search-results)))
    (should (gethash "turn1search2" (map-elt client :web-search-results)))))

(ert-deftest agent-shell-codex-app-server-buffers-split-web-citations ()
  "Web citation delimiters should survive arbitrary streaming boundaries."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--record-web-search-results
     client
     '((results . (((ref_id . "turn1search0")
                    (url . "https://example.com/source")
                    (title . "Source"))))))
    (dolist (delta '("Claim. ci"
                     "teturn1search0"
                     " Done."))
      (agent-shell-codex-app-server--handle-notification
       client
       `((method . "item/agentMessage/delta")
         (params . ((itemId . "message-1")
                    (delta . ,delta))))))
    (should (= (length notifications) 2))
    (should (equal (map-nested-elt (cadr notifications)
                                   '(params update content text))
                   "Claim. "))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update content text))
                   "[source](<https://example.com/source>) Done."))))

(ert-deftest agent-shell-codex-app-server-hides-unresolved-web-citation-markers ()
  "Unknown web references should not expose private citation delimiters."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (setq delivered notification)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((itemId . "message-1")
                  (delta . "Claim. citeturn1search0")))))
    (should (equal (map-nested-elt delivered '(params update content text))
                   "Claim. (source unavailable)"))))

(ert-deftest agent-shell-codex-app-server-ignores-child-thread-notifications ()
  "Child thread output should not enter the parent Agent Shell view."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "thread-root")
    (map-put! client :active-turn-id "turn-root")
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "thread/started")
       (params . ((thread . ((id . "thread-child")
                             (parentThreadId . "thread-root")))))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((threadId . "thread-child")
                  (turnId . "turn-child")
                  (itemId . "message-child")
                  (delta . "child output")))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/started")
       (params . ((threadId . "thread-child")
                  (turnId . "turn-child")
                  (item . ((id . "command-child")
                           (type . "commandExecution")
                           (command . "printf child")))))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/started")
       (params . ((threadId . "thread-child")
                  (turn . ((id . "turn-child")))))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((threadId . "thread-child")
                  (turn . ((id . "turn-child")
                           (status . "completed")))))))
    (should (equal (map-elt client :thread-id) "thread-root"))
    (should (equal (map-elt client :active-turn-id) "turn-root"))
    (should-not (gethash "command-child" (map-elt client :tool-items)))
    (should-not notifications)))

(ert-deftest agent-shell-codex-app-server-renders-root-collaboration-updates ()
  "Root collaboration updates should remain visible when children are filtered."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (map-put! client :thread-id "thread-root")
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (setq delivered notification)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/started")
       (params . ((threadId . "thread-root")
                  (turnId . "turn-root")
                  (item . ((id . "collab-root")
                           (type . "collabAgentToolCall")
                           (tool . "spawnAgent")
                           (prompt . "Review the adapter")
                           (receiverThreadIds . ("thread-child"))))))))
    (should (equal (map-nested-elt delivered
                                   '(params update sessionUpdate))
                   "tool_call"))
    (should (equal (map-nested-elt delivered
                                   '(params update toolCallId))
                   "collab-root"))))

(ert-deftest agent-shell-codex-app-server-renders-late-sub-agent-completion ()
  "A child completion may arrive after its parent turn has completed."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (map-put! client :thread-id "thread-root")
    (agent-shell-codex-app-server--dismiss-turn client "turn-root")
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (dolist (method '("item/started" "item/completed"))
      (agent-shell-codex-app-server--handle-notification
       client
       `((method . ,method)
         (params . ((threadId . "thread-root")
                    (turnId . "turn-root")
                    (item . ((id . "activity-1")
                             (type . "subAgentActivity")
                             (kind . "completed")
                             (agentThreadId . "thread-child")
                             (agentPath . "/root/reviewer"))))))))
    (should (= (length notifications) 2))
    (should (equal (map-nested-elt (cadr notifications)
                                   '(params update sessionUpdate))
                   "tool_call"))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update sessionUpdate))
                   "tool_call_update"))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update status))
                   "completed"))))

(ert-deftest agent-shell-codex-app-server-keeps-streamed-message-together ()
  "Interleaved tool activity keeps the display whole and the transcript readable."
  (require 'agent-shell)
  (dolist (activity '(standalone paired already-started started-only))
    (let ((transcript (make-temp-file "agent-shell-codex-transcript-" nil ".md")))
      (unwind-protect
          (with-temp-buffer
            (comint-mode)
            (setq major-mode 'agent-shell-mode)
            (let ((state (agent-shell--make-state :buffer (current-buffer)))
                  (client (agent-shell-codex-app-server-make-client :command "sh"))
                  (agent-shell--stream-render-interval 0.05)
                  (agent-shell-persistent-prompt-enabled nil)
                  (agent-shell--transcript-file transcript))
              (map-put! state :active-requests (list (list (cons :method "session/prompt"))))
              (map-put! state :request-count 1)
              (setq-local agent-shell--state state)
              (acp-subscribe-to-notifications
               :client client
               :on-notification (lambda (notification)
                                  (agent-shell--on-notification
                                   :state state :acp-notification notification)))
              (let* ((item (if (memq activity '(already-started started-only))
                               '((id . "command-1") (type . "commandExecution")
                                 (command . "echo ok") (aggregatedOutput . "ok"))
                             '((id . "subagent-completed-turn-2")
                               (type . "subAgentActivity") (kind . "completed")
                               (agentPath . "/root/reviewer"))))
                     (started `((method . "item/started") (params (item . ,item))))
                     (completed `((method . "item/completed")
                                  (params (item . ((status . "completed") ,@item))))))
                (dolist (notification
                         (append
                          (when (eq activity 'already-started) (list started))
                          '(((method . "item/agentMessage/delta")
                             (params (itemId . "message-1") (delta . "The next step will"))))
                          (when (memq activity '(paired started-only)) (list started))
                          (unless (eq activity 'started-only) (list completed))
                          '(((method . "item/agentMessage/delta")
                             (params (itemId . "message-1") (delta . " run after review."))))))
                  (agent-shell-codex-app-server--handle-notification client notification)))
              (agent-shell--flush-stream-render state)
              (should (string-search "The next step will run after review." (buffer-string)))
              (when (memq activity '(standalone paired))
                (should (string-search "Completed /root/reviewer" (buffer-string))))
              (let ((transcript-text (with-temp-buffer
                                       (insert-file-contents transcript)
                                       (buffer-string))))
                (if (eq activity 'started-only)
                    (should (string-search "The next step will run after review." transcript-text))
                  (should (string-match-p "## Agent (.*)\n\n run after review\\."
                                          transcript-text))))))
        (when (file-exists-p transcript)
          (delete-file transcript))))))

(ert-deftest agent-shell-codex-app-server-heading-survives-interleaved-sub-agent ()
  "Sub-agent activity after a heading-only delta must not strip its newline."
  (require 'agent-shell)
  (with-temp-buffer
    (comint-mode)
    (setq major-mode 'agent-shell-mode)
    (let ((state (agent-shell--make-state :buffer (current-buffer)))
          (client (agent-shell-codex-app-server-make-client :command "sh"))
          (agent-shell--stream-render-interval nil)
          (agent-shell-persistent-prompt-enabled nil))
      (map-put! state :active-requests (list (list (cons :method "session/prompt"))))
      (map-put! state :request-count 1)
      (setq-local agent-shell--state state)
      (acp-subscribe-to-notifications
       :client client
       :on-notification (lambda (notification)
                          (agent-shell--on-notification
                           :state state :acp-notification notification)))
      (dolist (notification
               '(((method . "item/agentMessage/delta")
                  (params (itemId . "message-1") (delta . "## Summary\n\n")))
                 ((method . "item/started")
                  (params (item (id . "subagent-completed-turn-2")
                                (type . "subAgentActivity")
                                (kind . "completed")
                                (agentPath . "/root/reviewer"))))
                 ((method . "item/completed")
                  (params (item (id . "subagent-completed-turn-2")
                                (type . "subAgentActivity")
                                (kind . "completed")
                                (agentPath . "/root/reviewer"))))
                 ((method . "item/agentMessage/delta")
                  (params (itemId . "message-1") (delta . "The next step will run.")))))
        (agent-shell-codex-app-server--handle-notification client notification))
      (should-not (string-search "SummaryThe next step" (buffer-string)))
      (should (string-search "Summary\n\nThe next step will run." (buffer-string))))))

(ert-deftest agent-shell-codex-app-server-interleaved-async-message-keeps-stream-intact ()
  "An async agent message between deltas must not split the streamed message."
  (require 'agent-shell)
  (with-temp-buffer
    (comint-mode)
    (setq major-mode 'agent-shell-mode)
    (let ((state (agent-shell--make-state :buffer (current-buffer)))
          (client (agent-shell-codex-app-server-make-client :command "sh"))
          (agent-shell--stream-render-interval nil)
          (agent-shell-persistent-prompt-enabled nil))
      (map-put! state :active-requests (list (list (cons :method "session/prompt"))))
      (map-put! state :request-count 1)
      (setq-local agent-shell--state state)
      (acp-subscribe-to-notifications
       :client client
       :on-notification (lambda (notification)
                          (agent-shell--on-notification
                           :state state :acp-notification notification)))
      (dolist (notification
               '(((method . "item/agentMessage/delta")
                  (params (itemId . "message-1") (delta . "The next step will")))
                 ((method . "item/completed")
                  (params (item (id . "async-1") (type . "agentMessage")
                                (delivery . "async") (text . "Background update."))))
                 ((method . "item/agentMessage/delta")
                  (params (itemId . "message-1") (delta . " run after review.")))))
        (agent-shell-codex-app-server--handle-notification client notification))
      (should (string-search "The next step will run after review." (buffer-string)))
      (should (string-search "Background update." (buffer-string))))))

(ert-deftest agent-shell-codex-app-server-buffers-leading-markdown-heading ()
  "A heading-only first delta should remain visible when content follows."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((itemId . "message-1")
                  (delta . "# Review Request\n")))))
    (should-not notifications)
    (should (equal (map-nested-elt client '(:pending-agent-message :text))
                   "# Review Request\n"))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((itemId . "message-1")
                  (delta . "\nReview these changes.")))))
    (should-not (map-elt client :pending-agent-message))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update content text))
                   "# Review Request\n\nReview these changes."))))

(ert-deftest agent-shell-codex-app-server-renders-async-agent-messages ()
  "Async agent messages should render without a streaming delta."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (setq delivered notification)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/completed")
       (params . ((threadId . "thread-root")
                  (turnId . "turn-root")
                  (item . ((id . "message-1")
                           (type . "agentMessage")
                           (text . "Still investigating.")
                           (phase . "finalAnswer")
                           (delivery . "async")))))))
    (should (equal (map-nested-elt delivered
                                   '(params update sessionUpdate))
                   "agent_message_chunk"))
    (should (equal (map-nested-elt delivered '(params update messageId))
                   "message-1"))
    (should (equal (map-nested-elt delivered '(params update content text))
                   "Still investigating."))))

(ert-deftest agent-shell-codex-app-server-completed-message-without-deltas ()
  "Show unstreamed completions without repeating streamed or hidden text."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")) messages errors)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification
     (lambda (event) (push (map-nested-elt event '(params update content text)) messages)))
    (agent-shell-codex-app-server-subscribe-to-errors
     :client client :on-error (lambda (err) (push (map-elt err 'message) errors)))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "item/agentMessage/delta") (params (itemId . "a") (delta . "First"))))
    (dolist (item '(((type . "agentMessage") (id . "b") (text . "Second"))
                    ((type . "agentMessage") (id . "a") (text . "First"))
                    ((type . "agentMessage") (id . "c") (text . "Hidden")
                     (moderation (display (mode . "hide"))))))
      (agent-shell-codex-app-server--handle-notification
       client `((method . "item/completed") (params (item . ,item)))))
    (should (equal messages '("Second" "First")))
    ;; Without a word the turn would seem to end with no answer.
    (should (equal errors '("Codex withheld an answer after moderation")))))

(ert-deftest agent-shell-codex-app-server-commands-follow-the-model ()
  "Effort commands leave completion on Reserve and return with another model,
whichever buffer is current when the settings notification arrives."
  (with-temp-buffer
    (let ((client (agent-shell-codex-app-server-tests--persistent-client))
          announced)
      (setq-local agent-shell--state
                  (list (cons :client client) (cons :session nil) (cons :available-commands nil)))
      (agent-shell-codex-app-server-subscribe-to-notifications
       :client client :on-notification
       (lambda (event)
         (let ((update (map-nested-elt event '(params update))))
           (when (equal (map-elt update 'sessionUpdate) "available_commands_update")
             (map-put! agent-shell--state :available-commands (map-elt update 'availableCommands))
             (push (mapcar (lambda (command) (map-elt command 'name))
                           (map-elt update 'availableCommands))
                   announced)))))
      (let ((set-model (lambda (model)
                         (with-temp-buffer
                           (agent-shell-codex-app-server--handle-notification
                            client `((method . "thread/settings/updated")
                                     (params (threadId . "thread")
                                             (threadSettings (model . ,model) (effort . "high")))))))))
        (dolist (model '("ordinary" "ordinary" "gpt-reserve" "capable"))
          (funcall set-model model)))
      (should (equal (nreverse announced)
                     '(("persistent" "goal" "review" "compact" "thread-goal") ("review" "compact" "thread-goal")
                       ("persistent" "goal" "review" "compact" "thread-goal")))))))

(ert-deftest agent-shell-codex-app-server-sleep-wait-lifecycle ()
  "A late completion cannot clear a newer sleep, and interrupt ends the wait."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (map-put! client :active-turn-id "new")
    (agent-shell-codex-app-server--handle-notification
     client '((method . "item/started")
              (params (turnId . "new") (item (id . "s") (type . "sleep") (durationMs . 60000)))))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "turn/completed") (params (turn (id . "old")))))
    (should (equal (agent-shell-codex-app-server-background-work client) '("Sleeping for 60s")))
    (agent-shell-codex-app-server-interrupt client)
    (should-not (agent-shell-codex-app-server-background-work client))))

(ert-deftest agent-shell-codex-app-server-async-questions-do-not-block ()
  "Structured questions display once without reading from the minibuffer."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        (item '((id . "question-1") (type . "agentMessage") (delivery . "async")
                (text . "Which color?")
                (questions . (((title . "Which color?") (options . ("Red" "Blue")))))))
        displayed
        notified)
    (unwind-protect
        (let ((agent-shell-codex-app-server-question-hook
               (list (lambda (context) (push context notified)))))
          (cl-letf (((symbol-function 'display-buffer)
                   (lambda (buffer &rest _) (push buffer displayed)))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) (ert-fail "Notification handler blocked"))))
          (dotimes (_ 2)
            (agent-shell-codex-app-server--handle-notification
             client `((method . "item/completed") (params . ((item . ,item))))))
          (should (= (length displayed) 1))
          (should (= (length notified) 1))
          (should (eq (map-elt (car notified) :client) client))
          (should (eq (map-elt (car notified) :buffer) (car displayed)))
          (should (equal (map-elt (car notified) :questions) (map-elt item 'questions)))
          (with-current-buffer (car displayed)
            (should (string-match-p "Which color?" (buffer-string)))
            (should (string-match-p "Blue" (buffer-string)))
            (search-forward "Dismiss")
            (button-activate (button-at (1- (point)))))))
      (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer))) displayed))
    (should (eq (map-elt (gethash "question-1" (map-elt client :async-questions)) :status)
                'dismissed))))

(ert-deftest agent-shell-codex-app-server-questions-respect-display-rules ()
  "User display rules choose the question window without taking focus."
  (save-window-excursion
    (delete-other-windows)
    (let* ((shell (generate-new-buffer " *Codex window test*"))
           (other (generate-new-buffer " *Codex unrelated window*"))
           (client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
           (agent-window (selected-window))
           (other-window (split-window-right))
           (agent-shell-codex-app-server-question-hook nil)
           (display-buffer-overriding-action nil)
           (display-buffer-alist
            `(("\\`\\*Codex questions:"
               ,(lambda (buffer _alist)
                  (set-window-buffer other-window buffer)
                  other-window)))))
      (unwind-protect
          (progn
            (set-window-buffer agent-window shell)
            (set-window-buffer other-window other)
            (select-window agent-window)
            (agent-shell-codex-app-server--show-async-questions
             client '((id . "question") (questions . (((title . "Which color?"))))))
            (should (eq (window-buffer other-window)
                        (map-elt (gethash "question" (map-elt client :async-questions)) :buffer)))
            (should (eq (window-buffer agent-window) shell))
            (should (eq (selected-window) agent-window))
            (should (= (length (window-list)) 2)))
        (maphash (lambda (_id context)
                   (when (buffer-live-p (map-elt context :buffer))
                     (kill-buffer (map-elt context :buffer))))
                 (map-elt client :async-questions))
        (kill-buffer shell)
        (kill-buffer other)))))

(ert-deftest agent-shell-codex-app-server-question-mode-line-needs-input ()
  "Question names use the existing yellow input face without changing identity."
  (with-temp-buffer
    (rename-buffer " *Codex questions: 100%*" t)
    (agent-shell-codex-app-server-question-mode)
    (let ((name (eval (cadar mode-line-buffer-identification) t)))
      (should (eq (get-text-property 0 'face name) 'agent-shell-status-input))
      (should (equal (substring-no-properties name) " *Codex questions: 100%%*"))
      (should (equal (buffer-name) " *Codex questions: 100%*")))))

(ert-deftest agent-shell-codex-app-server-async-questions-have-independent-status ()
  "Dismissing one question must not disable another question's Answer button."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        (agent-shell-codex-app-server-question-hook nil)
        displayed)
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer)
                   (lambda (buffer &rest _) (push buffer displayed))))
          (dolist (id '("first" "second"))
            (agent-shell-codex-app-server--show-async-questions
             client `((id . ,id) (questions . (((title . "Which color?")))))))
          (let ((first (gethash "first" (map-elt client :async-questions)))
                (second (gethash "second" (map-elt client :async-questions))))
            (with-current-buffer (map-elt first :buffer)
              (goto-char (point-min))
              (search-forward "Dismiss")
              (button-activate (button-at (1- (point)))))
            (should (eq (map-elt first :status) 'dismissed))
            (should (eq (map-elt second :status) 'pending))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) (signal 'quit nil))))
              (with-current-buffer (map-elt second :buffer)
                (goto-char (point-min))
                (search-forward "Answer")
                (condition-case nil
                    (button-activate (button-at (1- (point))))
                  (quit nil))))
            (should (eq (map-elt second :status) 'pending))))
      (dolist (buffer displayed)
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest agent-shell-codex-app-server-question-quit-dismisses-only-current-buffer ()
  "The q command dismisses and kills only its question without sending input."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        (agent-shell-codex-app-server-question-hook nil)
        displayed)
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer)
                   (lambda (buffer &rest _) (push buffer displayed)))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest _) (ert-fail "Dismissal sent a request")))
                  ((symbol-function 'agent-shell--insert-to-shell-buffer)
                   (lambda (&rest _) (ert-fail "Dismissal sent input"))))
          (dolist (id '("first" "second"))
            (agent-shell-codex-app-server--show-async-questions
             client `((id . ,id) (questions . (((title . "Which color?")))))))
          (let ((first (gethash "first" (map-elt client :async-questions)))
                (second (gethash "second" (map-elt client :async-questions))))
            (with-current-buffer (map-elt first :buffer)
              (should (derived-mode-p 'special-mode))
              (call-interactively (key-binding (kbd "q"))))
            (should (eq (map-elt first :status) 'dismissed))
            (should-not (buffer-live-p (map-elt first :buffer)))
            (should (eq (map-elt second :status) 'pending))
            (should (buffer-live-p (map-elt second :buffer)))))
      (dolist (buffer displayed)
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest agent-shell-codex-app-server-question-answer-shortcut-steers-or-retries ()
  "The a command delivers immediately; cancellation and rejection allow retry."
  (require 'agent-shell)
  (dolist (outcome '(accepted cancelled rejected))
    (with-temp-buffer
      (rename-buffer "Codex @ project / build" t)
      (let* ((shell (current-buffer))
             (client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
             (agent-shell--state (agent-shell--make-state :buffer shell))
             (agent-shell-codex-app-server-question-hook nil)
             question-buffer request)
        (map-put! agent-shell--state :client client)
        (map-put! client :thread-id "thread-1")
        (map-put! client :active-turn-id "turn-1")
        (map-put! client :pending-prompt '((:turn-id . "turn-1")))
        (unwind-protect
            (cl-letf (((symbol-function 'display-buffer)
                       (lambda (buffer &rest _) (setq question-buffer buffer)))
                      ((symbol-function 'completing-read)
                       (lambda (prompt &rest _)
                         (should (equal prompt (format "[%s] Which color? " (buffer-name shell))))
                         (if (eq outcome 'cancelled) (signal 'quit nil) "Green")))
                      ((symbol-function 'shell-maker-busy) (lambda (&rest _) t))
                      ((symbol-function 'agent-shell--build-content-blocks)
                       (lambda (text) `(((type . "text") (text . ,text)))))
                      ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                       (lambda (&rest args) (setq request args)))
                      ((symbol-function 'agent-shell--prompt-queue-enqueue)
                       (lambda (&rest _) (ert-fail "Question answer was queued"))))
              (agent-shell-codex-app-server--show-async-questions
               client '((id . "question") (questions . (((title . "Which color?"))))))
              (with-current-buffer question-buffer
                (should (string-prefix-p (concat (buffer-name shell) "\n\nWhich color?") (buffer-string)))
                (condition-case nil
                    (call-interactively (key-binding (kbd "a")))
                  (quit (should (eq outcome 'cancelled)))))
              (let ((context (gethash "question" (map-elt client :async-questions))))
                (if (eq outcome 'cancelled)
                    (should-not request)
                  (should (equal (plist-get request :method) "turn/steer"))
                  (should (equal (map-elt (seq-first (map-elt (plist-get request :params) 'input)) 'text)
                                 "Which color?\nGreen"))
                  (should (eq (map-elt context :status) 'answering))
                  (should (buffer-live-p question-buffer))
                  (if (eq outcome 'accepted)
                      (funcall (plist-get request :on-success) '((turnId . "turn-1")))
                    (funcall (plist-get request :on-failure) '((message . "Rejected")))))
                (should (eq (map-elt context :status)
                            (if (eq outcome 'accepted) 'answered 'pending)))
                (should (eq (buffer-live-p question-buffer) (not (eq outcome 'accepted))))))
          (when (buffer-live-p question-buffer) (kill-buffer question-buffer)))))))

(ert-deftest agent-shell-codex-app-server-reconnect-preserves-buffer ()
  "Reconnect releases the old writer before resuming and preserves the buffer."
  (dolist (outcome '(failure success busy))
    (with-temp-buffer
      (insert "Conversation\nDraft")
      (let* ((old (agent-shell-codex-app-server-make-client :command "sh"))
             (agent-shell--state (list (cons :client old)))
             resume stopped model-fetches)
        (map-put! old :thread-id "thread-1")
        (map-put! old :available-models '(((model . "stale-model"))))
        (setq old (assq-delete-all :reconnecting old))
        (should-not (assq :reconnecting old))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'agent-shell-codex-app-server-send-request)
                   (lambda (&rest args) (funcall (plist-get args :on-success) nil)))
                  ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                   (lambda (client on-success &optional _on-failure)
                     (setq model-fetches (1+ (or model-fetches 0)))
                     (map-put! client :available-models
                               '(((model . "fresh-model"))))
                     (funcall on-success)))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args)
                     (should (memq old stopped))
                     (setq resume args)))
                  ((symbol-function 'agent-shell-codex-app-server-shutdown)
                   (lambda (&rest args) (push (plist-get args :client) stopped))))
          (agent-shell-codex-app-server-reconnect)
          (should-not (eq (map-elt agent-shell--state :client) old))
          (should (= model-fetches 1))
          (should (equal (mapcar #'agent-shell-codex-app-server--model-id
                                 (map-elt (map-elt agent-shell--state :client)
                                          :available-models))
                         '("fresh-model")))
          (should (equal (plist-get resume :method) "thread/resume"))
          (should (eq (map-elt (plist-get resume :params) 'excludeTurns) t))
          (when (eq outcome 'busy)
            (map-put! (map-elt agent-shell--state :client) :active-turn-id "new-turn"))
          (if (memq outcome '(success busy))
              (funcall (plist-get resume :on-success)
                       '((thread . ((id . "thread-1") (daybreakEnabled . t)))))
            (funcall (plist-get resume :on-failure) '((message . "Login required"))))
          (when (eq outcome 'success)
            (should (eq (map-elt (map-elt agent-shell--state :client) :daybreak) 'on)))
          (should (equal (buffer-string) "Conversation\nDraft"))
          (should (= (length stopped) (if (eq outcome 'success) 1 2)))
          (should (equal (map-elt (map-elt agent-shell--state :client) :thread-id) "thread-1"))
          (should-not (map-elt (map-elt agent-shell--state :client) :reconnecting))
          (should (eq (eq (car stopped) old) (eq outcome 'success)))
          (should-not (map-elt old :reconnecting)))))))

(ert-deftest agent-shell-codex-app-server-reconnect-from-exit-event ()
  "Lisp can reconnect the same thread from the exit event without asking.
Nothing is sent but the resume, even when the exit cut off a turn."
  (require 'agent-shell)
  (dolist (outcome '(success failure))
    (dolist (turn-running '(t nil))
      (with-temp-buffer
        (setq-local major-mode 'agent-shell-mode)
        (let* ((agent-shell-inhibit-system-sleep nil)
               (shell (current-buffer))
               (old (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
               (state (agent-shell--make-state :buffer shell :agent-config '((:buffer-name . "Codex"))))
               exits calls results)
          (setq-local agent-shell--state state)
          (map-put! state :client old)
          (map-put! old :thread-id "thread")
          (when turn-running
            (map-put! old :active-turn-id "turn")
            (map-put! old :pending-prompt
                      `((:buffer . ,shell)
                        (:on-failure . ,(lambda (&rest _) (push 'turn-failed exits))))))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Asked")))
                    ((symbol-function 'agent-shell-codex-app-server-send-request)
                     (lambda (&rest args)
                       (push (map-elt (plist-get args :request) :method) calls)
                       (funcall (plist-get args :on-success) nil)))
                    ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                     (lambda (_client success &optional _failure) (funcall success)))
                    ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                     (lambda (&rest args)
                       (push (cons (plist-get args :method)
                                   (map-elt (plist-get args :params) 'threadId))
                             calls)
                       (if (eq outcome 'success)
                           (funcall (plist-get args :on-success) '((thread . ((id . "thread")))))
                         (funcall (plist-get args :on-failure) '((message . "Login required")) nil)))))
            (agent-shell-subscribe-to
             :shell-buffer shell :event 'agent-exited
             :on-event (lambda (event)
                         (push (map-elt event :data) exits)
                         (agent-shell-codex-app-server-reconnect
                          :no-confirm t
                          :on-success (lambda () (push (list 'success (current-buffer)) results))
                          :on-failure (lambda (reason) (push (list reason (current-buffer)) results)))))
            (with-temp-buffer
              (agent-shell-codex-app-server--process-sentinel old "killed\n")))
          (should (equal (car exits) `((:reason . "Codex app-server exited: killed")
                                       (:turn-running . ,turn-running))))
          (should (equal (cdr exits) (when turn-running '(turn-failed))))
          (should (equal calls '(("thread/resume" . "thread") "initialize")))
          (should (equal results `((,(if (eq outcome 'success) 'success "Login required") ,shell))))
          (should (equal (map-nested-elt state '(:client :thread-id)) "thread"))
          (setq major-mode 'fundamental-mode))))))

(ert-deftest agent-shell-codex-app-server-shutdown-is-not-an-exit ()
  "Stopping or replacing Codex on purpose reports no exit."
  (require 'agent-shell)
  (with-temp-buffer
    (setq-local major-mode 'agent-shell-mode)
    (let* ((agent-shell-inhibit-system-sleep nil)
           (client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer (current-buffer)))
           (state (agent-shell--make-state :buffer (current-buffer)))
           exits)
      (setq-local agent-shell--state state)
      (agent-shell-subscribe-to :shell-buffer (current-buffer) :event 'agent-exited
                                :on-event (lambda (_) (push t exits)))
      (agent-shell-codex-app-server--process-sentinel client "killed\n")
      (should-not exits)
      (map-put! state :client client)
      (agent-shell-codex-app-server--process-sentinel client "killed\n")
      (should (equal exits '(t)))
      (map-put! client :shutting-down t)
      (agent-shell-codex-app-server--process-sentinel client "killed\n")
      (should (equal exits '(t)))
      (setq major-mode 'fundamental-mode))))

(ert-deftest agent-shell-codex-app-server-reconnect-checks-saved-history ()
  "Release a live writer only after the replacement can read its history."
  (dolist (saved '(nil t))
    (with-temp-buffer
      (let* ((old (agent-shell-codex-app-server-make-client :command "sh"))
             (agent-shell--state (list (cons :client old)))
             calls retired)
        (map-put! old :thread-id "thread")
        (map-put! old :daybreak 'on)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'agent-shell-codex-app-server--client-started-p)
                   (lambda (client) (eq client old)))
                  ((symbol-function 'agent-shell-codex-app-server-send-request)
                   (lambda (&rest args) (funcall (plist-get args :on-success) nil)))
                  ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                   (lambda (_client success &optional _failure) (funcall success)))
                  ((symbol-function 'agent-shell-codex-app-server-shutdown)
                   (lambda (&rest args) (push (plist-get args :client) retired)))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args)
                     (push (plist-get args :method) calls)
                     (pcase (car calls)
                       ("thread/turns/list"
                        (should-not retired)
                        (should-not (eq old (plist-get args :client)))
                        (should (equal (plist-get args :params)
                                       '((threadId . "thread") (limit . 1) (itemsView . "notLoaded"))))
                        (if saved
                            (funcall (plist-get args :on-success) '((data . [])))
                          (funcall (plist-get args :on-failure) '((message . "No history")) nil)))
                       ("thread/resume"
                        (should (eq old (car retired)))
                        (funcall (plist-get args :on-success) '((thread (id . "thread")))))))))
          (agent-shell-codex-app-server-reconnect)
          (should (equal (reverse calls) (if saved '("thread/turns/list" "thread/resume")
                                           '("thread/turns/list"))))
          (should (eq saved (eq old (car retired))))
          (should (eq saved (not (eq old (map-elt agent-shell--state :client)))))
          (should (eq 'on (map-nested-elt agent-shell--state '(:client :daybreak))))
          (should-not (map-elt old :reconnecting)))))))

(ert-deftest agent-shell-codex-app-server-reconnect-allows-five-minutes ()
  "A delayed resume can succeed before the deadline; timeout preserves the buffer."
  (dolist (outcome '(timeout success))
    (with-temp-buffer
      (insert "Conversation\nDraft")
      (let* ((old (agent-shell-codex-app-server-make-client :command "sh"))
             (agent-shell--state (list (cons :client old)))
             (watchdog (timer-create))
             delay timeout resume stopped notice)
        (map-put! old :thread-id "thread-1")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'run-at-time)
                   (lambda (seconds repeat function &rest args)
                     (should-not repeat)
                     (setq delay seconds timeout (lambda () (apply function args)))
                     watchdog))
                  ((symbol-function 'agent-shell-codex-app-server-send-request)
                   (lambda (&rest args) (funcall (plist-get args :on-success) nil)))
                  ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                   (lambda (_client on-success &optional _on-failure)
                     (funcall on-success)))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args)
                     (setq resume args)
                     (puthash 1 '((:method . "thread/resume"))
                              (map-elt (plist-get args :client) :pending-requests))))
                  ((symbol-function 'agent-shell-codex-app-server-shutdown)
                   (lambda (&rest args) (push (plist-get args :client) stopped)))
                  ((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (setq notice (apply #'format format-string args)))))
          (agent-shell-codex-app-server-reconnect)
          (should (= delay 300))
          (should (equal (plist-get resume :method) "thread/resume"))
          (let ((replacement (map-elt agent-shell--state :client)))
            (should (map-elt replacement :reconnecting))
            (should (equal stopped (list old)))
            (if (eq outcome 'timeout)
                (progn
                  (funcall timeout)
                  (should (equal stopped (list replacement old)))
                  (should (string-match-p
                           "Timed out after 300 seconds waiting for thread/resume"
                           notice))
                  (funcall (plist-get resume :on-success) '((thread . ((id . "thread-1")))))
                  (should (string-match-p "Codex reconnect failed" notice)))
              (funcall (plist-get resume :on-success) '((thread . ((id . "thread-1")))))
              (should (equal stopped (list old)))
              (should (string-match-p "Codex reconnected" notice))
              (funcall timeout)
              (should (equal stopped (list old))))
            (should-not (map-elt replacement :reconnecting))
            (should-not (map-elt old :reconnecting))
            (should (equal (map-elt replacement :thread-id) "thread-1"))
            (should (eq (map-elt agent-shell--state :client) replacement))
            (should (equal (buffer-string) "Conversation\nDraft"))))))))

(ert-deftest agent-shell-codex-app-server-reconnect-preserves-async-questions ()
  "Open and closed question contexts survive reconnect and failure safely."
  (require 'agent-shell)
  (dolist (outcome '(success initialize-failure resume-failure cancelled))
    (with-temp-buffer
      (insert "Conversation\nDraft")
      (let* ((shell (current-buffer))
             (old (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
             (agent-shell--state `((:buffer . ,shell) (:client . ,old)))
             (agent-shell-codex-app-server-question-hook nil)
             (questions (map-elt old :async-questions))
             displayed resume sent)
        (map-put! old :thread-id "thread-1")
        (unwind-protect
            (cl-letf (((symbol-function 'display-buffer)
                       (lambda (buffer &rest _) (push buffer displayed)))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (&rest _) (not (eq outcome 'cancelled))))
                      ((symbol-function 'agent-shell-codex-app-server-send-request)
                       (lambda (&rest args)
                         (if (eq outcome 'initialize-failure)
                             (funcall (plist-get args :on-failure) "Login required")
                           (funcall (plist-get args :on-success) nil))))
                      ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                       (lambda (_client on-success &optional _on-failure)
                         ;; Notifications can arrive before the old writer retires.
                         (agent-shell-codex-app-server--show-async-questions
                          (map-elt agent-shell--state :client)
                          '((id . "late") (questions . (((title . "Late?"))))))
                         (funcall on-success)))
                      ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                       (lambda (&rest args) (setq resume args)))
                      ((symbol-function 'agent-shell-codex-app-server-shutdown)
                       (lambda (&rest args)
                         (map-put! (plist-get args :client) :shutting-down t)))
                      ((symbol-function 'completing-read) (lambda (&rest _) "Because"))
                      ((symbol-function 'shell-maker-busy) (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell--prompt-queue-enqueue)
                       (lambda (&rest _) (ert-fail "Question answer was queued")))
                      ((symbol-function 'agent-shell--insert-to-shell-buffer)
                       (lambda (&rest args)
                         (should (eq (plist-get args :shell-buffer) shell))
                         (should (plist-get args :submit))
                         (setq sent (plist-get args :text)))))
              (dolist (id '("open" "closed" "answered"))
                (agent-shell-codex-app-server--show-async-questions
                 old `((id . ,id) (questions . (((title . "Why?")))))))
              (kill-buffer (map-elt (gethash "closed" questions) :buffer))
              (setf (map-elt (gethash "answered" questions) :status) 'answered)
              (kill-buffer (map-elt (gethash "answered" questions) :buffer))
              (if (eq outcome 'cancelled)
                  (should-error (agent-shell-codex-app-server-reconnect) :type 'user-error)
                (agent-shell-codex-app-server-reconnect))
              (if (memq outcome '(initialize-failure cancelled))
                  (progn
                    (should (eq (map-elt agent-shell--state :client) old))
                    (should-not (map-elt old :shutting-down))
                    (should (eq (map-elt old :async-questions) questions)))
                (let ((replacement (map-elt agent-shell--state :client)))
                  (should-not (eq replacement old))
                  (should (map-elt old :shutting-down))
                  (should (= (hash-table-count (map-elt old :async-questions)) 0))
                  (should (eq (map-elt replacement :async-questions) questions))
                  (should (gethash "late" questions))
                  (should (equal (plist-get resume :method) "thread/resume"))
                  (if (eq outcome 'resume-failure)
                      (progn
                        (funcall (plist-get resume :on-failure) "Resume failed")
                        (should (map-elt replacement :shutting-down))
                        ;; A failed resume must retain questions for the next retry.
                        (agent-shell-codex-app-server-reconnect)
                        (should-not (eq (map-elt agent-shell--state :client) replacement)))
                    (should-not (map-elt replacement :shutting-down)))
                  (funcall (plist-get resume :on-success) '((thread . ((id . "thread-1")))))))
              (let* ((current (map-elt agent-shell--state :client))
                     (context (gethash "open" questions)))
                (maphash (lambda (_id question)
                           (should (eq (map-elt question :client) current)))
                         questions)
                (should (eq (map-elt context :status) 'pending))
                (should (eq (map-elt (gethash "closed" questions) :status) 'pending))
                (should (eq (map-elt (gethash "answered" questions) :status) 'answered))
                (should (equal (buffer-string) "Conversation\nDraft"))
                (when (memq outcome '(success resume-failure))
                  ;; Replayed items must not duplicate retained question buffers.
                  (agent-shell-codex-app-server--show-async-questions
                   current '((id . "open") (questions . (((title . "Why?"))))))
                  (should (= (length displayed) 4)))
                (with-current-buffer (map-elt context :buffer)
                  (goto-char (point-min))
                  (search-forward "Answer")
                  (button-activate (button-at (1- (point)))))
                (should (equal sent "Why?\nBecause"))
                (should (eq (map-elt context :status) 'answered))
                (should-not (buffer-live-p (map-elt context :buffer)))))
          (dolist (buffer displayed)
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest agent-shell-codex-app-server-reconnect-during-answer-entry ()
  "An answer being collected follows a reconnect of the same thread."
  (with-temp-buffer
    (let* ((shell (current-buffer))
           (old (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
           (agent-shell--state `((:buffer . ,shell) (:client . ,old)))
           (context `((:client . ,old) (:status . pending)
                      (:questions . (((title . "Why?"))))))
           sent)
      (map-put! old :thread-id "thread-1")
      (puthash "question" context (map-elt old :async-questions))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'agent-shell-codex-app-server-send-request)
                 (lambda (&rest args) (funcall (plist-get args :on-success) nil)))
                ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                 (lambda (_client on-success &optional _on-failure) (funcall on-success)))
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args)
                   (funcall (plist-get args :on-success) '((thread . ((id . "thread-1")))))))
                ((symbol-function 'agent-shell-codex-app-server-shutdown)
                 (lambda (&rest args) (map-put! (plist-get args :client) :shutting-down t)))
                ((symbol-function 'completing-read)
                 (lambda (&rest _)
                   (should (eq (map-elt context :status) 'answering))
                   (agent-shell-codex-app-server-reconnect)
                   "Because"))
                ((symbol-function 'shell-maker-busy) (lambda (&rest _) nil))
                ((symbol-function 'agent-shell--insert-to-shell-buffer)
                 (lambda (&rest args) (setq sent (plist-get args :text)))))
        (agent-shell-codex-app-server--answer-async-questions context)
        (should-not (eq (map-elt context :client) old))
        (should (eq (map-elt context :client) (map-elt agent-shell--state :client)))
        (should (eq (map-elt context :status) 'answered))
        (should (equal sent "Why?\nBecause"))))))

(ert-deftest agent-shell-codex-app-server-answer-waits-for-reconnect ()
  "Answers given while reconnecting stay pending instead of being lost."
  (dolist (phase '(initializing resuming))
    (with-temp-buffer
      (let* ((shell (current-buffer))
             (old (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
             (agent-shell--state `((:buffer . ,shell) (:client . ,old)))
             (context (list (cons :client old) (cons :status 'pending)
                            (cons :questions '(((title . "Why?"))))))
             initialized resume sent)
        (map-put! old :thread-id "thread-1")
        (puthash "question" context (map-elt old :async-questions))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'agent-shell-codex-app-server-send-request)
                   (lambda (&rest args) (setq initialized (plist-get args :on-success))))
                  ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                   (lambda (client on-success &optional _on-failure)
                     ;; The replacement may report a question before it takes over.
                     (agent-shell-codex-app-server--show-async-questions
                      client '((id . "early") (questions . (((title . "Early?"))))))
                     (funcall on-success)))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args) (setq resume args)))
                  ((symbol-function 'agent-shell-codex-app-server-shutdown)
                   (lambda (&rest args) (map-put! (plist-get args :client) :shutting-down t)))
                  ((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'completing-read) (lambda (&rest _) "Because"))
                  ((symbol-function 'shell-maker-busy) (lambda (&rest _) nil))
                  ((symbol-function 'agent-shell--insert-to-shell-buffer)
                   (lambda (&rest args) (setq sent (plist-get args :text)))))
          (unwind-protect
              (progn
                (agent-shell-codex-app-server-reconnect)
                (when (eq phase 'resuming)
                  (funcall initialized nil)
                  (should (equal (plist-get resume :method) "thread/resume")))
                (should-error (agent-shell-codex-app-server--answer-async-questions context)
                              :type 'user-error)
                (should (eq (map-elt context :status) 'pending))
                (should-not sent)
                (when (eq phase 'initializing)
                  (funcall initialized nil))
                (funcall (plist-get resume :on-success) '((thread . ((id . "thread-1")))))
                (let ((current (map-elt agent-shell--state :client)))
                  (should (eq (map-elt context :client) current))
                  (should (eq (map-elt (gethash "early" (map-elt current :async-questions)) :client)
                              current)))
                (agent-shell-codex-app-server--answer-async-questions context)
                (should (equal sent "Why?\nBecause"))
                (should (eq (map-elt context :status) 'answered)))
            (maphash (lambda (_id question)
                       (when (buffer-live-p (map-elt question :buffer))
                         (kill-buffer (map-elt question :buffer))))
                     (map-elt (map-elt agent-shell--state :client) :async-questions))))))))

(ert-deftest agent-shell-codex-app-server-show-account-test ()
  "Account inspection uses the running client and never refreshes credentials."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
           (agent-shell--state (list (cons :client client)))
           request notice)
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p)
                 (lambda (_client) t))
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args) (setq request args)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq notice (apply #'format format-string args)))))
        (agent-shell-codex-app-server-show-account)
        (should (eq (plist-get request :client) client))
        (should (equal (plist-get request :method) "account/read"))
        (should (equal (plist-get request :params)
                       `((refreshToken . ,(agent-shell-codex-app-server--json-bool nil)))))
        (dolist (entry '((((type . "chatgpt") (email . "user@example.com") (planType . "pro"))
                         "user@example.com (pro)")
                        (((type . "apiKey")) "apiKey")
                        (nil "Not signed in")))
          (funcall (plist-get request :on-success) (list (cons 'account (car entry))))
          (should (string-suffix-p (cadr entry) notice)))
        (funcall (plist-get request :on-failure) nil)
        (should (string-suffix-p "Could not read the running Codex account" notice))))))

(ert-deftest agent-shell-codex-app-server-show-account-rejects-other-buffers ()
  "Account inspection cannot start a process from an unrelated buffer."
  (with-temp-buffer
    (let ((agent-shell--state nil))
      (should-error (agent-shell-codex-app-server-show-account) :type 'user-error))))

(ert-deftest agent-shell-codex-app-server-reconnect-rejects-active-turn ()
  "Reconnect cannot interrupt an active turn."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
           (agent-shell--state (list (cons :client client))))
      (map-put! client :thread-id "thread-1")
      (map-put! client :active-turn-id "turn-1")
      (should-error (agent-shell-codex-app-server-reconnect) :type 'user-error))))

(ert-deftest agent-shell-codex-app-server-async-answer-sends-immediately ()
  "Free text answers go to the originating shell once, even after a turn ends."
  (require 'agent-shell)
  (dolist (busy '(t nil))
    (with-temp-buffer
      (let* ((shell (current-buffer))
             (client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
             (agent-shell--state `((:buffer . ,shell) (:client . ,client)))
             (context (list (cons :client client)
                            (cons :status 'pending)
                            (cons :questions '(((title . "Which color?")
                                                (options . ("Red" "Blue")))))))
             request sent)
        (map-put! client :thread-id "thread-1")
        (when busy
          (map-put! client :active-turn-id "turn-1")
          (map-put! client :pending-prompt '((:turn-id . "turn-1"))))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) "Green"))
                  ((symbol-function 'shell-maker-busy) (lambda (&rest _) busy))
                  ((symbol-function 'agent-shell--build-content-blocks)
                   (lambda (text) `(((type . "text") (text . ,text)))))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args)
                     (should busy)
                     (setq request args)
                     (push (cons (current-buffer)
                                 (map-elt (seq-first (map-elt (plist-get args :params) 'input))
                                          'text))
                           sent)))
                  ((symbol-function 'agent-shell--prompt-queue-enqueue)
                   (lambda (&rest _) (ert-fail "Question answer was queued")))
                  ((symbol-function 'agent-shell--insert-to-shell-buffer)
                   (lambda (&rest args)
                     (should-not busy)
                     (should (eq (plist-get args :shell-buffer) shell))
                     (should (plist-get args :submit))
                     (push (cons (current-buffer) (plist-get args :text)) sent))))
          (agent-shell-codex-app-server--answer-async-questions context)
          (should (equal sent (list (cons shell "Which color?\nGreen"))))
          (should-error (agent-shell-codex-app-server--answer-async-questions context)
                        :type 'user-error)
          (when busy
            (should (eq (map-elt context :status) 'answering))
            (should (eq (plist-get request :client) client))
            (should (equal (plist-get request :method) "turn/steer"))
            (should (equal (map-elt (plist-get request :params) 'threadId) "thread-1"))
            (should (equal (map-elt (plist-get request :params) 'expectedTurnId) "turn-1"))
            (funcall (plist-get request :on-success) '((turnId . "turn-1"))))
          (should (eq (map-elt context :status) 'answered))
          (should (= (length sent) 1)))))))

(ert-deftest agent-shell-codex-app-server-async-answer-failure-keeps-question ()
  "Undelivered answers remain available to retry instead of being queued."
  (require 'agent-shell)
  (dolist (outcome '(rejected stale send-error no-active-turn))
    (with-temp-buffer
      (let* ((shell (current-buffer))
             (question-buffer (generate-new-buffer " *Codex question test*"))
             (client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer shell))
             (agent-shell--state `((:buffer . ,shell) (:client . ,client)))
             (context (list (cons :client client) (cons :buffer question-buffer)
                            (cons :status 'pending)
                            (cons :questions '(((title . "Why?"))))))
             request)
        (unwind-protect
            (progn
              (map-put! client :thread-id "thread-1")
              (unless (eq outcome 'no-active-turn)
                (map-put! client :pending-prompt '((:turn-id . "turn-1"))))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Because"))
                        ((symbol-function 'shell-maker-busy) (lambda (&rest _) t))
                        ((symbol-function 'agent-shell--build-content-blocks)
                         (lambda (text) `(((type . "text") (text . ,text)))))
                        ((symbol-function 'agent-shell--prompt-queue-enqueue)
                         (lambda (&rest _) (ert-fail "Failed question answer was queued")))
                        ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                         (lambda (&rest args)
                           (when (eq outcome 'send-error) (error "Send failed"))
                           (setq request args))))
                (if (memq outcome '(send-error no-active-turn))
                    (should-error (agent-shell-codex-app-server--answer-async-questions context)
                                  :type 'user-error)
                  (agent-shell-codex-app-server--answer-async-questions context)
                  (should (eq (map-elt context :status) 'answering))
                  (should (buffer-live-p question-buffer))
                  (if (eq outcome 'rejected)
                      (funcall (plist-get request :on-failure) nil nil)
                    (funcall (plist-get request :on-success) '((turnId . "other-turn"))))
                  (should (eq (map-elt context :status) 'pending))
                  (agent-shell-codex-app-server--answer-async-questions context)
                  (funcall (plist-get request :on-success) '((turnId . "turn-1")))
                  (should (eq (map-elt context :status) 'answered))
                  (should-not (buffer-live-p question-buffer)))
                (when (memq outcome '(send-error no-active-turn))
                  (should (eq (map-elt context :status) 'pending))
                  (should (buffer-live-p question-buffer)))))
          (when (buffer-live-p question-buffer) (kill-buffer question-buffer)))))))

(ert-deftest agent-shell-codex-app-server-async-answer-quit-keeps-question ()
  "Cancelling answer entry leaves questions available and does not interrupt."
  (let ((context `((:client . ,(agent-shell-codex-app-server-make-client :command "sh"))
                   (:status . pending) (:questions . (((title . "Why?")))))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (signal 'quit nil))))
      (condition-case nil
          (agent-shell-codex-app-server--answer-async-questions context)
        (quit nil)))
    (should (eq (map-elt context :status) 'pending))))

(ert-deftest agent-shell-codex-app-server-async-answer-rejects-stale-session ()
  "Questions cannot send answers into a replacement session."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-make-client
                    :command "sh" :context-buffer (current-buffer)))
           (agent-shell--state '((:client . other)))
           (context `((:client . ,client) (:status . pending)
                      (:questions . (((title . "Why?")))))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Because")))
        (should-error (agent-shell-codex-app-server--answer-async-questions context)
                      :type 'user-error))
      (should (eq (map-elt context :status) 'pending)))))

(ert-deftest agent-shell-codex-app-server-network-policy-decision-labels ()
  "Network policy denial must not be offered as approval."
  (dolist (action '("allow" "deny" "unknown"))
    (let* ((decision `((applyNetworkPolicyAmendment
                       . ((network_policy_amendment . ((host . "example.com") (action . ,action)))))))
           (spec (agent-shell-codex-app-server--decision-option-spec decision)))
      (if (equal action "unknown")
          (should-not spec)
        (should (equal (map-elt spec :payload) decision))
        (should (equal (map-elt spec :kind)
                       (if (equal action "deny") "reject_always" "allow_always")))
        (should (equal (map-elt spec :name)
                       (if (equal action "deny") "Deny Network: example.com" "Allow Network: example.com")))))))

(ert-deftest agent-shell-codex-app-server-flushes-heading-only-message ()
  "A heading-only message should flush visibly before turn completion."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((itemId . "message-1")
                  (delta . "# Review Request\n")))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-1")
                           (status . "completed")))))))
    (should-not (map-elt client :pending-agent-message))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update content text))
                   "# Review Request"))))

(ert-deftest agent-shell-codex-app-server-separates-reasoning-summary-parts ()
  "Reasoning summary parts should remain visually distinct."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        notifications)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/reasoning/summaryPartAdded")
       (params . ((turnId . "turn-1")
                  (summaryIndex . 0)))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/reasoning/summaryPartAdded")
       (params . ((turnId . "turn-1")
                  (summaryIndex . 1)))))
    (should (= (length notifications) 1))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update content text))
                   "\n\n"))))

(ert-deftest agent-shell-codex-app-server-file-change-content-uses-acp-diffs ()
  "File change content should use ACP diff content blocks."
  (let* ((changes '(((path . "new.txt")
                     (kind . ((type . "add")))
                     (diff . "hello\n"))
                    ((path . "old.txt")
                     (kind . ((type . "delete")))
                     (diff . "bye\n"))
                    ((path . "changed.txt")
                     (kind . ((type . "update")
                              (move_path . nil)))
                     (diff . "@@ -1 +1 @@\n-old\n+new\n"))))
         (content (agent-shell-codex-app-server--tool-content
                   (agent-shell-codex-app-server-make-client :command "sh")
                   `((id . "edit-1")
                     (type . "fileChange")
                     (changes . ,changes)))))
    (should (vectorp content))
    (should (= (length content) 3))
    (should (equal (map-nested-elt (elt content 0) '(type)) "diff"))
    (should (equal (map-nested-elt (elt content 0) '(path)) "new.txt"))
    (should (equal (map-nested-elt (elt content 0) '(oldText)) ""))
    (should (equal (map-nested-elt (elt content 0) '(newText)) "hello\n"))
    (should (equal (map-nested-elt (elt content 1) '(path)) "old.txt"))
    (should (equal (map-nested-elt (elt content 1) '(oldText)) "bye\n"))
    (should (equal (map-nested-elt (elt content 1) '(newText)) ""))
    (should (equal (map-nested-elt (elt content 2) '(path)) "changed.txt"))
    (should (equal (map-nested-elt (elt content 2) '(oldText)) "old"))
    (should (equal (map-nested-elt (elt content 2) '(newText)) "new"))))

(ert-deftest agent-shell-codex-app-server-renamed-hunks-preserve-locations ()
  "Distant edits in a renamed file must stay separate and navigable."
  (let* ((changes '[((path . "before")
                     (kind . ((type . "update") (move_path . "after")))
                     (diff . "@@ -2 +2 @@\n-old\n+new\n@@ -97 +97 @@\n-x\n+y\n"))])
         (blocks (agent-shell-codex-app-server--file-change-content-blocks changes)))
    (should (equal (agent-shell-codex-app-server--file-change-title changes)
                   "before -> after"))
    (should (equal (mapcar (lambda (block)
                             (mapcar (lambda (key) (map-elt block key))
                                     '(path oldText newText line)))
                           blocks)
                   '(("after" "old" "new" 2) ("after" "x" "y" 97))))))

(ert-deftest agent-shell-codex-app-server-patch-updates-render-edit-diffs ()
  "Patch updates should emit tool updates with ACP diff content."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        (changes '(((path . "new.txt")
                    (kind . ((type . "add")))
                    (diff . "hello\n"))))
        notifications)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/started")
       (params . ((item . ((id . "edit-1")
                           (type . "fileChange")
                           (changes . nil)))))))
    (agent-shell-codex-app-server--handle-notification
     client
     `((method . "item/fileChange/patchUpdated")
       (params . ((itemId . "edit-1")
                  (changes . ,changes)))))
    (let ((update (car notifications)))
      (should (equal (map-nested-elt update '(params update sessionUpdate))
                     "tool_call_update"))
      (should (equal (map-nested-elt update '(params update toolCallId))
                     "edit-1"))
      (should (equal (map-nested-elt update '(params update title))
                     "new.txt"))
      (should (equal (map-nested-elt update '(params update kind))
                     "edit"))
      (let ((diff (elt (map-nested-elt update '(params update content)) 0)))
        (should (equal (map-elt diff 'type) "diff"))
        (should (equal (map-elt diff 'path) "new.txt"))
        (should (equal (map-elt diff 'oldText) ""))
        (should (equal (map-elt diff 'newText) "hello\n"))))))

(ert-deftest agent-shell-codex-app-server-prompt-completion-runs-in-shell-buffer ()
  "Prompt completions should run in the shell buffer, not timer temp buffers."
  (let* ((target-buffer (generate-new-buffer " *agent-shell-codex-app-server-shell*"))
         (client (agent-shell-codex-app-server-make-client
                  :command "sh"
                  :context-buffer target-buffer))
         callback-buffer
         stop-reason)
    (unwind-protect
        (progn
          (map-put! client :pending-prompt
                    `((:turn-id . "turn-1")
                      (:buffer . ,target-buffer)
                      (:on-success . ,(lambda (response)
                                        (setq callback-buffer (current-buffer)
                                              stop-reason (map-elt response 'stopReason))))))
          (with-temp-buffer
            (emacs-lisp-mode)
            (agent-shell-codex-app-server--respond-to-pending-prompt
             client
             '((id . "turn-1")
               (status . "completed")))))
      (kill-buffer target-buffer))
    (should (eq callback-buffer target-buffer))
    (should (equal stop-reason "end_turn"))
    (should-not (map-elt client :pending-prompt))))

(ert-deftest agent-shell-codex-app-server-skips-echo-check-without-pending-echo ()
  "Do not probe the PTY shell when no echoed request is pending."
  (let ((client (agent-shell-codex-app-server-make-client
                 :command "sh"
                 :connection-type 'pty)))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--track-pty-echo-p)
               (lambda (_client)
                 (error "Unexpected PTY shell probe"))))
      (should-not
       (agent-shell-codex-app-server--consume-echoed-line client "{}")))))

(ert-deftest agent-shell-codex-app-server-ignores-pty-echoed-requests ()
  "Echoed PTY input should be discarded before JSON-RPC routing."
  (let ((client (agent-shell-codex-app-server-make-client
                 :command "sh"
                 :connection-type 'pty))
        (errors '()))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--track-pty-echo-p)
               (lambda (_client)
                 t)))
      (acp-subscribe-to-errors
       :client client
       :on-error (lambda (error)
                   (push error errors)))
      (map-put! client :echo-lines
                '("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\"}"))
      (agent-shell-codex-app-server--process-filter
       client
       "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\"}\r\n")
      (should-not (map-elt client :echo-lines))
      (should-not (map-elt client :message-queue))
      (should-not errors))))

(ert-deftest agent-shell-codex-app-server-structured-errors-use-inner-message ()
  "Structured error payloads should surface a human-readable message."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (agent-shell-codex-app-server-subscribe-to-errors
     :client client
     :on-error (lambda (error)
                 (setq delivered error)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "error")
       (params . ((message . ((message . "You've hit your usage limit.")
                              (codexErrorInfo . "usageLimitExceeded")
                              (additionalDetails)))))))
    (should (equal (map-elt delivered 'message)
                   "You've hit your usage limit."))))

(ert-deftest agent-shell-codex-app-server-notice-notifications-use-error-handlers ()
  "Warning-style app-server notifications should surface as notices."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (agent-shell-codex-app-server-subscribe-to-errors
     :client client
     :on-error (lambda (error)
                 (push (map-elt error 'message) delivered)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "warning")
       (params . ((message . "Network may be restricted")))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "configWarning")
       (params . ((summary . "Bad config")
                  (details . "Using defaults")))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "deprecationNotice")
       (params . ((summary . "Old setting")
                  (details . :json-false)))))
    (map-put! client :current-model-id "gpt-5.6-codex")
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "model/rerouted")
       (params . ((threadId . "thread-1")
                  (turnId . "turn-1")
                  (fromModel . "gpt-5.6-codex")
                  (toModel . "gpt-5.5-codex")
                  (reason . "highRiskCyberActivity")))))
    (should (equal (nreverse delivered)
                   '("Network may be restricted"
                     "Bad config: Using defaults"
                     "Old setting"
                     "Codex rerouted this turn from gpt-5.6-codex to gpt-5.5-codex (highRiskCyberActivity)")))
    (should (equal (map-elt client :current-model-id) "gpt-5.6-codex"))))

(ert-deftest agent-shell-codex-app-server-save-tool-entry-adds-status ()
  "New tool entries should accept status updates without `map-not-inplace'."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "echo hi")
                 (cwd . "/tmp")))
         (entry (agent-shell-codex-app-server--save-tool-entry
                 client item "inProgress")))
    (should (equal (map-elt entry :status) "in_progress"))
    (should (equal (map-elt (gethash "tool-1" (map-elt client :tool-items))
                            :status)
                   "in_progress"))))

(ert-deftest agent-shell-codex-app-server-execute-tools-use-command-label ()
  "Execute tools should use the command as their visible description."
  (let* ((item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "/bin/zsh -lc \"npm test\"")
                 (cwd . "/tmp")))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item)))
    (should (equal (map-elt entry :kind) "execute"))
    (should (equal (map-elt entry :description) "/bin/zsh -lc \"npm test\""))
    (should (equal (map-elt (map-elt entry :raw-input) 'description)
                   "/bin/zsh -lc \"npm test\""))
    (should (equal (map-elt (map-elt entry :raw-input) 'cwd)
                   "/tmp"))))

(ert-deftest agent-shell-codex-app-server-execute-tools-strip-run-prefix ()
  "Execute tool labels should not repeat a leading run verb."
  (let* ((item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "Run cargo fmt")
                 (cwd . "/tmp")))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item)))
    (should (equal (map-elt entry :kind) "execute"))
    (should (equal (map-elt entry :title) "cargo fmt"))
    (should (equal (map-elt entry :description) "cargo fmt"))
    (should (equal (map-elt entry :command) "Run cargo fmt"))))

(ert-deftest agent-shell-codex-app-server-read-commands-use-read-kind ()
  "Read-only command actions should render as `read' instead of `execute'."
  (let* ((item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "/bin/zsh -lc \"sed -n '1,220p' foo.txt\"")
                 (commandActions . (((type . "read"))))
                 (cwd . "/tmp")))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item)))
    (should (equal (map-elt entry :kind) "read"))
    (should (equal (map-elt entry :description)
                   "/bin/zsh -lc \"sed -n '1,220p' foo.txt\""))))

(ert-deftest agent-shell-codex-app-server-mixed-command-actions-use-execute-kind ()
  "Mixed or unknown command actions should stay `execute'."
  (let* ((item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "/bin/zsh -lc \"cat foo.txt && npm test\"")
                 (commandActions . (((type . "read"))
                                    ((type . "unknown"))))
                 (cwd . "/tmp")))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item)))
    (should (equal (map-elt entry :kind) "execute"))))

(ert-deftest agent-shell-codex-app-server-read-command-approvals-use-read-kind ()
  "Read-only command approvals should render as `read'."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (translated
          (agent-shell-codex-app-server--translate-request
           client
           '((method . "item/commandExecution/requestApproval")
             (id . 31)
             (params . ((itemId . "call-1")
                        (command . "/bin/zsh -lc \"sed -n '1,220p' foo.txt\"")
                        (commandActions . (((type . "read"))))
                        (cwd . "/tmp")))))))
    (should (equal (map-nested-elt translated '(params toolCall kind))
                   "read"))))

(ert-deftest agent-shell-codex-app-server-execute-approvals-strip-run-prefix ()
  "Execute approval labels should not repeat a leading run verb."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (translated
          (agent-shell-codex-app-server--translate-request
           client
           '((method . "item/commandExecution/requestApproval")
             (id . 32)
             (params . ((itemId . "call-1")
                        (command . "Run cargo fmt")
                        (cwd . "/tmp")))))))
    (should (equal (map-nested-elt translated '(params toolCall kind))
                   "execute"))
    (should (equal (map-nested-elt translated '(params toolCall title))
                   "cargo fmt"))
    (should (equal (map-nested-elt translated '(params toolCall rawInput description))
                   "cargo fmt"))))

(ert-deftest agent-shell-codex-app-server-write-stdin-approvals-use-callback-id ()
  "Terminal-input approvals should use their distinct callback identity."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (translated
          (agent-shell-codex-app-server--translate-request
           client
           '((method . "item/commandExecution/requestApproval")
             (id . 33)
             (params . ((kind . "writeStdin")
                        (itemId . "command-1")
                        (approvalId . "approval-1")
                        (reason . "Send input to the running command")
                        (cwd . "/tmp")))))))
    (should (equal (map-nested-elt translated '(params toolCall toolCallId))
                   "approval-1"))
    (should (equal (map-nested-elt translated '(params toolCall title))
                   "Send input to the running command"))
    (should (equal (map-nested-elt translated '(params toolCall kind))
                   "execute"))
    (should (equal (map-nested-elt translated
                                   '(params toolCall rawInput approvalId))
                   "approval-1"))
    (should-not (map-nested-elt translated '(params toolCall rawInput command)))))

(ert-deftest agent-shell-codex-app-server-coalesces-command-output-deltas ()
  "Command output deltas should be coalesced before notifying the UI."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "rg foo")
                 (cwd . "/tmp")))
         notifications
         timers)
    (agent-shell-codex-app-server--save-tool-entry client item "inProgress")
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (let ((agent-shell-codex-app-server--output-flush-interval 0.05))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest args)
                   (push args timers)
                   'fake-tool-output-timer)))
        (should-not
         (agent-shell-codex-app-server--translate-command-output
          client '((itemId . "tool-1")
                   (delta . "alpha"))))
        (should-not
         (agent-shell-codex-app-server--translate-command-output
          client '((itemId . "tool-1")
                   (delta . "beta"))))
        (should-not notifications)
        (should (= (length timers) 1))
        (agent-shell-codex-app-server--flush-tool-output-updates client)))
    (should (vectorp (map-nested-elt (car notifications)
                                     '(params update content))))
    (should (json-serialize (car notifications)))
    (should (equal (map-nested-elt (elt (map-nested-elt (car notifications)
                                                        '(params update content))
                                        0)
                                   '(content type))
                   "text"))
    (should (equal (map-nested-elt (elt (map-nested-elt (car notifications)
                                                        '(params update content))
                                        0)
                                   '(content text))
                   "alphabeta"))
    (should (zerop (hash-table-count (map-elt client :pending-tool-output-items))))
    (should-not (map-elt client :tool-output-flush-timer))))

(ert-deftest agent-shell-codex-app-server-bounds-streamed-command-output ()
  "Streamed command output should retain full state but render a bounded tail."
  (let* ((agent-shell-codex-app-server--tool-output-display-limit 5)
         (client (agent-shell-codex-app-server-make-client :command "sh"))
         (item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "printf abcdefghi")
                 (cwd . "/tmp")))
         translated)
    (agent-shell-codex-app-server--save-tool-entry client item "inProgress")
    (let ((agent-shell-codex-app-server--output-flush-interval nil))
      (agent-shell-codex-app-server--translate-command-output
       client '((itemId . "tool-1")
                (delta . "abc")))
      (setq translated
            (agent-shell-codex-app-server--translate-command-output
             client '((itemId . "tool-1")
                      (delta . "defghi")))))
    (should
     (equal (map-nested-elt
             (elt (map-nested-elt translated '(params update content)) 0)
             '(content text))
            (concat agent-shell-codex-app-server--tool-output-truncated-prefix
                    "efghi")))
    (should (equal (agent-shell-codex-app-server--tool-output-text
                    client
                    "tool-1")
                   "abcdefghi"))))

(ert-deftest agent-shell-codex-app-server-completed-command-output-is-complete ()
  "Completed command output should not inherit the streaming display bound."
  (let* ((agent-shell-codex-app-server--tool-output-display-limit 5)
         (client (agent-shell-codex-app-server-make-client :command "sh"))
         (item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "printf abcdefghi")
                 (cwd . "/tmp"))))
    (puthash "tool-1" "abcdefghi" (map-elt client :tool-outputs))
    (should
     (equal (map-nested-elt
             (elt (agent-shell-codex-app-server--tool-content client item t) 0)
             '(content text))
            "abcdefghi"))
    (should (equal (gethash "tool-1" (map-elt client :tool-outputs))
                   "abcdefghi"))))

(ert-deftest agent-shell-codex-app-server-completed-items-flush-buffered-output ()
  "Completed items should render buffered output even before debounce fires."
  (let* ((agent-shell-codex-app-server--tool-output-display-limit 5)
         (client (agent-shell-codex-app-server-make-client :command "sh"))
         (item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "rg foo")
                 (cwd . "/tmp")))
         (completed '((method . "item/completed")
                      (params . ((item . ((id . "tool-1")
                                          (type . "commandExecution")
                                          (command . "rg foo")
                                          (cwd . "/tmp")
                                          (status . "completed")))))))
         notifications
         cancelled-timer)
    (agent-shell-codex-app-server--save-tool-entry client item "inProgress")
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (let ((agent-shell-codex-app-server--output-flush-interval 0.05))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _args)
                   'fake-tool-output-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (timer)
                   (setq cancelled-timer timer))))
        (agent-shell-codex-app-server--translate-command-output
         client '((itemId . "tool-1")
                  (delta . "alphabeta")))
        (agent-shell-codex-app-server--handle-notification client completed)))
    (should (equal cancelled-timer 'fake-tool-output-timer))
    (should (vectorp (map-nested-elt (car notifications)
                                     '(params update content))))
    (should (json-serialize (car notifications)))
    (should (equal (map-nested-elt (elt (map-nested-elt (car notifications)
                                                        '(params update content))
                                        0)
                                   '(content type))
                   "text"))
    (should (equal (map-nested-elt (elt (map-nested-elt (car notifications)
                                                        '(params update content))
                                        0)
                                   '(content text))
                   "alphabeta"))
    (should (equal (map-nested-elt (car notifications) '(params update status))
                   "completed"))
    (should-not (gethash "tool-1" (map-elt client :tool-items)))
    (should-not (gethash "tool-1" (map-elt client :tool-outputs)))
    (should-not (gethash "tool-1" (map-elt client :tool-output-chunks)))
    (should (zerop (hash-table-count (map-elt client :pending-tool-output-items))))))

(ert-deftest agent-shell-codex-app-server-mcp-tools-render-result-and-description ()
  "MCP tool calls should expose a description and render text results."
  (let* ((item '((id . "tool-1")
                 (type . "mcpToolCall")
                 (server . "codex")
                 (tool . "find")
                 (arguments . ((pattern . "Codex")))
                 (result . ((content . (((type . "text")
                                         (text . "README.org:69"))))
                            (structuredContent . nil)))))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item))
         (content (agent-shell-codex-app-server--tool-content
                   (agent-shell-codex-app-server-make-client :command "sh")
                   item)))
    (should (equal (map-elt entry :title) "codex/find"))
    (should (equal (map-elt entry :description) "find"))
    (should (equal (map-elt (map-elt entry :raw-input) 'description) "find"))
    (should (vectorp content))
    (should (equal (map-nested-elt (elt content 0) '(content type))
                   "text"))
    (should (equal (map-nested-elt (elt content 0) '(content text))
                   "README.org:69"))))

(ert-deftest agent-shell-codex-app-server-mcp-read-only-tools-use-read-kind ()
  "MCP tools with a read-only hint should render as read operations."
  (let ((entry
         (agent-shell-codex-app-server--tool-entry-from-item
          '((id . "tool-1")
            (type . "mcpToolCall")
            (server . "codex")
            (tool . "find")
            (readOnlyHint . t)))))
    (should (equal (map-elt entry :kind) "read"))))

(ert-deftest agent-shell-codex-app-server-sleep-items-render-as-tools ()
  "Sleep lifecycle items should render with their requested duration."
  (let ((entry
         (agent-shell-codex-app-server--tool-entry-from-item
          '((id . "sleep-1")
            (type . "sleep")
            (durationMs . 1500)))))
    (should (equal (map-elt entry :title) "Wait 1.5s"))
    (should (equal (map-elt entry :kind) "other"))
    (should (= (map-nested-elt entry '(:raw-input durationMs)) 1500))))

(ert-deftest agent-shell-codex-app-server-dynamic-tools-fallback-to-name ()
  "Dynamic tool calls should use name/title fallbacks when tool is missing."
  (let* ((item '((id . "tool-1")
                 (type . "dynamicToolCall")
                 (name . "find")
                 (input . ((path . "README.org")))))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item)))
    (should (equal (map-elt entry :title) "find"))
    (should (equal (map-elt entry :description) "find"))
    (should (equal (map-elt (map-elt entry :raw-input) 'description) "find"))))

(ert-deftest agent-shell-codex-app-server-renders-collaboration-items ()
  "Collaboration items should render as ordinary tool calls."
  (let* ((item '((id . "collab-1")
                 (type . "collabAgentToolCall")
                 (tool . "spawnAgent")
                 (status . "completed")
                 (senderThreadId . "thread-1")
                 (prompt . "Review the adapter")
                 (model . "gpt-5.4")
                 (reasoningEffort . "high")
                 (receiverThreadIds . ("thread-2"))
                 (agentsStates . (("thread-2" . ((status . "completed")
                                                  (message . nil)))))))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item)))
    (should (equal (map-elt entry :title) "Spawn agent"))
    (should (equal (map-elt entry :kind) "other"))
    (should (equal (map-elt entry :description) "Review the adapter"))
    (should (equal (map-nested-elt entry '(:raw-input receiverThreadIds))
                   '("thread-2")))))

(ert-deftest agent-shell-codex-app-server-omits-empty-collaboration-fields ()
  "Absent collaboration details should not render as JSON null values."
  (let* ((item '((id . "collab-1")
                 (type . "collabAgentToolCall")
                 (tool . "wait")
                 (status . "completed")
                 (senderThreadId . "thread-1")
                 (receiverThreadIds . nil)
                 (prompt . nil)
                 (model . nil)
                 (reasoningEffort . nil)
                 (agentsStates . nil)))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item)))
    (should (equal (map-elt entry :title) "Wait for agents"))
    (should (equal (map-elt entry :raw-input)
                   '((description . "Wait for agents"))))))

(ert-deftest agent-shell-codex-app-server-recognizes-current-collaboration-tools ()
  "Current private collaboration tool variants should have useful titles."
  (dolist (spec '(("sendMessage" . "Send agent message")
                  ("followupTask" . "Follow up with agent")
                  ("interruptAgent" . "Interrupt agent")
                  ("listAgents" . "List agents")))
    (let ((entry
           (agent-shell-codex-app-server--tool-entry-from-item
            `((id . "collab-1")
              (type . "collabAgentToolCall")
              (tool . ,(car spec))
              (status . "completed")
              (senderThreadId . "thread-1")
              (receiverThreadIds . nil)
              (agentsStates . nil)))))
      (should (equal (map-elt entry :title) (cdr spec))))))

(ert-deftest agent-shell-codex-app-server-renders-completed-sub-agent-activity ()
  "Multi-Agent V2 completion activity should have a specific label."
  (let ((entry
         (agent-shell-codex-app-server--tool-entry-from-item
          '((id . "activity-1")
            (type . "subAgentActivity")
            (kind . "completed")
            (agentThreadId . "thread-2")
            (agentPath . "/root/reviewer")))))
    (should (equal (map-elt entry :title) "Completed /root/reviewer"))
    (should (equal (map-elt entry :description) "Completed"))))

(ert-deftest agent-shell-codex-app-server-normalizes-interrupted-tool-status ()
  "Interrupted collaboration calls should use a supported terminal status."
  (should (equal (agent-shell-codex-app-server--normalize-status "interrupted")
                 "failed")))

(ert-deftest agent-shell-codex-app-server-renders-image-generation-without-payload ()
  "Image generation should render its saved image without duplicating inline data."
  (let* ((item '((id . "image-1")
                 (type . "imageGeneration")
                 (status . "completed")
                 (revisedPrompt . "A precise diagram")
                 (result . "large-base64-payload")
                 (savedPath . "/tmp/diagram.png")))
         (content (agent-shell-codex-app-server--tool-content
                   (agent-shell-codex-app-server-make-client :command "sh")
                   item)))
    (should (equal (map-nested-elt (elt content 0) '(content type)) "image"))
    (should (equal (map-nested-elt (elt content 0) '(content uri))
                   "/tmp/diagram.png"))
    (should-not (string-match-p "base64" (json-serialize content)))))

(ert-deftest agent-shell-codex-app-server-renders-mcp-progress ()
  "MCP progress notifications should update the active tool call."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (agent-shell-codex-app-server--save-tool-entry
     client
     '((id . "mcp-1")
       (type . "mcpToolCall")
       (server . "browser")
       (tool . "navigate"))
     "inProgress")
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (setq delivered notification)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/mcpToolCall/progress")
       (params . ((turnId . "turn-1")
                  (itemId . "mcp-1")
                  (message . "Waiting for page load")))))
    (should (equal (map-nested-elt
                    (elt (map-nested-elt delivered '(params update content)) 0)
                    '(content text))
                   "Waiting for page load"))))

(ert-deftest agent-shell-codex-app-server-web-search-carries-description ()
  "Web search items should keep a fallback description even without a query."
  (let* ((item '((id . "tool-1")
                 (type . "webSearch")
                 (query . "")
                 (action . ((type . "openPage")
                            (url . "https://example.com")))))
         (entry (agent-shell-codex-app-server--tool-entry-from-item item))
         (content (agent-shell-codex-app-server--tool-content
                   (agent-shell-codex-app-server-make-client :command "sh")
                   item)))
    (should (equal (map-elt entry :description) "openPage"))
    (should (equal (map-elt (map-elt entry :raw-input) 'description) "openPage"))
    (should (vectorp content))
    (should (equal (map-nested-elt (elt content 0) '(content type))
                   "text"))
    (should (equal (map-nested-elt (elt content 0) '(content text))
                   "https://example.com"))))

(ert-deftest agent-shell-codex-app-server-permissions-support-session-scope ()
  "Permission requests should expose turn and session-scoped grant options."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (translated
          (agent-shell-codex-app-server--translate-request
           client
           '((method . "item/permissions/requestApproval")
             (id . 61)
             (params . ((threadId . "thr-1")
                        (turnId . "turn-1")
                        (itemId . "call-1")
                        (reason . "Need write access")
                        (permissions . ((fileSystem . ((write . ("/tmp/project")))))))))))
         (options (map-nested-elt translated '(params options)))
         captured-result)
    (should (equal (mapcar (lambda (option) (map-elt option 'kind)) options)
                   '("allow_once" "allow_always" "reject_once")))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server-send-permission-response
       :client client
       :request-id 61
       :option-id "grantForSession"))
    (should (equal (map-elt captured-result 'scope) "session"))
    (should (equal (map-nested-elt captured-result '(permissions fileSystem write))
                   '("/tmp/project")))))

(ert-deftest agent-shell-codex-app-server-permissions-display-grant-context ()
  "Permission dialogs should show requested access and execution context."
  (require 'agent-shell)
  (let* ((params '((itemId . "permissions-1")
                   (cwd . "/workspace")
                   (environmentId . "remote-build")
                   (reason . nil)
                   (permissions . ((network . ((enabled . t)))
                                   (fileSystem . ((write . ("/shared/docs"))))))))
         (translated
          (agent-shell-codex-app-server--translate-request
           (agent-shell-codex-app-server-make-client :command "sh")
           `((id . 60)
             (method . "item/permissions/requestApproval")
             (params . ,params))))
         (tool-call (map-nested-elt translated '(params toolCall)))
         (raw-input (map-elt tool-call 'rawInput))
         (title (agent-shell--permission-title
                 :tool-call `((:title . ,(map-elt tool-call 'title))
                              (:kind . ,(map-elt tool-call 'kind))
                              (:raw-input . ,raw-input)
                              (:content . ,(map-elt tool-call 'content))))))
    (should (equal (map-elt raw-input 'permissions)
                   (map-elt params 'permissions)))
    (dolist (detail '("/workspace" "remote-build" "/shared/docs" "network"))
      (should (string-match-p (regexp-quote detail) title)))))

(ert-deftest agent-shell-codex-app-server-permissions-reject-with-empty-object ()
  "Rejected permission requests should return an empty permissions object."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         captured-result)
    (agent-shell-codex-app-server--translate-request
     client
     '((method . "item/permissions/requestApproval")
       (id . 62)
       (params . ((threadId . "thr-1")
                  (turnId . "turn-1")
                  (itemId . "call-1")
                  (permissions . ((network . ((enabled . t)))))))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server-send-permission-response
       :client client
       :request-id 62
       :option-id "decline"))
    (should (equal (map-elt captured-result 'scope) "turn"))
    (should (hash-table-p (map-elt captured-result 'permissions)))))

(ert-deftest agent-shell-codex-app-server-routes-mcp-elicitation-requests ()
  "MCP elicitations should become permission prompts, not unsupported errors."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         dispatched
         rpc-error
         captured-result
         (request
          '((method . "mcpServer/elicitation/request")
            (id . 63)
            (params . ((threadId . "thr-1")
                       (turnId . "turn-1")
                       (serverName . "playwright")
                       (mode . "form")
                       (_meta . nil)
                       (message . "Allow browser navigation?")
                       (requestedSchema . ((type . "object")
                                           (properties . nil)
                                           (required . nil))))))))
    (agent-shell-codex-app-server-subscribe-to-requests
     :client client
     :on-request (lambda (translated)
                   (setq dispatched translated)))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-error)
               (lambda (&rest _args)
                 (setq rpc-error t)))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server--route-message client request)
      (should-not rpc-error)
      (should (equal (map-elt dispatched 'method) "session/request_permission"))
      (should (equal (map-elt dispatched 'id) 63))
      (should (equal (map-nested-elt dispatched '(params toolCall title))
                     "Allow browser navigation?"))
      (should (equal (map-nested-elt dispatched '(params toolCall kind))
                     "other"))
      (should (equal (mapcar (lambda (option)
                               (map-elt option 'optionId))
                             (map-nested-elt dispatched '(params options)))
                     '("accept" "decline" "cancel")))
      (agent-shell-codex-app-server-send-permission-response
       :client client
       :request-id 63
       :option-id "accept"))
    (should (equal (map-elt captured-result 'action) "accept"))
    (should-not (map-elt captured-result 'content))
    (should-not (map-elt captured-result '_meta))))

(ert-deftest agent-shell-codex-app-server-mcp-elicitations-expose-persistence ()
  "Approval elicitations should expose advertised persistence scopes."
  (let* ((translated
          (agent-shell-codex-app-server--translate-request
           (agent-shell-codex-app-server-make-client :command "sh")
           '((method . "mcpServer/elicitation/request")
             (id . 64)
             (params . ((serverName . "playwright")
                        (mode . "form")
                        (_meta . ((persist . ("session" "always"))))
                        (message . "Allow browser navigation?")
                        (requestedSchema . ((type . "object")
                                            (properties . nil))))))))
         (options (map-nested-elt translated '(params options))))
    (should (equal (mapcar (lambda (option) (map-elt option 'optionId)) options)
                   '("accept" "acceptForSession" "acceptAlways"
                     "decline" "cancel")))))

(ert-deftest agent-shell-codex-app-server-collects-typed-mcp-form-content ()
  "Standard MCP form fields should retain their protocol value types.

Every prompt is also attributed to the requesting MCP server, since the
minibuffer is the only place the user sees who is asking."
  (cl-letf (((symbol-function 'read-string)
             (lambda (prompt &rest _args)
               (should (string-prefix-p "[docs] " prompt))
               (if (string-prefix-p "[docs] Count" prompt) "3" "Ada")))
            ((symbol-function 'completing-read)
             (lambda (prompt &rest _args)
               (cond
                ((string-prefix-p "[docs] Enabled" prompt) "No")
                ((string-prefix-p "[docs] Color" prompt) "Green")
                (t (error "Unexpected prompt: %s" prompt)))))
            ((symbol-function 'completing-read-multiple)
             (lambda (prompt &rest _args)
               (should (string-prefix-p "[docs] " prompt))
               '("Read" "Write"))))
    (let ((content
           (agent-shell-codex-app-server--collect-mcp-form-content
            '((serverName . "docs")
              (requestedSchema
               . ((type . "object")
                  (required . ("name" "count" "enabled" "color" "scopes"))
                  (properties
                   . ((name . ((type . "string") (title . "Name")))
                      (count . ((type . "integer") (title . "Count")))
                      (enabled . ((type . "boolean") (title . "Enabled")))
                      (color . ((type . "string")
                                (title . "Color")
                                (oneOf . (((const . "green")
                                           (title . "Green"))))))
                      (scopes . ((type . "array")
                                 (title . "Scopes")
                                 (items . ((anyOf
                                            . (((const . "read")
                                                (title . "Read"))
                                               ((const . "write")
                                                (title . "Write"))))))))))))))))
      (should (equal (map-elt content 'name) "Ada"))
      (should (= (map-elt content 'count) 3))
      (should (eq (map-elt content 'enabled) :json-false))
      (should (equal (map-elt content 'color) "green"))
      (should (equal (map-elt content 'scopes) ["read" "write"])))))

(ert-deftest agent-shell-codex-app-server-accepts-required-empty-mcp-values ()
  "Required properties may contain empty values when the schema permits."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        (text-prompts 0)
        (array-prompts 0)
        captured-result)
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _args)
                 (should (= (setq text-prompts (1+ text-prompts)) 1))
                 ""))
              ((symbol-function 'completing-read-multiple)
               (lambda (&rest _args)
                 (should (= (setq array-prompts (1+ array-prompts)) 1))
                 nil))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server--route-message
       client
       '((method . "mcpServer/elicitation/request")
         (id . 68)
         (params . ((mode . "form")
                    (requestedSchema
                     . ((type . "object")
                        (required . ("note" "scopes"))
                        (properties
                         . ((note . ((type . "string") (maxLength . 0)))
                            (scopes . ((type . "array")
                                       (maxItems . 0)
                                       (items . ((type . "string")
                                                 (enum . ("read")))))))))))))))
    (should (equal (map-elt captured-result 'action) "accept"))
    (let ((content (map-elt captured-result 'content)))
      (should (map-contains-key content 'note))
      (should (equal (map-elt content 'note) ""))
      (should (equal (map-elt content 'scopes) [])))))

(ert-deftest agent-shell-codex-app-server-omits-empty-optional-mcp-form-fields ()
  "Optional MCP form fields left empty should stay out of the response.

Sending them as empty strings would fail the server's typed schema."
  (cl-letf (((symbol-function 'read-string)
             ;; Mirror `read-string': empty input yields DEFAULT-VALUE.
             (lambda (_prompt &optional _initial _history default &rest _args)
               (or default "")))
            ((symbol-function 'completing-read) (lambda (&rest _args) ""))
            ((symbol-function 'completing-read-multiple) (lambda (&rest _args) nil)))
    (let ((content
           (agent-shell-codex-app-server--collect-mcp-form-content
            '((requestedSchema
               . ((type . "object")
                  (required . ("kept"))
                  (properties
                   . ((kept . ((type . "string") (default . "value")))
                      (note . ((type . "string")))
                      (count . ((type . "integer")))
                      (enabled . ((type . "boolean")))
                      (color . ((type . "string") (enum . ("red" "green"))))
                      (scopes . ((type . "array")
                                 (items . ((type . "string")
                                           (enum . ("read"))))))))))))))
      (should (equal (map-keys content) '(kept)))
      (should (equal (map-elt content 'kept) "value")))))

(ert-deftest agent-shell-codex-app-server-revalidates-out-of-range-mcp-numbers ()
  "Numeric MCP form fields should re-prompt until the schema is satisfied."
  (let ((answers '("not-a-number" "99" "5"))
        prompts)
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _args) (pop answers)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) prompts))))
      (should (= (agent-shell-codex-app-server--read-mcp-form-value
                  "" "count"
                  '((type . "integer") (minimum . 1) (maximum . 10))
                  t)
                 5)))
    (should (equal (nreverse prompts)
                   '("Enter a valid integer"
                     "Value is outside the allowed range")))))

(ert-deftest agent-shell-codex-app-server-reads-legacy-enum-labels ()
  "Legacy `enum'/`enumNames' schemas should map labels back to values."
  (let (offered)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _args)
                 (setq offered collection)
                 "Green")))
      (should (equal (agent-shell-codex-app-server--read-mcp-form-value
                      "" "color"
                      '((type . "string")
                        (enum . ("red" "green"))
                        (enumNames . ("Red" "Green")))
                      t)
                     "green")))
    (should (equal offered '("Red" "Green")))))

(ert-deftest agent-shell-codex-app-server-declines-unsupported-mcp-form-fields ()
  "An unsupported field type should decline the form rather than answer it."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        captured-result
        error-message)
    (agent-shell-codex-app-server-subscribe-to-errors
     :client client
     :on-error (lambda (error) (setq error-message (map-elt error 'message))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server--route-message
       client
       '((method . "mcpServer/elicitation/request")
         (id . 67)
         (params . ((serverName . "docs")
                    (mode . "form")
                    (requestedSchema
                     . ((type . "object")
                        (properties . ((blob . ((type . "object"))))))))))))
    (should (equal (map-elt captured-result 'action) "decline"))
    (should (string-prefix-p "Failed to render MCP form" error-message))))

(ert-deftest agent-shell-codex-app-server-routes-typed-mcp-forms-directly ()
  "Non-empty standard MCP forms should return typed content directly."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        dispatched
        captured-result)
    (agent-shell-codex-app-server-subscribe-to-requests
     :client client
     :on-request (lambda (request) (setq dispatched request)))
    (cl-letf (((symbol-function
                'agent-shell-codex-app-server--collect-mcp-form-content)
               (lambda (_params) '((name . "Ada"))))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server--route-message
       client
       '((method . "mcpServer/elicitation/request")
         (id . 65)
         (params . ((mode . "form")
                    (requestedSchema . ((type . "object")
                                        (properties
                                         . ((name . ((type . "string"))))))))))))
    (should-not dispatched)
    (should (equal (map-elt captured-result 'action) "accept"))
    (should (equal (map-nested-elt captured-result '(content name)) "Ada"))))

(ert-deftest agent-shell-codex-app-server-declines-unsupported-mcp-modes ()
  "Unsupported form and verification modes should never offer acceptance."
  (dolist (mode '("openai/form" "openaiForm" "openai/userVerification"))
    (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
          captured-result
          dispatched)
      (agent-shell-codex-app-server-subscribe-to-requests
       :client client
       :on-request (lambda (request) (setq dispatched request)))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
                 (lambda (&rest args)
                   (setq captured-result (plist-get args :result)))))
        (agent-shell-codex-app-server--route-message
         client
         `((method . "mcpServer/elicitation/request")
           (id . 66)
           (params . ((mode . ,mode)
                      (requestedSchema . ((custom . t)))
                      (title . "Verify identity")
                      (description . "Verify this request")
                      (challenge . "opaque"))))))
      (should-not dispatched)
      (should (= (hash-table-count (map-elt client :pending-permissions)) 0))
      (should (equal (map-elt captured-result 'action) "decline"))
      (should-not (map-elt captured-result 'content)))))

(ert-deftest agent-shell-codex-app-server-structured-decisions-round-trip ()
  "Structured availableDecisions should survive request/response translation."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (decision '((acceptWithExecpolicyAmendment
                      . ((execpolicy_amendment
                          . ((add_rules . (((command . "curl .*"))))))))))
         (translated
          (agent-shell-codex-app-server--translate-request
           client
           `((method . "execCommandApproval")
             (id . 71)
             (params . ((callId . "call-1")
                        (command . "curl https://example.com")
                        (cwd . "/tmp")
                        (availableDecisions . (,decision "abort")))))))
         (options (map-nested-elt translated '(params options)))
         captured-result)
    (should (equal (mapcar (lambda (option) (map-elt option 'name)) options)
                   '("Allow via Policy" "Cancel")))
    (should (equal (mapcar (lambda (option) (map-elt option 'kind)) options)
                   '("allow_always" "allow_once")))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server-send-permission-response
       :client client
       :request-id 71
       :option-id "decision-0"))
    (should (equal captured-result `((decision . ,decision))))))

(ert-deftest agent-shell-codex-app-server-legacy-denials-include-reason ()
  "Legacy approval denials should include Codex's required rejection reason."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         captured-result)
    (agent-shell-codex-app-server--translate-request
     client
     '((method . "execCommandApproval")
       (id . 70)
       (params . ((callId . "call-1")
                  (command . "rm foo")
                  (availableDecisions . ("denied"))))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server-send-permission-response
       :client client
       :request-id 70
       :option-id "decision-0"))
    (should (equal (map-nested-elt captured-result
                                   '(decision denied rejection))
                   "Denied by user"))))

(ert-deftest agent-shell-codex-app-server-decline-and-cancel-stay-distinct ()
  "Decline and cancel decisions should remain separate ACP actions."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (translated
          (agent-shell-codex-app-server--translate-request
           client
           '((method . "item/commandExecution/requestApproval")
             (id . 72)
             (params . ((itemId . "call-1")
                        (command . "rm foo")
                        (cwd . "/tmp")
                        (availableDecisions . ("decline" "cancel")))))))
         (options (map-nested-elt translated '(params options))))
    (should (equal (mapcar (lambda (option) (map-elt option 'kind)) options)
                   '("reject_once" "allow_once")))
    (should (equal (mapcar (lambda (option) (map-elt option 'name)) options)
                   '("Reject" "Cancel")))))

(ert-deftest agent-shell-codex-app-server-file-change-cancel-uses-interrupt-path ()
  "File change approvals should rely on interrupt for cancel semantics."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (translated
          (agent-shell-codex-app-server--translate-request
           client
           '((method . "item/fileChange/requestApproval")
             (id . 73)
             (params . ((itemId . "call-1")
                        (reason . "Apply patch")
                        (grantRoot . "/tmp"))))))
         (options (map-nested-elt translated '(params options)))
         captured-result)
    (should (equal (mapcar (lambda (option) (map-elt option 'name)) options)
                   '("Allow" "Allow for this session" "Reject")))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq captured-result (plist-get args :result)))))
      (agent-shell-codex-app-server-send-permission-response
       :client client
       :request-id 73
       :cancelled t))
    (should (equal captured-result '((decision . "cancel"))))))

(ert-deftest agent-shell-codex-app-server-cancelled-missing-permission-is-ignored ()
  "Cancelling an already-cleared permission request should be a no-op."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        rpc-sent)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest _args)
                 (setq rpc-sent t))))
      (should-not
       (condition-case nil
           (progn
             (agent-shell-codex-app-server-send-permission-response
              :client client
              :request-id 12
              :cancelled t)
             nil)
         (error t))))
    (should-not rpc-sent)))

(ert-deftest agent-shell-codex-app-server-duplicate-permission-response-is-ignored ()
  "A duplicate response for a cleared request should be a no-op."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        responses)
    (agent-shell-codex-app-server--translate-request
     client
     '((method . "item/commandExecution/requestApproval")
       (id . 74)
       (params . ((itemId . "call-1")
                  (command . "ls")
                  (cwd . "/tmp")))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (push args responses))))
      (agent-shell-codex-app-server-send-permission-response
       :client client
       :request-id 74
       :option-id "grant")
      (agent-shell-codex-app-server-send-response
       :client client
       :response '((:request-id . 74)
                   (:result . ((outcome . ((outcome . "cancelled"))))))))
    (should (= (length responses) 1))))

(ert-deftest agent-shell-codex-app-server-completed-item-clears-pending-permission ()
  "Completed tool items should clear any matching pending permission."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (agent-shell-codex-app-server--translate-request
     client
     '((method . "item/commandExecution/requestApproval")
       (id . 75)
       (params . ((itemId . "call-1")
                  (command . "ls")
                  (cwd . "/tmp")))))
    (should (gethash 75 (map-elt client :pending-permissions)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/completed")
       (params . ((item . ((id . "call-1")
                           (type . "commandExecution")
                           (status . "completed")))))))
    (should-not (gethash 75 (map-elt client :pending-permissions)))))

(ert-deftest agent-shell-codex-app-server-turn-completion-clears-pending-permissions ()
  "Turn completion should discard orphaned pending permissions."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (agent-shell-codex-app-server--translate-request
     client
     '((method . "item/permissions/requestApproval")
       (id . 76)
       (params . ((permissions . ((network . ((reason . "Need network")))))))))
    (should (gethash 76 (map-elt client :pending-permissions)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-1")
                           (status . "completed")))))))
    (should-not (gethash 76 (map-elt client :pending-permissions)))))

(ert-deftest agent-shell-codex-app-server-withdrawn-permission-closes-only-matching-row ()
  "Server resolution cleans up the UI without acknowledging a second time."
  (with-temp-buffer
    (let ((client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer (current-buffer)))
          closed written)
      (setq-local agent-shell--state
                  (list (cons :client client) (cons :tool-calls '(("tool" (:permission-request-id . 18))))))
      (cl-letf (((symbol-function 'agent-shell--send-permission-response)
                 (lambda (&rest args)
                   (push (plist-get args :request-id) closed)
                   (agent-shell-codex-app-server-send-permission-response
                    :client client :request-id (plist-get args :request-id) :cancelled t)))
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
                 (lambda (&rest _) (setq written t))))
        (dolist (id '(17 18))
          (puthash id '((:tool-call-id . "tool")) (map-elt client :pending-permissions))
          (agent-shell-codex-app-server--handle-notification
           client `((method . "serverRequest/resolved") (params (requestId . ,id)))))
        (should (equal closed '(18)))
        (should-not written)))))

(ert-deftest agent-shell-codex-app-server-sub-agent-approval-outlives-parent-turn ()
  "A sub-agent's approval stays answerable until Codex resolves it."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (map-put! client :thread-id "parent")
    (dolist (request '((1 . "parent") (2 . "child") (3 . "child")))
      (agent-shell-codex-app-server--translate-request
       client `((method . "item/commandExecution/requestApproval") (id . ,(car request))
                (params (threadId . ,(cdr request)) (itemId . ,(format "item-%s" (car request)))
                        (command . "make")))))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "turn/completed")
              (params (threadId . "parent") (turn (id . "turn") (status . "completed")))))
    (should (equal (sort (hash-table-keys (map-elt client :pending-permissions)) #'<) '(2 3)))
    (agent-shell-codex-app-server-interrupt client)
    (agent-shell-codex-app-server--handle-notification
     client '((method . "serverRequest/resolved") (params (threadId . "child") (requestId . 2))))
    (should (equal (hash-table-keys (map-elt client :pending-permissions)) '(3)))))

(ert-deftest agent-shell-codex-app-server-command-approvals-show-context ()
  "An approval shows the target, extra permissions and rule being granted."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (cl-labels ((translate (params)
                  (map-elt (agent-shell-codex-app-server--translate-request
                            client `((method . "item/commandExecution/requestApproval") (id . 1)
                                     (params (itemId . "item") ,@params)))
                           'params))
                (context (request)
                  (map-nested-elt request '(toolCall content 0 content text))))
      (let ((request (translate '((networkApprovalContext (host . "example.com") (protocol . "https"))))))
        (should (equal (map-nested-elt request '(toolCall title)) "Allow network access"))
        (should (equal (context request) "Network access: https://example.com")))
      ;; Codex sends no command for managed network access, only a reason.
      (should (equal (map-nested-elt (translate '((command) (reason . "Fetch the index")
                                                  (networkApprovalContext (host . "example.com"))))
                                     '(toolCall title))
                     "Fetch the index"))
      (let ((request (translate '((command . "git push")
                                  (reason . "Publish the branch")
                                  (additionalPermissions (fileSystem (write "/srv/data")))
                                  (availableDecisions
                                   ((acceptWithExecpolicyAmendment
                                     (execpolicy_amendment "git" "push"))))))))
        (should (equal (map-nested-elt request '(toolCall title)) "git push"))
        (should (string-search "Publish the branch" (context request)))
        (should (string-search "/srv/data" (context request)))
        (should (equal (map-elt (car (map-elt request 'options)) 'name) "Always Allow: git push")))
      (should-not (map-elt (map-elt (translate '((command . "make"))) 'toolCall) 'content)))))

(ert-deftest agent-shell-codex-app-server-withdrawn-question-closes ()
  "Close a question Codex stopped waiting for, without answering or interrupting."
  (dolist (handler '(agent-shell-codex-app-server--handle-user-input-request
                     agent-shell-codex-app-server--handle-mcp-form-request))
    (dolist (ending '(resolved exit quit))
      (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
            responses interrupted finished)
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _)
                     (agent-shell-codex-app-server--enqueue-message
                      client '((method . "serverRequest/resolved") (params (requestId . 8))))
                     (sleep-for 0.02)
                     (if (eq ending 'exit)
                         (agent-shell-codex-app-server--end-thread client "Codex exited")
                       (agent-shell-codex-app-server--enqueue-message
                        client '((method . "serverRequest/resolved") (params (requestId . 9)))))
                     (when (eq ending 'quit) (signal 'quit nil))
                     (sleep-for 1)
                     (setq finished t)
                     "late"))
                  ((symbol-function 'agent-shell-codex-app-server-interrupt)
                   (lambda (_) (setq interrupted t)))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
                   (lambda (&rest args) (push args responses))))
          (funcall handler client
                   '((id . 9) (params (questions ((id . "q") (question . "Name?")))
                                      (requestedSchema (properties (name (type . "string")))))))
          (should-not finished)
          (should-not responses)
          (should-not interrupted)
          (should-not (map-elt client :reading-request)))))))

(ert-deftest agent-shell-codex-app-server-exited-process-is-not-replaced ()
  "Requests after an exit fail with a way to recover instead of a new process."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh" :connection-type 'pipe))
        (process (make-process :name "codex-exited" :command '("true")))
        failure)
    (while (process-live-p process) (accept-process-output process 0.05))
    (map-put! client :process process)
    (map-put! client :thread-id "thread")
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--start-client)
               (lambda (_) (ert-fail "Started an uninitialized process"))))
      (agent-shell-codex-app-server-send-request
       :client client :request (acp-make-session-prompt-request
                                :session-id "thread" :prompt '(((type . "text") (text . "hello"))))
       :on-failure (lambda (err _raw) (setq failure (map-elt err 'message))))
      (should (string-search "agent-shell-codex-app-server-reconnect" failure))
      (should-error (agent-shell-codex-app-server--send-rpc-request
                     :client client :method "thread/settings/update"))
      (should-error (agent-shell-codex-app-server--send-rpc-response
                     :client client :request-id 1 :result nil))
      (should (zerop (hash-table-count (map-elt client :pending-requests)))))))

(ert-deftest agent-shell-codex-app-server-structured-results-keep-false ()
  "A tool's false and empty results are not shown as null, or shown twice."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (cl-labels ((texts (text)
                  (let ((item (map-nested-elt
                               (agent-shell-codex-app-server--decode-message
                                (format "{\"method\":\"item/completed\",\"params\":{\"item\":{\"id\":\"t\",\"type\":\"mcpToolCall\",\"result\":{\"content\":[{\"type\":\"text\",\"text\":%s}],\"structuredContent\":{\"ok\":false,\"rows\":[],\"next\":null}}}}}"
                                        (json-encode text)))
                               '(params item))))
                    (mapcar (lambda (block) (map-nested-elt block '(content text)))
                            (agent-shell-codex-app-server--tool-content client item t)))))
      (let ((shown (cadr (texts "Done"))))
        (should (string-match-p "\"ok\": false" shown))
        (should (string-match-p "\"rows\": \\[\\]" shown))
        (should (string-match-p "\"next\": null" shown)))
      (should (= 1 (length (texts "{\"ok\": false, \"rows\": [], \"next\": null}")))))))

(ert-deftest agent-shell-codex-app-server-server-request-resolved-clears-pending-permission ()
  "A resolved server request should clear the matching pending permission."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (agent-shell-codex-app-server--translate-request
     client
     '((method . "item/permissions/requestApproval")
       (id . 77)
       (params . ((permissions . ((network . ((reason . "Need network")))))))))
    (should (gethash 77 (map-elt client :pending-permissions)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "serverRequest/resolved")
       (params . ((threadId . "thread-1")
                  (requestId . 77)))))
    (should-not (gethash 77 (map-elt client :pending-permissions)))))

(ert-deftest agent-shell-codex-app-server-wraps-pty-processes-in-raw-shell ()
  "PTY clients should disable terminal echo/canonical mode before exec."
  (let* ((client (agent-shell-codex-app-server-make-client
                  :command "sh"
                  :command-params '("app-server")
                  :connection-type 'pty))
         (command (agent-shell-codex-app-server--process-command client)))
    (should (equal (cadr command) "-lc"))
    (should (string-match-p "stty raw -echo < /dev/tty && exec sh app-server"
                            (caddr command)))
    (should-not (agent-shell-codex-app-server--track-pty-echo-p client))))

(ert-deftest agent-shell-codex-app-server-keeps-direct-command-for-pipes ()
  "Pipe clients should keep the original command list."
  (let* ((client (agent-shell-codex-app-server-make-client
                  :command "sh"
                  :command-params '("app-server")
                  :connection-type 'pipe))
         (command (agent-shell-codex-app-server--process-command client)))
    (should (equal command '("sh" "app-server")))
    (should-not (agent-shell-codex-app-server--track-pty-echo-p client))))

(ert-deftest agent-shell-codex-app-server-session-list-fetches-all-pages ()
  "Session listing should follow nextCursor until all pages are loaded."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         requests
         response)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (push (plist-get args :params) requests)
                 (funcall
                  (plist-get args :on-success)
                  (if (map-elt (plist-get args :params) 'cursor)
                      '((data . (((id . "thr-2")
                                  (preview . "Second session")
                                  (cwd . "/tmp")
                                  (createdAt . 2)
                                  (updatedAt . 3))))
                        (nextCursor . nil))
                    '((data . (((id . "thr-1")
                                (preview . "First session")
                                (cwd . "/tmp")
                                (createdAt . 1)
                                (updatedAt . 2))))
                      (nextCursor . "page-2")))))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "session/list")
                  (:params . ((cwd . "/tmp"))))
       :on-success (lambda (result)
                     (setq response result))))
    (should (= (length requests) 2))
    (should-not (map-elt (cadr requests) 'cursor))
    (should (equal (map-elt (car requests) 'cursor) "page-2"))
    (should (equal (mapcar (lambda (session) (map-elt session 'sessionId))
                           (map-elt response 'sessions))
                   '("thr-1" "thr-2")))))

(ert-deftest agent-shell-codex-app-server-resume-excludes-turn-payloads ()
  "Session resume responses should omit historical turn payloads."
  (dolist (method '("session/resume" "session/load"))
    (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
          request-method
          request-params
          response)
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--fetch-models)
                 (lambda (_client on-success &optional _on-failure)
                   (funcall on-success)))
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args)
                   (setq request-method (plist-get args :method)
                         request-params (plist-get args :params))
                   (funcall (plist-get args :on-success)
                            '((thread . ((id . "thread-1")))
                              (model . "gpt-5"))))))
        (agent-shell-codex-app-server-send-request
         :client client
         :request `((:method . ,method)
                    (:params . ((sessionId . "thread-1")
                                (cwd . "/tmp"))))
         :on-success (lambda (result)
                       (setq response result))))
      (should (equal request-method "thread/resume"))
      (should (equal (map-elt request-params 'threadId) "thread-1"))
      (should (eq (map-elt request-params 'excludeTurns) t))
      (should-not (map-contains-key request-params 'experimentalRawEvents))
      (should-not (map-contains-key request-params 'persistExtendedHistory))
      (should (equal (map-elt request-params 'cwd) "/tmp"))
      (should (equal (map-elt response 'sessionId) "thread-1")))))

(ert-deftest agent-shell-codex-app-server-resume-disables-visual-wrap ()
  "Session resume should avoid visual-wrap loops in large shell buffers."
  (let* ((target-buffer (generate-new-buffer " *agent-shell-codex-resume*"))
         (client (agent-shell-codex-app-server-make-client
                  :command "sh"
                  :context-buffer target-buffer))
         disabled)
    (unwind-protect
        (progn
          (with-current-buffer target-buffer
            (setq-local visual-wrap-prefix-mode t))
          (cl-letf (((symbol-function 'visual-wrap-prefix-mode)
                     (lambda (value)
                       (setq disabled value)
                       (setq visual-wrap-prefix-mode nil)))
                    ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                     (lambda (_client _on-success &optional _on-failure))))
            (agent-shell-codex-app-server-send-request
             :client client
             :request '((:method . "session/resume")
                        (:params . ((sessionId . "thread-1")
                                    (cwd . "/tmp"))))))
          (should (= disabled -1))
          (with-current-buffer target-buffer
            (should-not visual-wrap-prefix-mode)))
      (kill-buffer target-buffer))))

(ert-deftest agent-shell-codex-app-server-forks-sessions ()
  "Session forks should use thread/fork and return the new session."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        request-method
        request-params
        response)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--fetch-models)
               (lambda (_client on-success &optional _on-failure)
                 (funcall on-success)))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq request-method (plist-get args :method)
                       request-params (plist-get args :params))
                 (funcall (plist-get args :on-success)
                          '((thread . ((id . "thread-fork")))
                            (model . "gpt-5"))))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "session/fork")
                  (:params . ((sessionId . "thread-source")
                              (cwd . "/tmp"))))
       :on-success (lambda (result)
                     (setq response result))))
    (should (equal request-method "thread/fork"))
    (should (equal (map-elt request-params 'threadId) "thread-source"))
    (should (eq (map-elt request-params 'excludeTurns) t))
    (should (equal (map-elt request-params 'cwd) "/tmp"))
    (should (equal (map-elt response 'sessionId) "thread-fork"))
    (should (equal (map-elt client :thread-id) "thread-fork"))))

(ert-deftest agent-shell-codex-app-server-model-list-fetches-all-pages ()
  "Model listing should follow nextCursor until all pages are loaded."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         requests
         completed)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (push (plist-get args :params) requests)
                 (funcall
                  (plist-get args :on-success)
                  (if (map-elt (plist-get args :params) 'cursor)
                      '((data . (((id . "model-2")
                                  (model . "gpt-5.2")
                                  (displayName . "GPT-5.2")
                                  (description . "Second page")
                                  (isDefault . nil))))
                        (nextCursor . nil))
                    '((data . (((id . "model-1")
                                (model . "gpt-5.1")
                                (displayName . "GPT-5.1")
                                (description . "First page")
                                (isDefault . t))))
                      (nextCursor . "page-2")))))))
      (agent-shell-codex-app-server--fetch-models
       client
       (lambda ()
         (setq completed t))))
    (should completed)
    (should (= (length requests) 2))
    (should-not (map-elt (cadr requests) 'cursor))
    (should (equal (map-elt (car requests) 'cursor) "page-2"))
    (should (equal (mapcar (lambda (model) (map-elt model 'model))
                           (map-elt client :available-models))
                   '("gpt-5.1" "gpt-5.2")))))

(ert-deftest agent-shell-codex-app-server-model-list-failure-preserves-catalog ()
  "A failed model refresh should preserve the last complete catalog."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        failure)
    (map-put! client :available-models '(((model . "existing-model"))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (funcall (plist-get args :on-failure)
                          '((message . "Unavailable")) nil))))
      (agent-shell-codex-app-server--fetch-models
       client #'ignore
       (lambda (error _raw)
         (setq failure error))))
    (should (equal (map-elt failure 'message) "Unavailable"))
    (should (equal (mapcar #'agent-shell-codex-app-server--model-id
                           (map-elt client :available-models))
                   '("existing-model")))))

(ert-deftest agent-shell-codex-app-server-refresh-models-updates-live-session ()
  "Refreshing models should update the running client and shell choices."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-make-client
                    :command "sh"
                    :context-buffer (current-buffer)))
           (agent-shell--state
            `((:client . ,client)
              (:session . ((:id . "thread-1")
                           (:model-id . "existing-model")
                           (:models . (((:model-id . "existing-model"))))
                           (:mode-id . "reasoning:medium")
                           (:modes . nil)))))
           notice)
      (map-put! client :current-model-id "existing-model")
      (map-put! client :reasoning-effort "medium")
      (map-put! client :available-models '(((model . "existing-model"))))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p)
                 (lambda (_client) t))
                ((symbol-function 'agent-shell-codex-app-server--fetch-models)
                 (lambda (target on-success &optional _on-failure)
                   (map-put! target :available-models
                             '(((model . "existing-model")
                                (displayName . "Existing Model"))
                               ((model . "new-model")
                                (displayName . "New Model"))))
                   (funcall on-success)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq notice (apply #'format format-string args)))))
        (agent-shell-codex-app-server-refresh-models))
      (should (equal (mapcar (lambda (model) (map-elt model :model-id))
                             (map-nested-elt agent-shell--state '(:session :models)))
                     '("existing-model" "new-model")))
      (should (equal (map-nested-elt agent-shell--state '(:session :model-id))
                     "existing-model"))
      (should (string-match-p "added new-model" notice)))))

(ert-deftest agent-shell-codex-app-server-session-response-includes-reasoning-modes ()
  "Session responses should expose synthetic reasoning-effort modes."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (map-put! client :available-models
              '(((id . "model-1")
                 (model . "gpt-5.4")
                 (displayName . "GPT-5.4")
                 (description . "Main model")
                 (supportedReasoningEfforts . (((reasoningEffort . "low")
                                                (description . "Faster"))
                                               ((reasoningEffort . "medium")
                                                (description . "Balanced"))
                                               ((reasoningEffort . "xhigh")
                                                (description . "Deepest"))
                                               ((reasoningEffort . "max")
                                                (description . "Maximum"))
                                               ((reasoningEffort . "ultra")
                                                (description . "Ultra"))
                                               ((reasoningEffort . "persistent")
                                                (description . "Persistent"))
                                               ((reasoningEffort . "custom-effort")
                                                (description . "Model-defined"))))
                 (defaultReasoningEffort . "medium")
                 (isDefault . t))))
    (let ((response
           (agent-shell-codex-app-server--session-response
            client
            '((thread . ((id . "thread-1")))
              (model . "gpt-5.4")
              (reasoningEffort . "xhigh")))))
      (should (equal (map-nested-elt response '(modes currentModeId))
                     "reasoning:xhigh"))
      (should (equal (mapcar (lambda (mode) (map-elt mode 'id))
                             (map-nested-elt response '(modes availableModes)))
                     '("reasoning:low" "reasoning:medium" "reasoning:xhigh"
                       "reasoning:max" "reasoning:ultra" "reasoning:persistent"
                       "reasoning:custom-effort")))
      (should (equal (mapcar (lambda (mode) (map-elt mode 'name))
                             (map-nested-elt response '(modes availableModes)))
                     '("Low" "Medium" "XHigh" "Max" "Ultra" "Persistent"
                       "Custom-Effort"))))))

(ert-deftest agent-shell-codex-app-server-null-effort-uses-model-default ()
  "A thread without a chosen effort keeps the model's default."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (map-put! client :available-models
              '(((model . "m") (defaultReasoningEffort . "high")
                 (supportedReasoningEfforts ((reasoningEffort . "medium")) ((reasoningEffort . "high"))))))
    (agent-shell-codex-app-server--session-response
     client '((thread (id . "t")) (model . "m") (reasoningEffort . nil)))
    (should (equal (map-elt client :reasoning-effort) "high"))))

(defun agent-shell-codex-app-server-tests--persistent-client ()
  "Create a shell client whose initial model lacks Persistent mode."
  (let ((client (agent-shell-codex-app-server-make-client
                 :command "sh" :context-buffer (current-buffer))))
    (map-put! client :available-models
              '(((model . "ordinary")
                 (supportedReasoningEfforts . (((reasoningEffort . "high")))))
                ((model . "capable") (defaultReasoningEffort . "medium")
                 (supportedReasoningEfforts . (((reasoningEffort . "medium"))
                                               ((reasoningEffort . "high"))
                                               ((reasoningEffort . "persistent")))))
                ((model . "hidden") (hidden . t)
                 (supportedReasoningEfforts . (((reasoningEffort . "persistent")))))
                ((model . "gpt-reserve")
                 (supportedReasoningEfforts . (((reasoningEffort . "persistent")))))))
    (agent-shell-codex-app-server--session-response
     client '((thread . ((id . "thread"))) (model . "ordinary") (reasoningEffort . "high")))
    client))

(ert-deftest agent-shell-codex-app-server-context-uses-current-window ()
  "Lifetime counts must not fill the context meter after compaction."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (usage '((last (totalTokens . 45)) (total (totalTokens . 8400)) (modelContextWindow . 100)))
         updates)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification (lambda (msg) (push (map-nested-elt msg '(params update)) updates)))
    (agent-shell-codex-app-server--handle-notification
     client `((method . "thread/tokenUsage/updated") (params (turnId . "a") (tokenUsage . ,usage))))
    (should (= (map-elt (car updates) 'used) 45))
    (should (= (map-elt (car updates) 'size) 100))
    (agent-shell-codex-app-server--dismiss-turn client "a")
    (agent-shell-codex-app-server--handle-notification
     client `((method . "thread/tokenUsage/updated") (params (turnId . "a") (tokenUsage . ,usage))))
    (should (= 1 (length updates)))))

(ert-deftest agent-shell-codex-app-server-early-completion-is-not-cancellation ()
  "Preserve a completion which arrives before its turn/start response."
  (let ((client (agent-shell-codex-app-server-tests--persistent-client)) result)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--ensure-started) #'ignore)
              ((symbol-function 'agent-shell-codex-app-server--write-message)
               (lambda (c request)
                 (agent-shell-codex-app-server--handle-notification
                  c '((method . "turn/completed") (params (turn (id . "t") (status . "completed")))))
                 (agent-shell-codex-app-server--handle-response
                  c `((id . ,(map-elt request 'id)) (result (turn (id . "t"))))))))
      (agent-shell-codex-app-server-send-request
       :client client :request (acp-make-session-prompt-request
                                :session-id "thread" :prompt '(((type . "text") (text . "hello"))))
       :on-success (lambda (reply) (push (map-elt reply 'stopReason) result))))
    (should (equal result '("end_turn")))
    (should-not (map-elt client :pending-prompt))))

(ert-deftest agent-shell-codex-app-server-reentrant-interrupt ()
  "Send the interrupt before handing control to the next prompt."
  (let ((client (agent-shell-codex-app-server-tests--persistent-client)) order)
    (map-put! client :pending-prompt
              `((:turn-id . "old")
                (:on-success . ,(lambda (_result)
                                  (push 'next order)
                                  (map-put! client :active-turn-id "new")))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p) (lambda (_) t))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (push (map-elt (plist-get args :params) 'turnId) order)
                 (agent-shell-codex-app-server--handle-notification
                  client '((method . "turn/completed") (params (turn (id . "old"))))))))
      (agent-shell-codex-app-server-interrupt client))
    (should (equal order '(next "old")))
    (should (equal "new" (map-elt client :active-turn-id)))))

(ert-deftest agent-shell-codex-app-server-thread-close-detaches-work ()
  "Closing a foreign thread is harmless.  Own closure settles work once."
  (let ((client (agent-shell-codex-app-server-tests--persistent-client)) failures)
    (map-put! client :pending-prompt
              `((:turn-id . "active")
                (:on-failure . ,(lambda (&rest _) (push 'turn failures)))))
    (puthash 12 `((:on-failure . ,(lambda (&rest _)
                                    (push 'read failures)
                                    (puthash 13 'new (map-elt client :pending-requests)))))
             (map-elt client :pending-requests))
    (agent-shell-codex-app-server--handle-notification
     client '((method . "thread/closed") (params (threadId . "other"))))
    (should-not failures)
    (dotimes (_ 2)
      (agent-shell-codex-app-server--handle-notification
       client '((method . "thread/closed") (params (threadId . "thread")))))
    (should (equal failures '(turn read)))
    (should-not (map-elt client :pending-prompt))
    (should (gethash 13 (map-elt client :pending-requests)))))

(ert-deftest agent-shell-codex-app-server-manual-compaction ()
  "Acknowledge /compact only after the standalone compaction turn ends."
  (let ((client (agent-shell-codex-app-server-tests--persistent-client)) sent done)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args) (push args sent))))
      (agent-shell-codex-app-server-send-request
       :client client :request (acp-make-session-prompt-request
                                :session-id "thread" :prompt '(((type . "text") (text . "/compact"))))
       :on-success (lambda (reply) (push (map-elt reply 'stopReason) done)))
      (should (equal (plist-get (car sent) :method) "thread/compact/start"))
      (should (equal (plist-get (car sent) :params) '((threadId . "thread"))))
      (should (map-elt client :pending-prompt))
      (agent-shell-codex-app-server--handle-notification
       client '((method . "turn/started") (params (turn (id . "compact")))))
      (should-not done)
      (agent-shell-codex-app-server--handle-notification
       client '((method . "turn/completed") (params (turn (id . "compact") (status . "completed")))))
      (should (equal '("end_turn") done))
      (should-not (map-elt client :pending-prompt))
      (should (= 1 (length sent))))))

(ert-deftest agent-shell-codex-app-server-rejected-compaction-releases-prompt ()
  "Codex can refuse an acknowledged /compact with an error and no turn."
  (dolist (cancel '(nil t))
    (let ((client (agent-shell-codex-app-server-tests--persistent-client)) failures notices)
      (agent-shell-codex-app-server-subscribe-to-errors
       :client client :on-error (lambda (err) (push (map-elt err 'message) notices)))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request) #'ignore))
        (agent-shell-codex-app-server-send-request
         :client client :request (acp-make-session-prompt-request
                                  :session-id "thread" :prompt '(((type . "text") (text . "/compact"))))
         :on-success #'ignore
         :on-failure (lambda (err _raw) (push (map-elt err 'message) failures)))
        (when cancel (agent-shell-codex-app-server-interrupt client))
        (dolist (retry '(t nil))
          (agent-shell-codex-app-server--handle-notification
           client `((method . "error")
                    (params (threadId . "thread") (turnId . "compact") (willRetry . ,retry)
                            (error (message . "Cannot start /compact"))))))
        (should (equal failures (unless cancel '("Cannot start /compact"))))
        (should (= (length notices) (if cancel 2 1)))
        (should-not (map-elt client :pending-prompt))
        (should-not (map-elt client :interrupt-next-turn))))))

(ert-deftest agent-shell-codex-app-server-thread-reports ()
  "Read-only views use the latest diff, all limit buckets and all terminal pages."
  (with-temp-buffer
    (let ((client (agent-shell-codex-app-server-tests--persistent-client)) views requests)
      (setq-local agent-shell--state (list (cons :client client) (cons :session '((:id . "thread")))))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p) (lambda (_) t))
                ((symbol-function 'agent-shell-codex-app-server--display-report)
                 (lambda (_c _title text &rest _) (push text views)))
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args) (push args requests))))
        (dolist (diff '("old" "updated"))
          (agent-shell-codex-app-server--handle-notification
           client `((method . "turn/diff/updated") (params (threadId . "thread") (diff . ,diff)))))
        (agent-shell-codex-app-server-show-turn-diff)
        (should (equal (car views) "updated"))
        (agent-shell-codex-app-server-show-rate-limits)
        (should (equal (plist-get (car requests) :method) "account/rateLimits/read"))
        (funcall (plist-get (car requests) :on-success)
                 '((rateLimitsByLimitId (a (limitName . "A") (primary (usedPercent . 19)))
                                        (b (limitName . "B") (secondary (usedPercent . 50))))))
        (should (string-match-p "19% used" (car views)))
        (should (string-match-p "50% used" (car views)))
        (agent-shell-codex-app-server-show-background-terminals)
        (should (equal (plist-get (car requests) :method) "thread/backgroundTerminals/list"))
        (funcall (plist-get (car requests) :on-success)
                 '((data ((processId . "one") (command . "build"))) (nextCursor . "continue")))
        (should (equal "continue" (map-elt (plist-get (car requests) :params) 'cursor)))
        (funcall (plist-get (car requests) :on-success)
                 '((data ((processId . "two") (command . "test")))))
        (should (string-match-p "build" (car views)))
        (should (string-match-p "test" (car views)))
        (should (= (length views) 3))))))

(ert-deftest agent-shell-codex-app-server-daybreak-commands ()
  "Read, toggle and confirm settings before applying them to a new turn."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-tests--persistent-client))
           (model (agent-shell-codex-app-server--find-model client))
           sent failures stops)
      (map-put! client :available-models
                (list (cons '(availableAccessPrograms (cyber "standard" "daybreakRed" "daybreakBlue"))
                            model)))
      (setq-local agent-shell--state (list (cons :client client) (cons :session '((:id . "thread")))))
      ;; Simulate an already running client after a reload.
      (setq client (assq-delete-all :daybreak (assq-delete-all :daybreak-pending client)))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--ensure-started) #'ignore)
                ((symbol-function 'agent-shell-codex-app-server--write-message)
                 (lambda (_ message) (push message sent))))
        (cl-labels
            ((submit (text)
               (agent-shell-codex-app-server-send-request
                :client client
                :request (acp-make-session-prompt-request
                          :session-id "thread" :prompt `(((type . "text") (text . ,text))))
                :on-success (lambda (reply) (push (map-elt reply 'stopReason) stops))
                :on-failure (lambda (err _raw) (push (map-elt err 'message) failures))))
             (reply (thread)
               (agent-shell-codex-app-server--handle-response
                client `((id . ,(map-elt (car sent) 'id)) (result (thread . ,thread)))))
             (respond (enabled)
               (reply `((id . "thread") (daybreakEnabled . ,enabled)))))
          (submit "/DAYBREAK ")
          (should (equal (map-elt (car sent) 'method) "thread/read"))
          (should (eq :json-false (map-nested-elt (car sent) '(params includeTurns))))
          (respond nil)
          (should (equal (map-elt (car sent) 'method) "thread/metadata/update"))
          (should (equal (map-elt (car sent) 'params) '((threadId . "thread") (daybreakEnabled . t))))
          (should-not stops)
          (submit "/daybreak")
          (submit "Concurrent prompt")
          (should (= (length failures) 2))
          (should (= (length sent) 2))
          (respond t)
          (should (equal stops '("end_turn")))
          (should-not (map-elt client :daybreak-pending))
          (submit "Hello")
          (should (equal (map-elt (car sent) 'method) "turn/start"))
          (should (equal "daybreakBlue" (map-nested-elt (car sent) '(params cyberAccessProgram))))
          (should (equal "high" (map-nested-elt (car sent) '(params effort))))
          (should (equal "ordinary" (map-nested-elt (car sent) '(params model))))
          (agent-shell-codex-app-server--handle-response
           client `((id . ,(map-elt (car sent) 'id)) (error (message . "No live model"))))
          (submit "/daybreak status")
          (respond t)
          (submit "/daybreak on")
          (respond t)
          (should (= 5 (length sent)))
          (submit "/daybreak off")
          (respond t)
          (should (string-match-p "\"daybreakEnabled\":false" (json-encode (car sent))))
          (respond nil)
          (submit "Again")
          (should (equal "standard" (map-nested-elt (car sent) '(params cyberAccessProgram))))
          (should (= 4 (length stops))))))))

(ert-deftest agent-shell-codex-app-server-daybreak-capabilities ()
  "Resume restores the thread setting and model changes recheck eligibility."
  (let ((client (agent-shell-codex-app-server-tests--persistent-client)))
    (map-put! client :available-models
              '(((model . "dual") (availableAccessPrograms (cyber "standard" "daybreakRed")))
                ((model . "required") (availableAccessPrograms (cyber "daybreakBlue")))
                ((model . "other") (availableAccessPrograms (cyber "standard")))
                ((model . "restricted") (availableAccessPrograms (cyber "standard" "daybreakBlue")
                                                                (daybreakAvailability . "enrollmentRequired")))))
    (cl-labels ((program (model)
                  (map-put! client :current-model-id model)
                  (agent-shell-codex-app-server--daybreak-program client (map-elt client :daybreak))))
      (agent-shell-codex-app-server--session-response
       client '((thread (id . "resumed") (daybreakEnabled . t)) (model . "dual")))
      (should (equal (program "dual") "daybreakRed"))
      (dolist (model '("other" "restricted" "unknown"))
        (should-error (program model) :type 'user-error))
      (agent-shell-codex-app-server--session-response
       client '((thread (id . "new") (daybreakEnabled . nil)) (model . "dual")))
      (should (equal (program "dual") "standard"))
      (should (equal (program "required") "daybreakBlue"))
      (should-not (program "unknown"))
      (agent-shell-codex-app-server--session-response client '((thread (id . "legacy"))))
      (should-not (program "dual")))))

(ert-deftest agent-shell-codex-app-server-daybreak-saved-state ()
  "Check unavailable, ephemeral, stale and unconfirmed settings."
  (with-temp-buffer
    (let ((client (agent-shell-codex-app-server-tests--persistent-client))
          requests failures success)
      (setq-local agent-shell--state (list (cons :client client) (cons :session '((:id . "thread")))))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args) (push args requests))))
        (cl-labels ((toggle ()
                      (agent-shell-codex-app-server--daybreak
                       client 'daybreak nil (lambda (_) (push t success))
                       (lambda (err _) (push err failures))))
                    (reply (thread)
                      (funcall (plist-get (car requests) :on-success) `((thread . ,thread)))))
          (toggle)
          (reply '((id . "thread") (daybreakEnabled . nil)))
          (should (= 1 (length requests)))
          (map-put! client :available-models
                    '(((model . "ordinary") (availableAccessPrograms (cyber "standard" "daybreakBlue")))))
          (toggle)
          (reply '((id . "thread")))
          (toggle)
          (reply '((id . "thread") (daybreakEnabled . nil)))
          (reply '((id . "other") (daybreakEnabled . t)))
          (should-not (eq 'on (map-elt client :daybreak)))
          (toggle)
          (reply '((id . "thread") (daybreakEnabled . nil)))
          (funcall (plist-get (car requests) :on-failure) '((message . "Denied")) nil)
          (should (= 4 (length failures)))
          (should-not success)
          (toggle)
          (reply '((id . "thread") (ephemeral . t)))
          (should (eq (map-elt client :daybreak) 'on))
          (should (= 7 (length requests)))
          (toggle)
          (map-put! agent-shell--state :client nil)
          (reply '((id . "thread") (daybreakEnabled . t)))
          (should (= 5 (length failures)))
          (should-not (map-elt client :daybreak-pending))
          (should (= 1 (length success))))))))

(ert-deftest agent-shell-codex-app-server-thread-goal ()
  "The local goal command and its controls send only thread goal requests."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-tests--persistent-client))
           (saved '((threadId . "thread") (objective . "Fix tests") (status . "paused")
                    (tokensUsed . 5) (timeUsedSeconds . 7)))
           requests stop view
           (reply (lambda (goal)
                    (agent-shell-codex-app-server--handle-response
                     client `((id . ,(map-elt (car requests) 'id)) (result (goal . ,goal)))))))
      (setq-local agent-shell--state (list (cons :client client) (cons :session '((:id . "thread")))))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p) (lambda (_) t))
                ((symbol-function 'agent-shell-codex-app-server--ensure-started) #'ignore)
                ((symbol-function 'agent-shell-codex-app-server--write-message)
                 (lambda (_ message) (push message requests)))
                ((symbol-function 'display-buffer) (lambda (buffer &rest _) (setq view buffer))))
        (agent-shell-codex-app-server-send-request
         :client client
         :request (acp-make-session-prompt-request
                   :session-id "thread" :prompt '(((type . "text") (text . "/thread-goal"))))
         :on-success (lambda (result) (setq stop (map-elt result 'stopReason))))
        (should (equal stop "end_turn"))
        (should (equal (map-elt (car requests) 'params) '((threadId . "thread"))))
        (funcall reply nil)
        (with-current-buffer view
          (should (derived-mode-p 'agent-shell-codex-app-server-goal-mode))
          (should (string-match-p "No saved goal" (buffer-string)))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " Fix tests ")))
            (call-interactively (key-binding (kbd "s"))))
          (should (equal (map-elt (car requests) 'params)
                         '((threadId . "thread") (origin . "user")
                           (objective . "Fix tests") (status . "paused"))))
          (should-error (agent-shell-codex-app-server--goal-action 'start) :type 'user-error)
          (funcall reply saved)
          (should (string-match-p "5 / unlimited tokens" (buffer-string)))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "0")))
            (should-error (agent-shell-codex-app-server--goal-action 'budget) :type 'user-error))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "40")))
            (agent-shell-codex-app-server--goal-action 'budget))
          (should (equal (map-nested-elt (car requests) '(params tokenBudget)) 40))
          (funcall reply (cons '(tokenBudget . 40) saved))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
            (agent-shell-codex-app-server--goal-action 'budget))
          (should (string-match-p "\"tokenBudget\":null" (json-encode (car requests))))
          (funcall reply saved)
          (agent-shell-codex-app-server--goal-action 'start)
          (should (equal (map-elt (car requests) 'params)
                         '((threadId . "thread") (origin . "user") (status . "active"))))
          (funcall reply (map-insert saved 'status "active"))
          (agent-shell-codex-app-server--goal-action 'pause)
          (should (equal (map-nested-elt (car requests) '(params status)) "paused"))
          (funcall reply saved)
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Updated")))
            (agent-shell-codex-app-server--goal-action 'edit))
          (should (equal (map-nested-elt (car requests) '(params status)) "paused"))
          (should-not (assq 'tokenBudget (map-elt (car requests) 'params)))
          (funcall reply (map-insert saved 'objective "Updated"))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (agent-shell-codex-app-server--goal-action 'clear))
          (should (equal (map-elt (car requests) 'params) '((threadId . "thread") (origin . "user"))))
          (funcall reply nil)
          (should (string-match-p "No saved goal" (buffer-string))))
        (should (equal (mapcar (lambda (r) (map-elt r 'method)) (reverse requests))
                       '("thread/goal/get" "thread/goal/set" "thread/goal/set" "thread/goal/set"
                         "thread/goal/set" "thread/goal/set" "thread/goal/set" "thread/goal/clear")))
        (should (equal "high" (map-elt client :reasoning-effort)))
        (agent-shell-codex-app-server--close-goal)
        (should-not (buffer-live-p view))))))

(ert-deftest agent-shell-codex-app-server-goal-notifications ()
  "A late snapshot, another thread or a stale view cannot change a goal."
  (with-temp-buffer
    (let* ((shell (current-buffer))
           (client (agent-shell-codex-app-server-tests--persistent-client))
           (update '((method . "thread/goal/updated")
                     (params (threadId . "thread") (goal (threadId . "thread")
                                                        (status . "blocked") (objective . "Ship")))))
           (clear (lambda (id)
                    (agent-shell-codex-app-server--handle-notification
                     client `((method . "thread/goal/cleared") (params (threadId . ,id))))))
           requests)
      (setq-local agent-shell--state (list (cons :client client) (cons :session '((:id . "thread")))))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p) (lambda (_) t))
                ((symbol-function 'agent-shell-codex-app-server--ensure-started) #'ignore)
                ((symbol-function 'agent-shell-codex-app-server--write-message)
                 (lambda (_ message) (push message requests)))
                ((symbol-function 'display-buffer) #'ignore))
        (agent-shell-codex-app-server-goal)
        (with-current-buffer agent-shell-codex-app-server--goal-buffer
          (agent-shell-codex-app-server--handle-notification client update)
          (funcall clear "other-thread")
          (agent-shell-codex-app-server--handle-response
           client `((id . ,(map-elt (car requests) 'id)) (result (goal . nil))))
          (should (string-match-p "Blocked" (buffer-string)))
          (should (string-match-p "Ship" (buffer-string)))
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _) (funcall clear "thread") "Other")))
            (should-error (agent-shell-codex-app-server--goal-action 'edit) :type 'user-error))
          (should (string-match-p "No saved goal" (buffer-string)))
          (should (= (length requests) 1))
          (cl-letf (((symbol-function 'agent-shell-codex-app-server--write-message)
                     (lambda (&rest _) (error "Write failed"))))
            (agent-shell-codex-app-server--goal-action 'refresh))
          (should (string-match-p "Write failed" (buffer-string)))
          (should (zerop (hash-table-count (map-elt client :pending-requests))))
          (agent-shell-codex-app-server--goal-action 'refresh)
          (agent-shell-codex-app-server--handle-response
           client `((id . ,(map-elt (car requests) 'id)) (error (message . "Goals disabled"))))
          (should (string-match-p "Goals disabled" (buffer-string)))
          (with-current-buffer shell (map-put! agent-shell--state :client nil))
          (should-error (agent-shell-codex-app-server--goal-action 'refresh) :type 'user-error)
          (should (= (length requests) 2)))
        (agent-shell-codex-app-server--close-goal)))))

(ert-deftest agent-shell-codex-app-server-persistent-toggle ()
  "Pick a supported model atomically and restore the earlier effort once."
  (dolist (notification-first '(nil t))
    (with-temp-buffer
      (let* ((client (agent-shell-codex-app-server-tests--persistent-client))
             (agent-shell--state
              `((:client . ,client)
                (:session . ((:model-id . "ordinary") (:mode-id . nil) (:models) (:modes)))))
             (notification
              '((method . "thread/settings/updated")
                (params . ((threadId . "thread")
                           (threadSettings . ((model . "capable") (effort . "persistent")))))))
             (submit (lambda (text)
                       (acp-make-session-prompt-request
                        :session-id "thread" :prompt (list (list '(type . "text") (cons 'text text))))))
             requests responses)
        (agent-shell-codex-app-server--synchronize-models client)
        (should (equal (mapcar (lambda (m) (map-elt m :id))
                               (map-nested-elt agent-shell--state '(:session :modes)))
                       '("reasoning:high")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt choices &rest _)
                     (should (string-prefix-p (format "[Codex · %s] " (buffer-name)) prompt))
                     (should (equal choices '("capable"))) "capable"))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args) (push args requests))))
          (agent-shell-codex-app-server-send-request
           :client client :request (funcall submit "/persistent ")
           :on-success (lambda (result) (push result responses)))
          (should-not responses)
          (should (equal (map-elt client :current-model-id) "ordinary"))
          (should (equal (plist-get (car requests) :method) "thread/settings/update"))
          (should (equal (plist-get (car requests) :params)
                         '((threadId . "thread") (model . "capable") (effort . "persistent"))))
          (when notification-first
            (agent-shell-codex-app-server--handle-notification client notification))
          (funcall (plist-get (car requests) :on-success) nil)
          (unless notification-first
            (agent-shell-codex-app-server--handle-notification client notification))
          (should (equal responses '(((stopReason . "end_turn")))))
          (should (equal (map-nested-elt agent-shell--state '(:session :model-id)) "capable"))
          (should (equal (map-nested-elt agent-shell--state '(:session :mode-id))
                         "reasoning:persistent"))
          (agent-shell-codex-app-server-send-request
           :client client :request (funcall submit "/goal")
           :on-success (lambda (result) (push result responses)))
          (should (= 2 (length responses)))
          (should (= 1 (length requests)))
          (agent-shell-codex-app-server-send-request
           :client client :request (funcall submit "work"))
          (should (equal (plist-get (car requests) :method) "turn/start"))
          (should (equal (map-elt (plist-get (car requests) :params) 'effort) "persistent"))
          (agent-shell-codex-app-server-send-request
           :client client :request (funcall submit "/persistent"))
          (should (equal (plist-get (car requests) :params)
                         '((threadId . "thread") (effort . "high"))))
          (funcall (plist-get (car requests) :on-success) nil)
          (should (equal (map-elt client :reasoning-effort) "high")))))))

(ert-deftest agent-shell-codex-app-server-queue-keeps-commands-separate ()
  "Merge adjacent tasks without ever appending them to local commands."
  (require 'agent-shell)
  (with-temp-buffer
    (let* ((major-mode 'agent-shell-mode)
           (agent-shell-persistent-prompt-enabled nil)
           (agent-shell-prompt-queue-merge t)
           (client (agent-shell-codex-app-server-tests--persistent-client))
           (agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           submitted)
      (map-put! agent-shell--state :client client)
      (map-put! agent-shell--state :pending-prompts
                '("one" "two" "/persistent " "/GOAL" "/daybreak" "/daybreak status" "three" "/goal with text"))
      (cl-letf (((symbol-function 'agent-shell--insert-to-shell-buffer)
                 (lambda (&rest args) (push (plist-get args :text) submitted))))
        (dotimes (_ 6) (agent-shell--prompt-queue-process-next)))
      (should-not (map-elt agent-shell--state :pending-prompts))
      (should (equal (nreverse submitted)
                     '("one\n\ntwo" "/persistent " "/GOAL" "/daybreak" "/daybreak status" "three\n\n/goal with text"))))))

(ert-deftest agent-shell-codex-app-server-first-command-does-not-name-session ()
  "Only an actual prompt should supply the session title."
  (require 'agent-shell)
  (with-temp-buffer
    (let* ((major-mode 'agent-shell-mode)
           (agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (agent-shell-show-busy-indicator nil)
           (agent-shell--transcript-file nil))
      (map-put! agent-shell--state :client (agent-shell-codex-app-server-tests--persistent-client))
      (map-put! agent-shell--state :session (list (cons :id "thread") (cons :title nil)))
      (cl-letf (((symbol-function 'agent-shell--send-request) #'ignore)
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
        (agent-shell--send-command :prompt "/goal" :shell-buffer (current-buffer))
        (should-not (map-nested-elt agent-shell--state '(:session :title)))
        (agent-shell--send-command :prompt "Build" :shell-buffer (current-buffer))
        (should (equal (map-nested-elt agent-shell--state '(:session :title)) "Build"))))))

(ert-deftest agent-shell-codex-app-server-persistent-cancel-and-unsupported ()
  "Cancellation and missing catalog support never start a model turn."
  (let ((client (agent-shell-codex-app-server-tests--persistent-client))
        failures stops requests)
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil)))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args) (push args requests))))
      (dolist (command '("/persistent" "/GOAL"))
        (agent-shell-codex-app-server-send-request
         :client client
         :request (acp-make-session-prompt-request
                   :session-id "thread" :prompt `(((type . "text") (text . ,command))))
         :on-success (lambda (reply) (push (map-elt reply 'stopReason) stops))
         :on-failure (lambda (err _raw) (push err failures)))
        (map-put! client :available-models nil))
      (should (equal stops '("cancelled")))
      (should (= 1 (length failures)))
      (should-not requests)
      (should (equal (map-elt client :reasoning-effort) "high"))
      (agent-shell-codex-app-server-send-request
       :client client
       :request (acp-make-session-prompt-request
                 :session-id "thread" :prompt '(((type . "text") (text . "/goal fix this")))))
      (should (equal (plist-get (car requests) :method) "turn/start"))
      (should (equal (map-elt (seq-first (map-elt (plist-get (car requests) :params) 'input))
                              'text)
                     "/goal fix this")))))

(ert-deftest agent-shell-codex-app-server-live-effort-is-turn-scoped ()
  "Changing a running turn uses its own model and leaves the next turn alone."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-tests--persistent-client))
           (agent-shell--state `((:client . ,client)))
           request)
      (map-put! client :pending-prompt '((:turn-id . "running") (:model . "capable")))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p)
                 (lambda (_) t))
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (should (member "persistent" choices)) "persistent"))
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args) (setq request args))))
        (agent-shell-codex-app-server-set-turn-effort)
        (should (equal (plist-get request :method) "turn/settings/update"))
        (should (equal (plist-get request :params)
                       '((threadId . "thread") (turnId . "running") (effort . "persistent"))))
        (funcall (plist-get request :on-success) '((status . "applied")))
        (should (equal (map-elt client :reasoning-effort) "high"))
        (should (equal (map-elt client :current-model-id) "ordinary"))))))

(ert-deftest agent-shell-codex-app-server-context-compaction-activity ()
  "Long turns expose automatic compaction as one completed activity."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")) updates)
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client :on-notification
     (lambda (event) (push (map-nested-elt event '(params update)) updates)))
    (dolist (method '("item/started" "item/completed"))
      (agent-shell-codex-app-server--handle-notification
       client `((method . ,method)
                (params . ((item . ((type . "contextCompaction") (id . "compact"))))))))
    (should (equal (mapcar (lambda (update) (map-elt update 'status)) updates)
                   '("completed" "in_progress")))
    (should (equal (map-elt (car updates) 'title) "Compact context"))
    (should-not (gethash "compact" (map-elt client :tool-items)))))

(ert-deftest agent-shell-codex-app-server-session-set-mode-updates-reasoning-effort ()
  "Session mode changes should persist the reasoning effort with app-server."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         request-args
         response)
    (map-put! client :available-models
              '(((id . "model-1")
                 (model . "gpt-5.4")
                 (displayName . "GPT-5.4")
                 (supportedReasoningEfforts . (((reasoningEffort . "low")
                                                (description . "Faster"))
                                               ((reasoningEffort . "medium")
                                                (description . "Balanced"))
                                               ((reasoningEffort . "high")
                                                (description . "Deeper"))))
                 (defaultReasoningEffort . "medium")
                 (isDefault . t))))
    (map-put! client :current-model-id "gpt-5.4")
    (map-put! client :thread-id "thread-1")
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq request-args args))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "session/set_mode")
                  (:params . ((sessionId . "thread-1")
                              (modeId . "reasoning:high"))))
       :on-success (lambda (result)
                     (setq response result))))
    (should (equal (plist-get request-args :method) "thread/settings/update"))
    (should (equal (plist-get request-args :params)
                   '((threadId . "thread-1")
                     (effort . "high"))))
    (should-not (equal (map-elt client :reasoning-effort) "high"))
    (funcall (plist-get request-args :on-success) '())
    (should (equal (map-elt client :reasoning-effort) "high"))
    (should (equal (map-elt response 'modeId) "reasoning:high"))))

(ert-deftest agent-shell-codex-app-server-session-set-mode-rejects-unsupported-effort ()
  "Session mode changes should fail when the current model does not support the effort."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         delivered-error)
    (map-put! client :available-models
              '(((id . "model-1")
                 (model . "gpt-5.4-mini")
                 (displayName . "GPT-5.4 Mini")
                 (supportedReasoningEfforts . (((reasoningEffort . "low")
                                                (description . "Faster"))
                                               ((reasoningEffort . "medium")
                                                (description . "Balanced"))))
                 (defaultReasoningEffort . "low")
                 (isDefault . t))))
    (map-put! client :current-model-id "gpt-5.4-mini")
    (agent-shell-codex-app-server-send-request
     :client client
     :request '((:method . "session/set_mode")
                (:params . ((modeId . "reasoning:xhigh"))))
     :on-failure (lambda (error _raw)
                   (setq delivered-error error)))
    (should (string-match-p "not supported"
                            (map-elt delivered-error 'message)))
    (should-not (equal (map-elt client :reasoning-effort) "xhigh"))))

(ert-deftest agent-shell-codex-app-server-session-set-model-adjusts-invalid-effort ()
  "Model changes should persist a compatible reasoning effort with app-server."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         notifications
         request-args
         response)
    (map-put! client :available-models
              '(((id . "model-1")
                 (model . "gpt-5.4")
                 (displayName . "GPT-5.4")
                 (supportedReasoningEfforts . (((reasoningEffort . "medium")
                                                (description . "Balanced"))
                                               ((reasoningEffort . "high")
                                                (description . "Deeper"))))
                 (defaultReasoningEffort . "medium")
                 (isDefault . t))
                ((id . "model-2")
                 (model . "gpt-5.4-mini")
                 (displayName . "GPT-5.4 Mini")
                 (supportedReasoningEfforts . (((reasoningEffort . "low")
                                                (description . "Faster"))
                                               ((reasoningEffort . "medium")
                                                (description . "Balanced"))))
                 (defaultReasoningEffort . "low")
                 (isDefault . nil))))
    (map-put! client :current-model-id "gpt-5.4")
    (map-put! client :reasoning-effort "high")
    (map-put! client :thread-id "thread-1")
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq request-args args))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "session/set_model")
                  (:params . ((sessionId . "thread-1")
                              (modelId . "gpt-5.4-mini"))))
       :on-success (lambda (result)
                     (setq response result))))
    (should (equal (plist-get request-args :method) "thread/settings/update"))
    (should (equal (plist-get request-args :params)
                   '((threadId . "thread-1")
                     (model . "gpt-5.4-mini")
                     (effort . "low"))))
    (should (equal (map-elt client :current-model-id) "gpt-5.4"))
    (should (equal (map-elt client :reasoning-effort) "high"))
    (funcall (plist-get request-args :on-success) '())
    (should (equal (map-elt response 'modelId) "gpt-5.4-mini"))
    (should (equal (map-elt client :current-model-id) "gpt-5.4-mini"))
    (should (equal (map-elt client :reasoning-effort) "low"))
    (should (equal (map-nested-elt (car notifications)
                                   '(params update currentModeId))
                   "reasoning:low"))))

(ert-deftest agent-shell-codex-app-server-thread-settings-update-syncs-client ()
  "Server thread settings should authoritatively update the adapter state."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         notification)
    (map-put! client :thread-id "thread-1")
    (map-put! client :current-model-id "gpt-5.4")
    (map-put! client :reasoning-effort "medium")
    (agent-shell-codex-app-server-subscribe-to-notifications
     :client client
     :on-notification (lambda (update)
                        (setq notification update)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "thread/settings/updated")
       (params . ((threadId . "thread-1")
                  (threadSettings . ((model . "gpt-5.4-mini")
                                     (effort . "low")))))))
    (should (equal (map-elt client :current-model-id) "gpt-5.4-mini"))
    (should (equal (map-elt client :reasoning-effort) "low"))
    (should (equal (map-nested-elt notification
                                   '(params update currentModeId))
                   "reasoning:low"))))

(ert-deftest agent-shell-codex-app-server-ignores-other-thread-settings ()
  "Settings notifications for another loaded thread should be ignored."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (map-put! client :thread-id "thread-1")
    (map-put! client :current-model-id "gpt-5.4")
    (map-put! client :reasoning-effort "medium")
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "thread/settings/updated")
       (params . ((threadId . "thread-old")
                  (threadSettings . ((model . "gpt-5.4-mini")
                                     (effort . "low")))))))
    (should (equal (map-elt client :current-model-id) "gpt-5.4"))
    (should (equal (map-elt client :reasoning-effort) "medium"))))

(ert-deftest agent-shell-codex-app-server-records-mcp-server-startup-status ()
  "MCP startup notifications should retain the latest server status."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (map-put! client :thread-id "thread-1")
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "mcpServer/startupStatus/updated")
       (params . ((threadId . "thread-1")
                  (name . "playwright")
                  (status . "starting")))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "mcpServer/startupStatus/updated")
       (params . ((threadId . "thread-1")
                  (name . "playwright")
                  (status . "ready")))))
    (should (equal (map-elt (map-elt client :mcp-server-statuses) "playwright")
                   '((:status . "ready")
                     (:error)
                     (:failure-reason))))))

(ert-deftest agent-shell-codex-app-server-reports-mcp-server-startup-failures ()
  "Failed MCP startup notifications should appear in the notices UI."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (map-put! client :thread-id "thread-1")
    (agent-shell-codex-app-server-subscribe-to-errors
     :client client
     :on-error (lambda (error)
                 (setq delivered error)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "mcpServer/startupStatus/updated")
       (params . ((threadId . "thread-1")
                  (name . "playwright")
                  (status . "failed")
                  (error . "Could not find Chromium")
                  (failureReason . "startupTimeout")))))
    (should (equal (map-elt delivered 'message)
                   "MCP server playwright failed to start: Could not find Chromium"))
    (should (equal (map-elt (map-elt client :mcp-server-statuses) "playwright")
                   '((:status . "failed")
                     (:error . "Could not find Chromium")
                     (:failure-reason . "startupTimeout"))))))

(ert-deftest agent-shell-codex-app-server-ignores-other-thread-mcp-server-status ()
  "MCP startup state for another loaded thread should be ignored."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        delivered)
    (map-put! client :thread-id "thread-1")
    (agent-shell-codex-app-server-subscribe-to-errors
     :client client
     :on-error (lambda (error)
                 (setq delivered error)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "mcpServer/startupStatus/updated")
       (params . ((threadId . "thread-old")
                  (name . "playwright")
                  (status . "failed")
                  (error . "Should be ignored")))))
    (should-not (map-elt client :mcp-server-statuses))
    (should-not delivered)))

(ert-deftest agent-shell-codex-app-server-rejected-model-update-keeps-settings ()
  "A rejected settings request should leave the adapter state unchanged."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         failure-callback
         delivered-error)
    (map-put! client :thread-id "thread-1")
    (map-put! client :current-model-id "gpt-5.4")
    (map-put! client :reasoning-effort "high")
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq failure-callback (plist-get args :on-failure)))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "session/set_model")
                  (:params . ((sessionId . "thread-1")
                              (modelId . "gpt-5.4-mini"))))
       :on-failure (lambda (error _raw)
                     (setq delivered-error error))))
    (funcall failure-callback '((message . "Rejected")) nil)
    (should delivered-error)
    (should (equal (map-elt client :current-model-id) "gpt-5.4"))
    (should (equal (map-elt client :reasoning-effort) "high"))))

(ert-deftest agent-shell-codex-app-server-model-update-keeps-active-turn ()
  "Changing next-turn settings should not mutate active-turn tracking."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         request-args)
    (map-put! client :thread-id "thread-1")
    (map-put! client :active-turn-id "turn-1")
    (map-put! client :current-model-id "gpt-5.4")
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq request-args args))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "session/set_model")
                  (:params . ((sessionId . "thread-1")
                              (modelId . "gpt-5.4-mini"))))))
    (should (equal (plist-get request-args :method) "thread/settings/update"))
    (should (equal (map-elt client :active-turn-id) "turn-1"))))

(ert-deftest agent-shell-codex-app-server-collects-structured-user-input ()
  "User-input requests should return option and free-form answers."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         prompts
         response-id
         response-result
         (request
          (list (cons 'method "item/tool/requestUserInput")
                (cons 'id 91)
                (cons 'params
                      (list (cons 'threadId "thr-1")
                            (cons 'turnId "turn-1")
                            (cons 'itemId "call-1")
                            (cons 'questions
                                  (list
                                   (list (cons 'id "target")
                                         (cons 'question "Which target?")
                                         (cons 'header "Target")
                                         (cons 'isOther t)
                                         (cons 'options
                                               '(((label . "Core")
                                                  (description . "Inspect core"))
                                                 ((label . "TUI")
                                                  (description . "Inspect TUI")))))
                                   (list (cons 'id "details")
                                         (cons 'question "Anything else?")
                                         (cons 'header "Details")
                                         (cons 'isOther t)
                                         (cons 'options '())))))))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest args)
                 (push (car args) prompts)
                 "TUI"))
              ((symbol-function 'read-string)
               (lambda (prompt &rest _args)
                 (push prompt prompts)
                 "include snapshots"))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq response-id (plist-get args :request-id)
                       response-result (plist-get args :result)))))
      (agent-shell-codex-app-server--route-message
       client
       request))
    (should (= response-id 91))
    (should (equal (map-nested-elt response-result '(answers "target" answers))
                   '("TUI")))
    (should (equal (map-nested-elt response-result '(answers "details" answers))
                   '("user_note: include snapshots")))
    (should (equal (nreverse prompts)
                   '("[Codex] Target: Which target? " "[Codex] Details: Anything else? ")))))

(ert-deftest agent-shell-codex-app-server-user-input-supports-other-and-secret ()
  "User-input prompts should support free-form and masked answers."
  (let ((params '((questions . (((id . "target")
                                 (header . "Target")
                                 (question . "Which target?")
                                 (isOther . t)
                                 (options . (((label . "Core")
                                              (description . "Inspect core")))))
                                ((id . "token")
                                 (header . "Token")
                                 (question . "API token?")
                                 (isSecret . t))))))
        (answers '("Other (free-form)" "custom target" "token-value"))
        read-passwd-called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (pop answers)))
              ((symbol-function 'read-string)
               (lambda (&rest _args)
                 (pop answers)))
              ((symbol-function 'read-passwd)
               (lambda (&rest _args)
                 (setq read-passwd-called t)
                 (pop answers))))
      (let ((result
             (agent-shell-codex-app-server--collect-user-input-answers params)))
        (should (equal (map-nested-elt result '(answers "target" answers))
                       '("user_note: custom target")))
        (should (equal (map-nested-elt result '(answers "token" answers))
                       '("user_note: token-value")))
        (should read-passwd-called)))))

(ert-deftest agent-shell-codex-app-server-blocking-input-identifies-sender ()
  "The originating session labels both blocking questions and MCP fields."
  (with-temp-buffer
    (rename-buffer "Codex @ one / deploy" t)
    (let ((client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer (current-buffer)))
          (prefix (format "[%s] " (buffer-name)))
          prompts)
      (with-temp-buffer
        (cl-letf (((symbol-function 'read-string)
                   (lambda (prompt &rest _) (push prompt prompts) "yes"))
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-response) #'ignore))
          (agent-shell-codex-app-server--handle-user-input-request
           client '((id . 1) (params (questions . (((id . "a") (question . "Ready?")))))))
          (agent-shell-codex-app-server--handle-mcp-form-request
           client '((id . 2) (params (serverName . "docs")
                                     (requestedSchema (properties (name (type . "string")))))))))
      (should (equal (cadr prompts) (concat prefix "Ready? ")))
      (should (string-prefix-p (concat prefix "[docs] name") (car prompts))))))

(ert-deftest agent-shell-codex-app-server-empty-choice-is-unanswered ()
  "Submitting no option answers nothing, rather than an empty string."
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
    (should (equal (agent-shell-codex-app-server--collect-user-input-answers
                    '((questions ((id . "q") (question . "Which?") (options ((label . "A")))))))
                   '((answers ("q" (answers . []))))))))

(ert-deftest agent-shell-codex-app-server-mcp-choices-may-contain-commas ()
  "Several choices can be picked when their labels contain commas."
  (let ((unread-command-events nil) separator)
    (cl-letf (((symbol-function 'completing-read-multiple)
               (lambda (&rest _)
                 (setq separator crm-separator)
                 (split-string "Paris, France; Rome, Italy" crm-separator t))))
      (should (equal (agent-shell-codex-app-server--read-mcp-form-array
                      "Cities: " '((type . "array")
                                   (items (enum "Paris, France" "Rome, Italy")))
                      t)
                     ["Paris, France" "Rome, Italy"])))
    (should-not (string-match-p separator "Paris, France"))))

(ert-deftest agent-shell-codex-app-server-user-input-quit-interrupts-turn ()
  "Quitting a user-input prompt should interrupt the active turn."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        interrupted
        responded)
    (cl-letf (((symbol-function
                'agent-shell-codex-app-server--collect-user-input-answers)
               (lambda (_params)
                 (signal 'quit nil)))
              ((symbol-function 'agent-shell-codex-app-server-interrupt)
               (lambda (_client)
                 (setq interrupted t)))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest _args)
                 (setq responded t))))
      (agent-shell-codex-app-server--handle-user-input-request
       client
       '((id . 92)
         (params . ((questions . nil))))))
    (should interrupted)
    (should-not responded)))

(ert-deftest agent-shell-codex-app-server-user-input-auto-resolves-empty ()
  "Timed-out user-input requests should return an empty answers object."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        response-result)
    (cl-letf (((symbol-function
                'agent-shell-codex-app-server--collect-user-input-answers)
               (lambda (_params)
                 agent-shell-codex-app-server--auto-resolved))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq response-result (plist-get args :result)))))
      (agent-shell-codex-app-server--handle-user-input-request
       client
       '((id . 93)
         (params . ((autoResolutionMs . 60000)
                    (questions . nil))))))
    (should (hash-table-p (map-elt response-result 'answers)))
    (should (zerop (hash-table-count (map-elt response-result 'answers))))))

(ert-deftest agent-shell-codex-app-server-blocking-user-input-ignores-timeout ()
  "Only explicitly non-blocking user input should auto-resolve."
  (should-not
   (agent-shell-codex-app-server--user-input-timeout-ms
    '((isBlocking . t)
      (autoResolutionMs . 60000))))
  (should
   (= (agent-shell-codex-app-server--user-input-timeout-ms
       '((isBlocking . nil)
         (autoResolutionMs . 60000)))
      60000))
  (should
   (= (agent-shell-codex-app-server--user-input-timeout-ms
       '((isBlocking . nil)))
      agent-shell-codex-app-server--user-input-timeout))
  (should-not
   (agent-shell-codex-app-server--user-input-timeout-ms
    '((autoResolutionMs . 60000)))))

(ert-deftest agent-shell-codex-app-server-reports-cache-write-tokens ()
  "Prompt responses should include current cache-write token usage."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (map-put! client :latest-token-usage
              '((total . ((totalTokens . 20)
                          (inputTokens . 10)
                          (outputTokens . 5)
                          (reasoningOutputTokens . 2)
                          (cachedInputTokens . 4)
                          (cacheWriteInputTokens . 3)))))
    (should (= (map-nested-elt
                (agent-shell-codex-app-server--prompt-response
                 client '((status . "completed")))
                '(usage cachedWriteTokens))
               3))))

(ert-deftest agent-shell-codex-app-server-answers-current-time-requests ()
  "Current-time requests should receive whole Unix seconds."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        response-id
        response-result)
    (cl-letf (((symbol-function 'float-time)
               (lambda (&optional _time) 1234.75))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-response)
               (lambda (&rest args)
                 (setq response-id (plist-get args :request-id)
                       response-result (plist-get args :result)))))
      (agent-shell-codex-app-server--route-message
       client
       '((method . "currentTime/read")
         (id . 92)
         (params . ((threadId . "thread-1"))))))
    (should (= response-id 92))
    (should (= (map-elt response-result 'currentTimeAt) 1234))))

(ert-deftest agent-shell-codex-app-server-ignores-stale-turn-completion ()
  "A late completion for an older turn should not resolve the current prompt."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         current-result)
    (map-put! client :active-turn-id "turn-2")
    (map-put! client :pending-prompt
              `((:turn-id . "turn-2")
                (:buffer . ,(current-buffer))
                (:on-success . ,(lambda (result)
                                  (setq current-result result)))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-1")
                           (status . "completed")))))))
    (should (equal (map-elt client :active-turn-id) "turn-2"))
    (should (map-elt client :pending-prompt))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-2")
                           (status . "completed")))))))
    (should (equal (map-elt current-result 'stopReason) "end_turn"))
    (should-not (map-elt client :active-turn-id))
    (should-not (map-elt client :pending-prompt))))

(ert-deftest agent-shell-codex-app-server-turn-completion-clears-tool-state ()
  "Turn completion should release provider-side tool translation state."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (puthash "tool-1" '((:status . "in_progress"))
             (map-elt client :tool-items))
    (puthash "tool-1" "complete output"
             (map-elt client :tool-outputs))
    (puthash "tool-2" '("partial output")
             (map-elt client :tool-output-chunks))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-1")
                           (status . "completed")))))))
    (should (zerop (hash-table-count (map-elt client :tool-items))))
    (should (zerop (hash-table-count (map-elt client :tool-outputs))))
    (should (zerop (hash-table-count (map-elt client :tool-output-chunks))))))

(ert-deftest agent-shell-codex-app-server-interrupt-resolves-pending-prompt ()
  "Interrupt should finish the current prompt locally and interrupt remotely."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         interrupted-turn-id
         prompt-result
         cancelled-timer)
    (map-put! client :thread-id "thread-1")
    (map-put! client :process t)
    (map-put! client :tool-output-flush-timer 'fake-tool-output-timer)
    (puthash "tool-1" '((:status . "in_progress"))
             (map-elt client :tool-items))
    (puthash "tool-1" "partial output"
             (map-elt client :tool-outputs))
    (puthash "tool-1" t (map-elt client :pending-tool-output-items))
    (puthash "tool-1" '("partial output") (map-elt client :tool-output-chunks))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'cancel-timer)
               (lambda (timer)
                 (setq cancelled-timer timer)))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (setq interrupted-turn-id (map-elt (plist-get args :params) 'turnId))
                 (should (equal (plist-get args :method) "turn/interrupt")))))
      (map-put! client :active-turn-id "turn-1")
      (map-put! client :pending-prompt
                `((:turn-id . "turn-1")
                  (:buffer . ,(current-buffer))
                  (:on-success . ,(lambda (result)
                                    (setq prompt-result result)))))
      (agent-shell-codex-app-server-interrupt client))
    (should (equal interrupted-turn-id "turn-1"))
    (should (equal (map-elt prompt-result 'stopReason) "cancelled"))
    (should (member "turn-1" (map-elt client :dismissed-turn-ids)))
    (should-not (map-elt client :active-turn-id))
    (should-not (map-elt client :pending-prompt))
    (should (equal cancelled-timer 'fake-tool-output-timer))
    (should-not (map-elt client :tool-output-flush-timer))
    (should (zerop (hash-table-count (map-elt client :tool-items))))
    (should (zerop (hash-table-count (map-elt client :tool-outputs))))
    (should (zerop (hash-table-count (map-elt client :pending-tool-output-items))))
    (should (zerop (hash-table-count (map-elt client :tool-output-chunks))))))

(ert-deftest agent-shell-codex-app-server-ignores-dismissed-turn-updates ()
  "Late updates from a dismissed turn should not reach the ACP renderer."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "npm run lint")
                 (cwd . "/tmp")))
         notifications)
    (agent-shell-codex-app-server--save-tool-entry client item "inProgress")
    (agent-shell-codex-app-server--dismiss-turn client "turn-1")
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-1")
                           (status . "completed")))))))
    (should (member "turn-1" (map-elt client :dismissed-turn-ids)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/commandExecution/outputDelta")
       (params . ((threadId . "thread-1")
                  (turnId . "turn-1")
                  (itemId . "tool-1")
                  (delta . "lint output")))))
    (agent-shell-codex-app-server--handle-notification
     client
     `((method . "item/completed")
       (params . ((threadId . "thread-1")
                  (turnId . "turn-1")
                  (item . ,item)))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/agentMessage/delta")
       (params . ((threadId . "thread-1")
                  (turnId . "turn-1")
                  (itemId . "msg-1")
                  (delta . "The")))))
    (should-not notifications)
    (should-not (gethash "tool-1" (map-elt client :tool-output-chunks)))
    (should (member "turn-1" (map-elt client :dismissed-turn-ids)))))

(ert-deftest agent-shell-codex-app-server-ignores-completed-turn-output ()
  "Late command output after turn completion should not reach the ACP renderer."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (item '((id . "tool-1")
                 (type . "commandExecution")
                 (command . "pnpm dev --host 127.0.0.1")
                 (cwd . "/tmp")))
         notifications
         prompt-result)
    (agent-shell-codex-app-server--save-tool-entry client item "inProgress")
    (map-put! client :active-turn-id "turn-1")
    (map-put! client :pending-prompt
              `((:turn-id . "turn-1")
                (:buffer . ,(current-buffer))
                (:on-success . ,(lambda (result)
                                  (setq prompt-result result)))))
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (push notification notifications)))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "turn/completed")
       (params . ((turn . ((id . "turn-1")
                           (status . "completed")))))))
    (agent-shell-codex-app-server--handle-notification
     client
     '((method . "item/commandExecution/outputDelta")
       (params . ((threadId . "thread-1")
                  (turnId . "turn-1")
                  (itemId . "tool-1")
                  (delta . "vite output")))))
    (should (equal (map-elt prompt-result 'stopReason) "end_turn"))
    (should-not notifications)
    (should-not (gethash "tool-1" (map-elt client :tool-output-chunks)))
    (should (member "turn-1" (map-elt client :dismissed-turn-ids)))))

(ert-deftest agent-shell-codex-app-server-interrupt-cancels-pending-turn-start ()
  "Interrupt should reject an in-flight turn/start and cancel the next turn if needed."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         failure-message
         interrupted-turn-ids)
    (puthash 7 `((:method . "turn/start")
                 (:buffer . ,(current-buffer))
                 (:on-failure . ,(lambda (error _raw)
                                   (setq failure-message (map-elt error 'message)))))
             (map-elt client :pending-requests))
    (map-put! client :thread-id "thread-1")
    (map-put! client :process t)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (push (map-elt (plist-get args :params) 'turnId)
                       interrupted-turn-ids)
                 (should (equal (plist-get args :method) "turn/interrupt")))))
      (agent-shell-codex-app-server-interrupt client)
      (should (equal failure-message "Task cancelled"))
      (should (map-elt client :interrupt-next-turn))
      (agent-shell-codex-app-server--handle-notification
       client
       '((method . "turn/started")
         (params . ((turn . ((id . "turn-late")))))))
      ;; The turn/start reply still arrives and must not interrupt twice.
      (agent-shell-codex-app-server--handle-response
       client
       '((id . 7)
         (result . ((turn . ((id . "turn-late"))))))))
    (should (equal interrupted-turn-ids '("turn-late")))
    (should (agent-shell-codex-app-server--dismissed-turn-id-p client "turn-late"))
    (should-not (map-elt client :interrupt-next-turn))
    (should-not (map-elt client :active-turn-id))
    (should-not (map-elt client :pending-prompt))))

(ert-deftest agent-shell-codex-app-server-early-turn-start-reply-clears-active-turn ()
  "A turn/start reply beating turn/started should not strand the active turn."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        interrupted-turn-ids)
    (puthash 7 `((:method . "turn/start")
                 (:buffer . ,(current-buffer))
                 (:on-failure . ,(lambda (_error _raw) nil)))
             (map-elt client :pending-requests))
    (map-put! client :thread-id "thread-1")
    (map-put! client :process t)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (push (map-elt (plist-get args :params) 'turnId)
                       interrupted-turn-ids))))
      (agent-shell-codex-app-server-interrupt client)
      ;; Reply first, notification second.
      (agent-shell-codex-app-server--handle-response
       client
       '((id . 7)
         (result . ((turn . ((id . "turn-late")))))))
      (agent-shell-codex-app-server--handle-notification
       client
       '((method . "turn/started")
         (params . ((turn . ((id . "turn-late"))))))))
    (should (equal interrupted-turn-ids '("turn-late")))
    (should-not (map-elt client :interrupt-next-turn))
    (should-not (map-elt client :active-turn-id))))

(ert-deftest agent-shell-codex-app-server-failed-turn-start-disarms-interrupt ()
  "A turn/start that fails after interrupt must not arm the next turn.

Leaving `:interrupt-next-turn' set would silently interrupt and dismiss
the next turn the user starts, whose turn/completed is then ignored and
the prompt never resolves."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh")))
    (puthash 7 `((:method . "turn/start")
                 (:buffer . ,(current-buffer))
                 (:on-failure . ,(lambda (_error _raw) nil)))
             (map-elt client :pending-requests))
    (map-put! client :thread-id "thread-1")
    (map-put! client :process t)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest _args)
                 (error "No turn should be interrupted"))))
      (agent-shell-codex-app-server-interrupt client)
      (should (map-elt client :interrupt-next-turn))
      (agent-shell-codex-app-server--handle-response
       client
       '((id . 7)
         (error . ((message . "thread is busy")))))
      (should-not (map-elt client :interrupt-next-turn))
      ;; A later, legitimate turn now runs untouched.
      (agent-shell-codex-app-server--handle-notification
       client
       '((method . "turn/started")
         (params . ((turn . ((id . "turn-next"))))))))
    (should (equal (map-elt client :active-turn-id) "turn-next"))
    (should-not (agent-shell-codex-app-server--dismissed-turn-id-p
                 client "turn-next"))))

(ert-deftest agent-shell-codex-app-server-dismissed-turn-start-resolves-prompt ()
  "A turn/start reply for an already dismissed turn should resolve the prompt.

Otherwise no turn/completed remains to answer it and the shell stays
busy forever."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         prompt-result
         start-request)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args) (setq start-request args))))
      (agent-shell-codex-app-server-send-request
       :client client
       :request '((:method . "session/prompt")
                  (:params . ((sessionId . "thread-1")
                              (prompt . (((type . "text") (text . "hi")))))))
       :buffer (current-buffer)
       :on-success (lambda (result) (setq prompt-result result))))
    (should (equal (plist-get start-request :method) "turn/start"))
    (agent-shell-codex-app-server--dismiss-turn client "turn-1")
    (funcall (plist-get start-request :on-success)
             '((turn . ((id . "turn-1")))))
    (should (equal (map-elt prompt-result 'stopReason) "cancelled"))
    (should-not (map-elt client :pending-prompt))
    (should-not (map-elt client :active-turn-id))))

(ert-deftest agent-shell-codex-app-server-queue-survives-handler-errors ()
  "A bad message should not prevent later queued messages from being processed."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (calls 0)
         error-message)
    (acp-subscribe-to-errors
     :client client
     :on-error (lambda (error)
                 (setq error-message (map-elt error 'message))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--route-message)
               (lambda (_client message)
                 (setq calls (1+ calls))
                 (when (equal message 'bad)
                   (error "Boom")))))
      (map-put! client :message-queue '(bad good))
      (agent-shell-codex-app-server--drain-message-queue client)
      (sleep-for 0.01))
    (should (= calls 2))
    (should (equal error-message "Failed to handle app-server message: Boom"))
    (should-not (map-elt client :message-queue))
    (should-not (map-elt client :message-queue-busy))))

(ert-deftest agent-shell-codex-app-server-queue-recovers-from-cancelled-drain-timer ()
  "A cancelled drain timer should not prevent later messages from being handled."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (real-run-at-time (symbol-function 'run-at-time))
         timers
         (scheduled 0))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (&rest _args)
                 (setq scheduled (1+ scheduled))
                 (let ((timer (funcall real-run-at-time 60 nil #'ignore)))
                   (push timer timers)
                   timer))))
      (unwind-protect
          (progn
            (agent-shell-codex-app-server--schedule-message-drain client)
            (should (= scheduled 1))
            (agent-shell-codex-app-server--schedule-message-drain client)
            (should (= scheduled 1))
            (cancel-timer (map-elt client :message-drain-timer))
            (agent-shell-codex-app-server--schedule-message-drain client)
            (should (= scheduled 2))
            (should (memq (map-elt client :message-drain-timer) timer-list)))
        (mapc #'cancel-timer timers)))))

(ert-deftest agent-shell-codex-app-server-queue-reschedules-after-quit ()
  "Quitting a handler should leave the remaining messages scheduled."
  (let* ((client (agent-shell-codex-app-server-make-client :command "sh"))
         (real-run-at-time (symbol-function 'run-at-time))
         timers)
    (map-put! client :message-queue '(quit later))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--route-message)
               (lambda (_client message)
                 (when (eq message 'quit)
                   (signal 'quit nil))))
              ((symbol-function 'run-at-time)
               (lambda (&rest _args)
                 (let ((timer (funcall real-run-at-time 60 nil #'ignore)))
                   (push timer timers)
                   timer))))
      (unwind-protect
          (progn
            (condition-case nil
                (agent-shell-codex-app-server--drain-message-queue client)
              (quit nil))
            (should-not (map-elt client :message-queue-busy))
            (should (equal (map-elt client :message-queue) '(later)))
            (should (memq (map-elt client :message-drain-timer) timer-list)))
        (mapc #'cancel-timer timers)))))

(ert-deftest agent-shell-codex-app-server-filter-accepts-clients-without-new-slots ()
  "A client made before a reload of this file gains newer slots on use."
  (let ((client (list (cons :partial-output "")))
        seen)
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--enqueue-message)
               (lambda (_client message) (push message seen)))
              ((symbol-function 'agent-shell-codex-app-server--consume-echoed-line) #'ignore))
      (agent-shell-codex-app-server--process-filter client "{\"a\":")
      (agent-shell-codex-app-server--process-filter client "1}\n"))
    (should (= (length seen) 1))))

(ert-deftest agent-shell-codex-app-server-reports-a-usage-limit ()
  "The latest reset of the used up windows counts, and other errors do not."
  (let* ((now (float-time)) sent events
         (client (list (cons :thread-id "main") (cons :pending-prompt nil) (cons :active-turn-id nil)))
         (limited '((status . "failed") (error . ((codexErrorInfo . "usageLimitExceeded"))))))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args) (push args sent)))
              ((symbol-function 'agent-shell--emit-event)
               (lambda (&rest args) (push args events))))
      (agent-shell-codex-app-server--report-usage-limit
       client '((status . "failed") (error . ((codexErrorInfo . "serverOverloaded")))))
      (should-not sent)
      (agent-shell-codex-app-server--report-usage-limit client limited)
      (funcall (plist-get (car sent) :on-success)
               `((rateLimitsByLimitId
                  . ((codex . ((primary . ((usedPercent . 100) (resetsAt . ,(+ now 60))))
                               (secondary . ((usedPercent . 100) (resetsAt . ,(+ now 600))))))
                     (other . ((primary . ((usedPercent . 40) (resetsAt . ,(+ now 9000))))))))))
      (should (equal (map-elt (plist-get (car events) :data) :resets-at) (+ now 600)))
      (funcall (plist-get (car sent) :on-failure) nil nil)
      (should (equal (plist-get (car events) :data) '((:resets-at))))
      ;; A turn that started meanwhile has its own end.
      (map-put! client :active-turn-id "next")
      (funcall (plist-get (car sent) :on-failure) nil nil)
      (should (= (length events) 2))
      ;; Also when it has ended before the reply.
      (map-put! client :active-turn-id nil)
      (let ((reply (plist-get (car sent) :on-failure)))
        (agent-shell-codex-app-server--report-usage-limit client '((status . "completed")))
        (funcall reply nil nil))
      (should (= (length events) 2))
      ;; Or before the server has confirmed it.
      (agent-shell-codex-app-server--report-usage-limit client limited)
      (let ((reply (plist-get (car sent) :on-failure)))
        (agent-shell-codex-app-server-send-request
         :client client
         :request '((:method . "session/prompt")
                    (:params . ((prompt . (((type . "text") (text . "Next"))))))))
        (should (equal (plist-get (car sent) :method) "turn/start"))
        (funcall reply nil nil))
      (should (= (length events) 2)))))

(ert-deftest agent-shell-codex-app-server-catalog-change-coalesces ()
  "Refresh only the active provider, retaining it on every page."
  (with-temp-buffer
    (let* ((client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer (current-buffer)))
           (notice '((method . "model/list/changed") (params (modelProvider . "selected"))))
           sent)
      (setq-local agent-shell--state (list (cons :client client) '(:session (:id . "thread"))))
      (map-put! client :thread-id "thread")
      (map-put! client :model-provider "selected")
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--refresh-settings) #'ignore)
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args)
                   (should (equal (plist-get args :method) "model/list"))
                   (should (equal (map-elt (plist-get args :params) 'modelProvider) "selected"))
                   (push args sent))))
        (agent-shell-codex-app-server--handle-notification
         client '((method . "model/list/changed") (params (modelProvider . "other"))))
        (should-not sent)
        (dotimes (_ 3) (agent-shell-codex-app-server--handle-notification client notice))
        (should (= 1 (length sent)))
        (funcall (plist-get (car sent) :on-success) '((data . []) (nextCursor . "page")))
        (should (equal (map-elt (plist-get (car sent) :params) 'cursor) "page"))
        (funcall (plist-get (car sent) :on-success) '((data . [((model . "old"))])))
        (should (= 3 (length sent)))
        (should-not (map-elt (plist-get (car sent) :params) 'cursor))
        (funcall (plist-get (car sent) :on-success) '((data . [((model . "new"))])))
        (should (equal (map-elt client :available-models) '(((model . "new")))))
        (should-not (map-elt client :catalog-request))))))

(ert-deftest agent-shell-codex-app-server-review-result-appears-once ()
  "Codex's agent message repeating the review is dropped; other text is not."
  (dolist (case '(("No findings.\n" ("No findings."))
                  ("Something else" ("No findings." "Something else"))))
    (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
          shown)
      (agent-shell-codex-app-server-subscribe-to-notifications
       :client client
       :on-notification (lambda (value)
                          (push (map-nested-elt value '(params update content text)) shown)))
      (dolist (item `(((id . "exit") (type . "exitedReviewMode") (review . "No findings."))
                      ((id . "message") (type . "agentMessage") (text . ,(car case)))))
        (agent-shell-codex-app-server--handle-notification
         client `((method . "item/completed") (params . ((item . ,item))))))
      (should (equal (delete "" (nreverse shown)) (cadr case)))
      ;; Only the message right after the review can repeat it.
      (setq shown nil)
      (agent-shell-codex-app-server--handle-notification
       client '((method . "turn/started") (params . ((turn . ((id . "next")))))))
      (agent-shell-codex-app-server--handle-notification
       client '((method . "item/completed")
                (params . ((item . ((id . "later") (type . "agentMessage")
                                    (text . "No findings.")))))))
      (should (member "No findings." shown)))))

(ert-deftest agent-shell-codex-app-server-opened-thread-loads-its-provider-models ()
  "Resumed and forked threads list the models of the provider they were saved with."
  (dolist (method '("session/resume" "session/fork"))
    (with-temp-buffer
      (let ((client (agent-shell-codex-app-server-make-client
                     :command "sh" :context-buffer (current-buffer)))
            providers)
        (setq-local agent-shell--state (list (cons :client client) (cons :session nil)))
        (cl-letf (((symbol-function 'agent-shell-codex-app-server--refresh-settings) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server--announce-commands) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server--restore-session-name) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args)
                     (funcall
                      (plist-get args :on-success)
                      (if (equal (plist-get args :method) "model/list")
                          (let ((provider (map-elt (plist-get args :params) 'modelProvider)))
                            (push provider providers)
                            `((data . [((model . ,(or provider "default")))])))
                        '((thread . ((id . "opened"))) (model . "m") (modelProvider . "local")))))))
          (agent-shell-codex-app-server-send-request
           :client client
           :request `((:method . ,method) (:params . ((sessionId . "saved") (cwd . "/tmp"))))
           :on-success (lambda (response)
                         (map-put! agent-shell--state :session
                                   (list (cons :id (map-elt response 'sessionId)))))))
        (should (equal providers '("local" nil)))
        (should (equal (map-elt client :available-models) '(((model . "local")))))))))

(ert-deftest agent-shell-codex-app-server-provider-catalog-precedes-session-response ()
  "Resolve saved effort only after the provider catalog arrives, or fail once."
  (dolist (method '("session/resume" "session/load" "session/fork"))
    (dolist (failure '(nil t))
      (with-temp-buffer
        (let ((client (agent-shell-codex-app-server-make-client
                       :command "sh" :context-buffer (current-buffer)))
              pending results)
          (setq-local agent-shell--state (list (cons :client client) (cons :session nil)))
          (cl-letf (((symbol-function 'agent-shell-codex-app-server--announce-commands) #'ignore)
                    ((symbol-function 'agent-shell-codex-app-server--restore-session-name) #'ignore)
                    ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                     (lambda (&rest args)
                       (cond
                        ((not (equal (plist-get args :method) "model/list"))
                         (funcall (plist-get args :on-success)
                                  '((thread (id . "opened") (modelProvider . "local"))
                                    (model . "m") (reasoningEffort . "high"))))
                        ((map-elt (plist-get args :params) 'modelProvider)
                         (setq pending args))
                        (t
                         (funcall (plist-get args :on-success)
                                  '((data . [((model . "m")
                                              (supportedReasoningEfforts . [((reasoningEffort . "low"))]))]))))))))
            (agent-shell-codex-app-server-send-request
             :client client
             :request `((:method . ,method) (:params (sessionId . "saved") (cwd . "/tmp")))
             :on-success (lambda (response)
                           (push (map-nested-elt response '(modes currentModeId)) results))
             :on-failure (lambda (error _) (push (map-elt error 'message) results)))
            (should-not results)
            (should (equal (map-elt (plist-get pending :params) 'modelProvider) "local"))
            (if failure
                (funcall (plist-get pending :on-failure) '((message . "Unavailable")) nil)
              (funcall (plist-get pending :on-success)
                       '((data . [((model . "m")
                                   (supportedReasoningEfforts . [((reasoningEffort . "high"))]))]))))
            (should (equal results (if failure '("Unavailable") '("reasoning:high"))))))))))

(ert-deftest agent-shell-codex-app-server-reconnect-keeps-model-provider ()
  "A reconnect lists the thread's provider, following one Codex changed."
  (dolist (resumed '("local" "other"))
    (with-temp-buffer
      (let* ((old (agent-shell-codex-app-server-make-client
                   :command "sh" :context-buffer (current-buffer)))
             (agent-shell--state (list (cons :client old) '(:session (:id . "thread"))))
             providers)
        (map-put! old :thread-id "thread")
        (map-put! old :model-provider "local")
        (cl-letf (((symbol-function 'agent-shell-codex-app-server-send-request)
                   (lambda (&rest args) (funcall (plist-get args :on-success) nil)))
                  ((symbol-function 'agent-shell-codex-app-server--refresh-settings) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server--announce-commands) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server--restore-session-name) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server--stopped-p) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server-shutdown) #'ignore)
                  ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                   (lambda (&rest args)
                     (funcall
                      (plist-get args :on-success)
                      (pcase (plist-get args :method)
                        ("model/list"
                         (push (map-elt (plist-get args :params) 'modelProvider) providers)
                         '((data . [])))
                        (_ `((thread . ((id . "thread"))) (modelProvider . ,resumed))))))))
          (agent-shell-codex-app-server-reconnect :no-confirm t))
        (should (equal (map-elt (map-elt agent-shell--state :client) :model-provider) resumed))
        (should (equal (seq-uniq (reverse providers))
                       (if (equal resumed "local") '("local") '("local" "other"))))))))

(ert-deftest agent-shell-codex-app-server-pagination-refuses-cycle ()
  "A cyclic cursor fails once without publishing a partial catalog."
  (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
        (count 0) failure)
    (map-put! client :available-models '(previous))
    (cl-letf (((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
               (lambda (&rest args)
                 (should (< (cl-incf count) 3))
                 (funcall (plist-get args :on-success) '((data . [partial]) (nextCursor . "loop"))))))
      (agent-shell-codex-app-server--fetch-models
       client #'ert-fail (lambda (err _) (setq failure err))))
    (should (= count 2))
    (should (string-match-p "repeated cursor" (map-elt failure 'message)))
    (should (equal (map-elt client :available-models) '(previous)))))

(ert-deftest agent-shell-codex-app-server-native-review-lifecycle ()
  "Run an inline review through the ordinary prompt and interrupt lifecycle."
  (dolist (order '(normal early cancel rejected))
    (let ((client (agent-shell-codex-app-server-make-client :command "sh"))
          (done '((method . "turn/completed")
                  (params (threadId . "thread") (turn (id . "r") (status . "completed")))))
          writes outcomes)
      (map-put! client :thread-id "thread")
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--ensure-started) #'ignore)
                ((symbol-function 'agent-shell-codex-app-server--client-started-p) #'always)
                ((symbol-function 'agent-shell-codex-app-server--write-message)
                 (lambda (_ payload) (push payload writes))))
        (agent-shell-codex-app-server-send-request
         :client client :buffer (current-buffer)
         :request '((:method . "session/prompt")
                    (:params (prompt . [((type . "text") (text . "/review"))])))
         :on-success (lambda (result) (push (map-elt result 'stopReason) outcomes))
         :on-failure (lambda (_err _raw) (push 'failed outcomes)))
        (should (equal (map-elt (car writes) 'method) "review/start"))
        (should (equal (map-elt (car writes) 'params)
                       '((threadId . "thread") (delivery . "inline")
                         (target (type . "uncommittedChanges")))))
        (when (eq order 'early) (agent-shell-codex-app-server--handle-notification client done))
        (when (eq order 'cancel) (agent-shell-codex-app-server-interrupt client))
        (agent-shell-codex-app-server--handle-response
         client `((id . ,(map-elt (car writes) 'id))
                  (result (reviewThreadId . ,(if (eq order 'rejected) "foreign" "thread"))
                          (turn (id . "r") (status . "inProgress")))))
        (when (eq order 'cancel)
          (should (equal (map-elt (car writes) 'method) "turn/interrupt")))
        (when (eq order 'normal)
          (should-not outcomes)
          (agent-shell-codex-app-server--handle-notification client done))
        (should (equal outcomes (if (memq order '(cancel rejected)) '(failed) '("end_turn"))))
        (should-not (map-elt client :pending-prompt))
        (should-not (map-elt client :active-turn-id))))))

(ert-deftest agent-shell-codex-app-server-inspection-is-thread-scoped ()
  "Show complete tool and skill inventories only to the requesting thread."
  (with-temp-buffer
    (let ((client (agent-shell-codex-app-server-make-client :command "sh" :context-buffer (current-buffer)))
          calls reports)
      (map-put! client :thread-id "t1")
      (setq-local agent-shell--state (list (cons :client client) '(:session (:id . "t1"))))
      (cl-letf (((symbol-function 'agent-shell-codex-app-server--client-started-p) #'always)
                ((symbol-function 'agent-shell-cwd) (lambda () "/workspace"))
                ((symbol-function 'agent-shell-codex-app-server--display-report)
                 (lambda (_ _ text) (push text reports)))
                ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                 (lambda (&rest args) (push args calls))))
        (agent-shell-codex-app-server-show-mcp-servers)
        (should (equal (plist-get (car calls) :method) "mcpServerStatus/list"))
        (should (equal (map-elt (plist-get (car calls) :params) 'threadId) "t1"))
        (funcall (plist-get (car calls) :on-success)
                 '((data . [((name . "alpha") (tools (lookup) (edit)) (httpUrl . "private"))])
                   (nextCursor . "p2")))
        (should-not reports)
        (funcall (plist-get (car calls) :on-success) '((data . [((name . "beta"))])))
        (should (string-match-p "edit, lookup" (car reports)))
        (should (string-match-p "beta" (car reports)))
        (should-not (string-match-p "private" (car reports)))
        (agent-shell-codex-app-server-show-skills)
        (should (equal (plist-get (car calls) :method) "skills/list"))
        (should (equal (map-elt (plist-get (car calls) :params) 'cwds) ["/workspace"]))
        (funcall (plist-get (car calls) :on-success)
                 '((data . [((skills . [((name . "sample") (path . "/SKILL.md") (enabled . nil))]))])))
        (should (string-match-p "sample (disabled)" (car reports)))
        (agent-shell-codex-app-server-show-skills)
        (map-put! client :thread-id "t2")
        (funcall (plist-get (car calls) :on-success) '((data . [])))
        (should (= (length reports) 2))))))

(provide 'agent-shell-codex-app-server-tests)
;;; agent-shell-codex-app-server-tests.el ends here
