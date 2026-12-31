;;; agent-shell-antigravity-tests.el --- Tests for Antigravity -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-antigravity)

;;; Code:

(ert-deftest agent-shell-antigravity-default-config-options-test ()
  "Test that Antigravity config exposes default config options."
  (let ((default-config-options-fn
         (map-elt (agent-shell-antigravity-make-agent-config) :default-config-options)))

    (let ((agent-shell-antigravity-default-config-options nil))
      (should (null (funcall default-config-options-fn))))

    (let ((agent-shell-antigravity-default-config-options
           '(("model" . "gemini-2.5-pro")
             ("mode" . "auto"))))
      (should (equal (funcall default-config-options-fn)
                     '(("model" . "gemini-2.5-pro")
                       ("mode" . "auto")))))))

(ert-deftest agent-shell-antigravity-authentication-methods ()
  "Authentication uses the methods advertised by Antigravity ACP."
  (dolist (case '((nil "oauth-personal")
                  ((:login t) "oauth-personal")
                  ((:api-key "key") "gemini-api-key")
                  ((:agent-platform t) "agent-platform")))
    (let ((agent-shell-antigravity-authentication
           (apply #'agent-shell-antigravity-make-authentication (car case))))
      (should (equal (map-nested-elt (agent-shell-antigravity--authenticate-request)
                                     '(:params methodId))
                     (cadr case)))))
  (let ((agent-shell-antigravity-authentication
         (agent-shell-antigravity-make-authentication :none t)))
    (should-not (agent-shell-antigravity--authenticate-request))
    (should-not (map-elt (agent-shell-antigravity-make-agent-config) :needs-authentication)))
  (should-error (agent-shell-antigravity-make-authentication :login t :api-key "key")))

(defmacro agent-shell-antigravity-tests--with-client (&rest body)
  "Run BODY with `client' on a fake process and `shell' as its buffer.
`sent' holds the requests written, and `busy' whether the shell is busy."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (let ((client (acp-make-client :command "true"))
           (shell (current-buffer))
           (sent nil)
           (busy t))
       (map-put! client :process 'fake)
       (cl-letf (((symbol-function 'acp--client-started-p) (lambda (&rest _) t))
                 ((symbol-function 'process-send-string)
                  (lambda (_process json)
                    (setq sent (append sent (list (json-parse-string json :object-type 'alist))))))
                 ((symbol-function 'agent-shell--prompt-content-blocks)
                  (lambda (text) `(((type . "text") (text . ,text)))))
                 ((symbol-function 'agent-shell--expand-truncated-regions) #'identity)
                 ((symbol-function 'agent-shell--permission-pending-p) #'ignore)
                 ((symbol-function 'agent-shell-elicitation--pending-p) #'ignore)
                 ((symbol-function 'shell-maker-busy) (lambda () busy)))
         ,@body))))

(defun agent-shell-antigravity-tests--respond (client id &optional result error)
  "Deliver CLIENT's response to request ID with RESULT or ERROR."
  (acp--route-incoming-message
   :client client
   :message (acp--make-message
             :object `((jsonrpc . "2.0") (id . ,id)
                       ,@(if error `((error . ,error)) `((result . ,(or result '((stopReason . "end_turn"))))))))
   :on-notification #'ignore
   :on-request #'ignore))

(defun agent-shell-antigravity-tests--start-turn (client on-success)
  "Send a running prompt on CLIENT whose result goes to ON-SUCCESS."
  (acp-send-request :client client
                    :request '((:method . "session/prompt") (:params . ((sessionId . "s"))))
                    :on-success on-success))

(defun agent-shell-antigravity-tests--event (client shell fallback)
  "Return a busy-prompt event for CLIENT in SHELL with FALLBACK."
  `((:state . ((:client . ,client) (:buffer . ,shell) (:session . ((:id . "s")))))
    (:prompt . "Also do this")
    (:fallback . ,fallback)))

(ert-deftest agent-shell-antigravity-steers-into-running-turn ()
  "A busy prompt joins the running turn, which ends with the steered prompt."
  (agent-shell-antigravity-tests--with-client
    (let (turn-result accepted)
      (agent-shell-antigravity-tests--start-turn client (lambda (result) (setq turn-result result)))
      (cl-letf (((symbol-function 'agent-shell--active-input-accepted)
                 (lambda (_event) (setq accepted t))))
        (should (agent-shell-antigravity--handle-busy-prompt
                 (agent-shell-antigravity-tests--event
                  client shell (lambda () (error "No fallback expected")))))
        (let ((steer (car (last sent))))
          (should (equal (map-nested-elt steer '(params prompt)) [((type . "text") (text . "Also do this"))]))
          ;; One steer at a time.
          (should-not (agent-shell-antigravity--handle-busy-prompt
                       (agent-shell-antigravity-tests--event client shell #'ignore)))
          ;; Antigravity answers the running prompt at once, without usage ...
          (agent-shell-antigravity-tests--respond client 1)
          (should accepted)
          (should-not turn-result)
          ;; ... and the steered one, with the turn's usage, when the turn ends.
          (agent-shell-antigravity-tests--respond
           client (map-elt steer 'id) '((stopReason . "end_turn") (usage . ((totalTokens . 9)))))
          (should (equal (map-nested-elt turn-result '(usage totalTokens)) 9)))))))

(ert-deftest agent-shell-antigravity-refused-steer-queues-input ()
  "A refused steer leaves the running turn alone and queues the input."
  (agent-shell-antigravity-tests--with-client
    (let (turn-result fallback)
      (agent-shell-antigravity-tests--start-turn client (lambda (result) (setq turn-result result)))
      (should (agent-shell-antigravity--handle-busy-prompt
               (agent-shell-antigravity-tests--event client shell (lambda () (setq fallback t)))))
      (agent-shell-antigravity-tests--respond
       client (map-elt (car (last sent)) 'id) nil '((code . -32600) (message . "busy")))
      (should fallback)
      (agent-shell-antigravity-tests--respond client 1)
      (should (equal (map-elt turn-result 'stopReason) "end_turn")))))

(ert-deftest agent-shell-antigravity-steer-racing-turn-end ()
  "A turn that ends on its own before the steer joins keeps its result,
and a cancelled one does not queue the refused steer."
  (dolist (case '(("max_tokens" t) ("cancelled" nil)))
    (agent-shell-antigravity-tests--with-client
      (let (turn-result fallback accepted processed)
        (agent-shell-antigravity-tests--start-turn client (lambda (result) (setq turn-result result)))
        (cl-letf (((symbol-function 'agent-shell--active-input-accepted)
                   (lambda (_event) (setq accepted t)))
                  ((symbol-function 'agent-shell--prompt-queue-process-next)
                   (lambda () (setq processed t))))
          (should (agent-shell-antigravity--handle-busy-prompt
                   (agent-shell-antigravity-tests--event client shell (lambda () (setq fallback t)))))
          (agent-shell-antigravity-tests--respond
           client 1 `((stopReason . ,(car case)) (usage . ((totalTokens . 5)))))
          (should-not accepted)
          (should-not turn-result)
          (setq busy nil)
          (agent-shell-antigravity-tests--respond
           client (map-elt (car (last sent)) 'id) nil '((code . -32600) (message . "no turn")))
          (should (equal (map-elt turn-result 'stopReason) (car case)))
          (should (eq fallback (cadr case)))
          (should (eq processed (cadr case))))))))

(ert-deftest agent-shell-antigravity-failed-steer-send-preserves-running-turn ()
  "A failed write discards the unsent steer and keeps the running prompt."
  (agent-shell-antigravity-tests--with-client
    (let (turn-result)
      (agent-shell-antigravity-tests--start-turn client (lambda (result) (setq turn-result result)))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (&rest _) (error "Process write failed"))))
        (should-not (agent-shell-antigravity--handle-busy-prompt
                     (agent-shell-antigravity-tests--event client shell #'ignore))))
      (should (equal (mapcar #'car (map-elt client :pending-requests)) '(1)))
      (should-not (gethash client agent-shell-antigravity--unconfirmed-steers))
      (agent-shell-antigravity-tests--respond
       client 1 '((stopReason . "end_turn") (usage . ((totalTokens . 5)))))
      (should (equal (map-nested-elt turn-result '(usage totalTokens)) 5)))))

(ert-deftest agent-shell-antigravity-turn-ending-during-failed-steer-write ()
  "A turn that ends while its steer is being written still finishes the shell."
  (agent-shell-antigravity-tests--with-client
    (let (turn-result)
      (agent-shell-antigravity-tests--start-turn client (lambda (result) (setq turn-result result)))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (&rest _)
                   (agent-shell-antigravity-tests--respond
                    client 1 '((stopReason . "end_turn") (usage . ((totalTokens . 5)))))
                   (error "Process write failed"))))
        (should-not (agent-shell-antigravity--handle-busy-prompt
                     (agent-shell-antigravity-tests--event client shell #'ignore))))
      (should (equal (map-nested-elt turn-result '(usage totalTokens)) 5))
      (should-not (map-elt client :pending-requests)))))

(ert-deftest agent-shell-antigravity-busy-prompt-declines ()
  "Without a running prompt, with a blank prompt, or while the user is
asked something, the input is left to the next-turn queue."
  (agent-shell-antigravity-tests--with-client
    (should-not (agent-shell-antigravity--handle-busy-prompt
                 (agent-shell-antigravity-tests--event client shell #'ignore)))
    (agent-shell-antigravity-tests--start-turn client #'ignore)
    (let ((event (agent-shell-antigravity-tests--event client shell #'ignore)))
      (should-not (agent-shell-antigravity--handle-busy-prompt
                   (cons '(:prompt . "  ") event)))
      (cl-letf (((symbol-function 'agent-shell--permission-pending-p) (lambda (&rest _) t)))
        (should-not (agent-shell-antigravity--handle-busy-prompt event))))))

(ert-deftest agent-shell-antigravity-configures-steering ()
  "Antigravity registers a handler for prompts sent during a turn."
  (should (functionp (map-elt (agent-shell-antigravity-make-agent-config)
                             :busy-prompt-handler))))

(ert-deftest agent-shell-antigravity-folds-other-answer ()
  "Antigravity's KEY_other free-text field folds into the KEY choice."
  (let* ((choice '((type . "string") (title . "Color?")
                   (oneOf . (((const . "1") (title . "red"))
                             ((const . "2") (title . "blue"))))))
         (other '((type . "string") (title . "Other")))
         (schema `((type . "object") (properties . ((q1 . ,choice) (q1_other . ,other)))))
         (fields (agent-shell-elicitation--parse-schema
                  :requested-schema schema :infer-custom-by-name 'antigravity)))
    (should (equal (map-elt (seq-find (lambda (field) (equal (map-elt field :key) "q1")) fields)
                            :custom-key)
                   "q1_other"))))

(ert-deftest agent-shell-antigravity-system-prompt-in-meta ()
  "The system prompt goes where Antigravity reads it, keeping other `_meta'."
  (let ((request (agent-shell-antigravity--system-prompt-to-meta
                  `((:method . "session/new")
                    (:params . ((cwd . "/tmp")
                                (_meta . ((other . 1)))
                                ,@(acp--make-system-prompt-param :system-prompt "Be terse.")))))))
    (should-not (map-nested-elt request '(:params systemPrompt)))
    (should (equal (map-nested-elt request '(:params _meta antigravity systemPrompt append)) "Be terse."))
    (should (equal (map-nested-elt request '(:params _meta other)) 1)))
  (let ((prompt '((:method . "session/prompt") (:params . ((sessionId . "s"))))))
    (should (eq (agent-shell-antigravity--system-prompt-to-meta prompt) prompt))))

(ert-deftest agent-shell-antigravity-session-system-prompts-preserve-metadata ()
  "Forks and other session requests append instructions without modifying their input."
  (dolist (method '("session/new" "session/load" "session/resume" "session/fork"))
    (let* ((request `((:method . ,method)
                      (:params . ((cwd . "/example")
                                  (sessionId . "original")
                                  (_meta . ((other . "keep")
                                            (antigravity . ((eagerMcpServers . ["example"])
                                                            (systemPrompt . ((append . "old")
                                                                             (other . "setting")))))))
                                  (systemPrompt . ((content . [((type . "text") (text . "First"))
                                                              ((type . "text") (text . "Second"))])))))))
           (original (copy-tree request t))
           (converted (agent-shell-antigravity--system-prompt-to-meta request)))
      (should (equal request original))
      (should-not (map-nested-elt converted '(:params systemPrompt)))
      (should (equal (map-nested-elt converted '(:params _meta antigravity systemPrompt append))
                     "First\n\nSecond"))
      (should (equal (map-nested-elt converted '(:params _meta antigravity systemPrompt other))
                     "setting"))
      (should (equal (map-nested-elt converted '(:params _meta antigravity eagerMcpServers))
                     ["example"]))
      (should (equal (map-nested-elt converted '(:params _meta other)) "keep"))
      (should (equal (map-nested-elt converted '(:params sessionId)) "original")))))

(ert-deftest agent-shell-antigravity-client-preserves-user-decorator ()
  "A user decorator runs before Antigravity adapts the session request."
  (with-temp-buffer
    (let ((agent-shell-antigravity-authentication
           (agent-shell-antigravity-make-authentication :none t))
          decorated)
      (cl-letf (((symbol-function 'agent-shell--make-acp-client)
                 (lambda (&rest _)
                   `((:outgoing-request-decorator
                      . ,(lambda (request)
                           (setq decorated t)
                           (map-insert request :params
                                       (append (acp--make-system-prompt-param :system-prompt "Decorated")
                                               (map-elt request :params)))))))))
        (let* ((client (agent-shell-antigravity-make-client :buffer (current-buffer)))
               (request (funcall (map-elt client :outgoing-request-decorator)
                                 '((:method . "session/fork") (:params . ((sessionId . "original")))))))
          (should decorated)
          (should-not (map-nested-elt request '(:params systemPrompt)))
          (should (equal (map-nested-elt request '(:params _meta antigravity systemPrompt append))
                         "Decorated")))))))

(provide 'agent-shell-antigravity-tests)
;;; agent-shell-antigravity-tests.el ends here
