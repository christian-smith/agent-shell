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

(defmacro agent-shell-antigravity-tests--with-client (&rest body)
  "Run BODY with `client' on a fake process; `sent' holds written requests."
  (declare (indent 0) (debug t))
  `(let ((client (acp-make-client :command "true"))
         (sent nil))
     (map-put! client :process 'fake)
     (cl-letf (((symbol-function 'acp--client-started-p) (lambda (&rest _) t))
               ((symbol-function 'process-send-string)
                (lambda (_process json)
                  (setq sent (append sent (list (json-parse-string json :object-type 'alist))))))
               ((symbol-function 'agent-shell--build-content-blocks)
                (lambda (text) `(((type . "text") (text . ,text))))))
       ,@body)))

(defun agent-shell-antigravity-tests--respond (client id &optional result error)
  "Deliver CLIENT's response to request ID with RESULT or ERROR."
  (acp--route-incoming-message
   :client client
   :message (acp--make-message
             :object `((jsonrpc . "2.0") (id . ,id)
                       ,@(if error `((error . ,error)) `((result . ,(or result '((stopReason . "end_turn"))))))))
   :on-notification #'ignore
   :on-request #'ignore))

(ert-deftest agent-shell-antigravity-steers-into-running-turn ()
  "A busy prompt joins the running turn, which ends with the steered prompt."
  (agent-shell-antigravity-tests--with-client
    (let (turn-result accepted)
      (acp-send-request :client client
                        :request '((:method . "session/prompt") (:params . ((sessionId . "s"))))
                        :on-success (lambda (result) (setq turn-result result)))
      (cl-letf (((symbol-function 'agent-shell--active-input-accepted)
                 (lambda (_event) (setq accepted t))))
        (should (agent-shell-antigravity--handle-busy-prompt
                 `((:state . ((:client . ,client) (:session . ((:id . "s")))))
                   (:prompt . "Also do this")
                   (:fallback . ,(lambda () (error "No fallback expected"))))))
        (let ((steer (car (last sent))))
          (should (equal (map-elt steer 'method) "session/prompt"))
          (should (equal (map-nested-elt steer '(params prompt)) [((type . "text") (text . "Also do this"))]))
          ;; Antigravity answers the running prompt at once ...
          (agent-shell-antigravity-tests--respond client 1)
          (should accepted)
          (should-not turn-result)
          ;; ... and the steered one when the turn ends.
          (agent-shell-antigravity-tests--respond
           client (map-elt steer 'id) '((stopReason . "end_turn") (usage . ((totalTokens . 9)))))
          (should (equal (map-nested-elt turn-result '(usage totalTokens)) 9)))))))

(ert-deftest agent-shell-antigravity-refused-steer-queues-input ()
  "A refused steer leaves the running turn alone and queues the input."
  (agent-shell-antigravity-tests--with-client
    (let (turn-result fallback)
      (acp-send-request :client client
                        :request '((:method . "session/prompt") (:params . ((sessionId . "s"))))
                        :on-success (lambda (result) (setq turn-result result)))
      (should (agent-shell-antigravity--handle-busy-prompt
               `((:state . ((:client . ,client) (:session . ((:id . "s")))))
                 (:prompt . "Also do this")
                 (:fallback . ,(lambda () (setq fallback t))))))
      (agent-shell-antigravity-tests--respond
       client (map-elt (car (last sent)) 'id) nil '((code . -32600) (message . "busy")))
      (should fallback)
      (agent-shell-antigravity-tests--respond client 1)
      (should (equal (map-elt turn-result 'stopReason) "end_turn")))))

(ert-deftest agent-shell-antigravity-busy-prompt-needs-running-turn ()
  "Without a running prompt the input is left to the next-turn queue."
  (agent-shell-antigravity-tests--with-client
    (should-not (agent-shell-antigravity--handle-busy-prompt
                 `((:state . ((:client . ,client) (:session . ((:id . "s")))))
                   (:prompt . "Hi") (:fallback . ignore))))))

(ert-deftest agent-shell-antigravity-configures-steering ()
  "Antigravity registers a handler for prompts sent during a turn."
  (should (functionp (map-elt (agent-shell-antigravity-make-agent-config)
                             :busy-prompt-handler))))

(provide 'agent-shell-antigravity-tests)
;;; agent-shell-antigravity-tests.el ends here
