;;; agent-shell-google-tests.el --- Tests for Google agents -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-google)

;;; Code:

(ert-deftest agent-shell-google-authentication-methods ()
  "Each configured method produces its corresponding ACP authentication ID."
  (dolist (case '(((:login t) "oauth-personal")
                  ((:api-key "example-key") "gemini-api-key")
                  ((:vertex-ai t) "vertex-ai")
                  ((:gateway t) "gateway")
                  ((:none t) nil)))
    (let* ((agent-shell-google-authentication
            (apply #'agent-shell-google-make-authentication (car case)))
           (config (agent-shell-google-make-gemini-config))
           (request (funcall (map-elt config :authenticate-request-maker))))
      (should (equal (map-nested-elt request '(:params methodId)) (cadr case)))
      (should (eq (map-elt config :needs-authentication) (and (cadr case) t))))))

(ert-deftest agent-shell-google-authentication-rejects-mixed-methods ()
  "External authentication cannot silently override or accompany another method."
  (should-error (agent-shell-google-make-authentication))
  (dolist (method '(:api-key :login :vertex-ai :gateway))
    (should-error (apply #'agent-shell-google-make-authentication
                         (list method t :none t))))
  (should-error (agent-shell-google-make-authentication :login t :gateway t)))

(ert-deftest agent-shell-google-client-launch-settings ()
  "Authentication choices preserve the configured executable and environment."
  (dolist (method '(:login :vertex-ai :gateway :none))
    (let ((agent-shell-google-authentication
           (apply #'agent-shell-google-make-authentication (list method t)))
          (agent-shell-google-gemini-acp-command '("/example/gemini" "--acp" "--debug"))
          (agent-shell-google-gemini-environment
           '("GEMINI_API_KEY=example-key" "GOOGLE_GEMINI_BASE_URL=https://gateway.example")))
      (with-temp-buffer
        (cl-letf (((symbol-function 'agent-shell--make-acp-client) #'list))
          (let ((args (agent-shell-google-make-gemini-client :buffer (current-buffer))))
            (should (equal (plist-get args :command) "/example/gemini"))
            (should (equal (plist-get args :command-params) '("--acp" "--debug")))
            (should (equal (plist-get args :environment-variables)
                           agent-shell-google-gemini-environment))
            (should (eq (plist-get args :context-buffer) (current-buffer)))))))))

(ert-deftest agent-shell-google-api-key-resolved-at-client-start ()
  "Resolve functional API keys anew for each client without losing other settings."
  (let* ((calls 0)
         (agent-shell-google-authentication
          (agent-shell-google-make-authentication
           :api-key (lambda () (format "example-key-%d" (setq calls (1+ calls))))))
         (agent-shell-google-gemini-environment '("EXAMPLE=setting")))
    (with-temp-buffer
      (cl-letf (((symbol-function 'agent-shell--make-acp-client) #'list))
        (dotimes (index 2)
          (should (equal (plist-get (agent-shell-google-make-gemini-client
                                    :buffer (current-buffer))
                                   :environment-variables)
                         (list (format "GEMINI_API_KEY=example-key-%d" (1+ index))
                               "EXAMPLE=setting"))))))
    (should (= calls 2))))

(ert-deftest agent-shell-google-api-key-resolution-failure-stops-launch ()
  "A failed credential resolver raises an error instead of becoming an API key."
  (let ((agent-shell-google-authentication
         (agent-shell-google-make-authentication :api-key (lambda () (error "Unavailable")))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'agent-shell--make-acp-client)
                 (lambda (&rest _) (ert-fail "Client must not launch"))))
        (should-error (agent-shell-google-make-gemini-client :buffer (current-buffer)))))))

(provide 'agent-shell-google-tests)
;;; agent-shell-google-tests.el ends here
