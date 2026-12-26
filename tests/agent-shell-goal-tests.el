;;; agent-shell-goal-tests.el --- Tests for goals in every agent -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-anthropic-cli)
(require 'agent-shell-codex-app-server)

(defun agent-shell-goal-tests--call (client commands body)
  "Call BODY in an idle shell with CLIENT whose agent advertises COMMANDS.
BODY receives a function that runs a function and returns the prompts
submitted or queued and the Codex requests sent by it, and a function
that has the agent reply with a text to a request for a goal."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (directory (file-name-as-directory (make-temp-file "agent-shell-goal-" t)))
           (default-directory directory)
           (agent-shell-dot-subdir-function (lambda (name) (expand-file-name name directory)))
           sent)
      (map-put! agent-shell--state :init-finished t)
      (map-put! agent-shell--state :client client)
      (map-put! agent-shell--state :available-commands
                (mapcar (lambda (name) `((name . ,name))) commands))
      (map-put! (map-elt agent-shell--state :session) :id "thread")
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-shell-buffer) (lambda (&rest _) (current-buffer)))
                    ((symbol-function 'agent-shell-initialized-p) #'always)
                    ((symbol-function 'agent-shell--prompt-input) #'ignore)
                    ((symbol-function 'agent-shell-cwd) (lambda () directory))
                    ((symbol-function 'shell-maker-busy) #'ignore)
                    ((symbol-function 'message) #'ignore)
                    ((symbol-function 'agent-shell-codex-app-server--client-started-p) #'always)
                    ((symbol-function 'agent-shell-codex-app-server--thread-current-p) #'always)
                    ((symbol-function 'agent-shell-codex-app-server--send-rpc-request)
                     (lambda (&rest args)
                       (push (cons (plist-get args :method) (plist-get args :params)) sent)))
                    ((symbol-function 'agent-shell--prompt-queue-enqueue)
                     (lambda (&rest args) (push (plist-get args :prompt) sent)))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest args)
                       (let ((request (list (cons :method "session/prompt"))))
                         (map-put! agent-shell--state :active-requests (list request))
                         (push (plist-get args :text) sent)
                         (agent-shell--emit-event
                          :event 'input-submitted
                          :data `((:prompt . ,(plist-get args :text)) (:request . ,request))))
                       t)))
            (funcall body
                     (lambda (function)
                       (setq sent nil)
                       (funcall function)
                       (prog1 (nreverse sent)
                         (map-put! agent-shell--state :active-requests nil)))
                     (lambda (text)
                       (agent-shell-write-goal)
                       (setq sent nil)
                       (agent-shell--emit-event :event 'agent-message-chunk
                                                :data `((:text-chunk . ,text)))
                       (agent-shell--emit-event
                        :event 'turn-complete
                        :data `((:request . ,(car (map-elt agent-shell--state :active-requests)))
                                (:stop-reason . "end_turn"))))))
        (delete-directory directory t)))))

(ert-deftest agent-shell-goal-codex-test ()
  "Codex goals never use its /goal command, which means something else."
  (agent-shell-goal-tests--call
   '((:backend . codex-app-server) (:thread-id . "thread")) '("goal" "thread-goal")
   (lambda (run write)
     (let ((base '((threadId . "thread") (origin . "user"))))
       (should (equal (funcall run (lambda () (funcall write "Sure. <goal>Ship it\n\nTest it</goal>")))
                      `(("thread/goal/set" ,@base (objective . "Ship it\n\nTest it") (status . "active")))))
       (should (equal (funcall run (lambda ()
                                     (agent-shell-goal "Ship it")
                                     (agent-shell-goal "pause")
                                     (agent-shell-goal "resume")
                                     (agent-shell-goal "clear")))
                      `(("thread/goal/set" ,@base (objective . "Ship it") (status . "active"))
                        ("thread/goal/set" ,@base (status . "paused"))
                        ("thread/goal/set" ,@base (status . "active"))
                        ("thread/goal/clear" ,@base))))
       (let ((objective (map-elt (cdar (funcall run (lambda () (agent-shell-goal (make-string 5000 ?x)))))
                                 'objective)))
         (should (<= (length objective) 4000))
         (should (string-match "in the file \\(.+?\\.md\\)" objective))
         (should (= (file-attribute-size (file-attributes (match-string 1 objective))) 5001)))))))

(ert-deftest agent-shell-goal-claude-test ()
  "Claude takes goals through /goal, and has no way to pause one."
  (agent-shell-goal-tests--call
   '((:backend . anthropic-cli)) '("goal")
   (lambda (run write)
     (should (equal (funcall run (lambda () (funcall write "<goal>Ship it</goal>"))) '("/goal Ship it")))
     (should (equal (funcall run (lambda () (agent-shell-goal "clear"))) '("/goal clear")))
     ;; Claude would pursue "pause" as a goal, and take "stop" as a control.
     (should-not (funcall run (lambda () (should-error (agent-shell-goal "pause") :type 'user-error))))
     (should-not (funcall run (lambda () (funcall write "<goal>stop</goal>"))))
     (should (equal (funcall run (lambda () (agent-shell-goal (make-string 8000 ?x))))
                    (list (concat "/goal " (make-string 8000 ?x)))))
     (should (<= (length (car (funcall run (lambda () (agent-shell-goal (make-string 8001 ?x))))))
                 (+ 8000 (length "/goal ")))))))

(ert-deftest agent-shell-goal-other-agent-test ()
  "Any agent with a /goal command can be given a goal; others say so."
  (agent-shell-goal-tests--call
   nil '("goal")
   (lambda (run write)
     (should (equal (funcall run (lambda () (funcall write "<goal>Ship it</goal>"))) '("/goal Ship it")))
     (should-error (agent-shell-goal "clear") :type 'user-error)
     (map-put! agent-shell--state :available-commands nil)
     (should-error (agent-shell-goal "Ship it") :type 'user-error)
     (should-error (agent-shell-write-goal) :type 'user-error))))

(provide 'agent-shell-goal-tests)

;;; agent-shell-goal-tests.el ends here
