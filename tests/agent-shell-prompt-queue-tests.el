;;; agent-shell-prompt-queue-tests.el --- Recover unsent prompts -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)

(defvar agent-shell-queue-test--busy nil)

(defmacro agent-shell-queue-test--with-store (&rest body)
  "Run BODY with a private queue directory and no real agent."
  (declare (indent 0))
  `(let* ((user-emacs-directory (make-temp-file "queue-test-" t))
          (default-directory (file-name-as-directory user-emacs-directory))
          (agent-shell-prompt-queue-persist t)
          (agent-shell-inhibit-system-sleep nil)
          (agent-shell-a2a-auto-enable nil)
          (sent nil))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell--prompt-queue-echo) #'ignore)
                   ((symbol-function 'agent-shell--update-fragment) #'ignore)
                   ((symbol-function 'agent-shell-a2a--auto-expose) #'ignore)
                   ((symbol-function 'agent-shell--insert-to-shell-buffer)
                    (lambda (&rest args) (push (plist-get args :text) sent)))
                   ((symbol-function 'shell-maker-busy) (lambda (&rest _) agent-shell-queue-test--busy)))
           ,@body)
       (delete-directory user-emacs-directory t))))

(defmacro agent-shell-queue-test--session (id &rest body)
  "Run BODY in a fresh shell with session ID."
  (declare (indent 1))
  `(with-temp-buffer
     (setq-local major-mode 'agent-shell-mode)
     (setq-local agent-shell--state
                 (agent-shell--make-state :buffer (current-buffer)
                                          :agent-config '((:identifier . test))))
     (map-put! agent-shell--state :session (list (cons :id ,id)))
     (agent-shell--emit-event :event 'init-session)
     ,@body))

(ert-deftest agent-shell-queue-persist-reopen-paused ()
  "Keep plain text, explicit edits, removal and the draft across resumes."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "id"
      (let ((agent-shell-queue-test--busy t))
        (agent-shell-prompt-queue (propertize "excerpt" 'agent-shell-region-id 1
                                              'agent-shell-region-text "two\nlines \u00e9"))
        (agent-shell-busy-submit-queue "remove this")
        (agent-shell-prompt-queue "last"))
      (should (= #o600 (file-modes (agent-shell--prompt-queue-file)))))
    (agent-shell-queue-test--session "id"
      (agent-shell--emit-event :event 'init-session)
      (should (equal '("two\nlines \u00e9" "remove this" "last")
                     (map-elt agent-shell--state :pending-prompts)))
      (agent-shell--prompt-queue-process-next)
      (should-not sent)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ collection &rest _) (caar collection)))
                ((symbol-function 'agent-shell--prompt-queue-read)
                 (lambda (&rest args) (concat (plist-get args :initial) "!")))
                ((symbol-function 'y-or-n-p) #'always))
        (agent-shell-prompt-queue-edit)
        (agent-shell-prompt-queue-remove 1)))
    (agent-shell-queue-test--session "id"
      (insert "draft")
      (cl-letf (((symbol-function 'agent-shell--prompt-input-start) (lambda () (point-min))))
        (agent-shell-prompt-queue-resume))
      (should (equal sent '("two\nlines \u00e9!\n\nlast")))
      (should (equal (buffer-string) "draft"))
      (should-not (file-exists-p (agent-shell--prompt-queue-file))))
    (agent-shell-queue-test--session "id"
      (should-not (map-elt agent-shell--state :pending-prompts)))))

(ert-deftest agent-shell-queue-persist-user-only ()
  "An equal steer fallback and gateway text do not become user prompts."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "id"
      (let ((agent-shell-queue-test--busy t)
            (agent-shell-prompt-queue-persist nil))
        (agent-shell-prompt-queue "disabled")
        (should-not (file-exists-p (agent-shell--prompt-queue-file))))
      (let ((agent-shell-queue-test--busy t))
        (agent-shell-prompt-queue "same")
        (agent-shell-prompt-send-immediately "same")
        (let ((agent-shell-a2a--dispatch-buffer (current-buffer)))
          (agent-shell-prompt-queue "gateway")))
      (should (= 4 (length (map-elt agent-shell--state :pending-prompts)))))
    (agent-shell-queue-test--session "other"
      (should-not (map-elt agent-shell--state :pending-prompts)))
    (let ((default-directory temporary-file-directory))
      (agent-shell-queue-test--session "id"
        (should-not (map-elt agent-shell--state :pending-prompts))))
    (agent-shell-queue-test--session "id"
      (should (equal '("same") (map-elt agent-shell--state :pending-prompts)))
      (map-put! agent-shell--state :session '((:id . "different")))
      (agent-shell-prompt-queue-resume)
      (should-not sent))))

(ert-deftest agent-shell-queue-persist-follows-live-clear ()
  "A live /clear moves the remaining queue before the next submission."
  (require 'agent-shell-anthropic-cli)
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "before"
      (let ((client (list (cons :backend 'anthropic-cli)
                          (cons :context-buffer (current-buffer))
                          (cons :session-id "before")))
            (old (agent-shell--prompt-queue-file)))
        (map-put! agent-shell--state :client client)
        (map-put! agent-shell--state :available-commands '(((name . "clear"))))
        (agent-shell-busy-submit-queue "/clear")
        (agent-shell-busy-submit-queue "do X")
        (agent-shell--prompt-queue-process-next)
        (should (equal sent '("/clear")))
        (agent-shell-anthropic-cli--adopt-session client "after")
        (agent-shell--emit-event :event 'turn-complete)
        (should-not (file-exists-p old))
        (agent-shell-queue-test--session "after"
          (should agent-shell--prompt-queue-paused)
          (should (equal (map-elt agent-shell--state :pending-prompts) '("do X"))))
        (agent-shell--prompt-queue-process-next)
        (should (equal sent '("do X" "/clear")))
        (should-not (file-exists-p (agent-shell--prompt-queue-file)))))))

(ert-deftest agent-shell-queue-persist-retry-after-move ()
  "A failed dequeue after an ID change leaves one recoverable copy."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "first"
      (agent-shell-busy-submit-queue "mine")
      (map-put! (map-elt agent-shell--state :session) :id "second")
      (cl-letf (((symbol-function 'agent-shell--prompt-queue-write)
                 (lambda (&rest _) (error "Disk full"))))
        (agent-shell--prompt-queue-process-next))
      (should agent-shell--prompt-queue-paused)
      (should-not sent)
      (agent-shell-queue-test--session "first"
        (should-not (map-elt agent-shell--state :pending-prompts)))
      (agent-shell-queue-test--session "second"
        (should (equal (map-elt agent-shell--state :pending-prompts) '("mine"))))
      (agent-shell-prompt-queue-resume)
      (should (equal sent '("mine")))
      (should-not (file-exists-p (agent-shell--prompt-queue-file))))))

(ert-deftest agent-shell-queue-persist-conflicting-move ()
  "Changing a live ID cannot overwrite another queue or steal its prompts."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "other"
      (agent-shell-busy-submit-queue "theirs"))
    (agent-shell-queue-test--session "first"
      (agent-shell-busy-submit-queue "mine")
      (map-put! (map-elt agent-shell--state :session) :id "other")
      (agent-shell--prompt-queue-process-next)
      (should agent-shell--prompt-queue-paused)
      (should-not sent))
    (agent-shell-queue-test--session "first"
      (should (equal (map-elt agent-shell--state :pending-prompts) '("mine"))))
    (agent-shell-queue-test--session "other"
      (should (equal (map-elt agent-shell--state :pending-prompts) '("theirs"))))))

(ert-deftest agent-shell-queue-persist-selection-preserves-unsent-text ()
  "A selected session must not take over or silently discard pending work."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "first"
      (let ((kill-ring nil)
            (kill-ring-yank-pointer nil)
            (interprogram-cut-function (lambda (&rest _) (ert-fail "Clipboard export"))))
        (agent-shell-busy-submit-queue "mine")
        (agent-shell--prompt-queue-enqueue :prompt "unsaved")
        (map-put! agent-shell--state :session '((:id . "selected")))
        (agent-shell--emit-event :event 'init-session)
        (should-not (map-elt agent-shell--state :pending-prompts))
        (should (equal (car kill-ring) "mine\n\nunsaved"))
        (should-not sent)))
    (agent-shell-queue-test--session "first"
      (should agent-shell--prompt-queue-paused)
      (should (equal (map-elt agent-shell--state :pending-prompts) '("mine"))))))

(ert-deftest agent-shell-queue-persist-late-id-without-init ()
  "Early entries have no old file to compare against on the next write."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session nil
      (agent-shell-busy-submit-queue "early")
      (map-put! agent-shell--state :session '((:id . "now-known")))
      (agent-shell-busy-submit-queue "later")
      (agent-shell-queue-test--session "now-known"
        (should agent-shell--prompt-queue-paused)
        (should (equal (map-elt agent-shell--state :pending-prompts) '("early" "later"))))
      (agent-shell--prompt-queue-process-next)
      (should (equal sent '("early\n\nlater"))))
    (agent-shell-queue-test--session nil
      (agent-shell-busy-submit-queue "only")
      (map-put! agent-shell--state :session '((:id . "next")))
      (agent-shell--prompt-queue-process-next)
      (should (equal sent '("only" "early\n\nlater")))
      (should-not (file-exists-p (agent-shell--prompt-queue-file))))))

(ert-deftest agent-shell-queue-persist-uncertain-delivery ()
  "Once submission begins the disk queue must contain only later prompts."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "id"
      (agent-shell-busy-submit-queue "first")
      (agent-shell-busy-submit-queue "second")
      (let ((agent-shell-prompt-queue-merge nil) at-send)
        (cl-letf (((symbol-function 'agent-shell--insert-to-shell-buffer)
                   (lambda (&rest _)
                     (agent-shell-queue-test--session "id"
                       (setq at-send (map-elt agent-shell--state :pending-prompts)))
                     (error "Connection lost"))))
          (should-error (agent-shell--prompt-queue-process-next)))
        (should (equal '("second") at-send))))
    (agent-shell-queue-test--session "id"
      (agent-shell-prompt-queue-resume)
      (should (equal sent '("second"))))))

(ert-deftest agent-shell-queue-persist-blocks-stale-or-failed-writes ()
  "Do not send from a stale copy or before retiring the saved entry."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "id"
      (agent-shell-busy-submit-queue "one")
      (cl-letf (((symbol-function 'agent-shell--prompt-queue-write)
                 (lambda (&rest _) (error "Disk full"))))
        (agent-shell--prompt-queue-process-next))
      (should-not sent)
      (agent-shell-queue-test--session "id"
        (agent-shell-prompt-queue-resume))
      (agent-shell-prompt-queue-resume)
      (should (equal sent '("one"))))))

(ert-deftest agent-shell-queue-persist-reroute-before-steering ()
  "Even an interrupted steer can never be recovered as a queued prompt."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session "id"
      (agent-shell-busy-submit-queue "first")
      (agent-shell-busy-submit-queue "steer")
      (let ((agent-shell-queue-test--busy t))
        (cl-letf (((symbol-function 'y-or-n-p) #'always)
                  ((symbol-function 'agent-shell-steering-supported-p) #'always)
                  ((symbol-function 'agent-shell--send-steering)
                   (lambda (_prompt) (error "No acknowledgement"))))
          (should-error (agent-shell-busy-submit-reroute-queue-to-steer)))))
    (agent-shell-queue-test--session "id"
      (should (equal '("first") (map-elt agent-shell--state :pending-prompts))))))

(ert-deftest agent-shell-queue-persist-first-turn-and-private-files ()
  "Save early prompts on initialization and refuse to load exposed files."
  (agent-shell-queue-test--with-store
    (agent-shell-queue-test--session nil
      (agent-shell-busy-submit-queue "early")
      (map-put! agent-shell--state :session '((:id . "id")))
      (agent-shell--emit-event :event 'init-session)
      (should-not agent-shell--prompt-queue-paused))
    (agent-shell-queue-test--session "id"
      (should agent-shell--prompt-queue-paused)
      (set-file-modes (agent-shell--prompt-queue-file) #o644))
    (agent-shell-queue-test--session "id"
      (should-not (map-elt agent-shell--state :pending-prompts))
      (should-error (agent-shell-busy-submit-queue "new"))
      (set-file-modes (agent-shell--prompt-queue-file) #o600))
    (agent-shell-queue-test--session "id"
      (should (equal '("early") (map-elt agent-shell--state :pending-prompts)))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (agent-shell-prompt-queue-remove))
      (should-not (file-exists-p (agent-shell--prompt-queue-file)))
      (should-not sent))))

;;; agent-shell-prompt-queue-tests.el ends here
