;;; test/ai-hermes-test.el -*- lexical-binding: t; -*-

(defvar agent-shell-command-prefix)
(defvar agent-shell-cwd-function)
(defvar agent-shell-hermes-acp-command)

(defmacro +ai-hermes-test--jail-on (&rest body)
  "Run BODY as if sandbox-exec were installed and jailing on."
  `(let ((+ai-jail-enabled t)
         (+ai-jail-profile "/p/agent.sb"))
     (cl-letf (((symbol-function '+ai--jail-available-p) (lambda () t)))
       ,@body)))

(defvar-local +ai-hermes-test--identifier nil)

(defun +ai-hermes-test--shell (identifier directory)
  (with-current-buffer (generate-new-buffer " *shell*")
    (setq default-directory directory
          +ai-hermes-test--identifier identifier)
    (current-buffer)))

(defun +ai-hermes-test--config (buffer)
  (list (cons :identifier (buffer-local-value '+ai-hermes-test--identifier buffer))))

(ert-deftest +ai--hermes-command/runs-acp-as-the-given-profile ()
  (ert-info ("hermes-command should start Hermes' ACP server as the profile named")
    (should (equal '("hermes" "-p" "jail" "acp") (+ai--hermes-command "jail")))))

(ert-deftest +ai--agent-shell-jail-prefix/jails-the-agent-around-its-shell-directory ()
  (+ai-hermes-test--jail-on
   (with-temp-buffer
     (setq default-directory temporary-file-directory)
     (let ((prefix (+ai--agent-shell-jail-prefix (current-buffer))))
       (ert-info ("the prefix should run what follows under sandbox-exec with agent.sb")
         (should (equal '("sandbox-exec" "-f" "/p/agent.sb") (seq-take prefix 3))))
       (ert-info ("the prefix should make the shell's directory the jail's PROJECT")
         (should (member (concat "PROJECT=" (+ai--real-dir temporary-file-directory)) prefix)))
       (ert-info ("the prefix should leave the network open, as for hax")
         (should (member "NETWORK=open" prefix)))))))

(ert-deftest +ai--agent-shell-jail-prefix/keeps-a-local-session-on-loopback ()
  (+ai-hermes-test--jail-on
   (with-temp-buffer
     (setq default-directory temporary-file-directory)
     (setq-local +ai--agent-shell-network "local")
     (ert-info ("a shell started for a local model should get the loopback-only network, on restarts too")
       (should (member "NETWORK=local" (+ai--agent-shell-jail-prefix (current-buffer))))))))

(ert-deftest +ai--agent-shell-jail-prefix/adds-nothing-without-a-jail ()
  (let ((+ai-jail-enabled nil))
    (with-temp-buffer
      (ert-info ("with jailing off the prefix should be empty, so the agent's command runs as it is")
        (should-not (+ai--agent-shell-jail-prefix (current-buffer)))))))

(ert-deftest +ai--require-agent-shell-jail/refuses-a-prefix-that-is-not-the-jail ()
  (+ai-hermes-test--jail-on
   (let ((agent-shell-command-prefix '("docker" "exec")))
     (ert-info ("where the jail applies, an agent-shell that would not run agents through it should be refused")
       (should-error (+ai--require-agent-shell-jail temporary-file-directory) :type 'user-error)))
   (let ((agent-shell-command-prefix #'+ai--agent-shell-jail-prefix))
     (ert-info ("with the jail as agent-shell's command prefix nothing should be refused")
       (should-not (+ai--require-agent-shell-jail temporary-file-directory))))))

(ert-deftest +ai--require-agent-shell-jail/lets-unjailed-setups-start ()
  (let ((+ai-jail-enabled nil)
        (agent-shell-command-prefix nil))
    (ert-info ("where no jail applies, the prefix should not matter")
      (should-not (+ai--require-agent-shell-jail temporary-file-directory)))))

(ert-deftest +ai--hermes-buffer/finds-this-root-s-hermes-shell-only ()
  (let* ((root (file-name-as-directory (make-temp-file "hermes-root" t)))
         (elsewhere (file-name-as-directory (make-temp-file "hermes-other" t)))
         (wanted (+ai-hermes-test--shell 'hermes root))
         (shells (list (+ai-hermes-test--shell 'claude-code root)
                       (+ai-hermes-test--shell 'hermes elsewhere)
                       wanted)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () shells))
                  ((symbol-function 'agent-shell-get-config) #'+ai-hermes-test--config))
          (ert-info ("hermes-buffer should pick the Hermes shell started in this root, not another agent's or another root's")
            (should (eq wanted (+ai--hermes-buffer root))))
          (ert-info ("hermes-buffer should be nil for a root without a Hermes shell")
            (should-not (+ai--hermes-buffer temporary-file-directory))))
      (mapc #'kill-buffer shells)
      (delete-directory root t)
      (delete-directory elsewhere t))))

(ert-deftest +ai--hermes-buffer/is-nil-before-agent-shell-loads ()
  (cl-letf (((symbol-function 'agent-shell-buffers) nil))
    (ert-info ("hermes-buffer should find nothing, without loading agent-shell, while it is not loaded")
      (should-not (+ai--hermes-buffer temporary-file-directory)))))

;;; profiles and models

(ert-deftest +ai--hermes-profile-for/maps-each-model-to-its-jail-profile ()
  (let ((+ai-hermes-model-profiles '(("claude" . "jail") ("local" . "jail-local")))
        (+ai-hermes-profile "jail"))
    (pcase-dolist (`(,model . ,profile) '(("claude" . "jail") ("local" . "jail-local") (nil . "jail")))
      (ert-info ((format "model %S should run as the Hermes profile %s" model profile))
        (should (equal profile (+ai--hermes-profile-for model)))))))

(ert-deftest +ai--check-hermes-model/refuses-a-model-without-a-profile ()
  (let ((+ai-hermes-model-profiles '(("claude" . "jail") ("local" . "jail-local"))))
    (ert-info ("a model with a profile, or no model at all, should pass")
      (should-not (+ai--check-hermes-model "local"))
      (should-not (+ai--check-hermes-model nil)))
    (ert-info ("a model no jail profile exists for should stop the start, rather than run Hermes on its default")
      (should-error (+ai--check-hermes-model "gpt") :type 'user-error))))

(ert-deftest +ai--hermes-client-maker/starts-the-profile-and-pins-the-network ()
  (let ((agent-shell-hermes-acp-command '("hermes" "acp"))
        seen)
    (with-temp-buffer
      (let ((shell (current-buffer)))
        (cl-letf (((symbol-function 'agent-shell-hermes-make-client)
                   (lambda (&rest keys)
                     (setq seen (list agent-shell-hermes-acp-command (plist-get keys :buffer) (current-buffer))))))
          (with-temp-buffer
            (funcall (+ai--hermes-client-maker "jail-local" "local") shell)))
        (ert-info ("the client should be made for the shell, as the session's profile, from inside the shell buffer")
          (should (equal (list '("hermes" "-p" "jail-local" "acp") shell shell) seen)))
        (ert-info ("the shell should remember its jail network, for the prefix to read on every start")
          (should (equal "local" (buffer-local-value '+ai--agent-shell-network shell))))))
    (ert-info ("the command other Hermes shells start with should be left as it was")
      (should (equal '("hermes" "acp") agent-shell-hermes-acp-command)))))

(ert-deftest +ai--hermes-config/is-agent-shell-s-with-our-client-maker ()
  (cl-letf (((symbol-function 'agent-shell-hermes-make-agent-config)
             (lambda () (list (cons :identifier 'hermes) (cons :client-maker 'theirs))))
            ((symbol-function '+ai--hermes-client-maker) (lambda (profile network) (list 'ours profile network))))
    (let ((config (+ai--hermes-config "jail" "open")))
      (ert-info ("the config should stay agent-shell's Hermes config")
        (should (eq 'hermes (alist-get :identifier config))))
      (ert-info ("the config should make its client through the session's profile and network")
        (should (equal '(ours "jail" "open") (alist-get :client-maker config)))))))

;;; starting

(ert-deftest +ai--start-hermes/starts-agent-shell-in-root-as-the-model-s-profile ()
  (let ((agent-shell-command-prefix #'+ai--agent-shell-jail-prefix)
        (+ai-hermes-model-profiles '(("local" . "jail-local")))
        (+ai-pi-model-networks '(("local" . "local")))
        seen)
    (cl-letf (((symbol-function '+ai--hermes-config) (lambda (profile network) (list profile network)))
              ((symbol-function 'agent-shell-start)
               (lambda (&rest keys)
                 (setq seen (list (plist-get keys :config) (plist-get keys :session-id)
                                  (funcall agent-shell-cwd-function))))))
      (+ai--start-hermes "/r/" "local" "abc-123"))
    (ert-info ("start-hermes should start agent-shell in ROOT, as the model's profile and network, resuming the session given")
      (should (equal '(("jail-local" "local") "abc-123" "/r/") seen)))))

(ert-deftest +ai--start-hermes/starts-nothing-when-agent-shell-would-skip-the-jail ()
  (let ((agent-shell-command-prefix nil)
        started)
    (+ai-hermes-test--jail-on
     (cl-letf (((symbol-function '+ai--hermes-config) #'ignore)
               ((symbol-function 'agent-shell-start) (lambda (&rest _) (setq started t))))
       (ert-info ("start-hermes should refuse rather than run Hermes unjailed")
         (should-error (+ai--start-hermes temporary-file-directory) :type 'user-error))
       (ert-info ("nothing should have been started")
         (should-not started))))))

(defmacro +ai-hermes-test--launching (live &rest body)
  "Run BODY with hermes installed and the pieces of a launch recorded in `events'; LIVE is the running shell."
  (declare (indent 1))
  `(let (events)
     (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/hermes"))
               ((symbol-function '+main-checkout) (lambda (_root) "/r/"))
               ((symbol-function '+ai--hermes-buffer) (lambda (_root) ,live))
               ((symbol-function '+ai--hermes-profile-exists-p) (lambda (_profile) t))
               ((symbol-function 'pop-to-buffer) #'ignore)
               ((symbol-function '+ai-trust--gate)
                (lambda (agent root on-allow)
                  (push (list 'review agent root) events)
                  (funcall on-allow 'unchanged)))
               ((symbol-function '+ai--start-hermes)
                (lambda (root &optional model resume) (push (list 'start root model resume) events)))
               ((symbol-function '+ai--hand-hermes)
                (lambda (root &rest keys) (push (list 'hand root (plist-get keys :draft) (plist-get keys :send)) events))))
       ,@body)
     (setq events (nreverse events))))

(ert-deftest +ai--launch-hermes/reviews-prepares-starts-then-hands-over ()
  (let ((+ai-hermes-model-profiles '(("claude" . "jail")))
        (events (+ai-hermes-test--launching nil
                  (+ai--launch-hermes "/r/tree/" :draft "interview" :model "claude" :resume "abc-123"
                                      :review-root "/repo/" :prepare (lambda () (push '(prepare) events))))))
    (ert-info ("a fresh launch should review the repo named, run prepare, start on the model and session, then hand the draft over")
      (should (equal '((review hermes "/repo/") (prepare) (start "/r/tree/" "claude" "abc-123")
                       (hand "/r/tree/" "interview" nil))
                     events)))))

(ert-deftest +ai--launch-hermes/reviews-the-repo-a-worktree-belongs-to ()
  (let ((events (+ai-hermes-test--launching nil (+ai--launch-hermes "/r/tree/"))))
    (ert-info ("without a review root, the review should be of the main checkout the root belongs to")
      (should (equal '(review hermes "/r/") (car events))))))

(ert-deftest +ai--launch-hermes/hands-straight-to-a-running-shell ()
  (let* ((live (generate-new-buffer " *hermes*"))
         (events (unwind-protect
                     (+ai-hermes-test--launching live
                       (+ai--launch-hermes "/r/tree/" :draft "go" :send t :prepare (lambda () (push '(prepare) events))))
                   (kill-buffer live))))
    (ert-info ("a running shell has its inputs loaded: no review, no second start, only prepare and the hand-over")
      (should (equal '((prepare) (hand "/r/tree/" "go" t)) events)))))

(ert-deftest +ai--launch-hermes/refuses-without-hermes-on-path ()
  (cl-letf (((symbol-function 'executable-find) #'ignore))
    (ert-info ("a launch should say that hermes is not installed, not fail inside agent-shell")
      (should-error (+ai--launch-hermes "/r/") :type 'user-error))))

(ert-deftest +ai--launch-hermes/checks-the-model-before-any-review ()
  (let ((+ai-hermes-model-profiles '(("claude" . "jail")))
        reviewed)
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/hermes"))
              ((symbol-function '+ai-trust--gate) (lambda (&rest _) (setq reviewed t))))
      (ert-info ("a model without a profile should stop the launch")
        (should-error (+ai--launch-hermes "/r/" :model "gpt") :type 'user-error))
      (ert-info ("it should stop before the review opens")
        (should-not reviewed)))))

(ert-deftest +ai--launch-hermes/names-the-profile-that-was-never-created ()
  (let ((+ai-hermes-model-profiles '(("local" . "jail-local")))
        reviewed)
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/hermes"))
              ((symbol-function '+ai--hermes-buffer) #'ignore)
              ((symbol-function '+ai--hermes-profile-exists-p) #'ignore)
              ((symbol-function '+ai-trust--gate) (lambda (&rest _) (setq reviewed t))))
      (ert-info ("a start as a profile Hermes does not have should stop with the command that makes it")
        (should (equal "No Hermes profile jail-local yet; run: hermes profile create jail-local"
                       (cadr (should-error (+ai--launch-hermes "/r/" :model "local") :type 'user-error)))))
      (ert-info ("it should stop before the review opens")
        (should-not reviewed)))))

(ert-deftest +ai--launch-hermes/does-not-ask-a-running-shell-for-its-profile ()
  (let* ((live (generate-new-buffer " *hermes*"))
         (events (unwind-protect
                     (+ai-hermes-test--launching live
                       (cl-letf (((symbol-function '+ai--hermes-profile-exists-p) #'ignore))
                         (+ai--launch-hermes "/r/tree/")))
                   (kill-buffer live))))
    (ert-info ("a shell that is running has its profile: the hand-over should happen whatever the disk says")
      (should (equal '((hand "/r/tree/" nil nil)) events)))))

(ert-deftest +ai/hermes/launches-at-the-project-root ()
  (let (launched)
    (cl-letf (((symbol-function '+project-root) (lambda () "/r/tree/"))
              ((symbol-function '+ai--launch-hermes) (lambda (root &rest keys) (setq launched (cons root keys)))))
      (+ai/hermes))
    (ert-info ("SPC 6 should launch Hermes at the project root, with nothing to send")
      (should (equal '("/r/tree/") launched)))))

;;; talking to a shell

(defmacro +ai-hermes-test--with-shell (shell &rest body)
  "Run BODY with SHELL as the Hermes shell of every root."
  (declare (indent 1))
  `(cl-letf (((symbol-function '+ai--hermes-buffer) (lambda (_root) ,shell)))
     ,@body))

(ert-deftest +ai--send-hermes-input/queues-the-line-in-the-shell-of-this-directory ()
  (with-temp-buffer
    (let ((shell (current-buffer))
          sent)
      (+ai-hermes-test--with-shell shell
        (cl-letf (((symbol-function 'agent-shell-prompt-queue)
                   (lambda (prompt) (setq sent (list prompt (current-buffer))))))
          (ert-info ("send should say a shell took the line")
            (should (eq shell (with-temp-buffer (+ai--send-hermes-input "go" "feat/x")))))))
      (ert-info ("send should hand the line to agent-shell's queue from inside the shell, so a busy agent gets it next")
        (should (equal (list "go" shell) sent))))))

(ert-deftest +ai--send-hermes-input/says-when-no-shell-is-there ()
  (+ai-hermes-test--with-shell nil
    (ert-info ("send should return nil without a shell, so the flow can tell you to send it yourself")
      (should-not (+ai--send-hermes-input "go")))))

(ert-deftest +ai--prefill-hermes-input/inserts-without-sending ()
  (with-temp-buffer
    (let ((shell (current-buffer))
          inserted)
      (+ai-hermes-test--with-shell shell
        (cl-letf (((symbol-function 'agent-shell-insert) (lambda (&rest keys) (setq inserted keys))))
          (ert-info ("prefill should return the shell it wrote into")
            (should (eq shell (+ai--prefill-hermes-input "draft"))))))
      (ert-info ("prefill should insert the draft into the shell and not submit it")
        (should (equal (list "draft" shell nil)
                       (mapcar (lambda (key) (plist-get inserted key)) '(:text :shell-buffer :submit))))))))

(ert-deftest +ai--prefill-hermes-input/keeps-a-draft-nobody-took ()
  (let ((kill-ring nil))
    (+ai-hermes-test--with-shell nil
      (cl-letf (((symbol-function 'message) #'ignore))
        (ert-info ("prefill without a shell should return nil")
          (should-not (+ai--prefill-hermes-input "draft")))))
    (ert-info ("the draft should be on the kill ring instead")
      (should (equal "draft" (car kill-ring))))
    (ert-info ("no draft should mean nothing to do")
      (should-not (+ai--prefill-hermes-input nil)))))

(ert-deftest +ai--stop-hermes-session/kills-the-shell-of-the-root ()
  (let ((shell (generate-new-buffer " *hermes*")))
    (+ai-hermes-test--with-shell shell
      (ert-info ("stop should say it ended a session")
        (should (+ai--stop-hermes-session "/r/tree/" "feat/x"))))
    (ert-info ("stop should kill the shell, which shuts its agent down")
      (should-not (buffer-live-p shell))))
  (+ai-hermes-test--with-shell nil
    (ert-info ("stop should be nil for a root without a shell")
      (should-not (+ai--stop-hermes-session "/r/tree/")))))

(ert-deftest +ai--live-hermes-session-p/follows-the-shell ()
  (with-temp-buffer
    (+ai-hermes-test--with-shell (current-buffer)
      (ert-info ("a root with a Hermes shell should count as live")
        (should (eq t (+ai--live-hermes-session-p "/r/tree/" "feat/x"))))))
  (+ai-hermes-test--with-shell nil
    (ert-info ("a root without one should not")
      (should-not (+ai--live-hermes-session-p "/r/tree/")))))

(ert-deftest +ai--hand-hermes/sends-or-prefills-and-reports-the-session ()
  (with-temp-buffer
    (let ((shell (current-buffer))
          events)
      (+ai-hermes-test--with-shell shell
        (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                  ((symbol-function '+ai--send-hermes-input) (lambda (line &rest _) (push (list 'send line) events)))
                  ((symbol-function '+ai--prefill-hermes-input) (lambda (draft &rest _) (push (list 'prefill draft) events)))
                  ((symbol-function '+ai--report-hermes-session)
                   (lambda (buffer on-session) (push (list 'report buffer on-session) events))))
          (+ai--hand-hermes "/r/tree/" :draft "interview" :on-session 'recorder)
          (+ai--hand-hermes "/r/tree/" :draft "go" :send t)))
      (ert-info ("a draft should be prefilled, and sent only when asked; the session reported to whoever asked")
        (should (equal `((prefill "interview") (report ,shell recorder) (send "go") (report ,shell nil))
                       (nreverse events)))))))

(ert-deftest +ai--report-hermes-session/tells-the-id-now-or-when-the-session-exists ()
  (with-temp-buffer
    (let ((shell (current-buffer))
          (id "abc-123")
          told subscribed)
      (cl-letf (((symbol-function '+ai--agent-shell-session-id) (lambda (_buffer) id))
                ((symbol-function 'agent-shell-subscribe-to)
                 (lambda (&rest keys) (setq subscribed keys) 'token))
                ((symbol-function 'agent-shell-unsubscribe) #'ignore))
        (+ai--report-hermes-session shell (lambda (session) (push session told)))
        (ert-info ("a session that already has an id should be reported at once")
          (should (equal '("abc-123") told))
          (should-not subscribed))
        (setq id nil told nil)
        (+ai--report-hermes-session shell (lambda (session) (push session told)))
        (ert-info ("a session still starting should be waited for on the shell's init-session event")
          (should-not told)
          (should (equal (list shell 'init-session)
                         (list (plist-get subscribed :shell-buffer) (plist-get subscribed :event)))))
        (setq id "late-456")
        (funcall (plist-get subscribed :on-event) nil)
        (ert-info ("once the session exists its id should be reported")
          (should (equal '("late-456") told)))
        (ert-info ("nobody to tell should mean nothing to do")
          (should-not (+ai--report-hermes-session shell nil)))))))

;;; the grilling skill in the jail profiles

(ert-deftest +ai--hermes-profiles/lists-each-jail-profile-once ()
  (let ((+ai-hermes-profile "jail")
        (+ai-hermes-model-profiles '(("claude" . "jail") ("local" . "jail-local"))))
    (ert-info ("the profiles should be the default one and each model's, without repeats")
      (should (equal '("jail" "jail-local") (+ai--hermes-profiles))))))

(ert-deftest +ai--install-hermes-skill/copies-into-a-profile-that-exists ()
  (let* ((home (file-name-as-directory (make-temp-file "hermes-home" t)))
         (source (file-name-as-directory (make-temp-file "skill" t)))
         (+ai-hermes-home home))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "SKILL.md" source) (insert "grill"))
          (make-directory (expand-file-name "profiles/jail" home) t)
          (ert-info ("a profile that exists should get the skill under its skills directory")
            (should (equal (expand-file-name "profiles/jail/skills/grilling/" home)
                           (+ai--install-hermes-skill source "jail")))
            (should (file-exists-p (expand-file-name "profiles/jail/skills/grilling/SKILL.md" home))))
          (ert-info ("a profile that has the skill should be left as it is")
            (should-not (+ai--install-hermes-skill source "jail")))
          (ert-info ("a profile that was never created should not be made by copying a skill into it")
            (should-not (+ai--install-hermes-skill source "jail-local"))
            (should-not (file-exists-p (expand-file-name "profiles/jail-local" home)))))
      (delete-directory home t)
      (delete-directory source t))))

(ert-deftest +ai--hermes-interview-opening/names-the-skill-and-the-heading ()
  (ert-info ("the interview should open by asking Hermes for its grilling skill on the heading")
    (should (equal "Load your grilling skill and interview me about: Fix it"
                   (+ai--hermes-interview-opening "Fix it")))))
