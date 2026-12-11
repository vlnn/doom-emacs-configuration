;;; test/ai-hermes-test.el -*- lexical-binding: t; -*-

(defvar agent-shell-command-prefix)
(defvar agent-shell-cwd-function)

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

(ert-deftest +ai--start-hermes/starts-agent-shell-in-root-on-the-hermes-config ()
  (let ((agent-shell-command-prefix #'+ai--agent-shell-jail-prefix)
        seen)
    (cl-letf (((symbol-function 'agent-shell-hermes-make-agent-config) (lambda () 'hermes-config))
              ((symbol-function 'agent-shell-start)
               (lambda (&rest keys)
                 (setq seen (list (plist-get keys :config) (funcall agent-shell-cwd-function))))))
      (+ai--start-hermes "/r/"))
    (ert-info ("start-hermes should start agent-shell on Hermes' config, with ROOT as the shell's directory")
      (should (equal '(hermes-config "/r/") seen)))))

(ert-deftest +ai--start-hermes/starts-nothing-when-agent-shell-would-skip-the-jail ()
  (let ((agent-shell-command-prefix nil)
        started)
    (+ai-hermes-test--jail-on
     (cl-letf (((symbol-function 'agent-shell-hermes-make-agent-config) #'ignore)
               ((symbol-function 'agent-shell-start) (lambda (&rest _) (setq started t))))
       (ert-info ("start-hermes should refuse rather than run Hermes unjailed")
         (should-error (+ai--start-hermes temporary-file-directory) :type 'user-error))
       (ert-info ("nothing should have been started")
         (should-not started))))))

(ert-deftest +ai/hermes/refuses-without-hermes-on-path ()
  (cl-letf (((symbol-function 'executable-find) #'ignore))
    (ert-info ("SPC 6 should say that hermes is not installed, not fail inside agent-shell")
      (should-error (+ai/hermes) :type 'user-error))))

(ert-deftest +ai/hermes/reviews-the-repo-as-hermes-then-starts-at-the-project-root ()
  (let (gated started)
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/hermes"))
              ((symbol-function '+project-root) (lambda () "/r/tree/"))
              ((symbol-function '+main-checkout) (lambda (_root) "/r/"))
              ((symbol-function '+ai--hermes-buffer) #'ignore)
              ((symbol-function '+ai-trust--gate)
               (lambda (agent root on-allow)
                 (setq gated (list agent root))
                 (funcall on-allow 'unchanged)))
              ((symbol-function '+ai--start-hermes) (lambda (root) (setq started root))))
      (+ai/hermes))
    (ert-info ("Hermes should get a review of its own, of the repo the project belongs to")
      (should (equal '(hermes "/r/") gated)))
    (ert-info ("Hermes should then start at the project root")
      (should (equal "/r/tree/" started)))))

(ert-deftest +ai/hermes/focuses-a-running-shell-without-a-review ()
  (let ((live (generate-new-buffer " *hermes*"))
        reviewed)
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/hermes"))
                    ((symbol-function '+project-root) (lambda () "/r/"))
                    ((symbol-function '+ai--hermes-buffer) (lambda (_root) live))
                    ((symbol-function '+ai-trust--gate) (lambda (&rest _) (setq reviewed t))))
            (+ai/hermes)
            (ert-info ("SPC 6 should show the Hermes shell this project already has")
              (should (eq live (current-buffer))))
            (ert-info ("a running shell has its inputs loaded, so no review should open")
              (should-not reviewed))))
      (kill-buffer live))))
