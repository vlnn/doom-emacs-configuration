;;; my/ai/hermes.el -*- lexical-binding: t; -*-
;; Hermes Agent over ACP in agent-shell, SPC 6: reviewed like hax, jailed through
;; agent-shell's command prefix, run as the Hermes profile `+ai-hermes-profile' names.

(defvar agent-shell-command-prefix)
(defvar agent-shell-cwd-function)

(declare-function agent-shell-start "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-get-config "agent-shell")
(declare-function agent-shell-hermes-make-agent-config "agent-shell-hermes")

;;;###autoload
(defun +ai--agent-shell-jail-prefix (buffer)
  "What agent-shell runs an agent's command behind: the jail around shell BUFFER's directory.
Nil where no jail applies, so the command runs as it is."
  (+ai--jailed (buffer-local-value 'default-directory buffer) nil))

;;;###autoload
(defun +ai--agent-shell-jail-hooked-p ()
  (eq (bound-and-true-p agent-shell-command-prefix) #'+ai--agent-shell-jail-prefix))

;;;###autoload
(defun +ai--require-agent-shell-jail (root)
  (when (and (+ai--jail-applies-p root) (not (+ai--agent-shell-jail-hooked-p)))
    (user-error "agent-shell-command-prefix is not the jail; not starting Hermes unjailed")))

;;;###autoload
(defun +ai--hermes-shell-p (buffer root)
  (and (eq 'hermes (alist-get :identifier (agent-shell-get-config buffer)))
       (file-equal-p (buffer-local-value 'default-directory buffer) root)))

;;;###autoload
(defun +ai--hermes-buffer (root)
  "The Hermes shell started in ROOT, if agent-shell is loaded and has one."
  (when (fboundp 'agent-shell-buffers)
    (seq-find (lambda (buffer) (+ai--hermes-shell-p buffer root)) (agent-shell-buffers))))

;;;###autoload
(defun +ai--start-hermes (root)
  (require 'agent-shell nil t)
  (require 'agent-shell-hermes nil t)
  (+ai--require-agent-shell-jail root)
  (let ((agent-shell-cwd-function (lambda () root)))
    (agent-shell-start :config (agent-shell-hermes-make-agent-config))))

;;;###autoload
(defun +ai/hermes ()
  "Start or focus Hermes in agent-shell at the project root, reviewing the repo first when due."
  (interactive)
  (unless (executable-find "hermes")
    (user-error "hermes is not on PATH"))
  (let ((root (+project-root)))
    (if-let* ((live (+ai--hermes-buffer root)))
        (pop-to-buffer live)
      (+ai-trust--gate 'hermes (+main-checkout root)
                       (lambda (_verdict) (+ai--start-hermes root))))))
