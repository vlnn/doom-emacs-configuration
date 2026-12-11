;;; my/ai/hermes.el -*- lexical-binding: t; -*-
;; Hermes Agent over ACP in agent-shell: SPC 6, and the tasks agent a task names with :AGENT: hermes.
;; Reviewed like hax, jailed through agent-shell's command prefix, run as a Hermes profile of its own.

(require 'map)

(defvar agent-shell-command-prefix)
(defvar agent-shell-cwd-function)
(defvar agent-shell-hermes-acp-command)
(defvar agent-shell--state)

(declare-function agent-shell-start "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-get-config "agent-shell")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function agent-shell-prompt-queue "agent-shell-prompt-queue")
(declare-function agent-shell-hermes-make-agent-config "agent-shell-hermes")
(declare-function agent-shell-hermes-make-client "agent-shell-hermes")

(defvar-local +ai--agent-shell-network nil
  "The jail network this shell's agent started with; nil means open.")
(put '+ai--agent-shell-network 'permanent-local t)

;;; the jail

;;;###autoload
(defun +ai--agent-shell-jail-prefix (buffer)
  "What agent-shell runs an agent's command behind: the jail around shell BUFFER's directory.
Nil where no jail applies, so the command runs as it is."
  (+ai--jailed (buffer-local-value 'default-directory buffer) nil
               (buffer-local-value '+ai--agent-shell-network buffer)))

;;;###autoload
(defun +ai--agent-shell-jail-hooked-p ()
  (eq (bound-and-true-p agent-shell-command-prefix) #'+ai--agent-shell-jail-prefix))

;;;###autoload
(defun +ai--require-agent-shell-jail (root)
  (when (and (+ai--jail-applies-p root) (not (+ai--agent-shell-jail-hooked-p)))
    (user-error "agent-shell-command-prefix is not the jail; not starting Hermes unjailed")))

;;; profiles and models

;;;###autoload
(defun +ai--hermes-profiles ()
  "Every Hermes profile sessions started here may run as."
  (seq-uniq (cons +ai-hermes-profile (mapcar #'cdr +ai-hermes-model-profiles))))

;;;###autoload
(defun +ai--check-hermes-model (model)
  "Refuse a tasks.org MODEL no jail profile exists for, rather than run Hermes on its default."
  (when (and model (not (assoc model +ai-hermes-model-profiles)))
    (user-error "No Hermes profile for :MODEL: %s; set one of %s, or add it to `+ai-hermes-model-profiles'"
                model (string-join (mapcar #'car +ai-hermes-model-profiles) ", "))))

;;;###autoload
(defun +ai--hermes-profile-for (model)
  (if model
      (cdr (assoc model +ai-hermes-model-profiles))
    +ai-hermes-profile))

;;;###autoload
(defun +ai--hermes-client-maker (profile network)
  "A client maker for a shell that runs Hermes as PROFILE on jail NETWORK, on every start of that shell."
  (lambda (buffer)
    (with-current-buffer buffer
      (setq-local +ai--agent-shell-network network)
      (let ((agent-shell-hermes-acp-command (+ai--hermes-command profile)))
        (agent-shell-hermes-make-client :buffer buffer)))))

;;;###autoload
(defun +ai--hermes-config (profile network)
  (let ((config (copy-alist (agent-shell-hermes-make-agent-config))))
    (setf (alist-get :client-maker config) (+ai--hermes-client-maker profile network))
    config))

;;;###autoload
(defun +ai--hermes-profile-exists-p (profile)
  (file-directory-p (expand-file-name (concat "profiles/" profile) +ai-hermes-home)))

;;;###autoload
(defun +ai--require-hermes-profile (profile)
  (unless (+ai--hermes-profile-exists-p profile)
    (user-error "No Hermes profile %s yet; run: hermes profile create %s" profile profile)))

;;; shells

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
(defun +ai--live-hermes-session-p (root &optional _session)
  (and (+ai--hermes-buffer root) t))

;;;###autoload
(defun +ai--stop-hermes-session (root &optional _session)
  "End the Hermes shell of ROOT; killing it shuts the agent and its process group down. Nil without one."
  (when-let* ((shell (+ai--hermes-buffer root)))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer shell))
    t))

;;;###autoload
(defun +ai--send-hermes-input (line &optional _session)
  "Send LINE to the Hermes shell of this directory, queued while the agent is busy; nil without a shell."
  (when-let* ((shell (+ai--hermes-buffer default-directory)))
    (with-current-buffer shell
      (agent-shell-prompt-queue line))
    shell))

;;;###autoload
(defun +ai--keep-draft (draft)
  (kill-new draft)
  (message "No Hermes shell here; draft is on the kill ring: %s" draft)
  nil)

;;;###autoload
(defun +ai--prefill-hermes-input (draft &optional _session)
  "Put DRAFT into the input of this directory's Hermes shell, unsent; on the kill ring without a shell."
  (when draft
    (if-let* ((shell (+ai--hermes-buffer default-directory)))
        (progn (agent-shell-insert :text draft :shell-buffer shell)
               shell)
      (+ai--keep-draft draft))))

;;;###autoload
(defun +ai--hermes-interview-opening (heading)
  (format "Load your grilling skill and interview me about: %s" heading))

;;; sessions

;;;###autoload
(defun +ai--agent-shell-session-id (buffer)
  (map-nested-elt (buffer-local-value 'agent-shell--state buffer) '(:session :id)))

;;;###autoload
(defun +ai--await-hermes-session (buffer on-session)
  (let (token)
    (setq token (agent-shell-subscribe-to
                 :shell-buffer buffer
                 :event 'init-session
                 :on-event (lambda (_event)
                             (agent-shell-unsubscribe :subscription token)
                             (funcall on-session (+ai--agent-shell-session-id buffer)))))))

;;;###autoload
(defun +ai--report-hermes-session (buffer on-session)
  "Tell ON-SESSION the id of BUFFER's ACP session, now or once it exists."
  (when on-session
    (if-let* ((id (+ai--agent-shell-session-id buffer)))
        (funcall on-session id)
      (+ai--await-hermes-session buffer on-session))))

;;; starting

;;;###autoload
(defun +ai--start-hermes (root &optional model resume)
  "Start a Hermes shell in ROOT as MODEL's profile, reopening the session RESUME names."
  (require 'agent-shell nil t)
  (require 'agent-shell-hermes nil t)
  (+ai--require-agent-shell-jail root)
  (let ((agent-shell-cwd-function (lambda () root)))
    (agent-shell-start :config (+ai--hermes-config (+ai--hermes-profile-for model) (+ai--pi-network model))
                       :session-id resume)))

;;;###autoload
(cl-defun +ai--hand-hermes (root &key draft send on-session &allow-other-keys)
  "Show ROOT's Hermes shell, give it DRAFT (sent at once with SEND) and report its session to ON-SESSION."
  (when-let* ((shell (+ai--hermes-buffer root)))
    (pop-to-buffer shell)
    (let ((default-directory root))
      (if (and send draft)
          (+ai--send-hermes-input draft)
        (+ai--prefill-hermes-input draft)))
    (+ai--report-hermes-session shell on-session)))

;;;###autoload
(cl-defun +ai--open-hermes (root &rest args &key prepare model resume &allow-other-keys)
  (when prepare
    (funcall prepare))
  (unless (+ai--hermes-buffer root)
    (+ai--start-hermes root model resume))
  (apply #'+ai--hand-hermes root args))

;;;###autoload
(cl-defun +ai--launch-hermes (root &rest args &key model review-root &allow-other-keys)
  "Start or focus Hermes in ROOT once the repo review allows it; the keys are `+ai--launch-pi''s.
MODEL picks the profile and jail network of a shell that is not running yet, RESUME the
session it reopens; ON-SESSION is told the session's id. A running shell skips the review."
  (unless (executable-find "hermes")
    (user-error "hermes is not on PATH"))
  (+ai--check-hermes-model model)
  (if (+ai--hermes-buffer root)
      (apply #'+ai--open-hermes root args)
    (+ai--require-hermes-profile (+ai--hermes-profile-for model))
    (+ai-trust--gate 'hermes (or review-root (+main-checkout root))
                     (lambda (_verdict) (apply #'+ai--open-hermes root args)))))

;;;###autoload
(defun +ai/hermes ()
  "Start or focus Hermes in agent-shell at the project root, reviewing the repo first when due."
  (interactive)
  (+ai--launch-hermes (+project-root)))

;;; the grilling skill, which Hermes reads from its profile, not from the project

;;;###autoload
(defun +ai--hermes-skill-dir (profile)
  (expand-file-name (format "profiles/%s/skills/grilling/" profile) +ai-hermes-home))

;;;###autoload
(defun +ai--install-hermes-skill (source profile)
  "Copy the skill at SOURCE into PROFILE and return where it went; nil when PROFILE is missing or has it."
  (let ((target (+ai--hermes-skill-dir profile)))
    (when (and (+ai--hermes-profile-exists-p profile) (not (file-exists-p target)))
      (copy-directory source target nil t t)
      target)))

;;;###autoload
(defun +ai/hermes-install-skill ()
  "Give every jail profile that exists this config's grilling skill, so a task's interview can run on Hermes."
  (interactive)
  (let* ((source (expand-file-name ".agents/skills/grilling/" doom-user-dir))
         (installed (delq nil (mapcar (apply-partially #'+ai--install-hermes-skill source) (+ai--hermes-profiles))))
         (missing (seq-remove #'+ai--hermes-profile-exists-p (+ai--hermes-profiles))))
    (message "grilling skill: %s%s"
             (if installed (concat "copied to " (string-join installed ", ")) "nothing to copy")
             (if missing (format "; no such profile yet: %s" (string-join missing ", ")) ""))))
