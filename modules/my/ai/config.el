;;; my/ai/config.el -*- lexical-binding: t; -*-

;;; llama-server

(defconst +ai-llama-host "127.0.0.1:8080")
(defconst +ai-fast-model 'qwopus-coder)
(defconst +ai-think-model 'qwopus-reason)

(defconst +ai-llama-fallback-models
  '(qwopus-reason qwopus-coder qwopus-fast gpt-oss-20b))

(defun +ai--llama-url (path)
  (concat "http://" +ai-llama-host path))

(defun +ai--llama-model-ids (json)
  (mapcar (lambda (m) (intern (alist-get 'id m)))
          (alist-get 'data json)))

(defun +ai--llama-fetch-models ()
  (with-current-buffer (url-retrieve-synchronously (+ai--llama-url "/v1/models") t t 2)
    (goto-char url-http-end-of-headers)
    (let ((json-key-type 'symbol)
          (json-array-type 'list))
      (+ai--llama-model-ids (json-read)))))

(defun +ai--llama-models ()
  (or (ignore-errors (+ai--llama-fetch-models))
      +ai-llama-fallback-models))

(defun +ai--llama-backend ()
  (gptel-make-openai "llama-server"
    :host +ai-llama-host
    :protocol "http"
    :endpoint "/v1/chat/completions"
    :key "llama-server"
    :stream t
    :models (+ai--llama-models)))

(defun +ai--install-llama-backend ()
  (setq gptel-backend (+ai--llama-backend)
        gptel-quick-backend gptel-backend
        gptel-magit-backend gptel-backend))

(defun +ai/refresh-llama-models ()
  "Re-read the served model list after editing llama-server/config.ini."
  (interactive)
  (+ai--install-llama-backend)
  (message "gptel models: %s" (gptel-backend-models gptel-backend)))

(set-popup-rule! "^\\*llama-server\\*$"
  :side 'right :size 0.4 :select t :quit nil :ttl nil)

;;; gptel

(defun +ai--without-trailing-newlines (bounds)
  (cons (car bounds)
        (save-excursion (goto-char (cdr bounds)) (skip-chars-backward "\n" (car bounds)) (point))))

(defun +ai--bounds-at-point (&optional whole-defun)
  "(BEG . END) of the region when active, else the current line, or the defun when WHOLE-DEFUN."
  (+ai--without-trailing-newlines
   (cond ((use-region-p) (cons (region-beginning) (region-end)))
         ((and whole-defun (bounds-of-thing-at-point 'defun)))
         (t (cons (line-beginning-position) (line-end-position))))))

(defun +ai--text-at-point (&optional whole-defun)
  "Region when active, else the current line, or the defun when WHOLE-DEFUN."
  (pcase-let ((`(,beg . ,end) (+ai--bounds-at-point whole-defun)))
    (buffer-substring-no-properties beg end)))

(after! gptel
  (setq gptel-model +ai-fast-model
        gptel-include-reasoning 'ignore
        gptel-rewrite-default-action 'dispatch)
  (+ai--install-llama-backend)
  (setf (alist-get 'review gptel-directives)
        "You review code. Flag non-idiomatic constructs, missing or weak test cases, oversized functions, and asserts lacking explanation strings. Be terse."
        (alist-get 'plan gptel-directives)
        "You plan TDD work. Given a function or feature, list the failing tests to write first (in order) and the small named functions to implement. No code yet."
        (alist-get 'test gptel-directives)
        "You write pytest tests. Parametrize aggressively, mock with pytest-mock (never unittest.mock), give every assert an explanation string of the form 'X should Y'. Small named helpers over fixtures with logic. Output only code."
        (alist-get 'clojure gptel-directives)
        "You answer about idiomatic Clojure. Prefer threading macros, destructuring, and the seq library. Show minimal examples."))

;;; gptel-quick — SPC e e

(after! gptel
  (setq gptel-quick-model +ai-fast-model
        gptel-quick-word-count 24
        gptel-quick-timeout 60))

(defun +ai/quick (&optional whole-defun)
  "gptel-quick on the region, else the current line (defun with WHOLE-DEFUN)."
  (interactive "P")
  (gptel-quick (+ai--text-at-point whole-defun)))

(map! :leader
      (:prefix ("e" . "explain")
       :desc "Line, quickly"   "e" #'+ai/quick
       :desc "Line by line"    "a" #'+ai/annotate
       :desc "Line by line, popup" "A" #'+ai/annotate-popup
       :desc "What buffer does" "b" #'+ai/summarize
       :desc "What defun does"  "d" #'+ai/explain-defun))



;;; knobs the autoload files read

(defvar +ai-flymake-provider 'llama
  "Who reviews: `llama' for the local llama-server (the default) or `claude'.")

(defvar +ai-flymake-claude-model 'claude-sonnet-4-6)

(defvar +ai-flymake-max-lines 400
  "Buffers longer than this are not sent for review.")

(defvar +ai-flymake-display 'column
  "Where findings show: `column', aligned just past the code; `margin', the window's
right margin; or `eol', right after each line.")

(defvar +ai-flymake-column nil
  "Column the `column' display aligns to; nil means two past the longest line or `fill-column'.")

(defvar +ai-flymake-margin-width 48)

(defvar +ai-flymake-wrap-width nil
  "Width the `column' display wraps findings to; nil means what is left of the window.")

(defvar +ai-flymake-ignore-regexps
  '("\\`secrets\\.el\\'" "\\`\\.env\\(\\.\\|\\'\\)" "\\`\\.authinfo" "\\`\\.netrc\\'" "\\.pem\\'" "\\.key\\'")
  "File names, matched against the base name, never sent for review: they hold secrets.")

(defvar +ai-flymake-skip-ignored t
  "Whether files git ignores are left out too; they are usually generated, local or secret.")

(defvar +ai-flymake-off nil
  "Non-nil keeps the buffer from AI review. Set it file-locally for one file, or in
.dir-locals.el as ((nil . ((+ai-flymake-off . t)))) for a whole project; `SPC o l x'
and `SPC o l X' flip it for the session.")
(put '+ai-flymake-off 'safe-local-variable #'booleanp)

;; flymake 1.4+ runs no backend in a buffer `trusted-content-p' rejects; the review only reads the buffer
(put '+ai-flymake-backend 'flymake-always-safe t)

(defvar +ai-flymake-yield t
  "Whether a line's findings step aside to the nearest free row while point is on that line,
so the line can be edited with nothing glued to its end.")

(defvar +ai-summarize-model nil
  "Model `SPC e b' summarizes with; nil means `+ai-fast-model', C-u means `+ai-think-model'.")

(defvar +ai-trust-store-file (expand-file-name "~/.pi/agent/trust.json"))

(defvar +ai-trust-reviews-file
  (expand-file-name "ai-trust-reviews.el"
                    (if (boundp 'doom-cache-dir) doom-cache-dir user-emacs-directory)))

(defvar +ai-trust-own-emails nil
  "Commit emails that count as yours besides git's user.email, e.g. other machines.")

(defvar +ai-pi-model-args
  '(("local" "--model" "qwopus-coder")
    ("claude" "--provider" "anthropic" "--model" "claude-sonnet-4-6"))
  "pi CLI flags for each tasks.org :MODEL: value, used when a session starts.")

(defvar +ai-pi-model-networks '(("local" . "local"))
  "Jail network for each tasks.org :MODEL: value; other models get \"open\".")

(defconst +ai-hermes-profile "jail"
  "The Hermes profile SPC 6 runs as; agent.sb lets a jailed run write it and no other part of ~/.hermes.")

(defvar +ai-hermes-model-profiles '(("claude" . "jail") ("local" . "jail-local"))
  "The Hermes profile each tasks.org :MODEL: value runs as: a profile holds its model, so one per model.
Each needs its own write rule in agent.sb; the jail network is `+ai-pi-model-networks''s.")

(defvar +ai-hermes-home (expand-file-name "~/.hermes/")
  "Where Hermes keeps its profiles.")

;;; annotated explanation — SPC e a, beside the code; SPC e A in a popup

(defvar +ai-annotate-display 'column
  "Where annotations show: `column', `margin' or `eol', as for the review; the review's
column, wrap and margin widths apply.")

(add-hook 'doom-escape-hook #'+ai--annotate-clear)

(set-popup-rule! "^\\*gptel-annotate\\*$"
  :side 'right :size 0.5 :select t :quit t :ttl nil)


;;; summary of a buffer — SPC e b

(set-popup-rule! "^\\*gptel-summary\\*$"
  :side 'right :size 0.4 :select t :quit t :ttl nil)


;;; implement at point — SPC o l i

(map! :leader :desc "Implement here" "o l i" #'+ai/implement)

;;; AI review through Flymake — SPC o l r / SPC o l R

(map! :leader
      :desc "AI review code buffers" "o l r" #'+ai-flymake-global-mode
      :desc "AI review this buffer"  "o l b" #'+ai-flymake-mode
      :desc "AI review provider" "o l R" #'+ai/flymake-toggle-provider
      :desc "AI review display"  "o l m" #'+ai/flymake-toggle-display
      :desc "AI review status"   "o l ?" #'+ai/flymake-status
      :desc "AI review list"     "o l l" #'flymake-show-buffer-diagnostics
      :desc "AI review off here" "o l x" #'+ai/flymake-mute-buffer
      :desc "AI review off in project" "o l X" #'+ai/flymake-mute-project)

;;; gptel-magit — commit messages and diff explanations

(defun +ai--gptel-magit-require-staged (fn &rest args)
  (if (string-empty-p (magit-git-output "diff" "--cached"))
      (user-error "Nothing staged; stage the changes you want described")
    (apply fn args)))

(after! gptel-magit
  (setq gptel-magit-model +ai-fast-model
        gptel-magit-body-length 72)
  (advice-add 'gptel-magit--generate :around #'+ai--gptel-magit-require-staged))

(set-popup-rule! "^\\*gptel-magit diff-explain\\*$"
  :side 'right :size 0.4 :select t :quit 'current :ttl nil)

;;; agents

(use-package! aider
  :init
  (map! :leader :desc "aider" "1" #'aider-transient-menu)
  :config
  (require 'aider-doom)
  (setq aider-program "cecli"
        aider-args (list "--model" (format "openai/%s" +ai-fast-model)
                         "--openai-api-base" (+ai--llama-url "/v1")
                         "--openai-api-key" "llama-server"
                         "--no-show-model-warnings"))
  (set-popup-rule! "^\\*aider"   :quit nil)
  (set-popup-rule! "^\\*Python\\*" :quit nil))

(use-package! ai-code
  :config
  (ai-code-set-backend 'aider)
  (setq ai-code-menu-layout 'two-columns
        ai-code-auto-test-type 'ask-me)
  (map! "C-c a" #'ai-code-menu)
  (ai-code-prompt-filepath-completion-mode 1)
  (after! evil  (ai-code-backends-infra-evil-setup))
  (after! magit (ai-code-magit-setup-transients)))

(use-package! opencode
  :init
  (map! :leader :desc "opencode" "2" #'opencode)
  :config
  (setq opencode-default-model "anthropic/claude-sonnet-4-6")
  (set-popup-rule! "^\\*opencode" :side 'right :size 0.4 :select t :quit nil :ttl nil))

(defun +ai--pilish-grammars-in-emacs-state (&rest _)
  (when-let* ((buffer (get-buffer "*pilish-grammars*")))
    (with-current-buffer buffer
      (when (fboundp 'evil-emacs-state)
        (evil-emacs-state)))))

(use-package! pilish
  :commands (pilish)
  :init
  (setq pilish-project-trust-policy 'default
        pilish-essential-grammar-action 'auto
        pilish-extra-args nil)
  :config
  (advice-add 'pilish-install-grammars :after #'+ai--pilish-grammars-in-emacs-state))

(set-popup-rule! "^\\*pilish-" :ignore t)

(defun +ai--hermes-command (profile)
  (list "hermes" "-p" profile "acp"))

(use-package! agent-shell
  :defer t
  :init
  ;; with the file capabilities on, Emacs would write for the agent, outside the jail
  (setq agent-shell-command-prefix #'+ai--agent-shell-jail-prefix
        agent-shell-text-file-capabilities nil
        agent-shell-hermes-acp-command (+ai--hermes-command +ai-hermes-profile)
        agent-shell-hermes-default-session-mode-id "accept_edits"))

(load! "jail")

(defun +ai--hook-pi-jail ()
  "Every pi process pilish starts goes through the jail with its session's flags (pi.el)."
  (advice-add 'pilish--start-process :around #'+ai--pi-start-process-jailed))

(+ai--hook-pi-jail)

(defvar +tasks-agent)
(defvar +tasks-agents)

(defun +ai--pi-tasks-agent ()
  (list :launch #'+ai--launch-pi
        :send #'+ai--send-pilish-input
        :prefill #'+ai--prefill-pilish-input
        :input-buffer #'+ai--pilish-input-buffer
        :stop #'+ai--stop-pilish-session
        :live-p #'+ai--live-pilish-session-p
        :jail #'+ai--jailed
        :check-model #'+ai--check-pi-model
        :models (lambda () (mapcar #'car +ai-pi-model-args))
        :review-model (lambda () +ai-fast-model)))

(defun +ai--hermes-tasks-agent ()
  (list :launch #'+ai--launch-hermes
        :send #'+ai--send-hermes-input
        :prefill #'+ai--prefill-hermes-input
        :stop #'+ai--stop-hermes-session
        :live-p #'+ai--live-hermes-session-p
        :jail #'+ai--jailed
        :check-model #'+ai--check-hermes-model
        :models (lambda () (mapcar #'car +ai-hermes-model-profiles))
        :review-model (lambda () +ai-fast-model)
        :interview-opening #'+ai--hermes-interview-opening
        :own-skills t))

(setq +tasks-agent (+ai--pi-tasks-agent)
      +tasks-agents (list (cons "pi" +tasks-agent)
                          (cons "hermes" (+ai--hermes-tasks-agent))))

(set-popup-rule! "^\\*agent-review:" :side 'bottom :size 0.4 :select t :quit t)
(set-popup-rule! "^\\*\\(hax\\|pi-trust\\):" :side 'right :size 0.4 :select t :quit nil :ttl nil)

(map! :leader
      :desc "pi"  "3" #'+ai/pi
      :desc "hax" "4" #'+ai/hax
      :desc "hermes" "6" #'+ai/hermes)
