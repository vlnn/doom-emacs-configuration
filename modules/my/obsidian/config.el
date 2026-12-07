;;; my/obsidian/config.el -*- lexical-binding: t; -*-

(defvar +obsidian-vault nil
  "Directory of the Obsidian vault; set in secrets.el, so the path stays out of git.")

(defun +obsidian--usable-vault (vault)
  "VAULT under its true name, as Doom visits files and obsidian.el compares paths by prefix."
  (and vault
       (file-directory-p vault)
       (file-name-as-directory (file-truename vault))))

(defun +obsidian--in-vault-p (file vault)
  (and file vault (file-in-directory-p file vault)))

(defun +obsidian--enable-in-vault-h ()
  (when (+obsidian--in-vault-p buffer-file-name (+obsidian--usable-vault +obsidian-vault))
    (obsidian-enable-minor-mode)))

(defun +obsidian--tag-start ()
  (save-excursion
    (skip-chars-backward "[:alnum:]_/-")
    (and (eq (char-before) ?#) (point))))

(defun +obsidian-tag-capf ()
  (when-let* ((start (+obsidian--tag-start)))
    (list start (point) (obsidian-tags) :exclusive 'no)))

(defun +obsidian--add-tag-capf-h ()
  (add-hook 'completion-at-point-functions #'+obsidian-tag-capf nil t))

(use-package! obsidian
  :when (+obsidian--usable-vault +obsidian-vault)
  :commands (obsidian-enable-minor-mode)
  :init
  (setq markdown-enable-wiki-links t)
  ;; loading obsidian.el scans the whole vault, so other markdown must not pull it in
  (add-hook 'markdown-mode-hook #'+obsidian--enable-in-vault-h)
  (map! :leader
        :prefix "n"
        :desc "Obsidian jump"    "j" #'obsidian-jump
        :desc "Obsidian capture" "k" #'obsidian-capture
        :desc "Obsidian daily"   "i" #'obsidian-daily-note)
  :config
  (customize-set-variable 'obsidian-directory (+obsidian--usable-vault +obsidian-vault))
  (add-hook 'obsidian-mode-hook #'+obsidian--add-tag-capf-h)
  ;; evil sees a minor mode's localleader keys only after its keymaps are normalized
  (add-hook 'obsidian-mode-hook #'evil-normalize-keymaps)
  (map! :map obsidian-mode-map
        :localleader
        :desc "Jump to note"     "j" #'obsidian-jump
        :desc "Search vault"     "s" #'obsidian-search
        :desc "Find tag"         "#" #'obsidian-find-tag
        :desc "Insert wikilink"  "l" #'obsidian-insert-wikilink
        :desc "Follow link"      "f" #'obsidian-follow-link-at-point
        :desc "Backlinks panel"  "b" #'obsidian-toggle-backlinks-panel
        :desc "Jump to backlink" "B" #'obsidian-backlink-jump
        :desc "Move note"        "m" #'obsidian-move-file))
