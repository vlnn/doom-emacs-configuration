;;; my/dirvish/config.el -*- lexical-binding: t; -*-

(defun +dirvish/create (name)
  "Create NAME here: a directory when it ends in a slash, else an empty file."
  (interactive "sCreate (end with / for a directory): ")
  (if (directory-name-p name)
      (dired-create-directory name)
    (dired-create-empty-file name)))

(defun +dirvish/delete-permanently ()
  "Delete the marked files, or the one at point, without the trash."
  (interactive)
  (let ((delete-by-moving-to-trash nil))
    (dired-do-delete)))

(defun +dirvish--goto (directory)
  (lambda () (interactive) (find-file directory)))

(after! dirvish
  (setq dirvish-attributes
        '(nerd-icons vc-state file-size)
        dirvish-subtree-state-style 'nerd
        dirvish-preview-dispatchers '(image gif video audio epub archive pdf)
        dirvish-default-layout      '(1 0.125 0.375)
        dirvish-use-header-line     'global
        dirvish-use-mode-line       'global
        dirvish-header-line-format  '(:left (path) :right (yank free-space))
        dirvish-mode-line-format    '(:left (sort file-size symlink)
                                      :right (omit file-modes file-user index)))

  (setq dired-listing-switches "-l --almost-all --human-readable --group-directories-first --no-group"
        dired-dwim-target t
        delete-by-moving-to-trash t
        dired-omit-files (rx (or (seq bol "." (not (any ".")))
                                 (seq bol ".." eol))))

  ;; yazi's keys, with its hjkl moved onto this config's jkl;
  (map! :map dirvish-mode-map
        :n "j"   #'dired-up-directory
        :n ";"   #'dired-find-file
        :n "k"   #'dired-next-line
        :n "l"   #'dired-previous-line
        :n "H"   #'dirvish-history-go-backward
        :n "L"   #'dirvish-history-go-forward
        :n "gH"  #'dirvish-history-jump
        :n "gh"  (+dirvish--goto "~/")
        :n "gd"  (+dirvish--goto "~/Downloads/")
        :n "gc"  (+dirvish--goto "~/.config/")
        :n "a"   #'+dirvish/create
        :n "r"   #'dired-do-rename
        :n "R"   #'wdired-change-to-wdired-mode
        :n "d"   #'dired-do-delete
        :n "D"   #'+dirvish/delete-permanently
        :n "y"   #'dirvish-yank
        :n "p"   #'dirvish-yank
        :n "P"   #'dirvish-move
        :n "Y"   #'dirvish-yank-menu
        :n "cc"  #'dirvish-copy-file-path
        :n "cf"  #'dirvish-copy-file-name
        :n "f"   #'dirvish-narrow
        :n "/"   #'dirvish-narrow
        :n "s"   #'dirvish-fd
        :n "S"   #'+default/search-cwd
        :n ","   #'dirvish-quicksort
        :n "."   #'dired-omit-mode
        :n "TAB" #'dirvish-subtree-toggle
        :n "?"   #'dirvish-dispatch
        :n "q"   #'dirvish-quit))
