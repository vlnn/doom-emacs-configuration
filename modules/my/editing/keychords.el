;;; my/editing/keychords.el -*- lexical-binding: t; -*-

(defconst +editing-global-chords
  '(("jk" . avy-goto-char-timer)
    ("bn" . frog-jump-buffer)
    ("ji" . evil-avy-goto-line)
    ("sd" . basic-save-buffer)
    ("j;" . execute-extended-command))
  "Chords live in every state, insert included: letters only, or typing a number fires them.")

(defconst +editing-normal-chords
  '(("78" . sp-beginning-of-previous-sexp)
    ("89" . sp-beginning-of-sexp)
    ("90" . sp-end-of-sexp)
    ("0-" . sp-end-of-next-sexp))
  "Chords live in normal state only, where digits are not text.")

(defun +editing--define-chords (keymap chords)
  (pcase-dolist (`(,keys . ,command) chords)
    (key-chord-define keymap keys command)))

(use-package! key-chord
  :config
  (key-chord-mode 1)
  (+editing--define-chords (current-global-map) +editing-global-chords)
  (after! evil
    (+editing--define-chords evil-normal-state-map +editing-normal-chords)))
