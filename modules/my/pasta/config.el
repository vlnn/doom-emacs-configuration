;;; my/pasta/config.el -*- lexical-binding: t; -*-

;; Deferred, so the store loads shortly after startup rather than on the
;; first keystroke in Alfred, which waits 200 ms for an answer.
(use-package! pasta
  :when (locate-library "pasta")
  :defer 2
  :config
  (pasta-mode 1))
