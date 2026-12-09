;;; my/scratchpad/config.el -*- lexical-binding: t; -*-

(defvar org-agenda-window-setup)
(defvar dirvish-default-layout)
(defvar dirvish-hide-details)
(defvar server-after-make-frame-hook)

(defvar +scratchpad-homes
  '(("scratch-agenda" . +scratchpad--board)
    ("scratch-calc"   . full-calc)
    ("scratch-files"  . +scratchpad--files))
  "Frame name to the command showing that scratchpad's home view.")

(defvar +scratchpad-files-layout '(1 0.33 0.33)
  "Dirvish layout of the files scratchpad: parent, current and preview a third each.")

(defvar +scratchpad-frame-size '(160 . 45)
  "Columns and lines of a new scratchpad frame.")

(defvar +scratchpad--closing nil
  "Non-nil while a scratchpad frame is being deleted on purpose.")

(defun +scratchpad--frame-name (frame)
  (frame-parameter frame 'name))

(defun +scratchpad--find-frame (name)
  (seq-find (lambda (frame) (equal name (+scratchpad--frame-name frame)))
            (frame-list)))

(defun +scratchpad--home-command (frame)
  (alist-get (+scratchpad--frame-name frame) +scratchpad-homes nil nil #'equal))

(defun +scratchpad--window-system ()
  (or window-system
      (seq-find #'featurep '(ns mac pgtk x w32))))

;; A daemon's selected frame is its terminal, so `make-frame' must be told to go graphical.
(defun +scratchpad--frame-parameters (name graphics)
  `((name . ,name)
    (width . ,(car +scratchpad-frame-size))
    (height . ,(cdr +scratchpad-frame-size))
    ,@(when graphics `((window-system . ,graphics)))))

;; Doom applies its font and theme to a daemon's frames from this hook, which only
;; emacsclient runs; a frame made here would keep the stock font.
(defun +scratchpad--set-up-daemon-frame ()
  (when (daemonp)
    (run-hooks 'server-after-make-frame-hook)))

(defun +scratchpad--make-frame (name command)
  (let ((frame (make-frame (+scratchpad--frame-parameters name (+scratchpad--window-system)))))
    (with-selected-frame frame
      (+scratchpad--set-up-daemon-frame)
      (funcall command))
    frame))

(defun +scratchpad--frame (name command)
  "Focus the frame named NAME, first making it and filling it with COMMAND when missing."
  (select-frame-set-input-focus
   (or (+scratchpad--find-frame name)
       (+scratchpad--make-frame name command))))

(defun +scratchpad--open (name)
  (+scratchpad--frame name (alist-get name +scratchpad-homes nil nil #'equal)))

(defun +scratchpad--go-home (frame)
  (with-selected-frame frame
    (delete-other-windows)
    (funcall (+scratchpad--home-command frame))))

(defun +scratchpad--kept-p (frame)
  (and (not +scratchpad--closing)
       (+scratchpad--home-command frame)))

;; Every way of closing a frame ends in `delete-frame', the close button with FORCE set.
(defun +scratchpad--keep-frame-a (delete &optional frame force)
  "Send a scratchpad FRAME home instead of deleting it; DELETE any other frame."
  (let ((frame (or frame (selected-frame))))
    (if (+scratchpad--kept-p frame)
        (+scratchpad--go-home frame)
      (funcall delete frame force))))

(advice-add 'delete-frame :around #'+scratchpad--keep-frame-a)

(defun +scratchpad--make-missing (name command)
  (unless (+scratchpad--find-frame name)
    (condition-case failure
        (+scratchpad--make-frame name command)
      (error (message "Scratchpad %s: %s" name (error-message-string failure))))))

(defun +scratchpad--refocus (frame)
  (when (display-graphic-p frame)
    (select-frame-set-input-focus frame)))

(defun +scratchpad--open-all-when-idle ()
  (run-with-idle-timer 1 nil #'+scratchpad/open-all))

(add-hook 'doom-after-init-hook #'+scratchpad--open-all-when-idle)

(defun +scratchpad--board ()
  (let ((org-agenda-window-setup 'only-window))
    (+tasks/board)))

;; Loaded first: inside the `let', dirvish's own config would overwrite the binding, not the global.
(defun +scratchpad--files ()
  (require 'dirvish)
  (let ((dirvish-default-layout +scratchpad-files-layout))
    (dirvish)))

(defun +scratchpad--files-frame-p ()
  (equal "scratch-files" (+scratchpad--frame-name (selected-frame))))

;; Dirvish shows `ls -l' details outside its full-frame layout, so in the two-pane view.
(defun +scratchpad--hide-details-h ()
  (when (+scratchpad--files-frame-p)
    (setq-local dirvish-hide-details t)))

(add-hook 'dired-mode-hook #'+scratchpad--hide-details-h)

(defun +scratchpad--three-panes-p ()
  (and-let* ((session (dirvish-curr)))
    (dv-curr-layout session)))

(defun +scratchpad--enter-two-panes ()
  (dirvish-layout-toggle)
  (split-window-right))

(defun +scratchpad--leave-two-panes ()
  (delete-other-windows)
  (dirvish-layout-toggle))

(defun +scratchpad/toggle-two-panes ()
  "Switch the files scratchpad between three panes and two listings side by side."
  (interactive)
  (unless (+scratchpad--files-frame-p)
    (user-error "Two panes are for the scratch-files frame"))
  (if (+scratchpad--three-panes-p)
      (+scratchpad--enter-two-panes)
    (+scratchpad--leave-two-panes)))

(defun +scratchpad/tab ()
  "Go to the other listing in the two-pane files scratchpad, else toggle a subtree."
  (interactive)
  (if (and (+scratchpad--files-frame-p) (not (+scratchpad--three-panes-p)))
      (other-window 1)
    (dirvish-subtree-toggle)))

;; Runs after my/dirvish's own bindings, whose TAB this takes over.
(after! dirvish
  (map! :map dirvish-mode-map
        :n "M-t"  #'+scratchpad/toggle-two-panes
        :n "TAB"  #'+scratchpad/tab
        :n "<f5>" #'dired-do-copy
        :n "<f6>" #'dired-do-rename))

(defun +scratchpad/open-all ()
  "Make every scratchpad frame that is missing, leaving the focus where it was."
  (interactive)
  (let ((origin (selected-frame)))
    (pcase-dolist (`(,name . ,command) +scratchpad-homes)
      (+scratchpad--make-missing name command))
    (+scratchpad--refocus origin)))

(defun +scratchpad/home ()
  "Bring this scratchpad frame back to its home view."
  (interactive)
  (unless (+scratchpad--home-command (selected-frame))
    (user-error "Not in a scratchpad frame"))
  (+scratchpad--go-home (selected-frame)))

(defun +scratchpad/close ()
  "Delete this frame even when it is a scratchpad."
  (interactive)
  (let ((+scratchpad--closing t))
    (delete-frame)))

(defun +scratchpad/agenda ()
  "Open the tasks Board in its own frame, titled scratch-agenda."
  (interactive)
  (+scratchpad--open "scratch-agenda"))

(defun +scratchpad/calc ()
  "Open calc in its own frame, titled scratch-calc."
  (interactive)
  (+scratchpad--open "scratch-calc"))

(defun +scratchpad/files ()
  "Open dirvish, three equal panes, in its own frame, titled scratch-files."
  (interactive)
  (+scratchpad--open "scratch-files"))
