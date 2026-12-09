;;; my/scratchpad/config.el -*- lexical-binding: t; -*-

(defvar org-agenda-window-setup)

(defun +scratchpad--frame-name (frame)
  (frame-parameter frame 'name))

(defun +scratchpad--find-frame (name)
  (seq-find (lambda (frame) (equal name (+scratchpad--frame-name frame)))
            (frame-list)))

(defun +scratchpad--window-system ()
  (or window-system
      (seq-find #'featurep '(ns mac pgtk x w32))))

;; A daemon's selected frame is its terminal, so `make-frame' must be told to go graphical.
(defun +scratchpad--frame-parameters (name graphics)
  `((name . ,name)
    ,@(when graphics `((window-system . ,graphics)))))

(defun +scratchpad--make-frame (name command)
  (let ((frame (make-frame (+scratchpad--frame-parameters name (+scratchpad--window-system)))))
    (with-selected-frame frame
      (funcall command))
    frame))

(defun +scratchpad--frame (name command)
  "Focus the frame named NAME, first making it and filling it with COMMAND when missing."
  (select-frame-set-input-focus
   (or (+scratchpad--find-frame name)
       (+scratchpad--make-frame name command))))

(defun +scratchpad--board ()
  (let ((org-agenda-window-setup 'only-window))
    (+tasks/board)))

(defun +scratchpad/agenda ()
  "Open the tasks Board in its own frame, titled scratch-agenda."
  (interactive)
  (+scratchpad--frame "scratch-agenda" #'+scratchpad--board))

(defun +scratchpad/calc ()
  "Open calc in its own frame, titled scratch-calc."
  (interactive)
  (+scratchpad--frame "scratch-calc" #'full-calc))

(defun +scratchpad/files ()
  "Open dirvish in its own frame, titled scratch-files."
  (interactive)
  (+scratchpad--frame "scratch-files" #'dirvish))
