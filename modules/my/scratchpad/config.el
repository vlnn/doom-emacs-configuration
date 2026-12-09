;;; my/scratchpad/config.el -*- lexical-binding: t; -*-

(defvar org-agenda-window-setup)

(defvar +scratchpad-homes
  '(("scratch-agenda" . +scratchpad--board)
    ("scratch-calc"   . full-calc)
    ("scratch-files"  . dirvish))
  "Frame name to the command showing that scratchpad's home view.")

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
  "Open dirvish in its own frame, titled scratch-files."
  (interactive)
  (+scratchpad--open "scratch-files"))
