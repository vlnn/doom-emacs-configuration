;;; my/tasks/projects.el -*- lexical-binding: t; -*-
;; The Projects view: each project's open tasks under its name, opening with what is scheduled or due.

(defvar org-agenda-custom-commands)

(defconst +tasks--date-regexp "<[0-9]\\{4\\}-\\([0-9]\\{2\\}-[0-9]\\{2\\}\\)")

(defconst +tasks--projects-prefix-format
  '((todo . " %-12(+tasks--schedule-mark) %-24(+tasks--agenda-prefix) ")
    (agenda . " %-12:c%?-12t% s"))
  "Rows of the Projects view: a task's dates, then its branch, reason or plan mark as on the Board.")

(defconst +tasks--schedule-span 14)

;;;###autoload
(defun +tasks--month-day (timestamp)
  (when (and timestamp (string-match +tasks--date-regexp timestamp))
    (match-string 1 timestamp)))

;;;###autoload
(defun +tasks--due-mark (deadline)
  (when-let* ((day (+tasks--month-day deadline)))
    (concat "!" day)))

;;;###autoload
(defun +tasks--schedule-text (scheduled deadline)
  "A task's dates as a row shows them: the day it is SCHEDULED, then ! and the day of its DEADLINE."
  (string-join (delq nil (list (+tasks--month-day scheduled) (+tasks--due-mark deadline))) " "))

;;;###autoload
(defun +tasks--schedule-mark ()
  (+tasks--schedule-text (org-entry-get nil "SCHEDULED") (org-entry-get nil "DEADLINE")))

;;;###autoload
(defun +tasks--open-task-regexp ()
  (concat "^\\*+ " (regexp-opt (append +tasks-start-states +tasks-in-flight-states)) " "))

;;;###autoload
(defun +tasks--open-task-count (text)
  (let ((case-fold-search nil))
    (with-temp-buffer
      (insert text)
      (how-many (+tasks--open-task-regexp) (point-min)))))

;;;###autoload
(defun +tasks--dated-p (text)
  (and (string-match-p "\\(?:SCHEDULED\\|DEADLINE\\): <" text) t))

;;;###autoload
(defun +tasks--has-open-tasks-p (file)
  (< 0 (+tasks--open-task-count (+read-file file))))

;;;###autoload
(defun +tasks--has-dates-p (file)
  (+tasks--dated-p (+read-file file)))

;;;###autoload
(defun +tasks--project-header (file)
  (format "%s: %d open" (+tasks--project-category file) (+tasks--open-task-count (+read-file file))))

;;;###autoload
(defun +tasks--project-block (file)
  "One project's open tasks, in flight above ideas, read from its tasks.org FILE alone."
  `(todo "" ((org-agenda-files '(,file))
             (org-agenda-overriding-header ,(+tasks--project-header file))
             (org-agenda-prefix-format ',+tasks--projects-prefix-format)
             (org-agenda-sorting-strategy '(todo-state-down)))))

;;;###autoload
(defun +tasks--schedule-block (files)
  `(agenda "" ((org-agenda-files ',files)
               (org-agenda-overriding-header "Scheduled and due")
               (org-agenda-span ,+tasks--schedule-span)
               (org-agenda-start-on-weekday nil)
               (org-agenda-show-all-dates nil)
               (org-agenda-entry-types '(:scheduled :deadline))
               (org-agenda-prefix-format ',+tasks--projects-prefix-format))))

;;;###autoload
(defun +tasks--projects-blocks (files)
  "The Projects view over tasks.org FILES: what is scheduled, when anything is, then each project with open tasks."
  (let ((open (seq-filter #'+tasks--has-open-tasks-p files)))
    (append (when (seq-some #'+tasks--has-dates-p open)
              (list (+tasks--schedule-block open)))
            (mapcar #'+tasks--project-block open))))

;;;###autoload
(defun +tasks/projects ()
  "Show every known project's open tasks under its name, opening with what is scheduled or due."
  (interactive)
  (let ((blocks (+tasks--projects-blocks
                 (+tasks--project-files (bound-and-true-p projectile-known-projects)))))
    (unless blocks
      (user-error "No known project has open tasks in a %s" +tasks-file-name))
    (let ((org-agenda-custom-commands `(("p" "Projects" ,blocks))))
      (org-agenda nil "p"))))
