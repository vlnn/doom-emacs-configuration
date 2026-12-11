;;; test/tasks-projects-test.el -*- lexical-binding: t; -*-

(defvar projectile-known-projects)

(defconst +tasks-projects-test--dated
  "#+TODO: IDEA(i) TODO(t) PLAN(p!) RED(r!) GREEN(g!) REVIEW(v!) WAIT(w!) | DONE(d!) DROPPED(x@)
* Ideas
** IDEA Paint the shed
* Active
** RED Fix the roof
SCHEDULED: <2026-12-14 Mon> DEADLINE: <2026-12-20 Sun>
:PROPERTIES:
:BRANCH: feat/fix-the-roof
:END:
** DONE Buy nails
")

(defconst +tasks-projects-test--undated
  "#+TODO: IDEA(i) TODO(t) PLAN(p!) RED(r!) GREEN(g!) REVIEW(v!) WAIT(w!) | DONE(d!) DROPPED(x@)
* Ideas
** TODO Sweep the yard
")

(defconst +tasks-projects-test--finished
  "#+TODO: IDEA(i) TODO(t) PLAN(p!) RED(r!) GREEN(g!) REVIEW(v!) WAIT(w!) | DONE(d!) DROPPED(x@)
* Active
** DONE Lock up
")

(defmacro +tasks-projects-test--with-files (bindings &rest body)
  "Run BODY with each (VAR NAME TEXT) of BINDINGS bound to NAME/tasks.org holding TEXT, under a temp dir."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "tasks-projects" t))))
          ,@(mapcar (pcase-lambda (`(,var ,name ,text))
                      `(,var (+tasks-projects-test--write root ,name ,text)))
                    bindings))
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(defun +tasks-projects-test--write (root name text)
  (let ((file (expand-file-name (concat name "/tasks.org") root)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))
    file))

(defun +tasks-projects-test--setting (name block)
  (cadr (assq name (nth 2 block))))

(ert-deftest +tasks--schedule-text/shows-the-dates-a-task-has ()
  (pcase-dolist (`(,scheduled ,deadline ,expected)
                 '((nil nil "")
                   ("<2026-12-14 Mon>" nil "12-14")
                   (nil "<2026-12-20 Sun>" "!12-20")
                   ("<2026-12-14 Mon>" "<2026-12-20 Sun>" "12-14 !12-20")
                   ("<2026-12-14 Mon 10:00 +1w>" nil "12-14")))
    (ert-info ((format "schedule-text of scheduled %S, deadline %S should be %S" scheduled deadline expected))
      (should (equal expected (+tasks--schedule-text scheduled deadline))))))

(ert-deftest +tasks--open-task-count/counts-open-tasks-only ()
  (pcase-dolist (`(,text . ,expected)
                 `((,+tasks-projects-test--dated . 2)
                   (,+tasks-projects-test--undated . 1)
                   (,+tasks-projects-test--finished . 0)
                   ("* Ideas\nIDEA not a heading\n" . 0)))
    (ert-info ((format "open-task-count should find %d open task(s)" expected))
      (should (= expected (+tasks--open-task-count text))))))

(ert-deftest +tasks--dated-p/sees-scheduled-and-deadline-lines ()
  (ert-info ("dated-p should hold for a file with a SCHEDULED or DEADLINE date")
    (should (+tasks--dated-p +tasks-projects-test--dated))
    (should (+tasks--dated-p "** TODO x\nDEADLINE: <2026-12-20 Sun>\n")))
  (ert-info ("dated-p should not hold for a file without dates")
    (should-not (+tasks--dated-p +tasks-projects-test--undated))))

(ert-deftest +tasks--project-block/lists-one-project-s-open-tasks-under-its-name ()
  (+tasks-projects-test--with-files ((file "house" +tasks-projects-test--dated))
    (let ((block (+tasks--project-block file)))
      (ert-info ("a project block should list the open tasks of every state")
        (should (equal '(todo "") (seq-take block 2))))
      (ert-info ("a project block should read that project's tasks.org and no other")
        (should (equal (list file) (eval (+tasks-projects-test--setting 'org-agenda-files block) t))))
      (ert-info ("a project block should be headed by the project's name and how much is open")
        (should (equal "house: 2 open" (+tasks-projects-test--setting 'org-agenda-overriding-header block))))
      (ert-info ("a project block should put work in flight above ideas")
        (should (equal '(todo-state-down)
                       (eval (+tasks-projects-test--setting 'org-agenda-sorting-strategy block) t)))))))

(ert-deftest +tasks--projects-blocks/skips-projects-with-nothing-open ()
  (+tasks-projects-test--with-files ((yard "yard" +tasks-projects-test--undated)
                                     (shed "shed" +tasks-projects-test--finished))
    (ert-info ("the view should have a block for the project with open tasks and none for the finished one")
      (should (equal '("yard: 1 open")
                     (mapcar (apply-partially #'+tasks-projects-test--setting 'org-agenda-overriding-header)
                             (+tasks--projects-blocks (list yard shed))))))))

(ert-deftest +tasks--projects-blocks/puts-schedules-first-when-there-are-any ()
  (+tasks-projects-test--with-files ((house "house" +tasks-projects-test--dated)
                                     (yard "yard" +tasks-projects-test--undated))
    (let ((blocks (+tasks--projects-blocks (list house yard))))
      (ert-info ("with a dated task the view should open with the schedule, then one block per project")
        (should (equal '(agenda todo todo) (mapcar #'car blocks))))
      (ert-info ("the schedule should read only the projects' tasks.org files")
        (should (equal (list house yard)
                       (eval (+tasks-projects-test--setting 'org-agenda-files (car blocks)) t)))))
    (ert-info ("without any date the view should hold project blocks only")
      (should (equal '(todo) (mapcar #'car (+tasks--projects-blocks (list yard))))))))

(ert-deftest +tasks/projects/opens-the-view-over-every-known-project ()
  (+tasks-projects-test--with-files ((house "house" +tasks-projects-test--dated))
    (let ((projectile-known-projects (list (file-name-directory house)))
          opened)
      (cl-letf (((symbol-function 'org-agenda)
                 (lambda (_arg key)
                   (setq opened (list key (mapcar #'car (nth 2 (assoc key org-agenda-custom-commands))))))))
        (+tasks/projects))
      (ert-info ("SPC 5 P should open the Projects view built from the known projects' tasks.org files")
        (should (equal '("p" (agenda todo)) opened))))))

(ert-deftest +tasks/projects/says-so-when-no-project-has-open-tasks ()
  (let ((projectile-known-projects nil))
    (ert-info ("SPC 5 P should say there is nothing to show, not open an empty agenda")
      (should-error (+tasks/projects) :type 'user-error))))

(ert-deftest +tasks/projects/renders-each-project-s-tasks-with-their-dates ()
  (+tasks-projects-test--with-files ((house "house" +tasks-projects-test--dated)
                                     (yard "yard" +tasks-projects-test--undated))
    (let ((projectile-known-projects (list (file-name-directory house) (file-name-directory yard)))
          (org-agenda-files nil)
          (org-agenda-sticky nil)
          (org-agenda-window-setup 'current-window)
          (+tasks--added-agenda-files nil)
          text)
      (save-window-excursion
        (cl-letf (((symbol-function 'message) #'ignore))
          (+tasks/projects))
        (setq text (buffer-substring-no-properties (point-min) (point-max)))
        (kill-buffer))
      (dolist (buffer (list (get-file-buffer house) (get-file-buffer yard)))
        (when buffer (kill-buffer buffer)))
      (ert-info ("the Projects view should head each project's tasks with its name")
        (should (string-match-p "^house: 2 open" text))
        (should (string-match-p "^yard: 1 open" text)))
      (ert-info ("a task's row should carry its dates, its branch and its state")
        (should (string-match-p "12-14 !12-20 +feat/fix-the-roof +RED Fix the roof" text)))
      (ert-info ("in-flight work should come before the project's ideas")
        (should (< (string-match "RED Fix the roof" text) (string-match "IDEA Paint the shed" text))))
      (ert-info ("finished tasks should stay out of the view")
        (should-not (string-match-p "Buy nails" text)))
      (ert-info ("the view should open with what is scheduled")
        (should (< (string-match "Scheduled" text) (string-match "^house: 2 open" text)))))))

(ert-deftest +tasks/menu-file/binds-the-projects-view ()
  (let ((text (with-temp-buffer
                (insert-file-contents (expand-file-name "modules/my/tasks/menu.el" default-directory))
                (buffer-string))))
    (ert-info ("the menu should bind P to the view of every project's tasks")
      (should (string-search "(\"P\" \"projects: each one's open tasks, schedules first\" +tasks/projects)" text)))))
