;;; test/obsidian-test.el -*- lexical-binding: t; -*-

(defmacro +obsidian-test--with-vault (vault &rest body)
  (declare (indent 1))
  `(let ((,vault (file-truename (make-temp-file "vault" t))))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,vault t))))

(ert-deftest +obsidian--usable-vault/only-an-existing-directory ()
  (+obsidian-test--with-vault vault
    (ert-info ("an existing directory should be usable as the vault")
      (should (+obsidian--usable-vault vault)))
    (ert-info ("a missing directory should leave the module switched off")
      (should-not (+obsidian--usable-vault (expand-file-name "gone" vault))))
    (ert-info ("an unset vault should leave the module switched off")
      (should-not (+obsidian--usable-vault nil)))))

(ert-deftest +obsidian--usable-vault/resolves-symlinks ()
  (+obsidian-test--with-vault vault
    (let ((link (concat (directory-file-name vault) "-link")))
      (make-symbolic-link vault link)
      (unwind-protect
          (ert-info ("a symlinked vault should resolve to the directory files are visited under")
            (should (equal (file-name-as-directory vault) (+obsidian--usable-vault link))))
        (delete-file link)))))

(ert-deftest +obsidian--in-vault-p/files-under-the-vault-only ()
  (+obsidian-test--with-vault vault
    (dolist (case `((,(expand-file-name "note.md" vault) . t)
                    (,(expand-file-name "area/deep/note.md" vault) . t)
                    (,(expand-file-name "README.md" temporary-file-directory) . nil)
                    (nil . nil)))
      (ert-info ((format "%S should %s in the vault" (car case) (if (cdr case) "count as" "not count as")))
        (should (eq (cdr case) (and (+obsidian--in-vault-p (car case) vault) t)))))
    (ert-info ("no file should be in a vault that is not set")
      (should-not (+obsidian--in-vault-p (expand-file-name "note.md" vault) nil)))))

(ert-deftest +obsidian--enable-in-vault-h/leaves-other-markdown-alone ()
  (+obsidian-test--with-vault vault
    (let ((+obsidian-vault vault)
          (enabled 0))
      (cl-letf (((symbol-function 'obsidian-enable-minor-mode) (lambda () (setq enabled (1+ enabled)))))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "README.md" temporary-file-directory))
          (+obsidian--enable-in-vault-h)
          (set-buffer-modified-p nil)
          (ert-info ("markdown outside the vault should not load obsidian")
            (should (= 0 enabled))))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "note.md" vault))
          (+obsidian--enable-in-vault-h)
          (set-buffer-modified-p nil)
          (ert-info ("a note in the vault should get obsidian-mode")
            (should (= 1 enabled))))))))

(defmacro +obsidian-test--with-point-after (text &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     ,@body))

(ert-deftest +obsidian--tag-start/right-after-the-hash ()
  (dolist (case '(("see #pro" . 6)
                  ("#area/wo" . 2)
                  ("#" . 2)
                  ("plain word" . nil)
                  ("" . nil)))
    (+obsidian-test--with-point-after (car case)
      (ert-info ((format "%S should start its tag at %S" (car case) (cdr case)))
        (should (equal (cdr case) (+obsidian--tag-start)))))))

(ert-deftest +obsidian-tag-capf/offers-the-vault-tags ()
  (cl-letf (((symbol-function 'obsidian-tags) (lambda () '("project" "area/work"))))
    (+obsidian-test--with-point-after "see #pro"
      (pcase-let ((`(,start ,end ,tags . ,_) (+obsidian-tag-capf)))
        (ert-info ("the completed region should be the text after the hash")
          (should (equal "pro" (buffer-substring start end))))
        (ert-info ("the candidates should be the vault's tags")
          (should (equal '("project" "area/work") tags)))))
    (+obsidian-test--with-point-after "plain word"
      (ert-info ("text that is not a tag should be left to other completions")
        (should-not (+obsidian-tag-capf))))))

(ert-deftest +obsidian--add-tag-capf-h/buffer-local ()
  (with-temp-buffer
    (+obsidian--add-tag-capf-h)
    (ert-info ("the tag completion should be added to this buffer")
      (should (memq #'+obsidian-tag-capf completion-at-point-functions)))
    (ert-info ("the tag completion should not leak into other buffers")
      (should-not (memq #'+obsidian-tag-capf (default-value 'completion-at-point-functions))))))
