;;; test/obsidian-test.el -*- lexical-binding: t; -*-

(ert-deftest +obsidian--usable-vault/only-an-existing-directory ()
  (let ((vault (make-temp-file "vault" t)))
    (unwind-protect
        (progn
          (ert-info ("an existing directory should be usable as the vault")
            (should (+obsidian--usable-vault vault)))
          (ert-info ("a missing directory should leave the module switched off")
            (should-not (+obsidian--usable-vault (expand-file-name "gone" vault))))
          (ert-info ("an unset vault should leave the module switched off")
            (should-not (+obsidian--usable-vault nil))))
      (delete-directory vault t))))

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
