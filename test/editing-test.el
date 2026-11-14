;;; test/editing-test.el -*- lexical-binding: t; -*-

(defun +editing-test--digit-chord-p (chord)
  (string-match-p "[0-9]" (car chord)))

(ert-deftest +editing-global-chords/letters-only ()
  (dolist (chord +editing-global-chords)
    (ert-info ((format "global chord %s should hold no digit, or typing a number would fire it" (car chord)))
      (should-not (+editing-test--digit-chord-p chord)))))

(ert-deftest +editing-chords/each-keys-bound-once ()
  (let ((keys (mapcar #'car (append +editing-global-chords +editing-normal-chords))))
    (ert-info ("every chord should be bound once across both tables")
      (should (equal keys (seq-uniq keys))))))

(ert-deftest +editing--define-chords/binds-every-chord-in-the-keymap ()
  (let (calls)
    (cl-letf (((symbol-function 'key-chord-define)
               (lambda (keymap keys command) (push (list keymap keys command) calls))))
      (+editing--define-chords 'a-map '(("jk" . first) ("sd" . second))))
    (ert-info ("each chord should be defined in the given keymap, in order")
      (should (equal '((a-map "jk" first) (a-map "sd" second)) (nreverse calls))))))
