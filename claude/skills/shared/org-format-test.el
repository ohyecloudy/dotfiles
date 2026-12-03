;;; org-format-test.el --- Pins the rewrites org-format.el may and may not make -*- lexical-binding: t -*-

;; Usage: emacs -Q --batch -l org-format-test.el -f ert-run-tests-batch-and-exit

(require 'ert)

;; org-format.el formats every file left on the command line when loaded; hide the ert arguments from it.
(let ((command-line-args-left nil))
  (load (expand-file-name "org-format.el" (file-name-directory (or load-file-name buffer-file-name))) nil t))

(defun org-format-test--separate (text)
  (with-temp-buffer
    (insert text)
    (org-mode)
    (org-format--separate-markup-from-hangul)
    (buffer-string)))

(ert-deftest org-format-separates-hangul-after-verbatim-and-code ()
  (should (equal (org-format-test--separate "- =os.Logger=는 값을 가린다\n")
                 "- =os.Logger= 는 값을 가린다\n"))
  (should (equal (org-format-test--separate "- ~Workout~에 담는다\n")
                 "- ~Workout~ 에 담는다\n")))

(ert-deftest org-format-separates-every-markup-on-a-line ()
  (should (equal (org-format-test--separate "=a=와 =b=는 (=c=)로\n")
                 "=a= 와 =b= 는 (=c=)로\n")))

(ert-deftest org-format-keeps-markup-org-already-parses ()
  (dolist (text '("=X= 는\n" "=X=.\n" "(=<private>=)\n" "=X=\n" "a == b가\n" "*굵게*는\n"))
    (should (equal (org-format-test--separate text) text))))

(ert-deftest org-format-keeps-heading-links-matching-their-headings ()
  (should (equal (org-format-test--separate "* =a=도 범용\n- [[*=a=도 범용][a]]\n")
                 "* =a= 도 범용\n- [[*=a= 도 범용][a]]\n")))

(ert-deftest org-format-keeps-block-content ()
  (dolist (text '("#+begin_src swift\n  let s = \"=a=는\"\n#+end_src\n"
                  "#+begin_example\n  =a=는\n#+end_example\n"))
    (should (equal (org-format-test--separate text) text))))
