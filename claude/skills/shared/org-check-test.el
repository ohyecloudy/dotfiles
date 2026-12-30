;;; org-check-test.el --- Pins what org-check.el reports and what it lets through -*- lexical-binding: t -*-

;; Usage: emacs -Q --batch -l org-check-test.el -f ert-run-tests-batch-and-exit

(require 'ert)

;; org-check.el checks every file left on the command line when loaded; hide the ert arguments from it.
(let ((command-line-args-left nil))
  (load (expand-file-name "org-check.el" (file-name-directory (or load-file-name buffer-file-name))) nil t))

(defun org-check-test--run (check text)
  "Return the report lines CHECK prints for TEXT written to a temporary .org file."
  (let ((file (make-temp-file "org-check-test" nil ".org")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region text nil file nil 'silent))
          (let ((buffer (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buffer
                  (org-mode)
                  (split-string (with-output-to-string (funcall check file)) "\n" t))
              (kill-buffer buffer))))
      (delete-file file))))

(defun org-check-test--locations (text)
  (org-check-test--run #'org-check--code-locations text))

(ert-deftest org-check-reports-locations-outside-links ()
  (dolist (text '("- =:42= 참고\n"
                  "- =C:/Users/me/a.py= 참고\n"
                  "- C:/Users/me/a.py:3 참고\n"
                  "- ~/src/a.py:3 참고\n"
                  "- a.py:3 참고\n"))
    (should (= (length (org-check-test--locations text)) 1))))

(ert-deftest org-check-reports-malformed-link-targets ()
  (dolist (text '("- =[[file:C:/a.py::3][a.py:3]]=\n"
                  "- [[file:C:/a.py:3][a.py:3]]\n"
                  "- [[file:C:/a.py::3-5][a.py:3]]\n"
                  "- [[file:/c/Users/a.py::3][a.py:3]]\n"
                  "- [[file:src/a.py::3][a.py:3]]\n"))
    (should (org-check-test--locations text))))

(ert-deftest org-check-keeps-proper-links-and-non-paths ()
  (dolist (text '("- [[file:C:/Users/me/a.py::3][a.py:3]] 참고\n"
                  "- [[file:~/src/a.py::3][a.py:3]]\n"
                  "- =/code-tour= 실행\n"
                  "- =//CULTURE= 줄은 주석\n"
                  "- //CULTURE:12 형식\n"
                  "- https://example.com:8080/a\n"
                  "- [[*제목][제목]]\n"))
    (should-not (org-check-test--locations text))))

(defun org-check-test--backquotes (text)
  (org-check-test--run #'org-check--backquotes text))

(ert-deftest org-check-reports-markdown-backquotes-in-prose ()
  (dolist (text '("- `nil`이면 숨김\n"
                  "* 기반 지식 - `\\.name`\n"
                  "#+begin_src swift\n  let a = 1\n#+end_src\n\n- 뒤 `x`\n"))
    (should (= (length (org-check-test--backquotes text)) 1))))

(ert-deftest org-check-keeps-backquotes-in-literal-text ()
  (dolist (text '("#+begin_src markdown\n  `x`\n#+end_src\n"
                  "#+BEGIN_EXAMPLE\n  `x`\n#+END_EXAMPLE\n"
                  ": `x` 고정폭\n"
                  "- =`x`= 글자 그대로\n"
                  "- ~`x`~ 글자 그대로\n"
                  "- [[https://example.com/`x`][링크]]\n"
                  "- 백틱 하나 ` 만\n"))
    (should-not (org-check-test--backquotes text))))

(ert-deftest org-check-lint-reports-broken-heading-links ()
  (let ((reports (org-check-test--run #'org-check--lint
                                      "* TODO 제목 [1/2] :tag:\n\n- [[*제목][ok]]\n- [[*없는 제목][bad]]\n")))
    (should (= (length reports) 1))
    (should (string-match-p ":4: \\[org-lint:invalid-fuzzy-link\\]" (car reports)))))

(ert-deftest org-check-lint-allows-known-languages-only ()
  (let ((reports (org-check-test--run #'org-check--lint
                                      "* a\n\n#+begin_src mermaid\n  graph TD\n#+end_src\n\n#+begin_src json\n  {}\n#+end_src\n\n#+begin_src swift\n  let a = 1\n#+end_src\n\n#+begin_src plantumlx\n  x\n#+end_src\n")))
    (should (= (length reports) 1))
    (should (string-match-p "plantumlx" (car reports)))))

(defun org-check-test--line-endings (bytes)
  (let ((file (make-temp-file "org-check-test" nil ".org")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region bytes nil file nil 'silent))
          (split-string (with-output-to-string (org-check--line-endings file)) "\n" t))
      (delete-file file))))

(ert-deftest org-check-reports-mixed-line-endings-only ()
  (should (org-check-test--line-endings "a\r\nb\nc\r\n"))
  (should-not (org-check-test--line-endings "a\r\nb\r\n"))
  (should-not (org-check-test--line-endings "a\nb\n")))
