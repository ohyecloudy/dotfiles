;;; my-org-rich-link-test.el --- Tests for my-org-rich-link  -*- lexical-binding: t; -*-

(require 'ert)
(require 'org)
(require 'my-org-rich-link)

(defconst my/org-rich-link-test--url "https://example.com/a?b=1&c=2")

(defun my/org-rich-link-test--header-value (cf-html key)
  "Integer value of header KEY in CF-HTML."
  (string-match (concat key ":\\([0-9]+\\)") cf-html)
  (string-to-number (match-string 1 cf-html)))

;;; Plain text

(ert-deftest my/org-rich-link-test/plain-text-with-desc ()
  (should (equal (my/org-rich-link-plain-text "https://x.com" "제목 - Site")
                 "\"제목 - Site\" https://x.com")))

(ert-deftest my/org-rich-link-test/plain-text-without-desc ()
  (should (equal (my/org-rich-link-plain-text "https://x.com" nil)
                 "https://x.com")))

;;; HTML fragment

(ert-deftest my/org-rich-link-test/fragment-escapes ()
  (should (equal (my/org-rich-link-html-fragment my/org-rich-link-test--url "a <b> \"c\"")
                 "<a href=\"https://example.com/a?b=1&amp;c=2\">a &lt;b&gt; &quot;c&quot;</a>")))

(ert-deftest my/org-rich-link-test/fragment-without-desc-uses-url ()
  (should (equal (my/org-rich-link-html-fragment "https://x.com" nil)
                 "<a href=\"https://x.com\">https://x.com</a>")))

;;; CF_HTML

(ert-deftest my/org-rich-link-test/cf-html-is-unibyte ()
  (should-not (multibyte-string-p (my/org-rich-link-cf-html "<a>한글</a>"))))

(ert-deftest my/org-rich-link-test/cf-html-fragment-offsets ()
  (let* ((fragment "<a href=\"https://x.com\">수면 데칼 가이드</a>")
         (cf-html (my/org-rich-link-cf-html fragment))
         (start (my/org-rich-link-test--header-value cf-html "StartFragment"))
         (end (my/org-rich-link-test--header-value cf-html "EndFragment")))
    (should (equal (decode-coding-string (substring cf-html start end) 'utf-8)
                   fragment))))

(ert-deftest my/org-rich-link-test/cf-html-html-offsets ()
  (let* ((cf-html (my/org-rich-link-cf-html "<a>한글</a>"))
         (start (my/org-rich-link-test--header-value cf-html "StartHTML"))
         (end (my/org-rich-link-test--header-value cf-html "EndHTML")))
    (should (string-prefix-p "<html>" (substring cf-html start)))
    (should (= end (length cf-html)))))

;;; Link description

(defun my/org-rich-link-test--desc-at (org-text)
  "Description of the link at the start of ORG-TEXT."
  (with-temp-buffer
    (org-mode)
    (insert org-text)
    (goto-char (1+ (point-min)))
    (my/org-rich-link--link-desc (org-element-context))))

(ert-deftest my/org-rich-link-test/link-desc ()
  (should (equal (my/org-rich-link-test--desc-at "[[https://x.com][제목]]") "제목")))

(ert-deftest my/org-rich-link-test/link-desc-none ()
  (should-not (my/org-rich-link-test--desc-at "[[https://x.com]]")))

;;; my-org-rich-link-test.el ends here
