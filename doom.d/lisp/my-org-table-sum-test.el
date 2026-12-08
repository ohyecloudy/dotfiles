;;; my-org-table-sum-test.el --- Tests for my-org-table-sum  -*- lexical-binding: t; -*-

(require 'ert)
(require 'org)
(require 'my-org-table-sum)

;;; Parsing

(ert-deftest my/org-table-sum-test/parse-grouped ()
  (should (= 2054000 (my/org-table-sum--parse "2,054,000"))))

(ert-deftest my/org-table-sum-test/parse-plain ()
  (should (= 24000 (my/org-table-sum--parse "24000"))))

(ert-deftest my/org-table-sum-test/parse-negative ()
  (should (= -1500 (my/org-table-sum--parse "-1,500"))))

(ert-deftest my/org-table-sum-test/parse-trims-spaces ()
  (should (= 1000 (my/org-table-sum--parse " 1,000 "))))

(ert-deftest my/org-table-sum-test/parse-rejects-text ()
  (should-error (my/org-table-sum--parse "abc") :type 'user-error))

(ert-deftest my/org-table-sum-test/parse-rejects-bad-grouping ()
  (should-error (my/org-table-sum--parse "1,00") :type 'user-error)
  (should-error (my/org-table-sum--parse "1000,000") :type 'user-error))

;;; Formatting

(ert-deftest my/org-table-sum-test/format-small ()
  (should (string= "0" (my/org-table-sum--format 0)))
  (should (string= "999" (my/org-table-sum--format 999))))

(ert-deftest my/org-table-sum-test/format-grouped ()
  (should (string= "1,000" (my/org-table-sum--format 1000)))
  (should (string= "4,999,000" (my/org-table-sum--format 4999000))))

(ert-deftest my/org-table-sum-test/format-negative ()
  (should (string= "-1,234,567" (my/org-table-sum--format -1234567))))

;;; Sum

(ert-deftest my/org-table-sum-test/sum-mixed ()
  (should (string= "3,500" (my/org-table-sum '("1,000" "2500")))))

(ert-deftest my/org-table-sum-test/sum-empty ()
  (should (string= "0" (my/org-table-sum '()))))

(ert-deftest my/org-table-sum-test/tblfm ()
  (with-temp-buffer
    (org-mode)
    (insert "| a | 1,000 |\n"
            "|---+-------|\n"
            "| b | 2,054,000 |\n"
            "| c | 24,000 |\n"
            "|---+-------|\n"
            "| s |  |\n"
            "#+TBLFM: @>$2='(my/org-table-sum (list @I..@II))\n")
    (goto-char (point-min))
    (org-table-recalculate t)
    (goto-char (point-min))
    (should (re-search-forward "^| s +| 2,078,000 |$" nil t))))

;;; my-org-table-sum-test.el ends here
