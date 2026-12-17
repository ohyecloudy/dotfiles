;;; my-jira-test.el --- Tests for my-jira  -*- lexical-binding: t; -*-

(require 'ert)
(require 'my-jira)

(ert-deftest my/jira-test/issue-id-plain ()
  (should (equal (my/jira--issue-id "https://example.atlassian.net/browse/PROJ-123")
                 "PROJ-123")))

(ert-deftest my/jira-test/issue-id-ignores-query ()
  (should (equal (my/jira--issue-id "https://example.atlassian.net/browse/PROJ-123?xpis=abc")
                 "PROJ-123")))

(ert-deftest my/jira-test/issue-id-ignores-fragment ()
  (should (equal (my/jira--issue-id "https://example.atlassian.net/browse/PROJ-123#comment")
                 "PROJ-123")))

(ert-deftest my/jira-test/remove-query ()
  (should (equal (my/jira--remove-query "https://example.atlassian.net/browse/PROJ-123?xpis=abc")
                 "https://example.atlassian.net/browse/PROJ-123")))

(ert-deftest my/jira-test/remove-query-keeps-plain-url ()
  (should (equal (my/jira--remove-query "https://example.atlassian.net/browse/PROJ-123")
                 "https://example.atlassian.net/browse/PROJ-123")))

(ert-deftest my/jira-test/issue-id-jira-browse-path ()
  (should (equal (my/jira--issue-id "https://example.atlassian.net/jira/browse/PROJ-124")
                 "PROJ-124")))

(ert-deftest my/jira-test/remove-protocol-strips-trailing-slash ()
  (should (equal (my/jira--remove-protocol "https://example.atlassian.net/jira/browse/")
                 "example.atlassian.net/jira/browse")))

(ert-deftest my/jira-test/remove-protocol-keeps-path-without-slash ()
  (should (equal (my/jira--remove-protocol "https://example.atlassian.net/browse")
                 "example.atlassian.net/browse")))

;;; my-jira-test.el ends here
