;;; org-check.el --- Report rule violations in skill-generated .org files in one pass -*- lexical-binding: t -*-

;; Usage: emacs -Q --batch -l org-check.el <file.org>...
;; Contract: prints one "<absolute path>:<line>: [<check>] <message>" line per violation and exits 1;
;; exits 0 without output when every file passes. Inline shell checks broke when retyped, so they live here.

(require 'org)
(require 'org-lint)
(require 'seq)

(defconst org-check-known-languages '("mermaid" "json" "markdown" "scriban" "swift")
  "Src block languages with no mode under emacs -Q that skills still use on purpose.
They map to `fundamental-mode' so org-lint keeps flagging real typos in other languages.")

(defconst org-check-link-re "\\[\\[[^]]*\\]\\(?:\\[[^]]*\\]\\)?\\]"
  "Org links; removed before the code location rules so a proper link is never reported.")

(defconst org-check-location-rules
  '(("line-only verbatim" . "=:[0-9]+=")
    ;; Two slashes minimum skips slash commands such as =/code-tour=; a slash right after the first one
    ;; is a comment marker such as =//CULTURE=, not a path.
    ("verbatim path" . "=\\(?:[A-Za-z]:\\)?/[^/=[:space:]][^=[:space:]]*/[^=]*=")
    ("bare path with line" . "\\(?:^\\|[^/[:alnum:]_.-]\\)\\(?:[A-Za-z]:\\|~\\)?/[^/[:space:]][^[:space:]]*:[0-9]+")
    ("file name only" . "\\(?:^\\|[^/[:alnum:]_.-]\\)[[:alnum:]_.-]+\\.[[:alpha:]]+:[0-9]+"))
  "Code locations written outside a link, checked on each line with links removed.")

(defconst org-check-link-rules
  '(("verbatim link" . "=\\[\\[")
    ("single colon line in link" . "\\[\\[file:[^]]*[^:]:[0-9]+\\]")
    ("line range in link" . "\\[\\[file:[^]]*::[0-9]+-")
    ("MSYS path in link" . "\\[\\[file:/[A-Za-z]/")
    ("relative path in link" . "\\[\\[file:\\(?:[^/A-Za-z~]\\|[A-Za-z][^:]\\)"))
  "Malformed link targets, checked on each original line.")

(defun org-check--report (file line check message)
  (princ (format "%s:%d: [%s] %s\n" file line check message)))

(defun org-check--code-locations (file)
  "Report rule matches line by line; return the number of reports."
  (let ((case-fold-search nil)
        (count 0)
        (line-number 0))
    (dolist (line (split-string (buffer-string) "\n"))
      (setq line-number (1+ line-number))
      (let ((unlinked (replace-regexp-in-string org-check-link-re "" line t t)))
        (dolist (rule org-check-location-rules)
          (when (string-match (cdr rule) unlinked)
            (org-check--report file line-number "code-location"
                               (format "%s: %s" (car rule) (string-trim (match-string 0 unlinked))))
            (setq count (1+ count))))
        (dolist (rule org-check-link-rules)
          (when (string-match (cdr rule) line)
            (org-check--report file line-number "code-location" (car rule))
            (setq count (1+ count))))))
    count))

(defconst org-check-literal-span-re "=[^=\n]+=\\|~[^~\n]+~"
  "Org verbatim and code spans; a backquote inside them is shown as written, so it is not reported.")

(defun org-check--backquotes (file)
  "Report markdown backquote code in prose, which org shows as plain backquotes; return the number of reports."
  (let ((case-fold-search t)
        (count 0)
        (line-number 0)
        (in-block nil))
    (dolist (line (split-string (buffer-string) "\n"))
      (setq line-number (1+ line-number))
      (cond
       ((string-match-p "^[ \t]*#\\+begin_" line) (setq in-block t))
       ((string-match-p "^[ \t]*#\\+end_" line) (setq in-block nil))
       ((or in-block (string-match-p "^[ \t]*:\\(?: \\|$\\)" line)))
       (t
        (let ((prose (replace-regexp-in-string
                      org-check-literal-span-re ""
                      (replace-regexp-in-string org-check-link-re "" line t t) t t)))
          (when (string-match "`[^`]+`" prose)
            (org-check--report file line-number "markup"
                               (format "markdown backquote, use =...= for identifiers: %s"
                                       (match-string 0 prose)))
            (setq count (1+ count)))))))
    count))

(defun org-check--lint (file)
  "Report every org-lint warning; return the number of reports."
  (let ((count 0))
    (dolist (result (org-lint))
      (let ((info (cadr result)))
        (org-check--report file (string-to-number (aref info 0))
                           (format "org-lint:%s" (org-lint-checker-name (aref info 3)))
                           (aref info 2))
        (setq count (1+ count))))
    count))

(defun org-check--line-endings (file)
  "Report a file mixing CRLF and LF lines; return the number of reports."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (let ((crlf (how-many "\r\n" (point-min) (point-max)))
          (lf (how-many "\\(?:^\\|[^\r]\\)\n" (point-min) (point-max))))
      (if (and (> crlf 0) (> lf 0))
          (progn (org-check--report file 1 "line-ending" (format "mixed line endings: %d CRLF, %d LF" crlf lf))
                 1)
        0))))

(defun org-check-file (file)
  "Run every check on FILE; return the number of reports."
  (let ((buffer (find-file-noselect file)))
    (prog1
        (with-current-buffer buffer
          (org-mode)
          (+ (org-check--code-locations file)
             (org-check--backquotes file)
             (org-check--lint file)
             (org-check--line-endings file)))
      (kill-buffer buffer))))

(dolist (language org-check-known-languages)
  (add-to-list 'org-src-lang-modes (cons language 'fundamental)))

;; Batch output follows the locale coding system, which garbles Hangul paths and messages on Windows.
(setq locale-coding-system 'utf-8)
(prefer-coding-system 'utf-8)

;; Loading with no file arguments (the ERT tests) only defines the checks.
(when command-line-args-left
  (let ((dir default-directory)
        (total 0))
    (dolist (f command-line-args-left)
      (setq total (+ total (org-check-file (expand-file-name f dir)))))
    (setq command-line-args-left nil)
    (kill-emacs (if (> total 0) 1 0))))
