;;; my-org-table-sum.el --- Sum org table fields written with thousands separators  -*- lexical-binding: t; -*-

;;; Commentary:

;; Calc reads "2,054,000" as a vector, so TBLFM `vsum' cannot total amounts
;; written with commas.  This package lets a TBLFM Lisp formula do it while
;; keeping commas in both the inputs and the result:
;;
;;   #+TBLFM: @>$2='(my/org-table-sum (list @I..@II))

;;; Code:

(defconst my/org-table-sum--number-regexp
  "\\`-?\\(?:[0-9]+\\|[0-9]\\{1,3\\}\\(?:,[0-9]\\{3\\}\\)+\\)\\'"
  "Integer, either plain or grouped by commas every three digits.")

(defconst my/org-table-sum--group-size 3
  "Number of digits between thousands separators.")

(defun my/org-table-sum--parse (field)
  "Return the integer in FIELD, such as \"2,054,000\" or \"24000\".
Signal `user-error' if FIELD is not such an integer, so a typo shows
up as #ERROR instead of being silently counted as 0."
  (let ((text (string-trim field)))
    (unless (string-match-p my/org-table-sum--number-regexp text)
      (user-error "Not an integer: %S" field))
    (string-to-number (replace-regexp-in-string "," "" text))))

(defun my/org-table-sum--format (number)
  "Return integer NUMBER as a string with commas every three digits."
  (let* ((digits (number-to-string (abs number)))
         (head (let ((r (% (length digits) my/org-table-sum--group-size)))
                 (if (zerop r) my/org-table-sum--group-size r)))
         (groups (list (substring digits 0 head))))
    (let ((i head))
      (while (< i (length digits))
        (push (substring digits i (+ i my/org-table-sum--group-size)) groups)
        (setq i (+ i my/org-table-sum--group-size))))
    (concat (if (< number 0) "-" "")
            (string-join (nreverse groups) ","))))

(defun my/org-table-sum (fields)
  "Return the sum of FIELDS as a comma-grouped string.
FIELDS is a list of field strings, as given by (list @I..@II) in a
TBLFM Lisp formula."
  (my/org-table-sum--format
   (apply #'+ (mapcar #'my/org-table-sum--parse fields))))

(provide 'my-org-table-sum)
;;; my-org-table-sum.el ends here
