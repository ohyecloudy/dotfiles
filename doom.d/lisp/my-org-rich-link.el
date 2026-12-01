;;; my-org-rich-link.el --- Copy org links as rich links  -*- lexical-binding: t; -*-

;; Puts an org web link on the clipboard the way browsers do, so pasting
;; into rich editors (Google Docs, etc.) yields the title as link text.
;; The clipboard carries both CF_HTML (<a href>) and plain text ("title" URL).

(require 'org-element)
(require 'subr-x)

(defconst my/org-rich-link--web-types '("http" "https")
  "Link types that can be copied as rich links.")

(defconst my/org-rich-link--cf-html-header-format
  (concat "Version:0.9\r\n"
          "StartHTML:%010d\r\n"
          "EndHTML:%010d\r\n"
          "StartFragment:%010d\r\n"
          "EndFragment:%010d\r\n")
  "CF_HTML header.  Fixed-width offsets keep the header length constant.")

(defconst my/org-rich-link--cf-html-prefix
  "<html>\r\n<body>\r\n<!--StartFragment-->"
  "HTML before the fragment.")

(defconst my/org-rich-link--cf-html-suffix
  "<!--EndFragment-->\r\n</body>\r\n</html>"
  "HTML after the fragment.")

(defconst my/org-rich-link--powershell-script
  (concat
   "Add-Type -AssemblyName System.Windows.Forms;"
   "$html = [IO.File]::ReadAllBytes($env:MY_RICH_LINK_HTML_FILE);"
   "$text = [IO.File]::ReadAllText($env:MY_RICH_LINK_TEXT_FILE, [Text.Encoding]::UTF8);"
   "$data = New-Object System.Windows.Forms.DataObject;"
   "$data.SetData('HTML Format', (New-Object IO.MemoryStream(,$html)));"
   "$data.SetData('UnicodeText', $text);"
   "[System.Windows.Forms.Clipboard]::SetDataObject($data, $true)")
  "Sets CF_HTML from raw UTF-8 bytes so .NET does not re-encode the offsets.")

(defun my/org-rich-link--escape-html (string)
  "Escape STRING for HTML text and attribute values."
  (replace-regexp-in-string
   "[&<>\"]"
   (lambda (char)
     (pcase char
       ("&" "&amp;")
       ("<" "&lt;")
       (">" "&gt;")
       ("\"" "&quot;")))
   string t t))

(defun my/org-rich-link-plain-text (url desc)
  "Plain-text form of URL with DESC, as Chromium copies it.
DESC nil means URL only."
  (if desc (format "\"%s\" %s" desc url) url))

(defun my/org-rich-link-html-fragment (url desc)
  "Anchor element for URL.  DESC nil uses URL as the link text."
  (format "<a href=\"%s\">%s</a>"
          (my/org-rich-link--escape-html url)
          (my/org-rich-link--escape-html (or desc url))))

(defun my/org-rich-link-cf-html (fragment)
  "Wrap FRAGMENT in CF_HTML and return it as UTF-8 bytes (unibyte string).
Offsets in the header are byte offsets, as the format requires."
  (let* ((bytes (lambda (s) (string-bytes (encode-coding-string s 'utf-8))))
         (header-len (length (format my/org-rich-link--cf-html-header-format 0 0 0 0)))
         (start-fragment (+ header-len (funcall bytes my/org-rich-link--cf-html-prefix)))
         (end-fragment (+ start-fragment (funcall bytes fragment)))
         (end-html (+ end-fragment (funcall bytes my/org-rich-link--cf-html-suffix))))
    (encode-coding-string
     (concat (format my/org-rich-link--cf-html-header-format
                     header-len end-html start-fragment end-fragment)
             my/org-rich-link--cf-html-prefix
             fragment
             my/org-rich-link--cf-html-suffix)
     'utf-8)))

(defun my/org-rich-link--write-file (file content coding)
  "Write CONTENT to FILE with CODING and no EOL conversion."
  (let ((coding-system-for-write coding))
    (write-region content nil file nil 'silent)))

(defun my/org-rich-link--set-clipboard-w32 (cf-html text)
  "Put CF-HTML bytes and plain TEXT on the Windows clipboard."
  (let ((html-file (make-temp-file "my-rich-link-" nil ".html"))
        (text-file (make-temp-file "my-rich-link-" nil ".txt")))
    (unwind-protect
        (progn
          (my/org-rich-link--write-file html-file cf-html 'no-conversion)
          (my/org-rich-link--write-file text-file text 'utf-8-unix)
          (let ((process-environment
                 (append (list (concat "MY_RICH_LINK_HTML_FILE=" html-file)
                               (concat "MY_RICH_LINK_TEXT_FILE=" text-file))
                         process-environment)))
            (with-temp-buffer
              (let ((status (call-process "powershell.exe" nil t nil
                                          "-NoProfile" "-NonInteractive" "-STA"
                                          "-Command" my/org-rich-link--powershell-script)))
                (unless (eq status 0)
                  (error "Failed to set clipboard (exit %s): %s"
                         status (string-trim (buffer-string))))))))
      (delete-file html-file)
      (delete-file text-file))))

(defun my/org-rich-link-copy (url desc)
  "Copy URL with DESC to the clipboard as a rich link."
  (unless (eq system-type 'windows-nt)
    (user-error "Rich link copy is only supported on Windows"))
  (my/org-rich-link--set-clipboard-w32
   (my/org-rich-link-cf-html (my/org-rich-link-html-fragment url desc))
   (my/org-rich-link-plain-text url desc)))

(defun my/org-rich-link--link-desc (link)
  "Description text of org LINK element, or nil when it has none."
  (let ((begin (org-element-property :contents-begin link))
        (end (org-element-property :contents-end link)))
    (when (and begin end)
      (string-trim (buffer-substring-no-properties begin end)))))

;;;###autoload
(defun my/org-copy-rich-link-at-point ()
  "Copy the web link at point so rich editors paste its description as link text."
  (interactive)
  (let ((link (org-element-context)))
    (unless (eq (org-element-type link) 'link)
      (user-error "No link at point"))
    (unless (member (org-element-property :type link) my/org-rich-link--web-types)
      (user-error "Not a web link: %s" (org-element-property :raw-link link)))
    (let ((url (org-element-property :raw-link link))
          (desc (my/org-rich-link--link-desc link)))
      (my/org-rich-link-copy url desc)
      (message "Copied rich link: %s" (or desc url)))))

(provide 'my-org-rich-link)
;;; my-org-rich-link.el ends here
