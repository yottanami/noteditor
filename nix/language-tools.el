;;; language-tools.el --- what the `language-tools' check probes -*- lexical-binding: t; -*-
;;; Commentary:
;; Loaded by the flake's `language-tools' check (ideas#1175) in
;; `noteditor --batch': the TypeScript and Java servers' tools resolve on the
;; launcher's PATH, jdtls runs on a Java it accepts, and its configuration
;; and workspace are under the XDG cache, not the store.
;;; Code:
(princ (format "TOOL tsserver=%s\n" (and (executable-find "tsserver") t)))
(princ (format "TOOL jdtls=%s\n" (and (executable-find "jdtls") t)))
(let* ((java (getenv "NOTEDITOR_JDTLS_JAVA"))
       (out (and java (shell-command-to-string (concat (shell-quote-argument java) " -version 2>&1"))))
       (major (and out (string-match "version \"\\([0-9]+\\)" out) (string-to-number (match-string 1 out)))))
  (princ (format "JDTLS-JAVA 25+=%s\n" (and major (>= major 25)))))
(require 'lsp-java)
(let* ((root (make-temp-file "proj" t))
       (default-directory (file-name-as-directory root))
       (cmd (lsp-java--ls-command))
       (xdg (getenv "XDG_CACHE_HOME"))
       (cache (expand-file-name "noteditor/jdtls/"
                                (if (and xdg (not (string-empty-p xdg))) xdg "~/.cache")))
       (arg (lambda (flag) (cadr (member flag cmd)))))
  (dolist (flag '("-configuration" "-data"))
    (let ((dir (funcall arg flag)))
      (princ (format "DIR %s at %s\n" flag dir))
      (princ (format "DIR %s in-cache=%s writable=%s\n" flag
                     (and dir (string-prefix-p cache (expand-file-name dir)) t)
                     (and dir (file-writable-p (expand-file-name "probe" dir)) t))))))
;;; language-tools.el ends here
