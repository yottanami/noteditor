;;; startup-modes.el --- what the `startup-modes' check probes -*- lexical-binding: t; -*-
;;; Commentary:
;; Loaded by the flake's `startup-modes' check (ideas#1174) in
;; `noteditor --batch', after startup.  Prints MODES, TAB and LSP lines that
;; the check compares; see nix/checks.nix.
;;; Code:
(require 'cl-lib)

(princ (format "MODES which-key=%s company=%s company-box=%s yas=%s\n"
               (bound-and-true-p which-key-mode)
               (bound-and-true-p global-company-mode)
               (and (boundp 'company-mode-hook) (memq 'company-box-mode company-mode-hook) t)
               (bound-and-true-p yas-global-mode)))

(defun startup-modes--tab (text)
  "TAB after TEXT in a Python buffer with company's popup open: the line."
  (find-file (make-temp-file "tab" nil ".py"))
  (insert "define_x = 1\n" text)
  ;; company won't turn itself on in --batch, and here it completes from the
  ;; buffer's own words, standing in for a language server's candidates.
  (company-mode 1)
  (let ((company-backends '(company-dabbrev-code))
        (company-minimum-prefix-length 1))
    (company-manual-begin)
    (let ((popup (and company-candidates t)))
      (call-interactively (lookup-key company-active-map (kbd "TAB")))
      (prog1 (format "%s popup=%s -> %s" text popup
                     (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
        (set-buffer-modified-p nil)
        (kill-buffer)))))

(if (fboundp 'company-manual-begin)
    (progn
      ;; A snippet key expands even with the popup open; anything else
      ;; still completes.
      (princ (format "TAB %s\n" (startup-modes--tab "def")))
      (princ (format "TAB %s\n" (startup-modes--tab "defi"))))
  (princ "TAB no company\n"))

(require 'lsp-mode)
(princ (format "LSP dap-mode=%s dap-auto=%s\n"
               (featurep 'dap-mode) (bound-and-true-p dap-auto-configure-mode)))
;;; startup-modes.el ends here
