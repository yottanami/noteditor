;;; plugins/ide/core.el --- IDE: LSP, debugging, linting, completion and tree-sitter -*- lexical-binding: t; -*-
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;
;;; Commentary:
;; Shared by the language plugins, which register their modes with `noteditor-register-language'.
;;; Code:
(require 'lib/pkg/core)
(require 'core/utils)

;; With a language server up, company's popup is open by the time TAB is
;; pressed after a snippet key (idle delay 0), so its TAB has to expand the
;; snippet too, or `def' + TAB never expands (ideas#1174).
(defun ide/company-tab ()
  "TAB in the completion popup: expand a snippet keyed at point, else complete."
  (interactive)
  (if (and (bound-and-true-p yas-minor-mode)
           (fboundp 'yas-maybe-expand-abbrev-key-filter)
           (yas-maybe-expand-abbrev-key-filter t))
      (progn
        (company-abort)
        (yas-expand))
    (company-complete-common-or-cycle)))

(defun ide/initialize ()
  "Initialize Noteditor's IDE plugin."
  ;; LSP and tree-sitter for the languages: once every plugin has loaded, so
  ;; the language plugins have registered themselves.
  (add-hook 'noteditor-after-plugins-hook #'ide/enable-languages)

  (pkg/use rainbow-delimiters
    :hook (prog-mode . rainbow-delimiters-mode))

  ;; LSP and DAP Mode Configuration
  (pkg/use lsp-mode
    :commands (lsp lsp-deferred)
    :init
    ;; `lsp-keymap-prefix' must be set before lsp-mode is loaded.
    (setq lsp-keymap-prefix "C-c l") ;; Use "C-c l" as the prefix for lsp commands
    (setq lsp-headerline-breadcrumb-enable nil)
    (setq lsp-enable-indentation nil)
    (setq lsp-enable-on-type-formatting nil)
    ;; Route diagnostics through flycheck (configured below).
    (setq lsp-diagnostics-provider :flycheck)
    ;; No Copilot in noteditor (ideas#956).  lsp-mode's package autoloads
    ;; define `lsp-copilot-login' and `lsp-copilot-check-status' at startup,
    ;; long before lsp-mode loads; unbind them here so M-x never offers them.
    (mapatoms (lambda (sym)
                (when (and (string-prefix-p "lsp-copilot-" (symbol-name sym))
                           (autoloadp (symbol-function sym)))
                  (fmakunbound sym))))
    :bind (:map lsp-mode-map
                ;; xref's `M-.'/`M-?' already work via lsp's xref backend; make
                ;; the intent explicit and add a mnemonic references binding.
                ("M-." . lsp-find-definition)
                ("M-?" . lsp-find-references))
    :config
    ;; The rest of the Copilot cleanup (ideas#956) needs lsp-mode loaded:
    ;; don't load its bundled client when a server starts, and drop the
    ;; `lsp-copilot-ls-*?' message predicates that lsp-protocol defines,
    ;; which only lsp-copilot.el uses.  `remq', not `delq', so the
    ;; defcustom's default list isn't edited in place.
    (setq lsp-client-packages (remq 'lsp-copilot lsp-client-packages))
    (unless (featurep 'lsp-copilot)
      (mapatoms (lambda (sym)
                  (when (and (fboundp sym)
                             (string-prefix-p "lsp-copilot-" (symbol-name sym)))
                    (fmakunbound sym))))))

  (pkg/use lsp-ui
    :init
    (progn
      (setq lsp-ui-doc-enable t
            lsp-ui-doc-show-with-cursor t))
    :config
    (add-hook 'lsp-mode-hook 'lsp-ui-mode)
    ;; Peek-style jump to definition/references (popup with preview).
    (define-key lsp-ui-mode-map [remap xref-find-definitions]
                #'lsp-ui-peek-find-definitions)
    (define-key lsp-ui-mode-map [remap xref-find-references]
                #'lsp-ui-peek-find-references))

  (pkg/use helm-lsp :commands helm-lsp-workspace-symbol)

  (pkg/use lsp-treemacs :commands lsp-treemacs-errors-list)

  ;; DAP Mode for Debugging.  The language plugins add their adapters
  ;; (dap-python, dap-java, dap-lldb) once dap-mode loads.
  ;; Loaded with lsp-mode, as `:after' means: without `:defer nil' it waited
  ;; for `M-x dap-debug' (ideas#1174).
  (pkg/use dap-mode
    :after lsp-mode
    :defer nil
    :config
    (dap-auto-configure-mode))

  ;; On-the-fly linting.  lsp-mode feeds its diagnostics through flycheck
  ;; (see `lsp-diagnostics-provider' above); flycheck also covers non-LSP
  ;; buffers.  `:defer nil' loads it eagerly so the global mode is live at
  ;; startup (the `pkg/use' macro force-defers unless `:defer' is given).
  (pkg/use flycheck
    :defer nil
    :config
    (global-flycheck-mode))

  ;; Optional: Hydra for easier control
  (pkg/use hydra)

  (pkg/use edbi)

  ;; `:defer nil' so `global-company-mode' is on at startup; deferred, it
  ;; waited for something to load company (ideas#1174).
  (pkg/use company
    :defer nil
    :bind (:map company-active-map
                ("M-n" . company-select-next)
                ("M-p" . company-select-previous)
                ("TAB" . ide/company-tab)
		("<tab>" . ide/company-tab)
                ("M-d" . company-show-doc-buffer))
    :config
    (progn
      ;; Use Company for completion
      (bind-key [remap completion-at-point] #'company-complete company-mode-map)
      (setq company-show-numbers t)
      (setq company-idle-delay 0)
      (setq company-tooltip-limit 20)
      (setq company-echo-delay 0)
      (setq company-tooltip-align-annotations t)
      (setq company-dabbrev-downcase nil)
      (global-company-mode)))

  (pkg/use company-box
    :after company
    :defer nil
    :config
    (add-hook 'company-mode-hook 'company-box-mode))

  ;; Snippets in every buffer, from yasnippet-snippets' collection (its
  ;; autoloads add it when yasnippet loads).  `:defer nil', or the mode never
  ;; came on (ideas#1174).
  (pkg/use yasnippet
    :defer nil
    :config
    (yas-global-mode 1)))

(defun ide/enable-languages ()
  "LSP and tree-sitter for the registered languages.
Only those in `noteditor-devel-languages'.
Both classic and `*-ts-mode' hooks get `lsp-deferred', so LSP starts whether
or not tree-sitter remapping succeeded."
  (dolist (lang noteditor-devel-languages)
    (dolist (hook (alist-get lang noteditor--language-hooks))
      (add-hook hook #'lsp-deferred)))
  ;; Tree-sitter: auto-remap classic major modes to the built-in `*-ts-mode'
  ;; per file type, using grammars baked in by Nix.  `treesit-auto' falls back
  ;; to the classic mode when a grammar is missing or ABI-incompatible.
  ;; `:defer nil' so `global-treesit-auto-mode' is active before files open.
  (pkg/use treesit-auto
    :defer nil
    :init
    (setq treesit-auto-install nil) ;; grammars come from Nix; never fetch
    (setq treesit-auto-langs
          (delete-dups
           (mapcan (lambda (lang)
                     (copy-sequence
                      (alist-get lang noteditor--language-ts-langs)))
                   noteditor-devel-languages)))
    :config
    (global-treesit-auto-mode)))

(provide 'plugins/ide/core)
;;; plugins/ide/core.el ends here
