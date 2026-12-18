;;; plugins/java/core.el --- Java: jdtls and debugging -*- lexical-binding: t; -*-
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
;; lsp-java on the Nix-provided jdtls (NOTEDITOR_JDTLS_HOME), never its download.
;;; Code:
(require 'lib/pkg/core)
(require 'core/utils)
(require 'cl-lib)

;; jdtls writes into its configuration directory and its workspace, so
;; neither can be in the read-only store (ideas#1175).  Both live under
;; $XDG_CACHE_HOME/noteditor/jdtls (~/.cache when unset): a writable copy of
;; the store's config_linux, made once per jdtls build, and one workspace per
;; project.
(defun java--cache-dir ()
  "noteditor's jdtls directory under the XDG cache directory."
  (expand-file-name "noteditor/jdtls/"
                    (or (let ((x (getenv "XDG_CACHE_HOME")))
                          (and x (not (string-empty-p x)) x))
                        "~/.cache")))

(defun java--writable-config ()
  "A writable copy of jdtls' config_linux for this jdtls build.
Keyed on the install directory, so a new jdtls gets a fresh copy."
  (let* ((src (expand-file-name "config_linux" lsp-java-server-install-dir))
         (dest (expand-file-name
                (concat "config-" (substring (secure-hash 'sha1 (file-truename src)) 0 12))
                (java--cache-dir))))
    (unless (file-directory-p dest)
      (make-directory (file-name-directory (directory-file-name dest)) t)
      (copy-directory src dest nil t t)
      ;; Copied from the store, so read-only: let jdtls write.
      (dolist (f (cons dest (directory-files-recursively dest "" t)))
        (set-file-modes f (logior (file-modes f) #o200))))
    dest))

(defun java--project-workspace (root)
  "jdtls' workspace (-data) directory for the project at ROOT."
  (let ((root (directory-file-name (expand-file-name root))))
    (expand-file-name
     (format "workspace/%s-%s/" (file-name-nondirectory root)
             (substring (secure-hash 'sha1 root) 0 12))
     (java--cache-dir))))

(defun java--ls-command (command)
  "Run lsp-java's COMMAND with this project's workspace and the writable config."
  (let* ((root (or (lsp-workspace-root) default-directory))
         (lsp-java-server-config-dir (java--writable-config))
         (lsp-java-workspace-dir (java--project-workspace root))
         (lsp-java-workspace-cache-dir (expand-file-name ".cache/" lsp-java-workspace-dir)))
    (funcall command)))

(defun java--setup-lsp-java ()
  "Point lsp-java at the writable directories, one jdtls per project."
  (when (getenv "NOTEDITOR_JDTLS_HOME")
    (advice-add 'lsp-java--ls-command :around #'java--ls-command)
    ;; One server per project, so each gets its own workspace: lsp-mode
    ;; reuses a multi-root server for every project instead.
    ;; By slot offset: the accessor's setter only exists once lsp-mode has
    ;; loaded, after this file was read.
    (when-let* ((client (gethash 'jdtls lsp-clients)))
      (aset client (cl-struct-slot-offset 'lsp--client 'multi-root) nil))))

(defun java/initialize ()
  "Initialize Noteditor's java plugin."
  (noteditor-register-language 'java
    '(java-mode-hook java-ts-mode-hook)
    '(java))
  ;; Point lsp-java at the hermetic, Nix-provided jdtls (set via
  ;; NOTEDITOR_JDTLS_HOME in the wrapper) instead of its runtime auto-download.
  (pkg/use lsp-java
    :init
    (when-let* ((jdtls-home (getenv "NOTEDITOR_JDTLS_HOME")))
      (setq lsp-java-server-install-dir jdtls-home))
    ;; jdtls runs on its own, newer Java (see nix/plugins.nix).
    (when-let* ((java (getenv "NOTEDITOR_JDTLS_JAVA")))
      (setq lsp-java-java-path java)))
  (with-eval-after-load 'lsp-java
    (java--setup-lsp-java))
  (with-eval-after-load 'dap-mode
    (require 'dap-java)))

(provide 'plugins/java/core)
;;; plugins/java/core.el ends here
