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
      (setq lsp-java-server-install-dir jdtls-home)))
  (with-eval-after-load 'dap-mode
    (require 'dap-java)))

(provide 'plugins/java/core)
;;; plugins/java/core.el ends here
