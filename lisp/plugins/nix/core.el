;;; plugins/nix/core.el --- Nix: nix-mode and nixd -*- lexical-binding: t; -*-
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
;; nix-mode for .nix files, with the nixd language server.
;;; Code:
(require 'lib/pkg/core)

(defun nix/initialize ()
  "Initialize Noteditor's nix plugin."
  (pkg/use nix-mode
    :mode "\\.nix\\'")
  ;; Add nix-mode to the lsp-mode hook
  (add-hook 'nix-mode-hook #'lsp)
  (with-eval-after-load 'lsp-mode
    (add-to-list 'lsp-language-id-configuration '(nix-mode . "nix"))
    (lsp-register-client
     (make-lsp-client :new-connection (lsp-stdio-connection '("nixd"))
                      :major-modes '(nix-mode)
                      :server-id 'nixd))))

(provide 'plugins/nix/core)
;;; plugins/nix/core.el ends here
