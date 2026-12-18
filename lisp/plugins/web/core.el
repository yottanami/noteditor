;;; plugins/web/core.el --- Web development: templates, Svelte, Haml and YAML -*- lexical-binding: t; -*-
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
;; Svelte buffers start LSP; web-mode is there for JSX, TSX and HTML.
;;; Code:
(require 'lib/pkg/core)

(defun web/initialize ()
  "Initialize Noteditor's web development plugin."
  (pkg/use haml-mode)

  ;; Enable lsp-mode for Svelte files
  (pkg/use svelte-mode)
  (add-hook 'svelte-mode-hook #'lsp)

  (add-hook 'svelte-mode-hook
          (lambda ()
            (setq js-indent-level 4)
            (setq css-indent-offset 4)
            (setq indent-tabs-mode nil)))

  (pkg/use yaml-mode)
  (add-to-list 'auto-mode-alist '("\\.yml\\'" . yaml-mode)))

(provide 'plugins/web/core)
;;; plugins/web/core.el ends here
