;;; plugins/typescript/core.el --- TypeScript: typescript-language-server -*- lexical-binding: t; -*-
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
;; typescript-mode, LSP via typescript-language-server, 4-space indent.
;;; Code:
(require 'lib/pkg/core)
(require 'core/utils)

(defun typescript/initialize ()
  "Initialize Noteditor's typescript plugin."
  (noteditor-register-language 'typescript
    '(typescript-mode-hook typescript-ts-mode-hook tsx-ts-mode-hook)
    '(typescript tsx))
  (pkg/use typescript-mode)
  ;; TypeScript indentation
  (add-hook 'typescript-mode-hook
            (lambda ()
              (setq typescript-indent-level 4)
              (setq indent-tabs-mode nil))))

(provide 'plugins/typescript/core)
;;; plugins/typescript/core.el ends here
