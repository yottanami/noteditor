;;; plugins/python/core.el --- Python: pylsp and debugpy -*- lexical-binding: t; -*-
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
;; LSP via pylsp; debugging with debugpy.
;;; Code:
(require 'lib/pkg/core)
(require 'core/utils)

(defun python/initialize ()
  "Initialize Noteditor's python plugin."
  (noteditor-register-language 'python
    '(python-mode-hook python-ts-mode-hook)
    '(python))
  (with-eval-after-load 'dap-mode
    (require 'dap-python)
    (setq dap-python-executable "python3")
    ;; Set default debug template
    (setq dap-python-debugger 'debugpy)))

(provide 'plugins/python/core)
;;; plugins/python/core.el ends here
