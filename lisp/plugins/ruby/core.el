;;; plugins/ruby/core.el --- Ruby: LSP through ruby-lsp -*- lexical-binding: t; -*-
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
;; `ruby-mode'/`ruby-ts-mode' are built in; LSP uses the project's ruby-lsp.
;;; Code:
(require 'lib/pkg/core)
(require 'core/utils)

(defun ruby/initialize ()
  "Initialize Noteditor's ruby plugin."
  (noteditor-register-language 'ruby
    '(ruby-mode-hook ruby-ts-mode-hook)
    '(ruby))
  ;; Prefer the `ruby-lsp' server; the rubocop and typeprof LSP clients are
  ;; noisy and fail to start without dedicated project setup, so keep them
  ;; disabled.
  (with-eval-after-load 'lsp-mode
    (add-to-list 'lsp-disabled-clients 'rubocop-ls)
    (add-to-list 'lsp-disabled-clients 'typeprof-ls)))

(provide 'plugins/ruby/core)
;;; plugins/ruby/core.el ends here
