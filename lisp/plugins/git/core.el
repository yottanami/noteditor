;;; plugins/git/core.el --- Git: magit and change markers in the gutter -*- lexical-binding: t; -*-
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
;; `C-x g' opens magit; diff-hl marks changed lines.
;;; Code:
(require 'lib/pkg/core)

(defun git/initialize ()
  "Initialize Noteditor's git plugin."
  (pkg/use magit
    :bind ("C-x g" . magit-status))

  (pkg/use diff-hl
    :init
    (global-diff-hl-mode)))

(provide 'plugins/git/core)
;;; plugins/git/core.el ends here
