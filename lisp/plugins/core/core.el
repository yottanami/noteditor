;;; plugins/core/core.el --- The package layer -*- lexical-binding: t; -*-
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
;; Always on: sets up `use-package' over the packages Nix provides.
;;; Code:
(require 'lib/pkg/core)

(defun core/initialize ()
  "Initialize Noteditor's package layer."
  ;; Only the loaded plugins' packages (`noteditor-active-packages', set by
  ;; noteditor-config.el); everything when there's no such list.
  (pkg/initialize (bound-and-true-p noteditor-active-packages)))

(provide 'plugins/core/core)
;;; plugins/core/core.el ends here
