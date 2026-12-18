;;; core/utils.el --- Shared helpers: the install path and plugin loading -*- lexical-binding: t; -*-
;;
;;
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
;; Defines `noteditor-home' and `load-plugin', which every plugin goes through.
;;; Code:

(defvar noteditor-home (getenv "NOTEDITOR_HOME")
  "The path to noteditor-home.")

(defvar noteditor-tmp (concat noteditor-home "/tmp"))

(defun load-plugin(name)
  "Load the plugin by the NAME."
  (require (intern (format "plugins/%s/core" name)))
  (funcall (intern (format "%s/initialize" name)))
  )

(provide 'core/utils)
;;; core/utils.el ends here
