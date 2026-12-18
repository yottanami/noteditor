;;; plugins/project/core.el --- Projects: projectile, ag and ripgrep search, the project tree -*- lexical-binding: t; -*-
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
;; Project switching and search; `s-p' and `C-c p' open projectile's commands.
;;; Code:
(require 'lib/pkg/core)

(defun project/initialize ()
  "Initialize Noteditor's project plugin."
  (pkg/use projectile
    :init
    (projectile-mode +1)
    :config
    (progn
      ;; We don't want the auto discovery on startup
      ;; (setq projectile-auto-discover nil)
      (setq projectile-indexing-method 'native)
      (setq projectile-enable-caching t)
      ;; `projectile-project-search-path' is left alone (empty by default):
      ;; set it in ~/.config/noteditor/user.el (see share/noteditor/user.el.example).
      )
    :bind (:map projectile-mode-map
		("s-p" . projectile-command-map)
		("C-c p" . projectile-command-map)))

  (pkg/use projectile-ripgrep
    :after projectile)

  (pkg/use ag)

  (pkg/use helm-ag
    :after projectile)

  (pkg/use treemacs-projectile
    :after (treemacs projectile)))

(provide 'plugins/project/core)
;;; plugins/project/core.el ends here
