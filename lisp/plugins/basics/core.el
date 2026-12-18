;;; plugins/basics/core.el --- The editing-basics plugin -*- lexical-binding: t; -*-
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
;;
;; General purpose text editing plugin: basic UI, navigation, search and
;; window management.  Code-development features live in the `devel' plugin.
;;
;;; Code:
(require 'lib/pkg/core)

;; The launcher's tool directories, in its order ($NOTEDITOR_TOOL_PATH, set
;; by the Nix package), first in PATH and `exec-path', followed by what was
;; there already, with no directory listed twice (ideas#1170).
(defun noteditor-basics--restore-tool-path ()
  "Put the launcher's tool directories back at the front of PATH and `exec-path'."
  (let ((tools (split-string (or (getenv "NOTEDITOR_TOOL_PATH") "") path-separator t)))
    (when tools
      (let ((front (lambda (dirs)
                     (let ((seen nil) (out nil))
                       (dolist (d (append tools dirs))
                         (let ((key (directory-file-name (expand-file-name d))))
                           (unless (member key seen)
                             (push key seen)
                             (push d out))))
                       (nreverse out)))))
        (setenv "PATH" (mapconcat #'identity (funcall front (split-string (or (getenv "PATH") "") path-separator t))
                                    path-separator))
        (setq exec-path (funcall front exec-path))))))

(defun basics/initialize ()
  "Initialize the Noteditor basics plugin."

  (ido-mode 1)                        ;; Better open file completion also for projectile
  ;; Line numbers in every file and text buffer, not terminals, EXWM windows
  ;; or special buffers (ideas#1176): on through the hooks, and in the
  ;; buffers already open (*scratch*).  Turning the mode on once only ever
  ;; reached the buffer that was current at startup.
  (add-hook 'prog-mode-hook #'display-line-numbers-mode)
  (add-hook 'text-mode-hook #'display-line-numbers-mode)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'prog-mode 'text-mode)
        (display-line-numbers-mode 1))))
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (menu-bar-mode -1)
  (column-number-mode t)
  (show-paren-mode t)
  (electric-pair-mode 1)
  (delete-selection-mode 1)           ;; Yank the region on type
  (setq inhibit-splash-screen t)      ;; Remove splash screen
  (setq initial-scratch-message nil)  ;; scratch should be scratch
  (setq ido-enable-flex-matching t)   ;; Enables fuzzy matching
  (setq ido-everywhere t)             ;; Use ido for more completion tasks
  ;; Changes the way ido displays the completion list
  (setq ido-decorations (quote ("\n-> " "" "\n   " "\n   ..." "[" "]" " [No match]" " [Matched]" " [Not readable]" " [Too big]" " [Confirm]")))
  ;; The shell is one of the default apps (ideas#1152): the build's or
  ;; user.el's choice, else the user's own $SHELL, else bash, else sh.
  ;; Empty values count as unset (some setups export SHELL="").
  (setq-default explicit-shell-file-name
                 (seq-find (lambda (sh) (and sh (not (string-empty-p sh))))
                           (list (noteditor-app 'shell)
                                 (getenv "SHELL")
                                 (executable-find "bash")
                                 "sh")))

  ;; Ensures that Emacs inherits the PATH and other environment variables from your shell.
  (pkg/use exec-path-from-shell
    :init
    (exec-path-from-shell-initialize))
  ;; That swaps in the login shell's PATH, which lacks the tools the
  ;; launcher put first (language servers and the like): put them back in
  ;; front (ideas#1170).
  (noteditor-basics--restore-tool-path)

  (pkg/use smart-mode-line
    :straight (smart-mode-line :source melpa)
    :defer nil
    :init
    (progn
      (setq sml/theme 'respectful)
      (setq sml/no-confirm-load-theme t)
      (sml/setup)))

  (pkg/use discover)

  ;; Jump to the things
  (pkg/use avy
    :bind ("s-j" . avy-goto-word-1))

  (pkg/use ace-window
    :bind ("C-<tab>" . ace-window))

  (pkg/use ctrlf
    :defer t
    :init
    (ctrlf-mode +1))

  (pkg/use treemacs)

  ;; `:defer nil': `pkg/use' defers otherwise, and nothing else loads
  ;; which-key, so the mode never came on (ideas#1174).
  (pkg/use which-key
    :defer nil
    :config
    (which-key-mode))

  (defun kill-all-buffers ()
  "Kill all buffers. Kill 'Em All!"
  (interactive)
  (mapc 'kill-buffer (buffer-list)))
  ;; Define a keyboard shortcut for the kill-other-buffers function
  (global-set-key (kbd "C-x C-k") 'kill-all-buffers)

)

(provide 'plugins/basics/core)
;;; plugins/basics/core.el ends here
