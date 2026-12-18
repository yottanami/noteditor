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

;; --- Languages -------------------------------------------------------------
;; Each language plugin registers its major-mode hooks and tree-sitter
;; grammars; the ide plugin then wires LSP and tree-sitter for the languages
;; in `noteditor-devel-languages' once every plugin has loaded.

(defvar noteditor-devel-languages
  '(c-cpp python ruby java typescript javascript nix)
  "Languages noteditor auto-enables IDE features (LSP + tree-sitter) for.
Valid symbols: c-cpp python ruby java typescript javascript nix.
A language whose plugin is off is ignored here.
Override in ~/.config/noteditor/user.el, e.g. to Python and Ruby only.
The user file loads first and this is a `defvar', so a value the user set
is never clobbered.")

(defvar noteditor--language-hooks nil
  "Major-mode hooks that should auto-start LSP, keyed by language symbol.")

(defvar noteditor--language-ts-langs nil
  "Tree-sitter grammar symbols per language, driving `treesit-auto'.")

(defun noteditor-register-language (lang hooks ts-langs)
  "Register language LANG: its major-mode HOOKS and tree-sitter TS-LANGS."
  (setf (alist-get lang noteditor--language-hooks) hooks)
  (setf (alist-get lang noteditor--language-ts-langs) ts-langs))

;; --- Default apps (ideas#1152) ---------------------------------------------------

(defvar noteditor-apps nil
  "Default apps, as an alist from app to a shell command, e.g.
  (setq noteditor-apps \='((terminal . \"xterm\") (browser . \"firefox\")))
in user.el.  The apps are browser, terminal, launcher, fileManager,
screenshot, lock, mediaPlayer, notifications (t or nil) and shell.  An app
not set here keeps the value the build chose (apps.json, from nix/apps.nix
or the package's `apps').  \"\" means Emacs' own: the prompt for the
launcher, Dired for the file manager, $SHELL (else bash) for the shell.")

(defvar noteditor--app-defaults nil
  "The apps as the build wrote them (apps.json): set ones and defaults.")

(defconst noteditor--app-env
  '((terminal . "TERMINAL") (browser . "BROWSER") (mediaPlayer . "MUSIC_PLAYER"))
  "Environment variables that can choose an app the build didn't set.")

(defun noteditor-app (app)
  "The command for APP (ideas#1152 c8): `noteditor-apps' in user.el first,
then an app set in Nix (the package's apps, programs.noteditor.apps), then
its environment variable ($TERMINAL, $BROWSER, $MUSIC_PLAYER), then the
default.  An empty variable counts as unset."
  (let* ((user (assq app noteditor-apps))
         (set (assq app (alist-get 'set noteditor--app-defaults)))
         (env (let ((v (getenv (or (alist-get app noteditor--app-env) ""))))
                (and v (not (string-empty-p v)) v))))
    (cond (user (cdr user))
          (set (cdr set))
          (env env)
          (t (alist-get app (alist-get 'defaults noteditor--app-defaults))))))

(defvar noteditor-after-plugins-hook nil
  "Run once every plugin of the session has loaded.")

(provide 'core/utils)
;;; core/utils.el ends here
