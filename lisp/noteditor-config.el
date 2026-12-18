;;; noteditor-config.el --- Noteditor's entry point -*- lexical-binding: t; -*-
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
;; Loaded by the `noteditor' and `noteditor-wm' launchers: reads the user's
;; overrides, then loads the plugins for an editor or a window-manager session.
;;; Code:

;; Abort loudly on load errors only when explicitly debugging
;; (set NOTEDITOR_DEBUG=true).  A normal launch stays quiet.
(setq debug-on-error (string= (getenv "NOTEDITOR_DEBUG") "true"))

(defvar noteditor-home (getenv "NOTEDITOR_HOME")
  "Where Noteditor is installed: the directory holding `lisp/' and `share/'.")

(defconst noteditor-lisp-directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "The directory of Noteditor's elisp: `core', `lib' and `plugins' live here.")
(add-to-list 'load-path noteditor-lisp-directory)

(setq user-emacs-directory "~/.noteditor/emacs.d")

(defun noteditor-config-home ()
  "$XDG_CONFIG_HOME, or ~/.config when it is unset or empty (as the XDG spec says)."
  (let ((xdg (getenv "XDG_CONFIG_HOME")))
    (if (and xdg (not (string-empty-p xdg))) xdg (expand-file-name "~/.config"))))

(defun noteditor-user-file ()
  "The user's override file: $XDG_CONFIG_HOME/noteditor/user.el.
Falls back to ~/.config/noteditor/user.el when XDG_CONFIG_HOME is unset.
A starting point ships as share/noteditor/user.el.example."
  (expand-file-name "noteditor/user.el" (noteditor-config-home)))

(defun noteditor-old-user-files ()
  "Places earlier versions read the override file from, newest first."
  (list (expand-file-name "noteditor/noteditor-user.el" (noteditor-config-home))
        (expand-file-name "~/.noteditor/noteditor-user.el")))

;; The user's overrides come before the plugins, so the plugins see them.
(defun noteditor-load-user-file (file)
  "Load the user's FILE.
Emacs 31 warns, in a *Warnings* buffer on every start, about a file without
a `lexical-binding' cookie; a user.el often has none (Home Manager's
userConfig didn't, ideas#1158).  It still loads as before, with dynamic
binding; only that warning is left out, for this file."
  ;; Emacs's own switch for this one warning (see
  ;; `internal--get-default-lexical-binding').  Special, so the let reaches
  ;; `load' even if warnings.el hasn't defined it yet.
  (defvar warning-inhibit-types)
  (let ((warning-inhibit-types '((files missing-lexbind-cookie))))
    (load file nil 'nomessage)))

(let ((new (noteditor-user-file)))
  (if (file-exists-p new)
      (noteditor-load-user-file new)
    (let ((old (seq-find #'file-exists-p (noteditor-old-user-files))))
      (when old
        (noteditor-load-user-file old)
        (message "Noteditor: %s has moved to %s; it was loaded from the old place this time"
                 (abbreviate-file-name old) (abbreviate-file-name new))))))

(require 'core/utils)
(require 'lib/pkg/core)

;; --- Plugins ------------------------------------------------------------------
;; Which plugins exist, and which this session loads, comes from the manifest
;; the Nix build writes (nix/plugins.nix -> plugins.json): Emacs keeps no list
;; of its own (ideas#1150).

(defun noteditor-plugins-file ()
  "The plugin manifest the build wrote.
$NOTEDITOR_PLUGINS, else plugins.json in `noteditor-home'."
  (or (getenv "NOTEDITOR_PLUGINS")
      (and noteditor-home (expand-file-name "plugins.json" noteditor-home))))

(defun noteditor-plugins ()
  "The plugin manifest, a list of alists in load order (nil when it can't be read)."
  (let ((file (noteditor-plugins-file)))
    (if (and file (file-readable-p file))
        (with-temp-buffer
          (insert-file-contents file)
          (json-parse-buffer :object-type 'alist :array-type 'list
                             :false-object nil :null-object nil))
      (display-warning 'noteditor
                       (format "No plugin manifest at %s: start Noteditor with its launcher (`noteditor' or `noteditor-wm'), which sets NOTEDITOR_PLUGINS" file))
      nil)))

(defun noteditor-read-apps ()
  "The default apps the build wrote ($NOTEDITOR_APPS), as an alist."
  (let ((file (or (getenv "NOTEDITOR_APPS")
                  (and noteditor-home (expand-file-name "apps.json" noteditor-home)))))
    (when (and file (file-readable-p file))
      (with-temp-buffer
        (insert-file-contents file)
        (json-parse-buffer :object-type 'alist :false-object nil :null-object nil)))))

(setq noteditor--app-defaults (noteditor-read-apps))

(defun noteditor-session ()
  "This session's name in the manifest's `sessions': \"wm\" or \"editor\"."
  (if (string= (getenv "NOTEDITOR_WM") "true") "wm" "editor"))

;; Turning plugins off and on at run time, in user.el (ideas#1151).  Both take
;; plugin names or category names, as symbols.  No rebuild is needed to turn a
;; plugin off; one that isn't in the build needs a rebuild to turn on.
(defvar noteditor-disabled-plugins nil
  "Plugins not to load, by name, e.g. \='(org web).
A name means the plugin of that name; a name that isn't a plugin's means the
category (\='languages).  To turn a whole category off when a plugin shares
its name, write it with category: in front, e.g. \='category:editor (the
editor category is the editor, project, git, ide and ai plugins).  Core can't
be turned off.")

(defvar noteditor-enabled-plugins nil
  "Plugins to load that the build left out.
Named as in `noteditor-disabled-plugins'.
Only says that they need a rebuild with them enabled.")

(defun noteditor--expand (names plugins what)
  "The names of the PLUGINS that NAMES cover, saying so for any unknown name.
WHAT names the variable in the message."
  (let (out)
    (dolist (n names)
      (let* ((s (symbol-name n))
             (cat (and (string-prefix-p "category:" s) (substring s 9)))
             (hits (cond
                    (cat (seq-filter (lambda (p) (equal (alist-get 'category p) cat)) plugins))
                    ((seq-filter (lambda (p) (equal (alist-get 'name p) s)) plugins))
                    (t (seq-filter (lambda (p) (equal (alist-get 'category p) s)) plugins)))))
        (if hits
            (dolist (p hits) (push (alist-get 'name p) out))
          (message "Noteditor: %s names %s, which is neither a plugin nor a category" what s))))
    (delete-dups out)))

(defun noteditor-session-plugins (plugins session)
  "The PLUGINS this SESSION loads, in order, saying why any choice is ignored."
  (let ((off (noteditor--expand noteditor-disabled-plugins plugins "noteditor-disabled-plugins"))
        (on (noteditor--expand noteditor-enabled-plugins plugins "noteditor-enabled-plugins"))
        out)
    (dolist (plugin plugins)
      (let ((name (alist-get 'name plugin))
            (core (equal (alist-get 'category plugin) "core")))
        (cond
         ((and (member name off) core)
          (message "Noteditor: %s is core and can't be turned off; loading it anyway" name)
          (push plugin out))
         ((member name off))
         ((not (alist-get 'built plugin))
          (when (member name on)
            (message "Noteditor: plugin %s isn't in this build; rebuild with it enabled to use it" name)))
         ((member session (alist-get 'sessions plugin))
          (push plugin out)))))
    (nreverse out)))

(defvar noteditor-loaded-plugins nil
  "The plugins this session loaded, from the manifest.")

(defvar noteditor-active-packages nil
  "Emacs packages whose autoloads this session activates.
Those of every plugin in the build that isn't switched off, whichever session
it belongs to (the window-manager session still has magit's commands, as
before).  A plugin switched off leaves its packages, and their key bindings,
inactive.")

(let* ((plugins (noteditor-plugins))
       (off (let ((inhibit-message t) (message-log-max nil))
              ;; Quietly: noteditor-session-plugins says what's wrong, once.
              (noteditor--expand noteditor-disabled-plugins plugins ""))))
  (setq noteditor-loaded-plugins (noteditor-session-plugins plugins (noteditor-session)))
  (setq noteditor-active-packages
        (delete-dups
         (mapcan (lambda (p)
                   (when (and (alist-get 'built p)
                              (or (equal (alist-get 'category p) "core")
                                  (not (member (alist-get 'name p) off))))
                     (copy-sequence (alist-get 'emacsPackages p))))
                 plugins))))
(dolist (plugin noteditor-loaded-plugins)
  (load-plugin (alist-get 'name plugin)))
(run-hooks 'noteditor-after-plugins-hook)

(provide 'noteditor)
;;; noteditor-config.el ends here
