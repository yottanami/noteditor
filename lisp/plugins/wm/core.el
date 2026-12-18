;;; plugins/wm/core.el --- The EXWM window-manager plugin -*- lexical-binding: t; -*-

;; Author: yottanami <yottanami@gnu.org>
;; URL: https://github.com/yottanami/noteditor
;; License: GPL-3+

;;; Commentary:

;; This file contains the configuration for EXWM (Emacs X Window Manager),
;; including dynamic handling of display configurations when connecting or
;; disconnecting external monitors.

;;; Code:

(require 'lib/pkg/core)
(require 'cl-lib)

;;; Variables

(defvar wm/external-monitor-position "--above"
  "Position of the external monitor relative to the internal display.
Possible values include '--above', '--below', '--left-of', '--right-of'.")

;; Which program each app key starts comes from `noteditor-app' (ideas#1152):
;; user.el's `noteditor-apps', then an app set in Nix, then $TERMINAL,
;; $BROWSER or $MUSIC_PLAYER, then the default (nix/apps.nix).

(defun wm/launch-app (app)
  "Start APP's command."
  (wm/launch (noteditor-app app)))

;;; Initialization

(defun wm/initialize ()
  "Initialize EXWM window manager."
  (interactive)  
  (pkg/use exwm)
  (require 'exwm)
  (require 'exwm-randr)
  (require 'exwm-systemtray)
  ;; Default workspace count (formerly handled by `exwm-config-default').
  (unless (get 'exwm-workspace-number 'saved-value)
    (setq exwm-workspace-number 4))
  ;; Hide the menu bar, tool bar (icons) and scroll bar. In WM mode the
  ;; `editor' plugin is not loaded, so this used to be done by
  ;; `exwm-config-default'; restore it here now that we no longer call it.
  (menu-bar-mode -1)
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  ;; Make the X window class name the buffer name.
  (add-hook 'exwm-update-class-hook
            (lambda ()
              (exwm-workspace-rename-buffer exwm-class-name)))
  ;; Show X window buffers from *all* workspaces in buffer lists.  By default
  ;; EXWM hides buffers living on other workspaces (their names get a leading
  ;; space), which makes apps seem "lost" once you switch away.  Together with
  ;; the "s-a" binding below this lets any app be found and jumped to.
  (setq exwm-workspace-show-all-buffers t)
  ;; Set global keybindings (populates `exwm-input-global-keys' before start).
  (wm/setup-global-keybindings)
  ;; The s-w prompt's keymap ends in a catch-all `undefined', so the global
  ;; s-g never reaches it: close it the way its own C-g does (ideas#1176).
  (keymap-set exwm-workspace-switch-map "s-g" #'wm/abort-prompt)
  ;; Set up screen change hook
  (add-hook 'exwm-randr-screen-change-hook #'wm/update-displays)
  ;; Enable RandR support
  (exwm-randr-mode 1)
  ;; Enable the system tray so tray icons (e.g. network, battery) show.
  (exwm-systemtray-mode 1)
  ;; Start the window manager
  (exwm-wm-mode 1)
  ;; display-time-mode
  (display-time-mode 1)
  (display-battery-mode 1)
  ;; Notification daemon.  Normally started by the systemd `dunst' service;
  ;; `wm/ensure-daemon' only launches a copy if none is already running, so we
  ;; never fight over the notification D-Bus name.
  (when (noteditor-app 'notifications)
    (wm/ensure-daemon "dunst"))
  ;; Power manager: handles lid close, brightness keys and low-battery
  ;; warnings (which it routes through dunst).  Bundled with noteditor and
  ;; requires the UPower service to be enabled on the host.
  (wm/ensure-daemon "xfce4-power-manager")
  ;; StatusNotifier -> XEmbed bridge.  `exwm-systemtray' only speaks the old
  ;; XEmbed tray protocol, but modern applets (blueman-applet, nm-applet,
  ;; pasystray) publish their icons via StatusNotifier/AppIndicator instead and
  ;; exit when no watcher is present.  `snixembed' provides that watcher and
  ;; proxies each icon into an XEmbed one the tray can embed, so it must start
  ;; before the applets below.
  (wm/ensure-daemon "snixembed")
  ;; Tray applets (need the system tray enabled above).  Each requires its
  ;; matching system service on the host: NetworkManager, blueman/bluetooth
  ;; and PipeWire/PulseAudio respectively.
  (wm/ensure-daemon "nm-applet")
  (wm/ensure-daemon "blueman-applet")
  (wm/ensure-daemon "pasystray")
  )

;;; Session daemons

(defun wm/ensure-daemon (name &rest args)
  "Start the program NAME with ARGS unless it is already running.
Uses `pgrep' to avoid launching a duplicate when the same daemon is
already started elsewhere (e.g. by a systemd unit), which would make two
copies fight over a shared D-Bus name.  Does nothing if NAME is not on
the exec PATH."
  (when (and (executable-find name)
             ;; `pgrep -x' exits 0 when a process with this exact name is
             ;; found, non-zero otherwise; only launch when none is found.
             (not (zerop (call-process "pgrep" nil nil nil "-x" name))))
    (apply #'start-process name nil name args)))

;;; Helper Functions

(defun wm/get-connected-outputs ()
  "Get the list of connected outputs, separating internal and external monitors.
Returns a cons cell (INTERNAL . EXTERNALS), where INTERNAL is the internal
display output name, and EXTERNALS is a list of external display output names."
  (let ((internal-output nil)
        (external-outputs '()))
    (with-temp-buffer
      (call-process "xrandr" nil t nil)
      (goto-char (point-min))
      ;; Regex to match connected outputs and check for 'primary'
      (while (re-search-forward "^\\([^ ]+\\) connected\\( primary\\)?" nil t)
        (let ((output (match-string 1))
              (is-primary (match-string 2)))
          (if is-primary
              (progn
                (message "Internal (primary) display detected: %s" output)
                (setq internal-output output))
            (message "External display detected: %s" output)
            (push output external-outputs)))))
    ;; If no output is marked as primary, select the first connected output as internal
    (unless internal-output
      (message "No primary display detected; selecting first connected output as internal display")
      (with-temp-buffer
        (call-process "xrandr" nil t nil)
        (goto-char (point-min))
        (when (re-search-forward "^\\([^ ]+\\) connected" nil t)
          (setq internal-output (match-string 1))
          (message "Selected internal display: %s" internal-output)
          ;; Remove the selected internal output from external outputs if present
          (setq external-outputs (remove internal-output external-outputs)))))
    (cons internal-output (reverse external-outputs))))

(defun wm/build-xrandr-command (internal-output external-outputs)
  "Build the xrandr command based on INTERNAL-OUTPUT and EXTERNAL-OUTPUTS."
  (let ((xrandr-command (format "xrandr --output %s --auto" internal-output)))
    (dolist (output external-outputs)
      (setq xrandr-command
            (concat xrandr-command
                    (format " --output %s --auto %s %s"
                            output wm/external-monitor-position internal-output))))
    xrandr-command))

(defun wm/update-workspace-monitor-plist (internal-output external-outputs)
  "Update `exwm-randr-workspace-monitor-plist' based on connected outputs.
Assigns workspaces to monitors according to the desired configuration."
  (if external-outputs
      (progn
        (message "External monitors connected: %s" external-outputs)
        ;; Assign workspaces: all to external monitor except workspace 6
        (setq exwm-randr-workspace-monitor-plist
              (cl-loop for i from 0 to 9
                       append (list i (if (= i 6)
                                          internal-output
                                        (car external-outputs))))))
    ;; No external monitors connected
    (progn
      (message "No external monitors detected; all workspaces use internal display")
      (setq exwm-randr-workspace-monitor-plist nil))))  ;; All workspaces use default monitor

(defvar wm/--update-displays-timer nil
  "Pending timer for the deferred body of `wm/update-displays', or nil.")

(defun wm/update-displays ()
  "Update display configuration based on connected monitors.
Waits 2 seconds for hardware to settle before reconfiguring outputs,
without blocking Emacs while it waits -- since `exwm-randr-screen-change-hook'
can fire more than once in that window (e.g. plugging in two monitors
close together), a hotplug event during the wait cancels and reschedules
it rather than running the reconfiguration redundantly."
  (when wm/--update-displays-timer
    (cancel-timer wm/--update-displays-timer))
  (setq wm/--update-displays-timer
        (run-with-timer
         2 nil
         (lambda ()
           (setq wm/--update-displays-timer nil)
           (let* ((outputs (wm/get-connected-outputs))
                  (internal-output (car outputs))
                  (external-outputs (cdr outputs)))
             (if internal-output
                 (progn
                   ;; Build and execute xrandr command
                   (let ((xrandr-command (wm/build-xrandr-command internal-output external-outputs)))
                     (message "Executing xrandr command: %s" xrandr-command)
                     (start-process-shell-command "xrandr" nil xrandr-command))
                   ;; Update workspace monitor mapping
                   (wm/update-workspace-monitor-plist internal-output external-outputs))
               (message "No internal output detected; cannot configure displays")))))))

(defun wm/reset-displays ()
  "Force a hard off/on cycle on every external output.
Some docks never toggle the HPD line when only the monitor cable (not the
dock-to-laptop link) is unplugged and replugged, so xrandr keeps reporting
the output as `connected' with its old mode and never redoes link
training, leaving the monitor powered but signal-less.  Running `xrandr
--auto' alone does not help either, since xrandr sees no state change to
react to.  This reproduces the effect of physically unplugging the dock:
force every external output off, then let `wm/update-displays' rebuild
and re-apply the configuration from scratch."
  (interactive)
  (let ((external-outputs (cdr (wm/get-connected-outputs))))
    (if (null external-outputs)
        (message "wm/reset-displays: no external outputs connected")
      (dolist (output external-outputs)
        (message "wm/reset-displays: forcing %s off" output)
        (call-process "xrandr" nil nil nil "--output" output "--off"))
      (run-with-timer 1 nil #'wm/update-displays))))

;;; Keybindings

(defun wm/launch (command)
  "Start shell COMMAND as a detached process.
Unlike a bare `start-process', this honours multi-word commands such as
\"flameshot gui\".  Warns instead of failing when COMMAND is empty."
  (if (and (stringp command) (not (string-empty-p command)))
      (start-process-shell-command command nil command)
    (message "wm: no application configured for this keybinding")))

(defun wm/abort-prompt ()
  "Close the open prompt and go back where it was opened from.
Like C-g there, without leaving \"Quit\" in the echo area."
  (interactive)
  (run-at-time 0 nil #'message nil)
  (abort-minibuffers))

(defun wm/quit ()
  "Close the prompt that's open, or quit as usual.
`keyboard-quit' from a global EXWM key leaves a minibuffer prompt open
(s-d), so s-g closes it instead (ideas#1176).  The s-w prompt has its own
s-g, in `exwm-workspace-switch-map'."
  (interactive)
  (if (active-minibuffer-window)
      (wm/abort-prompt)
    (keyboard-quit)))

(defun wm/setup-global-keybindings ()
  "Set up global keybindings for EXWM."
  (setq exwm-input-global-keys
        `(
          ;; Bind "s-r" to exit char-mode and fullscreen mode.
          ([?\s-r] . exwm-reset)
          ([?\s-g] . wm/quit)
          ;; Switch to other window
          ([?\s-o] . other-window)
          ;; Bind "s-w" to switch workspace interactively.
          ([?\s-w] . exwm-workspace-switch)
          ;; Bind "s-a" to pick any buffer (including X windows on other
          ;; workspaces) and jump to the workspace it lives on.
          ([?\s-a] . exwm-workspace-switch-to-buffer)
          ;; Bind "s-<f5>" to force a display re-detection cycle.  Fixes docks
          ;; that leave an external output "connected" with no signal after
          ;; the monitor cable (not the dock link) is unplugged/replugged.
          ([s-f5] . wm/reset-displays)
          ;; Bind "s-0" to "s-9" to switch to a workspace by its index.
          ,@(mapcar (lambda (i)
                      `(,(kbd (format "s-%d" i)) .
                        (lambda ()
                          (interactive)
                          (exwm-workspace-switch-create ,i))))
                    (number-sequence 0 9))
          ;; Bind "s-d" to the launcher; by default Emacs' own prompt.
          ([?\s-d] . (lambda ()
                       (interactive)
                       (let ((launcher (noteditor-app 'launcher)))
                         (if (and launcher (not (string-empty-p launcher)))
                             (wm/launch launcher)
                           (let ((command (read-shell-command "$ ")))
                             (start-process-shell-command command nil command))))))
          ;; Bind "s-e" to the file manager; by default Dired on ~.
          ([?\s-e] . (lambda ()
                       (interactive)
                       (let ((fm (noteditor-app 'fileManager)))
                         (if (and fm (not (string-empty-p fm)))
                             (wm/launch fm)
                           (dired "~")))))
          ;; Bind "s-l" to "screen lock" (display-manager session locker).
          ;; `dm-tool' is intentionally NOT in this package's own Nix
          ;; closure (nix/package.nix's runtimeTools): it only does
          ;; anything meaningful when LightDM is the active display
          ;; manager, which is a host/session choice, not something
          ;; noteditor's own package should bundle. On a host without
          ;; LightDM this binding is a no-op rather than a broken path.
          ([?\s-l] . (lambda ()
                       (interactive)
                       (wm/launch-app 'lock)))
          ;; bind "s-s" to "screenshot".
          ([?\s-s] . (lambda ()
                       (interactive)
                       (wm/launch-app 'screenshot)))
          ;; Bind "s-m" to the configured music player.
          ([?\s-m] . (lambda ()
                       (interactive)
                       (wm/launch-app 'mediaPlayer)))
          ;; Bind "s-b" to the configured web browser.
          ([?\s-b] . (lambda ()
                       (interactive)
                       (wm/launch-app 'browser)))
          ;; Bind "s-x" to the configured terminal.
          ([?\s-x] . (lambda ()
                       (interactive)
                       (wm/launch-app 'terminal)))
          ;; Bind "s-t" to "tab-bar-mode".
          ([?\s-t] . tab-bar-mode)
          ;; Media keys.  EXWM grabs these on the root window so they work
          ;; regardless of the focused window.  Volume/mute go through
          ;; PipeWire's `wpctl'; brightness through `brightnessctl' (needs the
          ;; udev rule that makes the backlight writable by the `video' group).
          ([XF86AudioRaiseVolume] . (lambda ()
                                      (interactive)
                                      (wm/launch "wpctl set-volume -l 1.5 @DEFAULT_AUDIO_SINK@ 5%+")))
          ([XF86AudioLowerVolume] . (lambda ()
                                      (interactive)
                                      (wm/launch "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-")))
          ([XF86AudioMute] . (lambda ()
                               (interactive)
                               (wm/launch "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle")))
          ([XF86MonBrightnessUp] . (lambda ()
                                     (interactive)
                                     (wm/launch "brightnessctl set 5%+")))
          ([XF86MonBrightnessDown] . (lambda ()
                                       (interactive)
                                       (wm/launch "brightnessctl set 5%-")))
          )))

;;; Provide Feature

(provide 'plugins/wm/core)
;;; plugins/wm/core.el ends here
