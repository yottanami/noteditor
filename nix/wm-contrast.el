;;; wm-contrast.el --- WCAG contrast of the window-manager theme's faces -*- lexical-binding: t; -*-
;;; Commentary:
;; Loaded by the flake's `wm-contrast' check (ideas#1161) in `noteditor-wm'
;; on a real graphical frame (Xvfb), after the theme plugin has loaded the WM
;; theme, so every face is exactly what the session draws: Emacs resolves
;; leuven, the WM theme's overrides and inheritance itself.
;;
;; Prints one line per face, its foreground, the background it's drawn on
;; and the WCAG 2 contrast ratio, and exits 1 if any is below 4.5:1 (or a
;; colour can't be read).  Also checks the theme is still the owner's: an
;; orange background (HSL hue 15 to 40 degrees, saturation at least 60%) and
;; a near-black footer (every channel at most #20).
;;
;; $WM_CONTRAST_PRELUDE, if set, is a file loaded first: the self-test check
;; uses it to break the theme on purpose and expect a failure.
;;; Code:
(require 'cl-lib)
(require 'color)

(defconst wm-contrast-min 4.5)

(defun wm-contrast--say (text)
  "Print TEXT to stderr: on a graphical frame `princ' goes to the echo area."
  (princ text #'external-debugging-output))

(let ((prelude (getenv "WM_CONTRAST_PRELUDE")))
  (when (and prelude (not (string-empty-p prelude)))
    (load prelude nil t)
    ;; Apply the WM theme again, with whatever the prelude changed.
    (theme/load-wm-theme)))

(defun wm-contrast--rgb (color)
  "COLOR as three floats 0..1 on this frame, or nil."
  (when (and (stringp color) (not (string-prefix-p "unspecified" color)))
    (let ((v (color-values color)))
      (and v (mapcar (lambda (x) (/ x 65535.0)) v)))))

(defun wm-contrast--luminance (rgb)
  "WCAG 2 relative luminance of RGB."
  (cl-destructuring-bind (r g b)
      (mapcar (lambda (c) (if (<= c 0.04045) (/ c 12.92) (expt (/ (+ c 0.055) 1.055) 2.4))) rgb)
    (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))

(defun wm-contrast--ratio (fg bg)
  "WCAG 2 contrast ratio of colours FG and BG, or nil if either can't be read."
  (let ((a (wm-contrast--rgb fg)) (b (wm-contrast--rgb bg)))
    (when (and a b)
      (let ((la (wm-contrast--luminance a)) (lb (wm-contrast--luminance b)))
        (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05))))))

(defconst wm-contrast-fixed
  ;; (FACE . WHERE): the face's own background if it has one, else WHERE's.
  '((line-number . default)
    (line-number-current-line . default)
    (minibuffer-prompt . default)
    (link . default)
    (region . default)
    (mode-line . mode-line)
    (mode-line-buffer-id . mode-line)
    (mode-line-inactive . mode-line-inactive)))

(defun wm-contrast--faces ()
  "`default', every font-lock face Emacs has, then the fixed ones."
  (append '((default . default))
          (mapcar (lambda (f) (cons f 'default))
                  (sort (cl-remove-if-not (lambda (f) (string-prefix-p "font-lock-" (symbol-name f))) (face-list))
                        (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
          wm-contrast-fixed))

(defun wm-contrast-run ()
  "Print every face's ratio and the theme checks; exit 1 on any failure."
  (unless (display-graphic-p)
    (wm-contrast--say "wm-contrast needs a graphical frame (run it under xvfb-run)\n")
    (kill-emacs 2))
  (let ((failed nil))
    (dolist (entry (wm-contrast--faces))
      (let* ((face (car entry))
             (where (cdr entry))
             (fg (face-foreground face nil (list where 'default)))
             (bg (face-background face nil (list where 'default)))
             (ratio (wm-contrast--ratio fg bg)))
        (wm-contrast--say (format "%-36s %-9s on %-9s %s\n" face fg bg
                       (cond ((null ratio) "  FAIL: a colour can't be read")
                             ((< ratio wm-contrast-min) (format "%5.2f:1  FAIL" ratio))
                             (t (format "%5.2f:1" ratio)))))
        (when (or (null ratio) (< ratio wm-contrast-min)) (push face failed))))
    ;; Still the owner's look: orange page, near-black footer.
    (let ((page (wm-contrast--rgb (face-background 'default))))
      (cl-destructuring-bind (h s _l) (apply #'color-rgb-to-hsl (or page '(0 0 0)))
        (let* ((hue (* 360 h)) (sat (* 100 s)) (ok (and page (<= 15 hue 40) (>= sat 60))))
          (wm-contrast--say (format "background %s: hue %.0f, saturation %.0f%%%s\n" (face-background 'default) hue sat
                         (if ok "" "  FAIL: not orange")))
          (unless ok (push 'orange failed)))))
    (let* ((footer (face-background 'mode-line))
           (rgb (wm-contrast--rgb footer))
           (dark (and rgb (cl-every (lambda (c) (<= c (/ 32 255.0))) rgb))))
      (wm-contrast--say (format "footer %s%s\n" footer (if dark "" "  FAIL: not near black")))
      (unless dark (push 'footer failed)))
    (if failed
        (progn (wm-contrast--say (format "below %.1f:1 or off-theme: %s\n" wm-contrast-min (reverse failed)))
               (kill-emacs 1))
      (wm-contrast--say "every face at least 4.5:1, and the theme is still orange with a black footer\n")
      (kill-emacs 0))))

(wm-contrast-run)
;;; wm-contrast.el ends here
