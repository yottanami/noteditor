;;; wm-contrast.el --- WCAG contrast of the window-manager theme's faces -*- lexical-binding: t; -*-
;;; Commentary:
;; Loaded by the flake's `wm-contrast' check (ideas#1161) in
;; `noteditor-wm --batch', after the theme plugin has loaded the WM theme.
;; Prints one line per face, its foreground, the background it's drawn on
;; and the WCAG 2 contrast ratio, and exits 1 if any is below 4.5:1.
;; Also checks the theme is still the owner's: an orange background (HSL hue
;; 15 to 40 degrees, saturation at least 60%) and a near-black footer (every
;; channel at most #20).
;;; Code:
(require 'cl-lib)
(require 'color)

(defconst wm-contrast-min 4.5)

(load "term/tty-colors" nil t)   ; color-name-rgb-alist

(defun wm-contrast--rgb (color)
  "COLOR (a name or #hex) as three floats 0..1, or nil.
Not `color-values': on a batch frame that snaps every colour to the
terminal's eight.  Hex is parsed as written; a name comes from the X11
colour table."
  (when (and (stringp color) (not (string-prefix-p "unspecified" color)))
    (let ((v (or (color-values-from-color-spec color)
                 (cdr (assoc (downcase (replace-regexp-in-string " " "" color)) color-name-rgb-alist)))))
      (and v (mapcar (lambda (x) (/ x 65535.0)) v)))))

(defun wm-contrast--luminance (rgb)
  "WCAG 2 relative luminance of RGB."
  (cl-destructuring-bind (r g b)
      (mapcar (lambda (c) (if (<= c 0.04045) (/ c 12.92) (expt (/ (+ c 0.055) 1.055) 2.4))) rgb)
    (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))

(defun wm-contrast--ratio (fg bg)
  "WCAG 2 contrast ratio of colours FG and BG."
  (let ((a (wm-contrast--luminance (wm-contrast--rgb fg)))
        (b (wm-contrast--luminance (wm-contrast--rgb bg))))
    (/ (+ (max a b) 0.05) (+ (min a b) 0.05))))

;; A batch frame is a dumb terminal: Emacs resets faces on it, so leuven's
;; specs (for displays with 89+ colours) never apply there.  So the faces are
;; resolved the way a graphical light frame resolves them: the face's own
;; attribute (what `theme/load-wm-theme' sets), else the first entry of its
;; leuven spec (or its defface spec) whose display a colour, light, graphical
;; frame matches, else what it inherits, else `default'.

(defun wm-contrast--display-ok (display)
  "Whether DISPLAY (a face spec's display condition) fits a GUI colour light frame."
  (or (eq display t)
      (and (listp display)
           (cl-every (lambda (c)
                       (pcase c
                         (`(class . ,v) (memq 'color v))
                         (`(min-colors . ,_) t)
                         (`(background . ,v) (memq 'light v))
                         (`(type . ,v) (cl-intersection v '(x pgtk w32 ns graphic)))
                         (`(supports . ,_) t)
                         (_ nil)))
                     display))))

(defun wm-contrast--spec-plist (face)
  "FACE's attributes on a graphical light frame, from leuven or its defface."
  (let ((spec (or (cadr (assq 'leuven (get face 'theme-face)))
                  (face-default-spec face))))
    (cl-loop for (display . rest) in spec
             when (wm-contrast--display-ok display)
             return (if (and (consp rest) (null (cdr rest)) (listp (car rest))) (car rest) rest))))

(defun wm-contrast--unspecified-p (v)
  (or (null v) (eq v 'unspecified) (and (stringp v) (string-prefix-p "unspecified" v))))

(defvar wm-contrast--set (make-hash-table :test #'equal)
  "(FACE . ATTR) to the value `theme/load-wm-theme' gave it, `unspecified'
included.  A face attribute alone can't tell \"set to unspecified\" (which
on a real frame shows the default, over leuven's spec) from \"never set\".")

(defun wm-contrast--record (face _frame &rest args)
  "Remember every attribute `set-face-attribute' gives FACE."
  (cl-loop for (attr value) on args by #'cddr
           do (puthash (cons face attr) value wm-contrast--set)))

(defun wm-contrast--resolve (face attr &optional seen)
  "FACE's ATTR as a graphical light frame shows it, or nil."
  (unless (memq face seen)
    (let* ((set (gethash (cons face attr) wm-contrast--set 'none))
           (own (face-attribute face attr))
           ;; What the WM theme set wins over leuven, even `unspecified'.
           (plist (if (eq set 'none) (wm-contrast--spec-plist face) nil)))
      (cond
       ((not (wm-contrast--unspecified-p own)) own)
       ((not (wm-contrast--unspecified-p (plist-get plist attr))) (plist-get plist attr))
       (t (let ((inherit (let ((i (face-attribute face :inherit)))
                           (if (wm-contrast--unspecified-p i) (plist-get plist :inherit) i))))
            (cl-some (lambda (f) (and (facep f) (wm-contrast--resolve f attr (cons face seen))))
                     (if (listp inherit) inherit (list inherit)))))))))

(defun wm-contrast--attr (face attr fallback)
  "FACE's ATTR on a graphical light frame, or FALLBACK."
  (or (wm-contrast--resolve face attr) fallback))

(defconst wm-contrast-faces
  ;; (FACE . WHERE): the face's own background if it has one, else WHERE's.
  '((default . default)
    (line-number . default)
    (line-number-current-line . default)
    (minibuffer-prompt . default)
    (link . default)
    (region . default)
    (mode-line . mode-line)
    (mode-line-buffer-id . mode-line)
    (mode-line-inactive . mode-line-inactive)))

(defun wm-contrast--faces ()
  "The faces to measure: the fixed ones, plus every font-lock face Emacs has."
  (append (list (car wm-contrast-faces))
          (mapcar (lambda (f) (cons f 'default))
                  (sort (cl-remove-if-not (lambda (f) (string-prefix-p "font-lock-" (symbol-name f))) (face-list))
                        (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
          (cdr wm-contrast-faces)))

(defun wm-contrast-run ()
  "Print every face's ratio and the theme checks; exit 1 on any failure."
  ;; Run the WM theme again, recording what it sets.
  (advice-add 'set-face-attribute :before #'wm-contrast--record)
  (unwind-protect (theme/load-wm-theme)
    (advice-remove 'set-face-attribute #'wm-contrast--record))
  (let* ((default-fg (wm-contrast--resolve 'default :foreground))
         (default-bg (wm-contrast--resolve 'default :background))
         (failed nil))
    (dolist (entry (wm-contrast--faces))
      (let* ((face (car entry))
             (where (cdr entry))
             (where-fg (wm-contrast--attr where :foreground default-fg))
             (where-bg (wm-contrast--attr where :background default-bg))
             (fg (wm-contrast--attr face :foreground where-fg))
             (bg (wm-contrast--attr face :background where-bg))
             (ratio (wm-contrast--ratio fg bg)))
        (princ (format "%-36s %-9s on %-9s %5.2f:1%s\n" face fg bg ratio
                       (if (< ratio wm-contrast-min) "  FAIL" "")))
        (when (< ratio wm-contrast-min) (push face failed))))
    ;; Still the owner's look: orange page, near-black footer.
    (cl-destructuring-bind (h s _l) (apply #'color-rgb-to-hsl (wm-contrast--rgb default-bg))
      (let ((hue (* 360 h)) (sat (* 100 s)))
        (princ (format "background %s: hue %.0f, saturation %.0f%%%s\n" default-bg hue sat
                       (if (and (<= 15 hue 40) (>= sat 60)) "" "  FAIL: not orange")))
        (unless (and (<= 15 hue 40) (>= sat 60)) (push 'orange failed))))
    (let* ((footer (wm-contrast--resolve 'mode-line :background))
           (dark (cl-every (lambda (c) (<= c (/ 32 255.0))) (wm-contrast--rgb footer))))
      (princ (format "footer %s%s\n" footer (if dark "" "  FAIL: not near black")))
      (unless dark (push 'footer failed)))
    (if failed
        (progn (princ (format "below %.1f:1 or off-theme: %s\n" wm-contrast-min (reverse failed)))
               (kill-emacs 1))
      (princ "every face at least 4.5:1, and the theme is still orange with a black footer\n"))))

(wm-contrast-run)
;;; wm-contrast.el ends here
