;;; master-theme.el --- master's WM theme (before ideas#1161), for the self-test -*- lexical-binding: t; -*-
;; The check must fail on these colours, naming each face and its ratio.
(defun theme/load-wm-theme ()
  "Load the window-manager theme: orange background, black footer.
Uses the built-in `leuven' light theme as a base, then overrides the
default background to a pastel orange and the mode-line (the bottom
footer menu) to black."
  (load-theme 'leuven t)
  (let ((background "#f97316")    ; window background (modern orange)
        (footer-bg  "#000000")   ; black
        (footer-fg  "#e8eaed")   ; light text on the footer
        (footer-inactive "#1c1c1c"))
    (set-face-attribute 'default nil :background background)
    (set-face-attribute 'fringe nil :background background)
    (set-face-attribute 'mode-line nil
                        :background footer-bg :foreground footer-fg
                        ;; Same color as the background, so the box reads as
                        ;; vertical padding (taller bar) rather than a border.
                        :box `(:line-width 6 :color ,footer-bg))
    (set-face-attribute 'mode-line-inactive nil
                        :background footer-inactive :foreground "#9aa0aa"
                        :box `(:line-width 6 :color ,footer-inactive))
    ;; Make the buffer name readable on the dark footer (leuven styles it
    ;; for a light background by default).
    (set-face-attribute 'mode-line-buffer-id nil
                        :foreground "#ffd479" :background 'unspecified)))

