;;; grey-prompt.el --- a #555555 minibuffer prompt on the orange -*- lexical-binding: t; -*-
;; Its background is set unspecified, so it's drawn on the page: 2.66:1.
(advice-add 'theme/load-wm-theme :after
            (lambda () (set-face-attribute 'minibuffer-prompt nil :foreground "#555555" :background 'unspecified)))
