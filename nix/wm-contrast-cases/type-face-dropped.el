;;; type-face-dropped.el --- the theme without its font-lock-type-face line -*- lexical-binding: t; -*-
;; As if that line were deleted: leuven's own colour comes back (#6434A3,
;; 2.92:1 on the orange), and the check must catch it.
(advice-add 'theme/load-wm-theme :after
            (lambda () (custom-theme-recalc-face 'font-lock-type-face)))
