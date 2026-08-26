;;; early-init.el --- Early Initialization for ultra-clean startup -*- lexical-binding: t; -*-

;; Disable GUI elements (menu-bar, tool-bar, scroll-bars) before frame creation safely
;; This prevents them from flashing during startup and completely removes them.
(setq menu-bar-old-value nil)
(setq tool-bar-old-value nil)

(when (fboundp 'menu-bar-mode) (menu-bar-mode -1))
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))

;; Prevent frame parameters from initializing with graphical bars
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars . nil) default-frame-alist)

;; Optimize startup speed by increasing GC threshold temporarily
(setq gc-cons-threshold (* 50 1024 1024)) ; 50MB

(provide 'early-init)
;;; early-init.el ends here
