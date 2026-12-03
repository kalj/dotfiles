;;; early-init.el --- Loaded before init.el and the first frame -*- lexical-binding: t -*-

;; Startup allocates a lot of memory, and with the default threshold (800 kB)
;; Emacs stops to collect garbage many times while loading the config. Turn
;; collection off during startup, then set a threshold that is higher than the
;; default, which also helps eglot, which allocates a lot while talking to
;; language servers.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1024 1024))))

;; Window appearance, set here rather than in init.el so the first window is
;; drawn this way from the start (no toolbar or scrollbars flashing up). This
;; replaces the Emacs settings that used to be in ~/.Xresources, and also
;; applies to emacsclient windows and on Wayland, where X resources are ignored.
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))
(when (fboundp 'scroll-bar-mode)
  (scroll-bar-mode -1))

;; Font, as "Family-Size" (size in points). Change the size for the current
;; session with C-x C-. and C-x C-, (see kalj-utils.el).
(push '(font . "Monospace-8") default-frame-alist)

;; Colour theme. Loaded here, before the first window exists, so the window
;; opens in the theme's colours instead of flashing white first. This works
;; for built-in themes; one from a package would have to wait for init.el.
;; M-x load-theme TAB lists the themes; switch for the session with C-c t.
(load-theme 'leuven-dark t)

;;; early-init.el ends here
