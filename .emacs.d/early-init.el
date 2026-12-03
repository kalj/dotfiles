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

;;; early-init.el ends here
