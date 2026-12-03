;;; kalj-evil.el --- Vi emulation -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-----------------------------------------------------------------------------
;; vi emulation
;;-----------------------------------------------------------------------------

(use-package evil
  :init
  (setq evil-want-integration t ;; This is optional since it's already set to t by default.
        evil-want-keybinding nil
        evil-disable-insert-state-bindings t)
  :config
  (evil-mode 1)

  (setq evil-want-fine-undo t)

  ;; Make / and ? search for plain text, like C-s and C-r, instead of regexps.
  ;; They then share one search history with C-s, so n/N repeat whichever
  ;; search was used last. For a regexp, press M-r during the search.
  (setq evil-regexp-search nil)
  ;; Make horizontal movement cross lines
  (setq-default evil-cross-lines t)

  ;; Make vertical movement work on visual lines
  (evil-define-key '(normal motion) 'global (kbd "<remap> <evil-next-line>") 'evil-next-visual-line)
  (evil-define-key '(normal motion) 'global (kbd "<remap> <evil-previous-line>") 'evil-previous-visual-line)

  (evil-define-key '(insert visual) 'global (kbd "C-å") 'evil-force-normal-state)
  (evil-define-key '(normal visual) 'global "q" 'my-comment-dwim)
  (evil-define-key '(normal) 'global (kbd "M-.") 'xref-find-definitions)
  )

(use-package evil-collection
  :after evil
  :config
  (evil-collection-init)
  )

(use-package evil-mc
  :after evil
  :config
  (global-evil-mc-mode t)
  )

(provide 'kalj-evil)
;;; kalj-evil.el ends here
