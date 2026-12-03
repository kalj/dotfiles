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

  ;; / and ? use evil's own search, as in vim: matches stay highlighted, and
  ;; n/N, * and :s//new/ all use the last search. (Emacs's isearch, the
  ;; default, behaves differently.) C-s instead shows all matching lines in a
  ;; list (consult-line, see kalj-completion.el).
  (evil-select-search-module 'evil-search-module 'evil-search)
  ;; ESC in normal state (and C-å) also clears the search highlights, like
  ;; :noh. Both run evil-force-normal-state.
  (advice-add 'evil-force-normal-state :after #'evil-ex-nohighlight)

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
