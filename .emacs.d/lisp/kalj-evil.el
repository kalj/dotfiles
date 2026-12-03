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

  ;; One search: / and ? run Emacs's isearch, the same as C-s and C-r, so
  ;; the prompt and keys are the same (C-s/C-r for next/previous match while
  ;; searching, M-r to toggle regexp). n/N repeat the last search, whichever
  ;; key started it. After d, c, y etc. (operator-pending state), / is
  ;; still evil's own search, so d/foo keeps working.
  (setq evil-search-module 'isearch
        evil-regexp-search nil)
  (evil-define-key '(normal motion visual) 'global
    "/" #'isearch-forward
    "?" #'isearch-backward)

  ;; Like vim, leave the cursor at the start of the match after a forward
  ;; search in normal state (isearch leaves it at the end).
  (defun my-isearch-goto-match-start ()
    (when (and isearch-forward
               isearch-other-end
               (not isearch-mode-end-hook-quit)
               (memq evil-state '(normal motion)))
      (goto-char isearch-other-end)))
  (add-hook 'isearch-mode-end-hook #'my-isearch-goto-match-start)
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
