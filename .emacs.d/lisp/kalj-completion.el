;;; kalj-completion.el --- which-key, ido, yasnippet, company -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-----------------------------------------------------------------------------
;; which-key
;;-----------------------------------------------------------------------------

(use-package which-key
  :demand
  :config
  (add-hook 'after-init-hook 'which-key-mode))

;;-----------------------------------------------------------------------------
;; Minibuffer completion: fido-vertical-mode (built in)
;;-----------------------------------------------------------------------------

;; A vertical candidate list with flex matching in every minibuffer prompt,
;; not just files and buffers as with ido. RET picks the top candidate, C-n/C-p
;; move, C-d opens dired on the current directory, M-j uses the input as typed.
(use-package icomplete
  :ensure nil
  :config
  ;; Ignore case, as ido-case-fold did
  (setq completion-ignore-case t
        read-file-name-completion-ignore-case t)
  (fido-vertical-mode 1))

;; Replaces ido's virtual buffers: remember recently opened files, and open
;; one of them with C-x C-r.
(use-package recentf
  :ensure nil
  :demand t
  :bind ("C-x C-r" . recentf-open)
  :config
  (recentf-mode 1))

;;-----------------------------------------------------------------------------
;; Auto completion, yasnippet,
;; rope/ropemacs/pymacs, etc
;;-----------------------------------------------------------------------------

(use-package yasnippet
  :config

  (yas-global-mode 1)
  ; personal snippets
  (add-to-list #'yas-snippet-dirs "~/.emacs.d/snippets")
  )

(use-package yasnippet-snippets)

;;-----------------------------------------------------------------------------
;; company mode
;;-----------------------------------------------------------------------------

(use-package company
  :after eglot
  :config
  (global-company-mode t)
  )

(provide 'kalj-completion)
;;; kalj-completion.el ends here
