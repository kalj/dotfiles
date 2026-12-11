;;; kalj-completion.el --- which-key, fido, recentf, consult, yasnippet, corfu -*- lexical-binding: t -*-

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
  :preface
  ;; In completion prompts SPC completes a word and does nothing when there's
  ;; nothing to complete, so a space can't be typed, e.g. "*.cpp *.h" in
  ;; M-x rgrep. Insert a space instead when completing wouldn't add anything.
  (defun kalj/minibuffer-can-complete-p ()
    "Non-nil if completing the minibuffer input would add to it."
    (let* ((beg (minibuffer-prompt-end))
           (input (buffer-substring beg (point-max)))
           (result (completion-try-completion
                    input minibuffer-completion-table
                    minibuffer-completion-predicate (- (point) beg))))
      ;; nil: no match, t: already a complete match, (STRING . POINT):
      ;; STRING is the input completed as far as possible.
      (and (consp result) (not (equal (car result) input)))))

  (defun kalj/minibuffer-space ()
    "Complete a word if that adds something, otherwise insert a space."
    (interactive)
    (if (and (not minibuffer-completing-file-name)
             (kalj/minibuffer-can-complete-p))
        (minibuffer-complete-word)
      (self-insert-command 1 ?\s)))
  :config
  (keymap-set icomplete-fido-mode-map "SPC" #'kalj/minibuffer-space)
  ;; ? shows the candidates in a *Completions* window, which fido already
  ;; shows in the minibuffer. Type a ? instead.
  (keymap-set icomplete-fido-mode-map "?" #'self-insert-command)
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
;; consult: search and navigation commands with live preview
;;-----------------------------------------------------------------------------

;; Mostly drop-in replacements for built-in commands, previewing the
;; candidate under the cursor as you move through the list.
;;   C-x b     buffers, recent files and bookmarks in one list
;;   C-c p b   buffers in the current project
;;   M-y       pick from the kill ring
;;   M-g g     go to line        M-g i  imenu (functions, classes, ...)
;;   M-g e     compile errors    M-g f  eglot/flymake diagnostics
;;   M-s l     lines in buffer   M-s r  ripgrep in project (needs rg)
;;   M-s g     git grep          M-s f  find file by name
;; M-. and M-? (eglot/xref) also show their results with preview.
(use-package consult
  :bind (("C-x b"   . consult-buffer)
         ("C-x 4 b" . consult-buffer-other-window)
         ("M-y"     . consult-yank-pop)
         ("M-g g"   . consult-goto-line)
         ("M-g M-g" . consult-goto-line)
         ("M-g i"   . consult-imenu)
         ("M-g e"   . consult-compile-error)
         ("M-g f"   . consult-flymake)
         ("M-s l"   . consult-line)
         ("M-s r"   . consult-ripgrep)
         ("M-s g"   . consult-git-grep)
         ("M-s f"   . consult-find))
  :init
  ;; In project.el's map, so it works under both C-x p and C-c p.
  (define-key project-prefix-map (kbd "b") #'consult-project-buffer)
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref))

;;-----------------------------------------------------------------------------
;; Auto completion, yasnippet,
;; rope/ropemacs/pymacs, etc
;;-----------------------------------------------------------------------------

;; Snippets are enabled per buffer in programming and text modes, instead of
;; globally at startup. Personal snippets in ~/.emacs.d/snippets are found
;; automatically, since that directory is in yas-snippet-dirs by default.
;;
;; The *scratch* buffer is skipped: its mode (lisp-interaction-mode) counts as
;; a programming mode, so it would load yasnippet and every snippet at startup.
(use-package yasnippet
  :preface
  (defun kalj/maybe-enable-yas ()
    "Enable `yas-minor-mode', except in the *scratch* buffer."
    (unless (eq major-mode 'lisp-interaction-mode)
      (yas-minor-mode 1)))
  :hook ((prog-mode text-mode) . kalj/maybe-enable-yas)
  :config
  (yas-reload-all))

(use-package yasnippet-snippets
  :after yasnippet)

;;-----------------------------------------------------------------------------
;; In-buffer completion popup: corfu
;;-----------------------------------------------------------------------------

;; Shows Emacs's built-in completion-at-point candidates (from eglot, elisp,
;; etc.) in a popup. With corfu-auto it pops up while typing, like company did.
(use-package corfu
  :init
  (global-corfu-mode 1)
  :config
  (setq corfu-auto t))

;; Corfu draws its popup in a child frame, which terminal frames (emacs -nw)
;; only support from Emacs 31. Before that, corfu-terminal draws it with text
;; overlays in terminal frames instead.
(use-package corfu-terminal
  :if (< emacs-major-version 31)
  :after corfu
  :config
  (corfu-terminal-mode 1))

(provide 'kalj-completion)
;;; kalj-completion.el ends here
