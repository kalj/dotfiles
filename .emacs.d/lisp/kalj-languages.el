;;; kalj-languages.el --- Language-specific modes and settings -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-----------------------------------------------------------------------------
;; c-mode customizations
;;-----------------------------------------------------------------------------

(use-package cc-mode
  :ensure nil
  :preface
  ;; C-c o switches between header and source file (ff-find-other-file).
  ;; Used by both the classic C modes and the tree-sitter ones.
  (defun my-c-other-file-setup ()
    (local-set-key (kbd "C-c o") 'ff-find-other-file)
    (setq-default cc-other-file-alist '(
                                        ("\\.cc\\'"
                                         (".hh" ".h"))
                                        ("\\.hh\\'"
                                         (".cc" ".C"))
                                        ("\\.c\\'"
                                         (".h"))
                                        ("\\.h\\'"
                                         (".c" ".cc" ".C" ".CC" ".cxx" ".cpp" ".cu" ".t"))
                                        ("\\.C\\'"
                                         (".H" ".hh" ".h"))
                                        ("\\.H\\'"
                                         (".C" ".CC" ".cpp"))
                                        ("\\.CC\\'"
                                         (".HH" ".H" ".hh" ".h"))
                                        ("\\.HH\\'"
                                         (".CC"))
                                        ("\\.c\\+\\+\\'"
                                         (".h++" ".hh" ".h"))
                                        ("\\.h\\+\\+\\'"
                                         (".c++"))
                                        ("\\.cpp\\'"
                                         (".hpp" ".hh" ".h" ".H"))
                                        ("\\.hpp\\'"
                                         (".cpp"))
                                        ("\\.cxx\\'"
                                         (".hxx" ".hh" ".h"))
                                        ("\\.hxx\\'"
                                         (".cxx"))
                                        ("\\.cu\\'"
                                         (".h" ".cuh"))
                                        ("\\.cuh\\'"
                                         (".cu" ".cut"))
                                        ("\\.cut\\'"
                                         (".h" ".cuh"))))
    (setq-default ff-search-directories
                  '("." "../src" "../../src" "../source" "../../source" "../include" "../include/*" "../inc" "../inc/*")))

  ;; customizations for all c-related modes
  (defun my-c-mode-common-hook ()

    ;; make enums etc indent correctly
    (c-set-offset 'brace-list-intro '+)

    ;; also make argument lists starting on a new line indent correctly
    (c-set-offset 'arglist-intro '+)

    ;; Changes the indentation of substatement parantheses
    (c-set-offset 'substatement-open 0)
    (my-c-other-file-setup))

  (defun my-java-mode-hook ()
    "Change the indentation of substatement parantheses."
    (c-set-offset 'substatement-open 0))
  :init
  ;; make standard indentation offset :=4
  (setq-default c-basic-offset my-basic-offset)
  ;; use c++-mode as default for .h header files
  :mode (("\\.h\\'" . c++-mode)
         ("\\.t\\'" . c++-mode))
  :hook ((c-mode-common . my-c-mode-common-hook)
         (java-mode . my-java-mode-hook)))

;;-----------------------------------------------------------------------------
;; tree-sitter
;;-----------------------------------------------------------------------------

;; Use the tree-sitter versions of these modes (c-ts-mode, c++-ts-mode, ...)
;; for more accurate highlighting and indentation. Each language needs a
;; grammar, which Emacs offers to download and compile (needs git and a C
;; compiler) the first time a file in that language is opened. Without the
;; grammar, the classic mode is used.
(defvar my-treesit-modes
  '(c-ts-mode c++-ts-mode python-ts-mode rust-ts-mode cmake-ts-mode bash-ts-mode)
  "Tree-sitter modes to use instead of the classic ones.")

(when (and (fboundp 'treesit-available-p) (treesit-available-p))
  (if (>= emacs-major-version 31)
      ;; Built in from Emacs 31.
      (setopt treesit-auto-install-grammar 'ask
              treesit-enabled-modes my-treesit-modes)
    ;; Emacs 29-30: the treesit-auto package does the same job.
    (use-package treesit-auto
      :demand t
      :config
      (setq treesit-auto-install 'prompt
            treesit-auto-langs '(c cpp python rust cmake bash))
      (treesit-auto-add-to-auto-mode-alist treesit-auto-langs)
      (global-treesit-auto-mode))))

;; Settings for the tree-sitter C and C++ modes, matching the classic ones:
;; 4-space indentation, braces not indented relative to if/for/while, and
;; C-c o to switch between header and source.
(use-package c-ts-mode
  :ensure nil
  :defer t
  :custom
  (c-ts-mode-indent-offset my-basic-offset)
  (c-ts-mode-indent-style 'k&r)
  :hook (c-ts-base-mode . my-c-other-file-setup))

(use-package cmake-ts-mode
  :ensure nil
  :defer t
  :custom
  (cmake-ts-mode-indent-offset my-basic-offset))

(use-package cuda-mode
  :mode "\\.cu[th]?$"
  )

;;-----------------------------------------------------------------------------
;; Fortran
;;-----------------------------------------------------------------------------

(use-package f90
  :ensure nil
  :defer t
  :hook (f90-mode . (lambda ()
                      (local-unset-key (kbd "C-j")))))

;;-----------------------------------------------------------------------------
;; octave
;;-----------------------------------------------------------------------------

(use-package octave
  :commands octave-mode
  :mode (("\\.m$" . octave-mode))
  :hook (
         (octave-mode . (lambda ()
                          (abbrev-mode 1)
                          (auto-fill-mode 1)
                          (if (display-graphic-p)
                              (font-lock-mode 1))
                          (setq octave-block-offset my-basic-offset
                                indent-tabs-mode nil
                                octave-comment-char ?%)
                          ))
         )
  )

;;-----------------------------------------------------------------------------
;; abc-mode
;;-----------------------------------------------------------------------------

(use-package abc-mode
  :preface
  (defun abc-show-current-ps()
    (interactive)
    (save-buffer)
    (shell-command
     (read-from-minibuffer
      "Options: "
      (concat "atril" " "
              (replace-regexp-in-string "\.abc$" ".ps" buffer-file-name)
              " &"
              ))))
  :mode ("\\.abc\\'" "\\.abp\\'")
  :bind (:map abc-mode-map
              ("C-c C-c" . abc-run-abc2ps-all)
              ("C-c C-v" . abc-show-current-ps))
  )


;;-----------------------------------------------------------------------------
;; LaTeX
;;-----------------------------------------------------------------------------

(use-package tex
  :ensure auctex
  :defer t
  :config

  (setq-default TeX-PDF-mode t)
  (setq-default TeX-command-default "Rubber")

  (defun my-latex-mode-hook()
    (add-to-list 'TeX-command-list '("XeLaTeX" "%`xelatex%(mode)%' %t" TeX-run-TeX nil t))
    (setq TeX-save-query nil)
    (orgtbl-mode)
    )
  (add-hook 'LaTeX-mode-hook 'my-latex-mode-hook)
  )

;;-----------------------------------------------------------------------------
;; Dockerfile mode
;;-----------------------------------------------------------------------------

(use-package dockerfile-mode
  :mode "Dockerfile\\'")

;;-----------------------------------------------------------------------------
;; shell mode customizations
;;-----------------------------------------------------------------------------

(use-package comint
  :ensure nil
  :defer t
  :config
  (setq comint-prompt-read-only t))

;;-----------------------------------------------------------------------------
;; Javascript mode customization
;;-----------------------------------------------------------------------------

(use-package js
  :ensure nil
  :defer t
  :hook (js-mode . (lambda ()
                     (setq tab-width 4))))

;;-----------------------------------------------------------------------------
;; Arduino mode
;;-----------------------------------------------------------------------------

(use-package arduino-mode
  :mode "\\.\\(pde\\|ino\\)$")

;;-----------------------------------------------------------------------------
;; Templates
;;-----------------------------------------------------------------------------

;; make emacs auto-load templates
; TODO: fails to install from melpa
(use-package template
  :load-path "~/.emacs.d/plugins"
  :config
  (template-initialize)
  )

;;-----------------------------------------------------------------------------
;; bb-mode
;;-----------------------------------------------------------------------------

(use-package bb-mode
  :load-path "~/.emacs.d/plugins"
  :mode "\\.\\(bb\\|bbappend\\)$")

;;-----------------------------------------------------------------------------
;; PKGBUILD mode
;;-----------------------------------------------------------------------------

(use-package pkgbuild-mode
  :mode "/PKGBUILD$")

;;-----------------------------------------------------------------------------
;; intel hex mode
;;-----------------------------------------------------------------------------
(use-package intel-hex-mode
  :defer t)

;;-----------------------------------------------------------------------------
;; verilog
;;-----------------------------------------------------------------------------

(use-package verilog-mode
  :ensure nil
  :preface
  (defun my-verilog-setup ()
    (clear-abbrev-table verilog-mode-abbrev-table))
  :init
  (setq save-abbrevs nil)
  :hook (verilog-mode . my-verilog-setup))

;; verilog-ts-mode: Verilog/SystemVerilog with tree-sitter, for more reliable
;; indentation and highlighting than verilog-mode, which guesses the code's
;; structure with regexps. It's built on verilog-mode, so AUTOs still work.
;;
;; It needs the tree-sitter grammar, installed once per machine with
;;   M-x verilog-ts-install-grammar   (needs git and a C/C++ compiler)
;; Until then, Verilog files open in plain verilog-mode as before.
(use-package verilog-ts-mode
  :commands verilog-ts-install-grammar
  :preface
  (defun kalj/use-verilog-ts-mode ()
    "Open Verilog files in `verilog-ts-mode' if its grammar is installed."
    (when (and (fboundp 'treesit-language-available-p)
               (treesit-language-available-p 'systemverilog))
      (add-to-list 'major-mode-remap-alist '(verilog-mode . verilog-ts-mode))))
  :init
  (kalj/use-verilog-ts-mode)
  :config
  ;; Right after installing the grammar, use verilog-ts-mode for files
  ;; opened from then on, without restarting Emacs.
  (advice-add 'verilog-ts-install-grammar :after
              (lambda (&rest _) (kalj/use-verilog-ts-mode)))
  ;; verilog-ts-mode keeps verilog-mode's "electric" keys: ; inserts a
  ;; newline, and ; : ` RET re-indent with verilog-mode's own rules. Make
  ;; them plain keys, so all indenting is done by tree-sitter.
  (keymap-set verilog-ts-mode-map ";" #'self-insert-command)
  (keymap-set verilog-ts-mode-map ":" #'self-insert-command)
  (keymap-set verilog-ts-mode-map "`" #'self-insert-command)
  (keymap-set verilog-ts-mode-map "RET" #'newline))

;; Verible's language server, through eglot: errors and lint warnings while
;; typing, quick fixes (C-c l a), formatting (M-x eglot-format-buffer) and
;; go to definition / find references (M-. / M-?).
;;
;; Verible isn't packaged in Debian; install it with ~/.dotfiles/install-verible.
;; On machines without it, Verilog files open without eglot, as before.
;;
;; Per project, in the project root:
;; - verible.filelist: the design files, one per line, for jumping between
;;   files, e.g.  find . -name '*.sv' -o -name '*.v' > verible.filelist
;; - .rules.verible_lint: lint rules to turn on or off, e.g.  -line-length
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((verilog-mode verilog-ts-mode)
                 . ("verible-verilog-ls" "--rules_config_search"))))

(defun kalj/verilog-eglot-maybe ()
  "Start eglot in Verilog buffers if Verible's language server is installed."
  (when (executable-find "verible-verilog-ls")
    (eglot-ensure)))

;; verilog-ts-mode is derived from verilog-mode, so this hook runs in both.
(add-hook 'verilog-mode-hook #'kalj/verilog-eglot-maybe)

;;-----------------------------------------------------------------------------
;; cmake-mode
;;-----------------------------------------------------------------------------

(use-package cmake-mode
  :defer t
  :init
  (setq cmake-tab-width my-basic-offset)
  )

;;-----------------------------------------------------------------------------
;; rust-mode
;;-----------------------------------------------------------------------------

(use-package rust-mode
  :defer t)

;;-----------------------------------------------------------------------------
;; haskell
;;-----------------------------------------------------------------------------

(use-package haskell-mode
  :defer t)

;;-----------------------------------------------------------------------------
;; markdown-mode
;;-----------------------------------------------------------------------------

(use-package markdown-mode
  :defer t)

;;-----------------------------------------------------------------------------
;; csv-mode
;;-----------------------------------------------------------------------------

(use-package csv-mode
  :defer t)

(provide 'kalj-languages)
;;; kalj-languages.el ends here
