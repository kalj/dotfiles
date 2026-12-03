;;; kalj-languages.el --- Language-specific modes and settings -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-----------------------------------------------------------------------------
;; c-mode customizations
;;-----------------------------------------------------------------------------

(use-package cc-mode
  :ensure nil
  :preface
  ;; customizations for all c-related modes
  (defun my-c-mode-common-hook ()

    ;; make enums etc indent correctly
    (c-set-offset 'brace-list-intro '+)

    ;; also make argument lists starting on a new line indent correctly
    (c-set-offset 'arglist-intro '+)

    ;; find-other-file key binding in c-mode
    (local-set-key (kbd "C-c o") 'ff-find-other-file)
    ;; Changes the indentation of substatement parantheses
    (c-set-offset 'substatement-open 0)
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
                  '("." "../src" "../../src" "../source" "../../source" "../include" "../include/*" "../inc" "../inc/*"))
    )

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
