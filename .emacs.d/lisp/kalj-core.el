;;; kalj-core.el --- Basic behaviour, appearance, encoding, backups -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-----------------------------------------------------------------------------
;; general behavior/appearance mods
;;-----------------------------------------------------------------------------

(defalias 'yes-or-no-p 'y-or-n-p)

;; no splash screen
(setq inhibit-splash-screen t)

;; no dialog boxes
(setq use-dialog-box nil)

;; remove toolbar - handled in .Xdefaults, BUT the stupid emacsclient/server
;; framework doesn't get this and still uses it...
(tool-bar-mode -1)

;; disable useless C-z behavior when not in a terminal
(if (display-graphic-p)
    (global-unset-key (kbd "C-x C-z")))

;; remove menu bar (can't be handled in Xresources, since should hold for -nw also)
(menu-bar-mode -1)

;; Change title bar to ~/file-path if the current buffer is a
;; real file or buffer name if it is just a buffer.
(setq frame-title-format
      '(:eval
        (if buffer-file-name
            (replace-regexp-in-string (getenv "HOME") "~"
                                      buffer-file-name)
          (buffer-name))))


;; inverse colors theme
(defun my-black-mode ()
  (interactive)
  (set-background-color "black")
  (set-foreground-color "#c7c4c4")
  (set-cursor-color "#c7c4c4")
  )

(defun my-white-mode ()
  (interactive)
  (set-background-color "white")
  (set-foreground-color "black")
  (set-cursor-color "black")
  )

(defun my-light-mode ()
  (interactive)
  (set-background-color "#ffffe0")
  (set-foreground-color "black")
  (set-cursor-color "black")
  )

;; Colour theme. Built-in themes: M-x load-theme TAB lists them all.
;; Change themes for the session with M-x switch-theme (C-c T).
(load-theme 'leuven-dark t)

(setq-default truncate-partial-width-windows nil)

(setq scroll-conservatively 5)

;; Cursor in same relative row and column during PgUP/DN
(setq scroll-preserve-screen-position t)

;; Start scrolling when 2 lines from top/bottom
(setq scroll-margin 2)

;; Always paste at the cursor
(setq mouse-yank-at-point t)

(delete-selection-mode t)

;; enable standard mouse copy/paste behavior
(setq select-enable-primary t)

;; remove annoying tooltips!
(tooltip-mode -1)

;; set the fill column
(setq-default fill-column 100)

;; Only use spaces for indentation
(setq-default indent-tabs-mode nil)

(defvar my-basic-offset 4)

(setq-default tab-width my-basic-offset)

;; trailing whitespaces are evil
;; therefore, delete them on save
;; BUT, only if .dir-local.el doesn't protest

(defvar dont-delete-trailing-whitespace t)
(make-variable-buffer-local 'dont-delete-trailing-whitespace)

(defun maybe-delete-trailing-whitespace ()
  "Delete trailing whitespace if dont-delete-trailing-whitespace is unset."
  (or dont-delete-trailing-whitespace
       (progn
     (delete-trailing-whitespace)
     )))

(add-hook 'before-save-hook 'maybe-delete-trailing-whitespace)

;; Show column number in modeline
(setq column-number-mode t)

;; Always flash for parens
(show-paren-mode 1)

;; Show unfinished keystrokes early
(setq echo-keystrokes 0.1)

;; ignore case when completing buffer names
(setq read-buffer-completion-ignore-case 1)

;; always follow vc symlinks
(setq vc-follow-symlinks t)

;;-----------------------------------------------------------------------------
;; Encoding systems
;;-----------------------------------------------------------------------------

(prefer-coding-system 'utf-8)
(set-language-environment 'utf-8)
(setq locale-coding-system 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(set-selection-coding-system 'utf-8)

;;-----------------------------------------------------------------------------
;; Backup and autosave folders
;;-----------------------------------------------------------------------------

;; Put autosave files (ie #foo#) and backup files (ie foo~) in one place,
;; *not* scattered all over the file system! They live under ~/.emacs.d/var/,
;; which unlike /tmp survives a reboot, so auto-save recovery works after a
;; crash. The directory is private, since backups contain file contents.
(defvar autosave-dir (locate-user-emacs-file "var/auto-saves/"))
(defvar backup-dir (locate-user-emacs-file "var/backups/"))

(dolist (dir (list autosave-dir backup-dir))
  (make-directory dir t))
(set-file-modes (locate-user-emacs-file "var/") #o700)

;; The t makes auto-save names include the full path, so files with the same
;; name in different directories don't overwrite each other's auto-saves.
(setq auto-save-file-name-transforms `((".*" ,autosave-dir t)))
(setq backup-directory-alist (list (cons "." backup-dir)))

;;-----------------------------------------------------------------------------
;; dead keys
;;-----------------------------------------------------------------------------

(require 'iso-transl)

(provide 'kalj-core)
;;; kalj-core.el ends here
