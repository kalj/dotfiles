;;; kalj-packages.el --- package.el and use-package setup -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-----------------------------------------------------------------------------
;; packages
;;-----------------------------------------------------------------------------

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))

;; No (package-initialize) here: since Emacs 27, installed packages are
;; activated before init.el runs, and calling it again repeats that work.

(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))

(eval-when-compile
  (require 'use-package))

;; To see which packages slow down startup: uncomment, restart Emacs and
;; run M-x use-package-report.
;; (setq use-package-compute-statistics t)

(setq use-package-always-ensure t)

(provide 'kalj-packages)
;;; kalj-packages.el ends here
