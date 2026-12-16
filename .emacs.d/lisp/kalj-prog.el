;;; kalj-prog.el --- Compile, formatting, ediff, git, LSP, projects -*- lexical-binding: t -*-

;; Split verbatim from the old ~/.emacs; loaded from ~/.emacs.d/init.el.

;;-------------------------------------------------------------------
;; compile code (C-c K: compile, C-c k: recompile)
;;-------------------------------------------------------------------

(use-package compile
  :preface
  (defun kalj/find-build-dir ()
    "Return the nearest ninja build directory for the current buffer, or nil.
Looks in the current directory and its parents for a build.ninja file,
either in the directory itself or in a subdirectory whose name starts
with \"build\" (build/, build-debug/, build_release/, ...). Ask which
of those subdirectories to use, even if there is only one; the most
recently built one is offered first."
    (let* ((has-ninja
            (lambda (dir) (file-exists-p (expand-file-name "build.ninja" dir))))
           (build-dirs
            (lambda (dir)
              (seq-filter has-ninja (directory-files dir t "\\`build" t))))
           (last-built
            (lambda (dir)
              (file-attribute-modification-time
               (file-attributes
                (let ((log (expand-file-name ".ninja_log" dir)))
                  (if (file-exists-p log) log (expand-file-name "build.ninja" dir)))))))
           (root (locate-dominating-file
                  default-directory
                  (lambda (dir)
                    (or (funcall has-ninja dir) (funcall build-dirs dir))))))
      (cond
       ((null root) nil)
       ((funcall has-ninja root) root)
       (t
        (let ((dirs (sort (funcall build-dirs root)
                          (lambda (a b) (time-less-p (funcall last-built b)
                                                     (funcall last-built a))))))
          (file-name-as-directory
           (expand-file-name
            (completing-read "Build directory: "
                             (mapcar #'file-name-nondirectory dirs)
                             nil t nil nil (file-name-nondirectory (car dirs)))
            root)))))))

  (defun my-compile (&optional ask-dir)
    "Run `compile' in the project's build directory.
The directory is found with `kalj/find-build-dir'. With a prefix
argument (C-u C-c K), or when no build directory is found, ask for it.
A project can set its own `compile-command' in .dir-locals.el."
    (interactive "P")
    (let ((default-directory
           (or (and (not ask-dir) (kalj/find-build-dir))
               (read-directory-name "Build in directory: "))))
      (call-interactively #'compile)))
  :bind (( "C-c K" . my-compile)
         ( "C-c k" . recompile))
  :config
  ; skip anything but errors
  (setq compilation-skip-threshold 2)

  ;; Follow the output while building, but stop at the first error so it
  ;; stays in view
  (setq compilation-scroll-output 'first-error)

  (setq compile-command "ninja -k0 ")

  ;; Close the compilation window if there was no error at all.
  (defun kalj/compilation-exit (status code msg)
    "After a successful build, bury the output buffer and close its window.
Runs in the compilation buffer. Only closes a window that actually
shows the output, and never the last window of a frame."
    (when (and (eq status 'exit) (zerop code))
      (let* ((buffer (current-buffer))
             (window (get-buffer-window buffer)))
        ;; Bury it, so that C-x b doesn't offer it first
        (bury-buffer buffer)
        (when (and window (eq (window-deletable-p window) t))
          (delete-window window))))
    ;; Always return what compilation-exit-message-function is expected to
    (cons msg code))
  (setq compilation-exit-message-function #'kalj/compilation-exit)
  )

;;-----------------------------------------------------------------------------
;; clang format
;;-----------------------------------------------------------------------------

(use-package clang-format
  :bind ("C-c f" . clang-format))

;;-----------------------------------------------------------------------------
;; Ediff
;;-----------------------------------------------------------------------------

(use-package ediff
  :defer t
  :config
    ;; Disable the ediff popup and integrate it instead (Xmonad doesn't handle this very well).
    (setq ediff-window-setup-function 'ediff-setup-windows-plain)
    ;; Split horizontally by default
    (setq ediff-split-window-function 'split-window-horizontally)
    )

;;-----------------------------------------------------------------------------
;; magit
;;-----------------------------------------------------------------------------

(use-package magit
  :bind (:map magit-file-section-map
              ("RET" . magit-diff-visit-file-other-window)
              :map magit-hunk-section-map
              ("RET" . magit-diff-visit-file-other-window))
  )

;;-----------------------------------------------------------------------------
;; lsp mode
;;-----------------------------------------------------------------------------

(use-package eglot
  :config
  (add-to-list 'eglot-server-programs
               '(cuda-mode "clangd")
               )
  :bind (:map eglot-mode-map
              ("C-c l r" . eglot-rename)
              ("C-c l a" . eglot-code-actions)
              ("C-c l o" . eglot-code-action-organize-imports)
              ("C-c l q" . eglot-code-action-quickfix)
              ("C-c l w" . eglot-code-action-rewrite)
              ("C-c l i" . eglot-code-action-inline)
              ("C-c l x" . eglot-code-action-extract)
              )
  :hook (
         (c++-mode . eglot-ensure)
         (c-mode . eglot-ensure)
         (cmake-mode . eglot-ensure)
         (python-mode . eglot-ensure)
         (cuda-mode . eglot-ensure)
         (rust-mode . eglot-ensure)
         (sh-mode . eglot-ensure)
         ;; tree-sitter versions of the modes above (see kalj-languages.el)
         (c-ts-mode . eglot-ensure)
         (c++-ts-mode . eglot-ensure)
         (cmake-ts-mode . eglot-ensure)
         (python-ts-mode . eglot-ensure)
         (rust-ts-mode . eglot-ensure)
         (bash-ts-mode . eglot-ensure)
         )
)

;;-----------------------------------------------------------------------------
;; projects: project.el (built in)
;;-----------------------------------------------------------------------------

;; project.el's commands live under C-x p. Also put them under C-c p, where
;; projectile's were. Common keys: f find file, p switch project, b switch
;; buffer, g search, c compile, s shell, d dired, k kill project buffers.
(use-package project
  :ensure nil
  :init
  (global-set-key (kbd "C-c p") project-prefix-map))

;;-----------------------------------------------------------------------------
;; formatting on save using apheleia: black for Python, clang-format for C/C++
;;-----------------------------------------------------------------------------

(use-package apheleia
  :preface
  (defun kalj/clang-format-dir (file)
    "Directory of the clang-format file for FILE, within FILE's repository.
Looks in FILE's directory and upwards, but not above the root of its
git repository, so a submodule doesn't use the parent repository's
file. A submodule has a .git file rather than a directory, which
`locate-dominating-file' also finds."
    (let ((dir (locate-dominating-file
                file (lambda (dir)
                       (or (file-exists-p (expand-file-name ".clang-format" dir))
                           (file-exists-p (expand-file-name "_clang-format" dir))))))
          (root (locate-dominating-file file ".git")))
      (and dir
           (or (null root) (file-in-directory-p dir root))
           dir)))

  ;; Format C/C++ on save only when the file's repository has a clang-format
  ;; file. Without one, clang-format would reformat the whole file in its
  ;; default style, which in someone else's project means huge diffs.
  ;; apheleia-mode is on in all C/C++ buffers, and the check is made on each
  ;; save, so adding or removing a .clang-format takes effect right away.
  (defvar-local kalj/apheleia-needs-clang-format nil
    "Non-nil if this buffer is formatted only when it has a clang-format file.")

  (defun kalj/apheleia-if-clang-format ()
    "Format on save, but only while there is a clang-format file."
    (setq kalj/apheleia-needs-clang-format t)
    (apheleia-mode 1))

  ;; To never format in a project, put this in its .dir-locals.el:
  ;;   ((nil . ((apheleia-inhibit . t))))
  ;; In a single buffer, M-x apheleia-mode turns formatting off and on.
  (defun kalj/apheleia-skip-p ()
    "Non-nil if apheleia should not format this buffer now."
    (or (bound-and-true-p apheleia-inhibit)
        (and kalj/apheleia-needs-clang-format
             (not (and buffer-file-name
                       (kalj/clang-format-dir buffer-file-name))))))

  (defun kalj/apheleia-formats-p ()
    "Non-nil if saving this buffer runs a formatter."
    (and (bound-and-true-p apheleia-mode)
         (not (kalj/apheleia-skip-p))))
  :config
  (add-hook 'apheleia-skip-functions #'kalj/apheleia-skip-p)
  :hook (((python-mode python-ts-mode) . apheleia-mode)
         ((c-mode c++-mode c-ts-mode c++-ts-mode) . kalj/apheleia-if-clang-format)))

;;-----------------------------------------------------------------------------
;; git grep with file patterns: M-s G (M-s g is consult's live git grep)
;;-----------------------------------------------------------------------------

(use-package vc-git
  :ensure nil
  :preface
  (defun kalj/vc-git-grep (arg)
    "Run `vc-git-grep', asking for a regexp, file pattern and directory.
With \\[universal-argument], also search the repository's submodules
\(git grep --recurse-submodules).
With \\[universal-argument] \\[universal-argument], edit the full git grep command before
running it."
    (interactive "P")
    (require 'vc-git)
    ;; Bind the global variable, not a lexical one of the same name
    (defvar vc-git-grep-template)
    (let ((vc-git-grep-template
           (if (equal arg '(4))
               (replace-regexp-in-string "\\<grep\\>" "grep --recurse-submodules"
                                         vc-git-grep-template t t)
             vc-git-grep-template))
          (current-prefix-arg (and (equal arg '(16)) '(4))))
      (call-interactively #'vc-git-grep)))
  :bind ("M-s G" . kalj/vc-git-grep))

;;-----------------------------------------------------------------------------
;; writable grep buffers
;;-----------------------------------------------------------------------------

(use-package wgrep
  :defer t)

(provide 'kalj-prog)
;;; kalj-prog.el ends here
