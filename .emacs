;;; Emacs4CL 0.5.0 <https://github.com/susam/emacs4cl>  -*- lexical-binding: t; -*-

;; Customize user interface.
(when (display-graphic-p)
  (tool-bar-mode 0)
  (scroll-bar-mode 0))
(setq inhibit-startup-screen t)

;; Dark theme.
(load-theme 'wombat)
(set-face-background 'default "#111")

;; Use spaces, not tabs, for indentation.
(setq-default indent-tabs-mode nil)

;; Highlight matching pairs of parentheses.
(setq show-paren-delay 0)
(show-paren-mode)

;; Workaround for https://debbugs.gnu.org/34341 in GNU Emacs <= 26.3.
(when (and (version< emacs-version "26.3") (>= libgnutls-version 30603))
  (setq gnutls-algorithm-priority "NORMAL:-VERS-TLS1.3"))

;; Use y/n instead of yes/no in interactive commands
(defalias 'yes-or-no-p 'y-or-n-p)

;; Write customizations to a separate file instead of this file.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file t)

;; Enable installation of packages from MELPA.
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))

;; Install use-package to keep packages neatly grouped
(unless (package-installed-p 'use-package)
  (package-install 'use-package))
(require 'use-package)

(use-package slime
  :ensure t
  :init
  (slime-setup '(slime-fancy
                 slime-quicklisp
                 slime-asdf
                 slime-repl
                 slime-fuzzy
                 slime-presentations
                 slime-media
                 slime-mdot-fu))
  :config
  ;; Configure SBCL as the Lisp program for SLIME.
  (add-to-list 'exec-path "/usr/local/bin")
  (setq inferior-lisp-program "sbcl")
  ;; Enable fuzzy completion
  (setf slime-complete-symbol-function 'slime-fuzzy-complete-symbol)
  (defun override-slime-del-key ()
    (define-key slime-repl-mode-map
                (read-kbd-macro paredit-backward-delete-key) nil))
  :hook ((slime-repl-mode . override-slime-del-key))
  :bind (("C-c s" . slime-selector)
         :map slime-repl-mode-map
         ("C-c M-1" . slime-macroexpand-1)
         :map slime-mode-map
         ("C-c M-1" . slime-macroexpand-1)
         ("C-c ~" . slime-sync-package-and-default-directory)))

(use-package paredit
  :ensure t
  :hook ((emacs-lisp-mode . enable-paredit-mode)
         (eval-expression-minibuffer-setup . enable-paredit-mode)
         (ielm-mode . enable-paredit-mode)
         (lisp-interaction-mode . enable-paredit-mode)
         (lisp-mode . enable-paredit-mode)
         (slime-repl-mode . enable-paredit-mode)))

(use-package rainbow-delimiters
  :ensure t
  :config
  (set-face-foreground 'rainbow-delimiters-depth-1-face "#c66")  ; red
  (set-face-foreground 'rainbow-delimiters-depth-2-face "#6c6")  ; green
  (set-face-foreground 'rainbow-delimiters-depth-3-face "#69f")  ; blue
  (set-face-foreground 'rainbow-delimiters-depth-4-face "#cc6")  ; yellow
  (set-face-foreground 'rainbow-delimiters-depth-5-face "#6cc")  ; cyan
  (set-face-foreground 'rainbow-delimiters-depth-6-face "#c6c")  ; magenta
  (set-face-foreground 'rainbow-delimiters-depth-7-face "#ccc")  ; light gray
  (set-face-foreground 'rainbow-delimiters-depth-8-face "#999")  ; medium gray
  (set-face-foreground 'rainbow-delimiters-depth-9-face "#666")  ; dark gray
  :hook ((emacs-lisp-mode . rainbow-delimiters-mode)
         (ielm-mode . rainbow-delimiters-mode)
         (lisp-interaction-mode . rainbow-delimiters-mode)
         (lisp-mode . rainbow-delimiters-mode)
         (slime-repl-mode . rainbow-delimiters-mode)))
