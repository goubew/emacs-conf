;; -*- lexical-binding: t; -*-
(use-package c-ts-mode
  :defer t
  :config
  (load-file (concat user-emacs-directory "funs/c-funs.el"))
  (c-set-offset 'case-label '+)
  :bind (:map c-mode-map
              ("C-c m o" . my-swap-h-c-file)
         :map c-ts-mode-map
              ("C-c m o" . my-swap-h-c-file)))

(use-package conf-mode
  :defer t
  :config
  (define-key conf-mode-map (kbd "C-c SPC") nil))

(use-package completion-preview
  :hook ((prog-mode text-mode) . completion-preview-mode)
  :bind (:map completion-preview-active-mode-map
         ("M-n" . completion-preview-next-candidate)
         ("M-p" . completion-preview-prev-candidate)))

(use-package css-mode
  :defer t
  :init
  (setq css-indent-offset 2))

(use-package dabbrev
  :defer t
  :init
  (setq dabbrev-case-fold-search nil))

(use-package eglot
  :init
  (setq eldoc-echo-area-use-multiline-p 5)
  :config
  (add-to-list 'eglot-ignored-server-capabilities
               :documentOnTypeFormattingProvider)
  (add-to-list 'eglot-ignored-server-capabilities :inlayHintProvider)
  (load-file (concat user-emacs-directory "funs/eglot-funs.el"))
  (add-hook 'eglot-managed-mode-hook #'my-eglot-capf-setup)
  :commands 'eglot
  :bind (("C-c l e" . eglot)
         ("C-c l a" . eglot-code-actions)
         ("C-c l d" . xref-find-definitions)
         ("C-c l h" . eldoc)
         ("C-c l o" . eglot-code-action-organize-imports)
         ("C-c l r" . eglot-rename)
         ("C-c l u" . xref-find-references)))

(use-package eldoc
  :defer t
  :init
  (setq eldoc-documentation-strategy 'eldoc-documentation-compose-eagerly))

(use-package elec-pair
  :defer t
  :hook (prog-mode . electric-pair-local-mode))

(use-package electric
  :defer t
  :hook ((prog-mode yaml-mode) . electric-indent-local-mode))

(use-package emacs
  :init
  (setq
   auto-save-file-name-transforms '((".*" "~/.saves/" t))
   backup-directory-alist '(("." . "~/.saves"))
   bidi-inhibit-bpa t
   compilation-scroll-output 'first-error
   enable-recursive-minibuffers t
   frame-title-format "Emacs"
   help-window-select t
   inhibit-startup-screen t
   isearch-lazy-count t
   ispell-program-name "aspell"
   kill-do-not-save-duplicates t
   mac-command-modifier 'control
   overflow-newline-into-fringe nil
   read-process-output-max (* 4 1024 1024) ; 4MB
   recentf-max-menu-items 25
   recentf-max-saved-items 25
   redisplay-skip-fontification-on-input t
   ring-bell-function 'ignore
   save-interprogram-paste-before-kill t
   sentence-end-double-space nil
   scroll-conservatively 33
   scroll-margin 2
   show-trailing-whitespace t
   split-width-threshold 200
   switch-to-buffer-obey-display-actions t
   switch-to-buffer-in-dedicated-window 'pop
   tab-always-indent 'complete
   use-short-answers t
   vc-follow-symlinks t
   visible-cursor nil
   window-divider-default-right-width 1
   window-divider-default-bottom-width 1
   x-underline-at-descent-line t)

  (setq-default
   bidi-display-reordering 'left-to-right
   bidi-paragraph-direction 'left-to-right
   fill-column 79
   indent-tabs-mode nil
   tab-width 4
   mode-line-format '("%e"
                      mode-line-front-space
                      mode-line-mule-info
                      mode-line-client
                      mode-line-modified
                      mode-line-remote
                      " %b %l:%C "
                      mode-line-format-right-align
                      mode-line-misc-info
                      flymake-mode-line-counters
                      " %p (" mode-name ") "))

  (setq display-buffer-alist
        '(
          ((or
            (major-mode . grep-mode)
            (major-mode . compilation-mode))
           (display-buffer-in-side-window)
           (side . bottom)
           (window-height . 0.25))
          ((or
            (major-mode . conf-mode)
            (major-mode . prog-mode)
            (major-mode . text-mode)
            (major-mode . help-mode)
            (major-mode . helpful-mode))
           (display-buffer-same-window
            display-buffer-use-least-recent-window))))

  (menu-bar-mode -1)
  (recentf-mode 1)
  (save-place-mode 1)
  (window-divider-mode 1)

  (add-to-list 'same-window-buffer-names "*compilation*")
  (load-file (concat user-emacs-directory "funs/emacs-funs.el"))
  (when enable-third-party-packages
    (load-file (concat user-emacs-directory "packages.el")))

  (when (or (display-graphic-p) (daemonp))
    (blink-cursor-mode 0)
    (tool-bar-mode -1)
    (scroll-bar-mode 0)

    (if (daemonp)
        (add-hook 'server-after-make-frame-hook #'my-set-font)
      (my-set-font)))

  :bind (("C-c s" . save-buffer)
         ("C-c =" . indent-region)
         ("C-c u" . universal-argument)
         ("M-RET" . electric-newline-and-maybe-indent)
         :map minibuffer-local-map
         ("C-w" . backward-kill-word)))

(use-package flymake
  :init
  (setq flymake-show-diagnostics-at-end-of-line nil)
  :bind (("C-c e n" . flymake-goto-next-error)
         ("C-c e p" . flymake-goto-prev-error)))

(use-package flyspell
  :config
  ;; Unmask the embark key bindings
  (dolist (key '("C-." "C-;" "C-M-i"))
    (define-key flyspell-mode-map (kbd key) nil))
  :hook ((prog-mode . flyspell-prog-mode)
         (yaml-mode . flyspell-prog-mode)
         (org-mode . flyspell-mode)
         (gfm-mode . flyspell-mode)))

(use-package go-ts-mode
  :defer t
  :config
  (setq go-ts-mode-indent-offset 4))

(use-package hippie-exp
  :defer t
  :bind ("M-/" . hippie-expand))

(use-package isearch
  :defer t
  :init
  (setq isearch-allow-motion t))

(use-package java-ts-mode
  :defer t
  :config
  (setq java-ts-mode-indent-offset 2))

(use-package org
  :defer t
  :init
  (setq
   org-adapt-indentation nil
   org-agenda-files '("~/org/")
   org-edit-src-content-indentation 0
   org-goto-interface 'outline-path-completion
   org-indent-mode-turns-on-hiding-stars nil
   org-outline-path-complete-in-steps nil
   org-startup-indented t
   org-src-window-setup t
   org-export-with-section-numbers nil
   org-export-with-toc nil
   org-export-with-author nil)
  :config
  (load-file (concat user-emacs-directory "funs/org-funs.el"))
  (add-to-list 'org-latex-packages-alist '("margin=0.5in" "geometry" nil))
  (add-to-list 'org-latex-packages-alist '("" "nopageno" nil))
  (define-key org-mode-map (kbd "C-j") nil)
  (add-hook 'org-mode-hook (lambda () (visual-line-mode 1))))

(use-package ox-ascii
  :defer t
  :init
  (setq
   org-ascii-global-margin 0
   org-ascii-inner-margin 0
   org-ascii-text-width 65))

(use-package prog-mode
  :hook (prog-mode . (lambda () (setq show-trailing-whitespace t))))

(use-package project
  :defer t
  :init
  (global-set-key (kbd "C-c p") project-prefix-map)
  (setq project-vc-extra-root-markers '(".projectile"))
  :config
  (define-key project-prefix-map "s" #'consult-ripgrep)
  (define-key project-prefix-map "m" #'magit-project-status)
  (add-to-list 'project-switch-commands '(magit-project-status "Magit") t)
  (add-to-list 'project-switch-commands '(consult-ripgrep "Ripgrep") t))

(use-package repeat
  :config
  (repeat-mode))

(use-package sh-script
  :defer t
  :init
  (setq sh-basic-offset 2))

(use-package smerge-mode
  :config
  (repeatize 'smerge-mode-map))

(use-package tab-bar
  :defer t
  :init
  (setq
   tab-bar-separator "|"
   tab-bar-new-button-show nil
   tab-bar-close-button-show nil))

(use-package winner
  :init
  (winner-mode 1))
