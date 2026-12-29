;; -*- lexical-binding: t; -*-

(setq user-full-name "Ronnie Holm"
      user-mail-address "mail@bugfree.dk"
      calendar-latitude 55.58556
      calendar-longitude 12.13139
      calendar-location-name "Roskilde"
      inhibit-startup-message t
      inhibit-startup-echo-area-message t
      scroll-margin 1
      scroll-conservatively 100000
      scroll-up-aggressively 0.01
      scroll-down-aggressively 0.01
      ring-bell-function 'ignore
      backup-inhibited t
      delete-by-moving-to-trash t
      gc-cons-threshold (* 512 1024 1024)
      compilation-ask-about-save nil ; save all modified buffer without asking
      compile-command "dotnet build"
      ediff-split-window-function #'split-window-horizontally
      ediff-merge-split-window-function #'split-window-horizontally
      use-dialog-box nil
      confirm-kill-processes nil
      require-final-newline t
      warning-minimum-level :error
      use-short-answers t
      initial-scratch-message nil
      native-comp-async-report-warnings-level 'warning
      custom-file (locate-user-emacs-file "custom.el"))

(defvar startup--file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 128 1024 1024)
                  file-name-handler-alist
                  (delete-dups (append file-name-handler-alist
                                       startup--file-name-handler-alist)))))

(load custom-file 'noerror)

;; https://protesilaos.com/codelog/2024-02-08-emacs-window-rules-display-buffer-alist
(setq display-buffer-alist
      '(("\\*Help\\*"
         (display-buffer-reuse-mode-window
          display-buffer-below-selected)
         (dedicated . t)
         (body-function . (lambda (window) (select-window window))))))

(setq-default fill-column 80
              indent-tabs-mode nil ; spaces over tabs
              tab-width 4
              compilation-scroll-output t)

;; don't show the toolbar and scrollbar
(tool-bar-mode -1)
(scroll-bar-mode -1)

(unless (display-graphic-p)
  (menu-bar-mode -1))

;; line numbering
(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'text-mode-hook #'display-line-numbers-mode)

;; change font
(defun rh/get-default-font ()
  (pcase system-type
    ('windows-nt "Consolas-10")
    ('gnu/linux  "DejaVu Sans Mono-10")
    (_           "Monospace-10")))

(setq default-frame-alist
      `((font . ,(rh/get-default-font))
        (width . 120)
        (height . 60)))

(defun rh/delete-trailing-blank-lines ()
  "Remove excess blank lines at the end of the buffer, leaving a single newline."
  (when (and buffer-file-name
             (not (eq major-mode 'special-mode))
             (not (string= (buffer-name) "*scratch*")))
    (save-excursion
      (goto-char (point-max))
      (skip-chars-backward " \t\n")
      (unless (bolp)
        (delete-region (point) (point-max))
        (insert "\n")))))

(add-hook 'before-save-hook #'delete-trailing-whitespace)
(add-hook 'before-save-hook #'rh/delete-trailing-blank-lines)

(blink-cursor-mode -1)
(column-number-mode t)
(size-indication-mode t)

(defun rh/open-init-file ()
  "Open the user's Emacs initialization file."
  (interactive)
  (find-file user-init-file))

(defun rh/split-window-below-and-select ()
  "Split window horizontally below and select the new window."
  (interactive)
  (select-window (split-window-below)))

(defun rh/split-window-right-and-select ()
  "Split window vertically to the right and select the new window."
  (interactive)
  (select-window (split-window-right)))

(keymap-global-set "<f12>" #'rh/open-init-file)
(keymap-global-set "C-x 2" #'rh/split-window-below-and-select)
(keymap-global-set "C-x 3" #'rh/split-window-right-and-select)
(keymap-global-set "C-c <left>"  #'windmove-left)
(keymap-global-set "C-c <right>" #'windmove-right)
(keymap-global-set "C-c <up>"    #'windmove-up)
(keymap-global-set "C-c <down>"  #'windmove-down)
(keymap-global-set "C-,"   #'duplicate-line)
(keymap-global-set "<f5>"  #'compile)
(keymap-global-set "<f6>"  #'recompile)
(keymap-global-set "<f7>"  #'previous-error)
(keymap-global-set "<f8>"  #'next-error)

;; add paths recursively
(let ((site-lisp (expand-file-name "~/.emacs.d/site-lisp/")))
  (when (file-directory-p site-lisp)
    (add-to-list 'load-path site-lisp)
    (let ((default-directory site-lisp))
      (normal-top-level-add-subdirs-to-load-path))))

(use-package dired
  :ensure nil
  :custom
  (delete-by-moving-to-trash t)
  (dired-listing-switches "-Alh")
  (dired-dwim-target t)
  (dired-guess-shell-alist-user '(("\\.mkv\\'" "mpv") (".*" "xdg-open")))
  (dired-auto-revert-buffer t)
  (dired-kill-when-opening-new-dired-buffer t)
  :hook (dired-mode . dired-hide-details-mode))

(require 'package)

(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)

(eval-when-compile
  (require 'use-package))

(let ((melpa-cache (expand-file-name "archives/melpa/archive-contents" package-user-dir)))
  (unless (file-exists-p melpa-cache)
    (package-refresh-contents)))

(setq use-package-always-ensure t)

(use-package minions
  :ensure t
  :config
  (minions-mode))

(use-package try
  :ensure t)

(use-package helpful
  :ensure t)

;; Sacha Chua: Emacs microhabit - Switching windows
;; https://www.youtube.com/watch?v=nKCKuRuvAOw
(use-package ace-window
  :ensure t
  :bind ("C-x o" . ace-window))

(use-package which-key
  :ensure nil
  :config (which-key-mode 1))

(use-package vertico
  :custom (vertico-cycle t)
  :config (vertico-mode 1))

(use-package savehist
  :ensure nil
  :init (savehist-mode 1))

(use-package saveplace
  :ensure nil
  :init (save-place-mode 1))

(use-package marginalia
  :ensure t
  :after vertico
  :custom
  (marginalia-annotators '(marginalia-annotators-heavy
                           marginalia-annotators-light
                           nil))
  :config (marginalia-mode 1))

(use-package editorconfig
  :ensure nil
  :config (editorconfig-mode 1))

(use-package consult
  :ensure t
  :bind
  (;; C-c bindings in `mode-specific-map'
   ("C-c M-x" . consult-mode-command)
   ("C-c h" . consult-history)
   ("C-c k" . consult-kmacro)
   ("C-c m" . consult-man)
   ("C-c i" . consult-info)
   ([remap Info-search] . consult-info)
   ;; C-x bindings in `ctl-x-map'
   ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
   ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
   ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
   ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
   ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
   ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
   ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
   ;; Custom M-# bindings for fast register access
   ("M-#" . consult-register-load)
   ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
   ("C-M-#" . consult-register)
   ;; Other custom bindings
   ("M-y" . consult-yank-pop)                ;; orig. yank-pop
   ;; M-g bindings in `goto-map'
   ("M-g e" . consult-compile-error)
   ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
   ("M-g g" . consult-goto-line)             ;; orig. goto-line
   ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
   ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
   ("M-g m" . consult-mark)
   ("M-g k" . consult-global-mark)
   ("M-g i" . consult-imenu)
   ("M-g I" . consult-imenu-multi)
   ;; M-s bindings in `search-map'
   ("M-s d" . consult-find)                  ;; Alternative: consult-fd
   ("M-s c" . consult-locate)
   ("M-s g" . consult-grep)
   ("M-s G" . consult-git-grep)
   ("M-s r" . consult-ripgrep)
   ("C-s" . consult-line)                    ;; orig. isearch-forward
   ("C-S-s" . consult-ripgrep)               ;; orig. isearch-forward
   ("M-s k" . consult-keep-lines)
   ("M-s u" . consult-focus-lines)
   ;; Isearch integration
   ("M-s e" . consult-isearch-history)
   :map isearch-mode-map
   ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
   ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
   ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
   ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
   ;; Minibuffer history
   :map minibuffer-local-map
   ("M-s" . consult-history)                 ;; orig. next-matching-history-element
   ("M-r" . consult-history))                ;; orig. previous-matching-history-element
  :hook (completion-list-mode . consult-preview-at-point-mode)
  :custom
  (consult-narrow-key "<")
  (register-preview-delay 0.5)
  (register-preview-function #'consult-register-format)
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :config
  ;; preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult--source-bookmark consult--source-file-register
   consult--source-recent-file consult--source-project-recent-file
   :preview-key '(:debounce 0.4 any))

  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides
   '((file (styles basic partial-completion)))))

;; https://leanpub.com/markdown-mode/read
(use-package markdown-mode
  :ensure t
  :commands (markdown-mode gfm-mode)
  :mode (("\\.md\\'" . gfm-mode)
         ("\\.markdown\\'" . markdown-mode))
  :custom
  (markdown-command
   (concat "pandoc"
           " --from=markdown --to=html"
           " --standalone --mathjax --highlight-style=pygments")))

(use-package markdown-toc
  :ensure t)

(use-package magit
  :ensure nil
  :custom
  (git-commit-summary-max-length 50)
  (git-commit-style-convention-checks '(non-empty-second-line overlong-summary-line)))

;; Avoid typing 'y' to quit an Ediff session
(defun rh/disable-y-or-n-for-ediff (orig-fun &rest args)
  "Advice to temporarily force `y-or-n-p' to return t when quitting Ediff."
  (cl-letf (((symbol-function #'y-or-n-p) (lambda (_prompt) t)))
    (apply orig-fun args)))

(advice-add #'ediff-quit :around #'rh/disable-y-or-n-for-ediff)

(use-package git-gutter
  :ensure t
  :config
  (global-git-gutter-mode 1))

(use-package company
  :ensure t
  :custom (company-minimum-prefix-length 3)
  :config (global-company-mode 1))

(use-package projectile
  :ensure t
  :init
  (when (file-directory-p "~/git")
    (setq projectile-project-search-path '("~/git")))
  :custom
  (projectile-enable-caching t)
  (projectile-indexing-method 'alien)
  (projectile-globally-ignored-file-suffixes '("#" "~" ".swp" ".o" ".so" ".exe" ".dll" ".elc" ".pyc" ".jar"))
  (projectile-globally-ignored-directories '(".git" "node_modules" "__pycache__" ".vs"))
  (projectile-globally-ignored-files '("TAGS" "tags" ".DS_Store"))
  (projectile-switch-project-action #'projectile-dired)
  :config
  (projectile-mode 1)
  :bind-keymap ("C-c C-p" . projectile-command-map))

(use-package neotree
  :ensure t
  :bind (("<f2>" . neotree-toggle)))

(use-package sly
  :ensure t
  :custom
  (inferior-lisp-program "~/Downloads/software/sbcl-2.6.11-x86-64-linux/run-sbcl.sh")
  (sly-net-coding-system 'utf-8-unix))

(use-package go-mode
  :ensure t
  :hook
  ((go-mode . electric-pair-local-mode)
   (go-mode . eglot-ensure))
  :config
  (add-hook 'go-mode-hook
            (lambda ()
              (add-hook 'before-save-hook #'eglot-format-buffer nil t)
              (add-hook 'before-save-hook (lambda ()
                                            (call-interactively #'eglot-code-action-organize-imports))
                        nil t))))

(use-package fsharp-mode
  :ensure t
  :hook
  ((fsharp-mode . electric-pair-local-mode)
   (fsharp-mode . eglot-ensure))
  :config
  (add-hook 'fsharp-mode-hook
            (lambda ()
              (add-hook 'before-save-hook #'eglot-format-buffer nil t))))

(use-package csharp-mode
  :ensure t
  :hook
  ((csharp-mode . electric-pair-local-mode)
   (csharp-mode . eglot-ensure)))

(use-package paredit
  :ensure t)

(use-package eldoc
  :ensure nil
  :hook (emacs-lisp-mode . eldoc-mode))

;; https://github.com/magnars/multiple-cursors.el
(use-package multiple-cursors
  :ensure t
  :bind
  (("C-S-c C-S-c" . mc/edit-lines)
   ("S-M-<down>" . mc/mark-next-like-this)
   ("S-M-<up>" . mc/mark-previous-like-this)
   ("C-c C-<" . mc/mark-all-like-this)
   ("C-\"" . mc/skip-to-next-like-this)
   ("C-:" . mc/skip-to-previous-like-this)
   ("S-M-<mouse-1>" . mc/add-cursor-on-click)))

;; https://github.com/magnars/expand-region.el
(use-package expand-region
  :ensure t
  :bind
  (("C-=" . er/expand-region)
   ("C--" . er/contract-region)))

;; https://github.com/emacsfodder/move-text
(use-package move-text
  :ensure t
  :bind
  (("<M-up>" . move-text-up)
   ("<M-down>" . move-text-down)))

;; https://github.com/abo-abo/avy
(use-package avy
  :ensure t
  :bind
  (("C-;" . avy-goto-char)
   ("C-:" . avy-goto-char-2)))

(use-package git-gutter
  :ensure t
  :config
  (global-git-gutter-mode 1))

(use-package rainbow-delimiters
  :ensure t
  :hook (prog-mode . rainbow-delimiters-mode))

;; Load the built-in Modus Vivendi Tinted theme cleanly without prompts
(load-theme 'modus-vivendi-tinted t)

(use-package ispell
  :ensure nil
  :custom
  (ispell-dictionary "en_US")
  (ispell-silently-savep t))

(use-package flyspell
  :ensure nil
  :hook
  ((message-mode . flyspell-mode)
   (git-commit-setup . flyspell-mode)
   (text-mode . flyspell-mode)
   (markdown-mode . flyspell-mode)))

(use-package erc
  :ensure nil
  :custom
  (erc-track-exclude-types '("JOIN" "NICK" "PART" "QUIT" "MODE"
                             "324" "329" "332" "333" "353" "477"))
  (erc-hide-list '("JOIN" "NICK" "PART" "QUIT")))

(use-package clojure-mode
  :ensure t
  :hook
  ((clojure-mode . eglot-ensure)
   (clojurescript-mode . eglot-ensure)
   (clojurec-mode . eglot-ensure))
  :config
  (add-hook 'clojure-mode-hook
            (lambda ()
              (add-hook 'before-save-hook #'eglot-format-buffer nil t))))

(use-package cider
  :ensure t)

(use-package macrostep
  :ensure t)

(use-package vterm
  :ensure t
  :custom
  (vterm-max-scrollback 10000)
  (vterm-kill-buffer-on-exit t))

(use-package tmr
  :ensure t)
