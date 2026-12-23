;;; package --- Summary -*- lexical-binding: t -*-
;;
;; File: .emacs
;;
;;; Commentary:
;;; Code:

;;; TODO
;; [ ] org mode

;; Temp fix for bad ~CC~ value
(setenv "CC" "gcc")

;;; Startup/UI Tuning

;; Remove startup wait time.
(modify-frame-parameters nil '((wait-for-wm . nil)))

;; Use more RAM etc, particularly for LSP mode
(setq gc-cons-threshold 100000000)
(setq read-process-output-max (* 1024 1024)) ;; 1mb

;; Don't show the startup message.
(setq inhibit-startup-message t
      inhibit-startup-echo-area-message "jterk"
      initial-scratch-message nil)

;;; Packages
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))

;; Added 2025-12-18 to get devel version of eglot to get "pull" diagnostic support
;; https://github.com/joaotavora/eglot/discussions/1290
(add-to-list 'package-archives '("gnu-devel" . "https://elpa.gnu.org/devel/"))

;;; Appearances _are_ important

;; Turn off the GUI
(if (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(if (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(if (fboundp 'menu-bar-mode) (menu-bar-mode -1))

;; Colors
(use-package solarized-theme
  :ensure t
  :config (load-theme 'solarized-dark t))

;; Font
(defvar jterk/frame-font "Menlo 12")
(if (x-list-fonts jterk/frame-font)
    (progn
      (set-frame-font jterk/frame-font)
      (add-to-list 'default-frame-alist `(font . ,jterk/frame-font))))

(column-number-mode t)

;; Show line numbers for modes that inherit from prog-mode
(add-hook 'prog-mode-hook 'display-line-numbers-mode)

;;; key bind crutches

;; Make it harder to quit emacs.
(global-unset-key (kbd "s-q"))

;; Don't show the font menu.
(global-unset-key (kbd "s-t"))

;; Unbind kill-buffer
(global-unset-key (kbd "s-k"))

;; Unbind suspend-frame
(global-unset-key (kbd "C-z"))
(global-unset-key (kbd "C-x C-z"))

;; Printing is rarely what I want
(global-unset-key (kbd "s-p"))

;; Key Bindings
(global-set-key "\C-x\C-m" 'execute-extended-command)
(global-set-key "\C-c\C-m" 'execute-extended-command)

(global-set-key "\C-w" 'backward-kill-word)
(global-set-key "\C-x\C-k" 'kill-region)
(global-set-key "\C-c\C-k" 'kill-region)

(global-set-key "\C-xu" 'browse-url-at-point)

;;; Utilities

;; Get exec path from shell env
(use-package exec-path-from-shell
  :unless (eq system-type 'windows-nt)
  :ensure t
  :config
  (setq exec-path-from-shell-arguments '("-l" "-i"))
  (add-to-list `exec-path-from-shell-variables "SHELL")
  (exec-path-from-shell-initialize))

;; Magit
(use-package magit
  :ensure t)

;; Majutsu (like magit but jj)
(use-package majutsu
  :vc (:url "https://github.com/0WD0/majutsu" :branch "main")
  :ensure t)

;; Get URLs for files in github (and other) repos
(use-package browse-at-remote
  :ensure t)

;; Org
(add-to-list 'load-path "~/tmp/org-mode/lisp")

(use-package org
  :config
  (setq org-startup-indented t)
  ;; debugging org issue
  ;;
  ;; 2026-07-21 - commented out because Ihor reported that the cache optimization is disabled by
  ;; default on main/bugfix now
  ;;
  ;; (setq org-element--cache-self-verify 'backtrace)
  ;; (setq org-element-cache-persistent nil)
  ;; (setq org-element--cache-diagnostics-level 3)
  ;; (setq org-element--cache-diagnostics-ring-size 50000)
  ;; (setq org-element--cache-disable-future-change-optimization t)
  )

(use-package org-roam
  :ensure t
  :after 'org)

(use-package verb
  :ensure t
  :after 'org)

(use-package htmlize
  :ensure t)

;; Vertico completion https://github.com/minad/vertico
(use-package vertico
  :ensure t
  :config
  (vertico-mode))

;; corfu completion popups https://github.com/minad/corfu
(use-package corfu
  :ensure t
  :config
  (global-corfu-mode)
  :custom
  (corfu-auto t))

;; Orderless https://github.com/oantolin/orderless
(use-package orderless
  :ensure t
  :config
  (setq completion-styles '(orderless basic))
  (setq completion-category-overrides '((file (styles basic partial-completion)))))

;; Consult https://github.com/minad/consult
(use-package consult
  :ensure t
  :hook (completion-list-mode . consult-preview-at-point-mode))

;; Marginalia https://github.com/minad/marginalia
(use-package marginalia
  :ensure t
  :config
  (marginalia-mode))

;; Maybe embark/embark-consult? https://github.com/oantolin/embark

(use-package flymake-popon
  :ensure t
  :config
  (add-hook 'flymake-mode-hook 'flymake-popon-mode))

;; ag
(use-package ag
  :ensure t)

;; GPT shell
(use-package chatgpt-shell
  :ensure t)

;; aidermacs
;;
;; experimenting with local LLM
(use-package aidermacs
  :ensure t
  :bind (("C-c a" . aidermacs-transient-menu))
  :config
  (setenv "OLLAMA_API_BASE" "http://ohgodsobig:11434")
  (setq aidermacs-default-model "ollama_chat/qwen3:8b")
  (setq aidermacs-backend 'vterm))

(use-package ghostel
  :ensure t)

;; Other claude things to consider; claude-code.el hasn't been touched in a bit
;;
;; https://github.com/ywatanabe1989/emacs-claude-code - not updated in a while
;;
;; https://github.com/manzaltu/claude-code-ide.el - recently updated; seems most expansive. try this
;; first?
;;
;; https://github.com/cpoile/claudemacs - recently updated
(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :bind ("C-c C-'" . claude-code-ide-menu)
  :config
  (setq claude-code-ide-window-width 110)
  (setq claude-code-ide-terminal-backend 'ghostel)
  ;; A hook would be better but the package doesn't support any. See
  ;; https://github.com/manzaltu/claude-code-ide.el/issues/203
  (advice-add 'claude-code-ide--start-session :after #'jterk/hide-trailing-whitespace-hook)
  (claude-code-ide-emacs-tools-setup))

;; restclient
(use-package restclient
  :ensure t)

;;; Documentation

(setq Info-additional-directory-list (list "~/docs/info"))

;;; Languages

;; Tree sitter
(setq treesit-language-source-alist
      '((go "https://github.com/tree-sitter/tree-sitter-go" "master" "src")
        (gomod "https://github.com/camdencheek/tree-sitter-go-mod" "main" "src")
        (json "https://github.com/tree-sitter/tree-sitter-json" "master" "src")
        (php "https://github.com/tree-sitter/tree-sitter-php" "master" "php/src")
        (python "https://github.com/tree-sitter/tree-sitter-python")
        (rust "https://github.com/tree-sitter/tree-sitter-rust")
        (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
        (prisma "https://github.com/victorhqc/tree-sitter-prisma" "main" "src")))

(setq major-mode-remap-alist
      '((go-mode . go-ts-mode)
        (json-mode . json-ts-mode)
        (php-mode . php-ts-mode)
	      (python-mode . python-ts-mode)
	      (tsx-mode . tsx-ts-mode)
	      (typescript-mode . typescript-ts-mode)))

;; bazel
(use-package bazel
  :ensure t
  :config
  (add-to-list 'auto-mode-alist '("'\\BUILD.in\\'" . bazel-mode)))

;; docker files
(use-package dockerfile-mode
  :ensure t)

;; eglot for LSP
(use-package eglot
  :ensure t
  ;; pin to gnu-devel to get support for pull diagnostics
  ;; https://github.com/joaotavora/eglot/discussions/1290
  :pin gnu-devel
  :config
  ;; attempting to resolve errors watching files...
  (setq eglot-max-file-watches 5000)
  (setq eglot-watch-files-outside-project-root nil))

;; Go
(use-package go-mode
  :ensure t
  :config
  (add-to-list 'auto-mode-alist '("\\.go$" . go-mode))
  (add-hook 'go-ts-mode-hook 'eglot-ensure)
  (add-hook
   'go-ts-mode-hook
   (lambda()
     (add-hook
      'write-contents-functions
      (lambda()
        (save-excursion
          (gofmt))
        nil)))))

;; JSON
(use-package json-mode
  :ensure t
  :config
  (add-to-list 'auto-mode-alist '("\\.json$" . json-mode)))

;; Markdown
(use-package markdown-mode
  :ensure t
  :config
  (add-hook 'markdown-mode-hook 'visual-line-mode))

;; PHP
(use-package web-mode
  :ensure t
  :config
  (add-hook 'web-mode-hook (lambda () (setq web-mode-markup-indent-offset 2)
                             (setq web-mode-code-indent-offset 2))))

;; TODO Not on melpa/elpa needs alternative install
;; (use-package php-ts-mode
;;  :ensure t)

;; Plant UML
(use-package plantuml-mode
  :ensure t
  :config
  (setq plantuml-default-exec-mode 'executable)
  (setq plantuml-output-type "png")
  (setq plantuml-indent-level 2)
  (setq org-plantuml-exec-mode 'plantuml)
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((plantuml . t)))

  ;; plantuml-modes completion does not work for me; disable it
  (defun jterk/plantuml-remove-completion-hook ()
    (setq completion-at-point-functions (list 'tags-completion-at-point-function)))

  :hook (plantuml-mode . jterk/plantuml-remove-completion-hook))


;; Protocol Buffers
(use-package protobuf-mode
  :ensure t)

;; Python
(use-package python
  :config
  ;; Use python-mode for pystachio files
  (add-to-list 'auto-mode-alist '("\\.pyst$" . python-mode))
  (add-hook 'python-ts-mode-hook 'eglot-ensure))

;; Automatically detect the right python environment
(use-package pet
  :ensure t
  :config
  (add-hook 'python-base-mode-hook 'pet-mode -10))

;; Rust
(use-package rustic
  :ensure t
  :config
  (setq rustic-lsp-client 'eglot))

;; TOML
(use-package toml-mode
  :ensure t)

;; node
(use-package nvm
  :ensure t
  :if (file-exists-p (concat (getenv "home") "/.nvm"))
  :config
  (nvm-use "24"))

;; Typescript
(use-package typescript-mode
  :ensure t
  :config
  (add-to-list 'auto-mode-alist '("\\.ts$" . typescript-mode))
  (add-to-list 'auto-mode-alist '("\\.tsx$" . tsx-mode))
  (add-hook 'tsx-ts-mode-hook 'eglot-ensure)
  (add-hook 'typescript-ts-mode-hook 'eglot-ensure))

;; YAML
(use-package yaml-mode
  :ensure t)

;; Caddyfiles
(use-package caddyfile-mode
  :ensure t)

;;; Formatting
;; Show trailing whitespace
(setq-default show-trailing-whitespace 't)

(defun jterk/hide-trailing-whitespace-hook ()
  "Hook to hide trailing whitespace"
  (setq show-trailing-whitespace nil))

;; Tabs -> 2 spaces
(setq c-basic-offset 2)
(setq css-indent-offset 2)
(setq go-ts-mode-indent-offset 2)
(setq js-indent-level 2)
(setq python-indent-offset 4)
(setq typescript-indent-level 2)
(setq-default indent-tabs-mode nil)
(setq-default tab-width 2)
(setq-default fill-column 100)

;; No line truncation!
(set-default 'truncate-lines t)
(setq truncate-partial-width-windows t)

;;; Bookkeeping
;; Consider replacing with no-littering https://github.com/emacscollective/no-littering
;; Keep various files in ~/tmp.
(use-package no-littering
  :ensure t
  :config
  (no-littering-theme-backups))

;; effectively disable customization by shunting it to an unused file
(if (not (file-directory-p "~/tmp"))
    (make-directory "~/tmp"))
(setq custom-file "~/tmp/custom.el")

;; Don't make me type 'yes'. Ever.
;;(defalias 'yes-or-no-p 'y-or-n-p)
(setq use-short-answers t)

;; Emacs server
(setenv "EDITOR" "emacsclient")
(server-start)

;;; Shells
(use-package vterm
  :unless (eq system-type 'windows-nt)
  :ensure t
  :config
  (setq vterm-shell (getenv "SHELL"))
  (setq vterm-max-scrollback 100000)
  (add-hook 'vterm-mode-hook 'jterk/hide-trailing-whitespace-hook))

(use-package eshell
  :config
  (add-hook 'eshell-mode-hook 'jterk/hide-trailing-whitespace-hook))

;;; Context specific
(add-to-list 'load-path (concat (getenv "HOME") "/emacs"))
(use-package context-init
  :if (file-exists-p (concat (getenv "HOME") "/emacs/context-init.el")))

