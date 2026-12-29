;;; -*- lexical-binding: t; -*-
;;; init.el --- Mateusz's Emacs configuration
;;
;; Copyright (c) 2017-2021 Mateusz P.J.
;;
;; Author: Mateusz Probachta-Jeżowski <mateusz.probachta@gmail.com>
;; URL: https://github.com/beetleman/.emacs.d
;; Keywords: convenience

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This is my personal Emacs configuration
;; based on https://github.com/bbatsov/emacs.d/blob/master/init.el

;;; License:

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License
;; as published by the Free Software Foundation; either version 3
;; of the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Code:

;; utils

(defmacro comment (&rest _body)
  "Ignore BODY, like Clojure's `comment'."
  nil)

;; GC, `inhibit-compacting-font-caches' and frame settings live in early-init.el.

(setq user-full-name "Mateusz Jeżowski"
      user-mail-address "mateusz.probachta@gmail.com")

;; LSP servers send large payloads; 1MB is fine on Emacs 30+ (macOS included).
(setq read-process-output-max (* 1024 1024))

;; Ensure Emacs loads the most recent byte-compiled files
;; (recommended by `compile-angel').
(setq load-prefer-newer t)

;; Custom file
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

;; Optimization
(setq idle-update-delay 1.0)

(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

(setq fast-but-imprecise-scrolling t)
(setq redisplay-skip-fontification-on-input t)

;; Title
(setq frame-title-format '("🐐 - %b")
      icon-title-format frame-title-format)

;; fix MacOS
;; key bindings
(when (eq system-type 'darwin) ;; mac specific settings
  (setq mac-option-modifier 'alt)
  (setq mac-command-modifier 'meta))

;; warn when opening files bigger than 100MB
(setq large-file-warning-threshold 100000000)

;; mode line settings
(line-number-mode t)
(column-number-mode t)
(size-indication-mode t)

;; Suppress GUI features (dialogs, startup screen and menu bar: see early-init.el)
(setq inhibit-startup-echo-area-message user-full-name
      inhibit-default-init t)
(unless (daemonp)
  (advice-add #'display-startup-echo-area-message :override #'ignore))


;; and show this majestic creature!
(setq initial-scratch-message
      ";;
;;             ❤ Happy Hacking ❤
;;       _))
;;      > *\\     _~
;;      `;'\\\\__-' \\_
;;         | )  _ \\ \\
;;        / / ``   w w
;;       w w
") ;; ejm97


(setq window-resize-pixelwise t)

;; fix C-z
(global-unset-key (kbd "C-z"))

(global-set-key (kbd "C-z C-z") 'beetleman--suspend-frame)
(global-set-key (kbd "C-x C-z") 'beetleman--suspend-frame)

(defun beetleman--suspend-frame ()
  "In a GUI environment, do nothing; otherwise `suspend-frame'."
  (interactive)
  (if (display-graphic-p)
      (message "suspend-frame disabled for graphical displays.")
    (suspend-frame)))

;; always require final \n
(setq require-final-newline t)

;; enable y/n answers
(setq use-short-answers t)

;; disable tooltips
(tooltip-mode -1)

;; recursive minibufers
(setq enable-recursive-minibuffers t)

;; store all backup and autosave files in the tmp dir
(setq backup-directory-alist
      `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))

;; Permanently indent with spaces, never with TABs
(defconst beetleman--tab-width 4
  "Default indentation width.")
(setq-default c-basic-offset   beetleman--tab-width
              tab-width        beetleman--tab-width
              indent-tabs-mode nil)

;; setup ediff
(setq ediff-window-setup-function 'ediff-setup-windows-plain)

;; setup windows dividers
(setq window-divider-default-places t
      window-divider-default-bottom-width 1
      window-divider-default-right-width 1)
(add-hook 'window-setup-hook #'window-divider-mode)

;; setup emacs window managment options
;; https://www.masteringemacs.org/article/demystifying-emacs-window-manager
(setq switch-to-buffer-in-dedicated-window 'pop
      switch-to-buffer-obey-display-actions t)

;; handle ULRs
(setopt browse-url-handlers
        '(("https?://emacswiki.org" . eww)
          ("https?://www.lispworks.com" . eww)))

;; my functions
(require 'ansi-color)
(defun beetleman--display-ansi-colors ()
  "Display colors in buffer which with color escaped."
  (interactive)
  (ansi-color-apply-on-region (point-min) (point-max)))

;; SETUP PACKAGES
(require 'package)

(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)

;; keep the installed packages in .emacs.d
(setq package-user-dir (expand-file-name "elpa" user-emacs-directory))
(package-initialize)

(defun beetleman--backup-elpa ()
  "Start a background ELPA backup after initialization.
The script backs up only when the package-name/version inventory changes."
  (let ((default-directory user-emacs-directory))
    (make-process
     :name "elpa-backup"
     :buffer (get-buffer-create "*ELPA backup*")
     :command (list "bash" (expand-file-name "bin/backup_elpa.sh"
                                             user-emacs-directory))
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (process event)
       (when (and (memq (process-status process) '(exit signal))
                  (not (and (eq (process-status process) 'exit)
                            (zerop (process-exit-status process)))))
         (message "ELPA backup failed; see *ELPA backup*: %s" event))))))

(add-hook 'emacs-startup-hook #'beetleman--backup-elpa)

;; upgrade buildin packages
(setopt package-install-upgrade-built-in t)

;; update the package metadata is the local cache is missing
(unless package-archive-contents
  (condition-case err
      (package-refresh-contents)
    (error (message "Cannot refresh package archives: %s"
                    (error-message-string err)))))

;; `use-package' is built in since Emacs 29.
(setq use-package-always-ensure t
      use-package-always-defer t
      use-package-expand-minimally t
      use-package-enable-imenu-support t)

(require 'use-package)


;;; BUILT-IN PACKAGES

(use-package autorevert
  :ensure nil
  :hook (after-init . global-auto-revert-mode)
  :config
  (setopt auto-revert-avoid-polling t)
  (setopt auto-revert-interval 5)
  (setopt auto-revert-check-vc-info t))

(use-package savehist
  :ensure nil
  :hook (after-init . savehist-mode))

(use-package delsel
  :ensure nil
  :hook (after-init . delete-selection-mode))

(use-package recentf
  :ensure nil
  :hook (after-init . recentf-mode)
  :custom
  (recentf-max-saved-items 300)
  (recentf-auto-cleanup 'never)          ; don't stat remote files on startup
  (recentf-autosave-interval 300))       ; Emacs 31

(use-package saveplace
  :ensure nil
  :hook (after-init . save-place-mode))

(use-package server
  :ensure nil
  :defer 1
  :config
  (unless (server-running-p) (server-start)))

(use-package dired
  :ensure nil
  :custom
  (dired-listing-switches "-alh")
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  (dired-dwim-target t)
  (delete-by-moving-to-trash t)
  :config
  ;; macOS `ls' lacks GNU options; prefer coreutils' `gls' when available.
  (when-let* (((eq system-type 'darwin))
              (gls (executable-find "gls")))
    (setopt insert-directory-program gls)))

(use-package emacs
  :ensure nil
  :custom
  (completion-cycle-threshold 3)
  (tab-always-indent 'complete)
  (kill-do-not-save-duplicates t)
  (save-interprogram-paste-before-kill t))

(use-package project
  :ensure nil
  :custom
  (project-prune-zombie-projects '((prompt . project-prune-zombies-default))))

(use-package window
  :ensure nil
  :if (>= emacs-major-version 31)
  :bind (("C-c w r" . window-layout-rotate-clockwise)
         ("C-c w R" . window-layout-rotate-anticlockwise)
         ("C-c w f" . window-layout-flip-topdown)
         ("C-c w F" . window-layout-flip-leftright)
         ("C-c w t" . window-layout-transpose)
         ("C-c w o" . rotate-windows)
         ("C-c w O" . rotate-windows-back)))

(use-package hl-line
  :ensure nil
  :hook ((after-init . global-hl-line-mode)
         ((dashboard-mode eshell-mode shell-mode term-mode mistty-mode) .
          (lambda () (setq-local global-hl-line-mode nil)))))

(use-package winner
  :ensure nil
  :hook (after-init . winner-mode))


(use-package ibuffer
  :ensure nil
  :bind ("C-x C-b" . ibuffer)
  :init (setq ibuffer-filter-group-name-face '(:inherit (font-lock-string-face bold))))

(use-package flymake
  :custom
  (flymake-inline-diagnostics 'short)
  (flymake-fringe-indicator-position 'right-fringe)
  (flymake-margin-indicator-position 'right-margin))

;;; THIRD-PARTY PACKAGES

(use-package compile-angel
  :demand t
  :config
  ;; Set `compile-angel-verbose' to nil to disable compile-angel messages.
  ;; (When set to nil, compile-angel won't show which file is being compiled.)
  (setq compile-angel-verbose nil
        compile-angel-debug nil
        native-comp-async-jobs-number 8)
  (setq compile-angel-exclude-core-emacs-directory t)
  (push "/init.el" compile-angel-excluded-path-suffixes)
  (push "/early-init.el" compile-angel-excluded-path-suffixes)
  (with-eval-after-load 'savehist
    (push (concat "/" (file-name-nondirectory savehist-file))
          compile-angel-excluded-path-suffixes))
  (with-eval-after-load 'recentf
    (push (concat "/" (file-name-nondirectory recentf-save-file))
          compile-angel-excluded-path-suffixes))
  (with-eval-after-load 'cus-edit
    (when (stringp custom-file)
      (push (concat "/" (file-name-nondirectory custom-file))
            compile-angel-excluded-path-suffixes)))
  (compile-angel-on-load-mode 1))

(comment
 (use-package doric-themes
   :demand t
   :config
   (setq doric-themes-to-toggle '(doric-obsidian doric-marble))
   (doric-themes-select (car doric-themes-to-toggle))

   :bind
   (("<f5>" . doric-themes-toggle))))


(use-package ef-themes
  :demand t
  :init
  (ef-themes-take-over-modus-themes-mode 1)
  :bind ("<f5>" . modus-themes-toggle)
  :config
  (setq modus-themes-to-toggle '(ef-dream ef-reverie)
        modus-themes-italic-constructs t
        modus-themes-bold-constructs nil
        modus-themes-mixed-fonts t)
  (setq modus-themes-common-palette-overrides
        `((bg-paren-match bg-magenta-intense)  ;; make matched parens more visable
          (bg-mode-line-active        bg-inactive)
          (border-mode-line-active    fg-dim)
          (bg-mode-line-inactive      bg-dim)
          (border-mode-line-inactive  bg-active)))
  (modus-themes-load-theme (car modus-themes-to-toggle)))

(comment
 (use-package modus-themes
   :demand t
   :bind ("<f5>" . #'modus-themes-toggle)
   :config
   ;; Add all your customizations prior to loading the themes
   (setq modus-themes-to-toggle '(modus-vivendi-tinted modus-operandi-tinted)
         modus-themes-italic-constructs t
         modus-themes-bold-constructs nil
         modus-themes-mixed-fonts t)
   (setq modus-themes-common-palette-overrides
         `((bg-paren-match bg-magenta-intense)  ;; make matched parens more visable
           (bg-mode-line-active bg-lavender)  ;; highlight current buffer mode-line
           (fg-mode-line-active fg-main)
           (border-mode-line-active bg-mode-line-active)
           (border-mode-line-inactive bg-mode-line-inactive)
           ,@modus-themes-preset-overrides-faint)) ;; use less distracting colors

   ;; Load the theme of your choice.
   (modus-themes-load-theme (car modus-themes-to-toggle))))

(use-package page-break-lines
  :hook (after-init . global-page-break-lines-mode))

(use-package meow
  :demand t
  :custom-face
  (meow-beacon-fake-selection ((t (:inherit region :underline t))))
  :config
  (setq meow-replace-state-name-list '((normal . "<N>")
                                       (motion . "<M>")
                                       (keypad . "<K>")
                                       (insert . "<I>")
                                       (beacon . "<B>"))
        meow-use-clipboard t)
  (setq meow-cheatsheet-layout meow-cheatsheet-layout-qwerty)
  (meow-motion-define-key
   '("<escape>" . ignore))
  (meow-leader-define-key
   ;; Use SPC (0-9) for digit arguments.
   '("1" . meow-digit-argument)
   '("2" . meow-digit-argument)
   '("3" . meow-digit-argument)
   '("4" . meow-digit-argument)
   '("5" . meow-digit-argument)
   '("6" . meow-digit-argument)
   '("7" . meow-digit-argument)
   '("8" . meow-digit-argument)
   '("9" . meow-digit-argument)
   '("0" . meow-digit-argument)
   '("/" . meow-keypad-describe-key)
   '("?" . meow-cheatsheet)
   '("u" . meow-universal-argument))
  (meow-normal-define-key
   '("0" . meow-expand-0)
   '("9" . meow-expand-9)
   '("8" . meow-expand-8)
   '("7" . meow-expand-7)
   '("6" . meow-expand-6)
   '("5" . meow-expand-5)
   '("4" . meow-expand-4)
   '("3" . meow-expand-3)
   '("2" . meow-expand-2)
   '("1" . meow-expand-1)
   '("-" . negative-argument)
   '(";" . meow-reverse)
   '("," . meow-inner-of-thing)
   '("." . meow-bounds-of-thing)
   '("[" . meow-beginning-of-thing)
   '("]" . meow-end-of-thing)
   '("a" . meow-append)
   '("A" . meow-open-below)
   '("b" . meow-back-word)
   '("B" . meow-back-symbol)
   '("c" . meow-change)
   '("d" . meow-delete)
   '("D" . meow-backward-delete)
   '("e" . meow-next-word)
   '("E" . meow-next-symbol)
   '("f" . meow-find)
   '("g" . meow-cancel-selection)
   '("G" . meow-grab)
   '("h" . meow-left)
   '("H" . meow-left-expand)
   '("i" . meow-insert)
   '("I" . meow-open-above)
   '("j" . meow-next)
   '("J" . meow-next-expand)
   '("k" . meow-prev)
   '("K" . meow-prev-expand)
   '("l" . meow-right)
   '("L" . meow-right-expand)
   '("m" . meow-join)
   '("n" . meow-search)
   '("O" . meow-to-block)
   '("p" . meow-yank)
   '("P" . meow-yank-pop)
   '("q" . meow-quit)
   '("Q" . meow-goto-line)
   '("r" . meow-replace)
   '("R" . meow-swap-grab)
   '("s" . meow-kill)
   '("t" . meow-till)
   '("u" . meow-undo)
   '("U" . meow-undo-in-selection)
   '("v" . meow-visit)
   '("w" . meow-mark-word)
   '("W" . meow-mark-symbol)
   '("x" . meow-line)
   '("X" . meow-goto-line)
   '("y" . meow-save)
   '("Y" . meow-sync-grab)
   '("z" . meow-pop-selection)
   '("'" . repeat)
   '("<escape>" . ignore)
   ;; documentation
   '("?" . "C-c D"))
  (meow-global-mode 1)
  
  (use-package meow-tree-sitter
    :init
    (meow-tree-sitter-register-defaults)
    (meow-normal-define-key
     '("o" . meow-tree-sitter-node))))

(use-package nerd-icons
  :config
  (setq nerd-icons-extension-icon-alist
        `(("tmpl" nerd-icons-devicon "nf-dev-html5" :face nerd-icons-lyellow)
          ("asd" nerd-icons-sucicon "nf-custom-common_lisp" :face nerd-icons-lorange)
          ("envrc" nerd-icons-faicon "nf-fa-cogs" :face nerd-icons-lred)
          ("edn" nerd-icons-devicon "nf-dev-clojure" :face nerd-icons-purple)
          ("lisp" nerd-icons-sucicon "nf-custom-common_lisp" :face nerd-icons-lorange)
          ("fasl" nerd-icons-octicon "nf-oct-file_binary" :face nerd-icons-dsilver)
          ,@nerd-icons-extension-icon-alist)))

(use-package nerd-icons-ibuffer
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode))

;; Group ibuffer's list by project
(use-package ibuffer-project
  :hook (ibuffer . (lambda ()
                     "Group ibuffer's list by project."
                     (setq ibuffer-filter-groups (ibuffer-project-generate-filter-groups))
                     (unless (eq ibuffer-sorting-mode 'project-file-relative)
                       (ibuffer-do-sort-by-project-file-relative))))
  :init (setq ibuffer-project-use-cache t))

;; treesit
(use-package treesit
  :ensure nil
  :if (and (fboundp 'treesit-available-p) (treesit-available-p))
  :custom
  (treesit-enabled-modes nil)
  (treesit-auto-install-grammar 'ask)
  :init
  (add-to-list 'treesit-language-source-alist
               '(nix "https://github.com/nix-community/tree-sitter-nix"))
  (dolist (remap '((sh-mode         . bash-ts-mode)
                   (python-mode     . python-ts-mode)
                   (javascript-mode . js-ts-mode)
                   (js-mode         . js-ts-mode)
                   (java-mode       . java-ts-mode)
                   (conf-toml-mode  . toml-ts-mode)
                   (yaml-mode       . yaml-ts-mode)
                   (typescript-mode . typescript-ts-mode)
                   (dockerfile-mode . dockerfile-ts-mode)))
    (add-to-list 'major-mode-remap-alist remap)))

;; Environment
(use-package exec-path-from-shell
  :custom
  (exec-path-from-shell-variables '("PATH" "MANPATH"
                                    "EGLOT_JAVA_JAVA_PROGRAM" "EMACS_AUTOFORMAT" "EMACS_GPTEL_COPILOT"
                                    "SSH_AUTH_SOCK" "SSH_AGENT_PID" "GPG_AGENT_INFO" "LANG" "LC_CTYPE"))
  :init
  (exec-path-from-shell-initialize)
  ;; CLI tools installed by Mise
  (let ((shims (expand-file-name "~/.local/share/mise/shims")))
    (when (file-directory-p shims)
      (setenv "PATH" (concat shims path-separator (getenv "PATH")))
      (push shims exec-path))))

(use-package mode-line-bell
  :hook (after-init . mode-line-bell-mode))

(use-package ws-butler
  :pin nongnu
  :custom
  (ws-butler-keep-whitespace-before-point nil)
  (ws-butler-convert-leading-tabs-or-spaces t)
  :hook ((prog-mode
          markdown-mode
          org-mode
          yaml-mode) . ws-butler-mode))

(use-package so-long
  :hook (after-init . global-so-long-mode))

;; for emacs profiling
(use-package esup
  :commands (esup)
  :config
  (setq esup-depth 0))

(use-package fancy-compilation
  :commands (fancy-compilation-mode)
  :custom
  (fancy-compilation-override-colors nil)
  (fancy-compilation-quiet-prelude nil)
  :init
  (with-eval-after-load 'compile
    (fancy-compilation-mode)))

(use-package treemacs
  :commands (treemacs-follow-mode
             treemacs-filewatch-mode
             treemacs-git-mode)
  :custom
  (treemacs-read-string-input 'from-minibuffer)
  (treemacs-git-mode 'deferred)
  (treemacs-collapse-dirs 7)
  (treemacs-deferred-git-apply-delay 1)
  (treemacs-move-files-by-mouse-dragging nil)
  :custom-face
  (cfrs-border-color ((t (:inherit posframe-border))))
  :bind
  (:map global-map
        ("M-0"       . treemacs-select-window)
        ("C-x t 1"   . treemacs-delete-other-windows)
        ("<f9>"      . treemacs)
        ("C-x t d"   . treemacs-select-directory)
        ("C-x t B"   . treemacs-bookmark)
        ("C-x t C-t" . treemacs-find-file)
        ("C-x t M-t" . treemacs-find-tag))
  :config
  (treemacs-follow-mode t)
  (treemacs-filewatch-mode t)

  (pcase (cons (not (null (executable-find "git")))
               (not (null (executable-find "python3"))))
    (`(t . t)
     (treemacs-git-mode 'deferred))
    (`(t . _)
     (treemacs-git-mode 'simple)))

  (use-package treemacs-nerd-icons
    :demand t
    :custom-face
    (treemacs-nerd-icons-root-face ((t (:inherit nerd-icons-dsilver :height 1.3))))
    (treemacs-nerd-icons-file-face ((t (:inherit nerd-icons-dsilver))))
    :config (treemacs-load-theme "nerd-icons"))

  (use-package treemacs-magit
    :demand t))

(use-package nerd-icons-dired
  :custom-face
  (nerd-icons-dired-dir-face ((t (:inherit nerd-icons-dsilver :foreground unspecified))))
  :hook (dired-mode . nerd-icons-dired-mode))

(use-package dired-quick-sort
  :init
  (with-eval-after-load 'dired
    (dired-quick-sort-setup)))

(use-package trashed
  :commands (trashed)
  :config
  (setq trashed-action-confirmer 'y-or-n-p)
  (setq trashed-use-header-line t)
  (setq trashed-sort-key '("Date deleted" . t))
  (setq trashed-date-format "%Y-%m-%d %H:%M:%S"))

(use-package diredfl
  :hook (dired-mode . diredfl-mode))

(use-package ace-window
  :hook ((after-init server-after-make-frame) . (lambda ()
                                                  "Display transient in child frames when available."
                                                  (when (and (fboundp 'posframe-workable-p)
                                                             (fboundp 'ace-window-posframe-mode)
                                                             (posframe-workable-p))
                                                    (ace-window-posframe-mode 1))))
  :bind (("M-o" . ace-window)))

(use-package which-key
  :hook (after-init . which-key-mode))

(use-package vundo
  :bind (("C-c v" . vundo)))

(use-package git-modes)

(use-package magit
  :custom
  (magit-log-margin '(t "%D" magit-log-margin-width t 18))
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-diff-refine-hunk t)
  :bind
  ("C-x g" . magit-status)
  :config
  (magit-add-section-hook 'magit-status-sections-hook
                          #'magit-insert-worktrees
                          nil t))

(with-eval-after-load 'project
  (define-key project-prefix-map "m" #'magit-project-status)
  (add-to-list 'project-switch-commands '(magit-project-status "Magit") t))

(use-package diff-hl
  :custom
  (diff-hl-draw-borders nil)
  (diff-hl-update-async 'thread)
  :hook ((after-init . global-diff-hl-mode)
         (after-init . global-diff-hl-show-hunk-mouse-mode)
         (dired-mode . diff-hl-dired-mode))
  :config
  ;; (diff-hl-flydiff-mode 1) ; to slow
  (setq-default fringes-outside-margins t)
  (with-eval-after-load 'magit
    (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh)))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion))))
  (completion-pcm-leading-wildcard t))

;; Enable vertico

(use-package vertico
  :hook (after-init . vertico-mode))

(use-package vertico-sort
  :ensure nil)

(use-package nerd-icons-completion
  :hook (vertico-mode . nerd-icons-completion-mode))

(use-package marginalia
  :hook (after-init . marginalia-mode))

;; Configure directory extension.
(use-package vertico-directory
  :after vertico
  :ensure nil ;; part of vertico
  ;; More convenient directory navigation commands
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  ;; Tidy shadowed file names
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package vertico-repeat
  :after vertico
  :ensure nil ;; part of vertico
  :bind ("<f6>" . vertico-repeat)
  :hook (minibuffer-setup . vertico-repeat-save))

(use-package vertico-multiform
  :after vertico
  :ensure nil ;; part of vertico
  :hook (vertico-mode . vertico-multiform-mode)
  :config
  (add-to-list 'vertico-multiform-categories
               '(jinx grid (vertico-grid-annotate . 20) (vertico-count . 4))))

(use-package super-save
  :hook (after-init . super-save-mode))

;; Example configuration for Consult
(use-package consult
  ;; Replace bindings. Lazily loaded due by `use-package'.
  :bind (;; C-c bindings (mode-specific-map)
         ("C-c h" . consult-history)
         ("C-c m" . consult-mode-command)
         ("C-c i" . consult-imenu)
         ;; ("C-c k" . consult-kmacro) ; conflict with meow
         ;; C-x bindings (ctl-x-map)
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings (goto-map)
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings (search-map)
         ("C-s" . consult-line)
         ("M-s d" . consult-find)
         ("M-s D" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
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

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)
  )


(use-package embark
  :bind (("C-." . embark-act)
         ("C-;" . embark-dwim)
         :map minibuffer-local-map
         ("C-c C-c" . embark-collect)
         ("C-c C-e" . embark-export)))

;; The `embark-consult' package is glue code to tie together `embark'
;; and `consult'.
(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package wgrep
  :bind (:map grep-mode-map
              ("e" . wgrep-change-to-wgrep-mode)
              ("C-x C-q" . wgrep-change-to-wgrep-mode)
              ("C-c C-c" . wgrep-finish-edit)))

(use-package breadcrumb
  :hook (after-init . breadcrumb-mode))

(use-package smartparens
  :hook ((prog-mode
          cider-repl-mode
          sly-mrepl-mode)
         . smartparens-strict-mode)
  :config
  (require 'smartparens-config)
  (sp-use-smartparens-bindings))

(use-package eldoc
  :hook (prog-mode . eldoc-mode)
  :bind (("C-c d" . eldoc)))

;; Top level so `C-c D' (also meow's `?') is always bound.
(use-package eldoc-box
  :custom
  (eldoc-box-lighter nil)
  (eldoc-box-only-multi-line t)
  (eldoc-box-clear-with-C-g t)
  :bind (("C-c D" . eldoc-box-help-at-point)))

(use-package string-inflection
  :bind ("C-c f" . string-inflection-all-cycle))

(use-package subword
  :hook (prog-mode . subword-mode))

(use-package yasnippet
  :diminish yas-minor-mode
  :hook (after-init . yas-global-mode))

(use-package yasnippet-snippets)

(use-package yasnippet-capf
  :after cape
  :init (add-to-list 'completion-at-point-functions #'yasnippet-capf))

(use-package hl-todo
  :hook ((after-init . global-hl-todo-mode))
  :custom-face
  (hl-todo ((t (:inherit default :height 0.9 :width condensed :weight bold :underline nil :inverse-video t))))
  :init (setq hl-todo-require-punctuation t
              hl-todo-highlight-punctuation ":"))

(use-package anzu
  :bind
  (([remap query-replace] . anzu-query-replace)
   ([remap query-replace-regexp] . anzu-query-replace-regexp))
  :hook
  (after-init . global-anzu-mode))

(use-package envrc
  :if (executable-find "direnv")
  :hook (after-init . envrc-global-mode)
  :bind (:map envrc-mode-map
              ("C-c E" . envrc-command-map)))  ; `C-c d' is `eldoc'

(use-package mistty
  ;; fish config
  ;; if [ "$INSIDE_EMACS" ]
  ;;   alias ee="emacsclient -n"
  ;;   alias dired="emacsclient --eval '(dired-jump)'"
  ;; end
  :bind (("C-c t t" . mistty-in-project)
         ("C-c t T" . mistty)
         :map mistty-prompt-map
         ;; fish: directory history
         ("M-<up>" . mistty-send-key)
         ("M-<down>" . mistty-send-key)
         ("M-<left>" . mistty-send-key)
         ("M-<right>" . mistty-send-key))
  :config
  (with-eval-after-load 'project
    (add-to-list 'project-kill-buffer-conditions '(major-mode . mistty-mode))))

(with-eval-after-load 'project
  (define-key project-prefix-map "t" #'mistty-in-project)
  (add-to-list 'project-switch-commands '(mistty-in-project "MisTTY") t))

(use-package editorconfig
  :init
  (editorconfig-mode 1))

(use-package corfu
  :custom
  (corfu-auto t)
  (corfu-auto-prefix 2)
  (corfu-preview-current nil)
  (corfu-auto-delay 0.2)
  (corfu-popupinfo-delay '(0.4 . 0.2))
  (corfu-cycle t)
  (corfu-on-exact-match nil)
  (corfu-preselect 'valid)
  :custom-face
  (corfu-border ((t (:inherit region :background unspecified))))
  :bind
  (:map corfu-map
        ("TAB" . corfu-next)
        ([tab] . corfu-next)
        ("S-TAB" . corfu-previous)
        ([backtab] . corfu-previous))
  :hook ((after-init . global-corfu-mode)
         (global-corfu-mode . corfu-popupinfo-mode)
         (global-corfu-mode . corfu-history-mode)))

(use-package nerd-icons-corfu
  :after corfu
  :init (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package cape
  :commands (cape-file cape-elisp-block cape-keyword)
  :autoload (cape-wrap-noninterruptible cape-wrap-nonexclusive cape-wrap-buster)
  :autoload (cape-wrap-silent cape-wrap-purify)
  :init
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-elisp-block)
  (add-to-list 'completion-at-point-functions #'cape-keyword)

  (advice-add 'comint-completion-at-point :around #'cape-wrap-nonexclusive)
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster)
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-nonexclusive)
  (advice-add 'pcomplete-completions-at-point :around #'cape-wrap-nonexclusive))

;; spell checking
(use-package jinx
  :if (executable-find "enchant-2")
  :hook (emacs-startup . global-jinx-mode)
  :bind (("M-$" . jinx-correct)
         ("C-M-$" . jinx-languages)))

(use-package dumb-jump
  :init
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

;; Org
(use-package org
  :hook
  ((org-mode . visual-line-mode)
   (org-mode . variable-pitch-mode)
   (org-babel-after-execute . org-redisplay-inline-images))
  :config
  (set-face-attribute 'org-meta-line nil :inherit 'fixed-pitch)
  (set-face-attribute 'org-document-info-keyword nil :inherit 'fixed-pitch)

  (add-to-list 'org-src-lang-modes '("gherkin" . feature))

  (defvar beetleman--org-babel-languages
    '((emacs-lisp . t)
      (python     . t)
      (shell      . t))
    "Alist of Org Babel languages to load.")

  (defvar beetleman--org-babel-trusted-languages
    '("mermaid")
    "Org Babel languages evaluated without confirmation.")

  (use-package ob-mermaid
    :init (cl-pushnew '(mermaid . t) beetleman--org-babel-languages :test #'equal))

  (setopt org-tags-column -80
          org-log-done 'time
          org-catch-invisible-edits 'smart
          org-startup-indented t
          org-hide-block-startup t
          org-ellipsis (if (char-displayable-p ?⏷) "⏷" nil)
          org-pretty-entities nil
          org-hide-emphasis-markers t

          org-src-fontify-natively t
          org-src-tab-acts-natively t
          org-confirm-babel-evaluate (lambda (lang _body)
                                       (not (member lang beetleman--org-babel-trusted-languages))))

  (org-babel-do-load-languages 'org-babel-load-languages
                               beetleman--org-babel-languages))

(use-package org-superstar
  :hook (org-mode . org-superstar-mode))

(use-package denote
  :hook (dired-mode . denote-dired-mode)
  :bind
  ( :map global-map
    ("C-c n n" . denote)
    ("C-c n d" . denote-dired)
    ("C-c n G" . denote-grep)
    ("C-c n r" . denote-rename-file)
    ("C-c n R" . denote-rename-file-using-front-matter)
    ("C-c n l" . denote-link)
    ("C-c n L" . denote-add-links)
    ("C-c n b" . denote-backlinks)
    ("C-c n q c" . denote-query-contents-link)
    ("C-c n q f" . denote-query-filenames-link)
    :map dired-mode-map
    ("C-c C-d C-i" . denote-dired-link-marked-notes)
    ("C-c C-d C-r" . denote-dired-rename-files)
    ("C-c C-d C-k" . denote-dired-rename-marked-files-with-keywords)
    ("C-c C-d C-R" . denote-dired-rename-marked-files-using-front-matter))
  :config
  ;; Remember to check the doc string of each of those variables.
  (setq denote-directory (expand-file-name "~/Documents/notes/"))
  (setq denote-save-buffers nil)
  (setq denote-known-keywords '("emacs" "work" "vertex" "people" "clojure" "js" "bash" "go" "python" "linux" "macos" "goat" "home" "project" "ticket"))
  (setq denote-infer-keywords t)
  (setq denote-sort-keywords t)
  (setq denote-prompts '(title keywords))
  (setq denote-excluded-directories-regexp nil)
  (setq denote-keywords-to-not-infer-regexp nil)
  (setq denote-rename-confirmations '(rewrite-front-matter modify-file-name))

  ;; Pick dates, where relevant, with Org's advanced interface:
  (setq denote-date-prompt-use-org-read-date t)

  ;; Automatically rename Denote buffers using the `denote-rename-buffer-format'.
  (denote-rename-buffer-mode 1))

(use-package consult-notes
  :commands (consult-notes
             consult-notes-search-in-all-notes)
  :bind
  (("C-c n f" . consult-notes)
   ("C-c n g" . consult-notes-search-in-all-notes))

  :config
  (consult-notes-denote-mode)
  (setq consult-notes-denote-files-function (lambda () (denote-directory-files nil t t))))

;; Languages

(use-package csv-mode
  :hook ((csv-mode . csv-align-mode)
         (csv-mode . csv-guess-set-separator)))

(use-package yaml-mode)

(use-package dockerfile-mode)
(use-package php-mode)
(use-package nix-mode)
(use-package kotlin-mode)
(use-package lua-mode)
(use-package gherkin-mode)
(use-package elixir-ts-mode)
(use-package erlang)

;; groovy / gradle

(use-package groovy-mode
  :mode (("\\.gradle?$" . groovy-mode)
         ("\\.groovy?$" . groovy-mode)))

;; OCaml

(defun beetleman--opam-env ()
  "Import the opam environment the first time an OCaml mode loads."
  (when-let* ((opam (executable-find "opam")))
    (dolist (var (car (read-from-string
                       (shell-command-to-string
                        (concat (shell-quote-argument opam) " env --sexp")))))
      (setenv (car var) (cadr var)))
    (setq exec-path (append (parse-colon-path (getenv "PATH"))
                            (list exec-directory)))))

(use-package caml
  :config (beetleman--opam-env))

(use-package tuareg
  :mode ("\\.ml[ily]?$" . tuareg-mode)
  :config (beetleman--opam-env))

(use-package merlin
  :custom
  (merlin-completion-with-doc t)
  :bind (:map merlin-mode-map
              ("M-." . merlin-locate)
              ("M-," . merlin-pop-stack)
              ("M-?" . merlin-occurrences)
              ("C-c C-j" . merlin-jump)
              ("C-c i" . merlin-locate-ident)
              ("C-c C-e" . merlin-iedit-occurrences))
  :hook ((tuareg-mode caml-mode) . merlin-mode))

(use-package utop
  :custom
  (utop-edit-command nil)
  :hook
  (tuareg-mode . (lambda ()
                   (setq utop-command "utop -emacs")
                   (utop-minor-mode))))


;; Setup rust

(use-package rust-mode
  :mode (("\\.rs$" . rust-mode)))

;; Setup Golang

(use-package go-mode
  :custom
  (go-ts-mode-indent-offset beetleman--tab-width)
  :config
  (use-package go-dlv)
  (use-package go-fill-struct)
  (use-package go-impl)

  (use-package go-tag
    :bind (:map go-mode-map
                ("C-c c a" . go-tag-add)
                ("C-c c r" . go-tag-remove)
                :map go-ts-mode-map
                ("C-c c a" . go-tag-add)
                ("C-c c r" . go-tag-remove))
    :init (setq go-tag-args (list "-transform" "camelcase")))

  (use-package go-gen-test
    :bind (:map go-mode-map
                ("C-c c g" . go-gen-test-dwim)
                :map go-ts-mode-map
                ("C-c c g" . go-gen-test-dwim)))

  (use-package gotest
    :bind (:map go-mode-map
                ("C-c c f" . go-test-current-file)
                ("C-c c t" . go-test-current-test)
                ("C-c c j" . go-test-current-project)
                ("C-c c b" . go-test-current-benchmark)
                ("C-c c c" . go-test-current-coverage)
                ("C-c c x" . go-run)
                :map go-ts-mode-map
                ("C-c c f" . go-test-current-file)
                ("C-c c t" . go-test-current-test)
                ("C-c c j" . go-test-current-project)
                ("C-c c b" . go-test-current-benchmark)
                ("C-c c c" . go-test-current-coverage)
                ("C-c c x" . go-run))))

;; Setup clojure

(use-package clojure-mode)


(use-package clj-refactor)

(defun portal.api/open ()
  (interactive)
  (cider-nrepl-sync-request:eval
   "(do
(ns dev)
(def portal ((requiring-resolve 'portal.api/open)
{:theme :portal.colors/nord
                            :name (-> (System/getProperty \"user.dir\")
                                      (clojure.string/split #\"/\")
                                      last)}))
(add-tap (requiring-resolve 'portal.api/submit))
)"))

(defun portal.api/clear ()
  (interactive)
  (cider-nrepl-sync-request:eval "(portal.api/clear)"))


(use-package cider
  :hook ((cider-mode . clj-refactor-mode)
         (cider-mode . eldoc-mode))
  :bind (:map clojure-mode-map
              ("<f8>" . #'portal.api/open)
              ("<f7>" . #'portal.api/clear))
  :custom
  (cider-repl-display-help-banner nil)
  (cider-repl-result-prefix ";; => ")
  (clojure-toplevel-inside-comment-form t)
  (cider-repl-history-size 2000)
  (cider-repl-history-file 'per-project)
  (cider-repl-buffer-size-limit nil)
  (cider-download-java-sources t)
  :config
  (cider-auto-test-mode 1))

(use-package cider-eval-sexp-fu)


;; Cucumber and Gherkin Syntax
(use-package feature-mode
  :mode ("\\.feature\\'" . feature-mode))

;; Common Lisp
(use-package sly
  :config
  (sly-symbol-completion-mode -1)
  (setq sly-net-coding-system 'utf-8-unix
        sly-complete-symbol-function 'sly-flex-completions ;;'sly-simple-completions
        sly-lisp-implementations '((qlot ("qlot" "exec" "ros" "-Q" "run")
                                         :coding-system utf-8-unix)
                                   (sbcl ("ros" "-Q" "run")
                                         :coding-system utf-8-unix))))

;; Setup Caddyfile

(use-package caddyfile-mode
  :mode (("Caddyfile\\'" . caddyfile-mode)
         ("caddy\\.conf\\'" . caddyfile-mode)))


;; Setup HCL

(use-package hcl-mode
  :mode ("\\.nomad\\'" . hcl-mode))


;; setup teraform

(use-package terraform-mode
  :mode ("\\.tf\\'" . terraform-mode))


;; Setup markdown

(use-package markdown-mode
  :custom
  (markdown-command
   (format "pandoc --defaults=%s"
           (shell-quote-argument
            (expand-file-name "pandoc/markdown-d2-preview.yaml"
                              user-emacs-directory))))
  :config
  (add-to-list 'markdown-code-lang-modes '("gherkin" . feature-mode)))


;; setup webmode

(use-package web-mode
  :mode (("\\.vue\\'" . web-mode)
         ("\\.html\\'" . web-mode)
         ("\\.htm\\'" . web-mode)
         ("\\.tmpl\\'" . web-mode)
         ("\\.ejs\\'" . web-mode))
  :config
  (setq web-mode-markup-indent-offset 2
        web-mode-css-indent-offset 2
        web-mode-code-indent-offset 2
        web-mode-enable-engine-detection t))

(use-package emmet-mode
  :hook ((web-mode
          css-mode
          css-ts-mode)
         . emmet-mode))

;; fish

(use-package fish-mode
  :preface
  (defun beetleman--format-fish-on-save ()
    (add-hook 'before-save-hook #'fish_indent-before-save nil t))
  :hook
  (fish-mode . beetleman--format-fish-on-save))

;; TS

(use-package typescript-mode)

;; JS

(use-package add-node-modules-path
  :hook (((js-mode
           js-ts-mode
           typescript-mode
           typescript-ts-mode
           tsx-ts-mode
           web-mode) . add-node-modules-path)))

;; json
;; use jsonian instead json-mode because json-mode derived from js-mode
;; and it make eglot to use js/ts lsp server for json if one is active
(use-package jsonian
  :mode ("\\.json\\'" . jsonian-mode))

;; LLM
(use-package eca
  :custom
  (eca-chat-mode-line-format
   '(:trust "  " :workspace-folders :add-workspace-button :remove-workspace-button " " :init-progress "  " :bg-jobs " " :elapsed-time "   " :context-bar :usage))
  (eca-chat-fontify-debounce-interval nil)
  (eca-worktree-mode 'isolated)
  (eca-chat-expandable-block-arrows t)
  (eca-chat-hide-markdown-markup nil)
  :preface
  (defun beetleman--eca-chat-jinx-pre-command ()
    "Disable Jinx when submitting a prompt; re-enable it while typing."
    (when (fboundp 'jinx-mode)
      (cond ((and (bound-and-true-p jinx-mode)
                  (memq this-command '(eca-chat--key-pressed-return
                                       eca-chat-send-prompt-at-chat)))
             (jinx-mode -1))
            ((and (not (bound-and-true-p jinx-mode))
                  (eq this-command 'self-insert-command))
             (jinx-mode 1)))))
  (defun beetleman--eca-chat-jinx-setup ()
    "Toggle Jinx around typing and submitting in `eca-chat-mode'."
    (when (derived-mode-p 'eca-chat-mode)
      (add-hook 'pre-command-hook #'beetleman--eca-chat-jinx-pre-command nil t)))
  :hook (eca-chat-mode . beetleman--eca-chat-jinx-setup)
  :config
  ;; If ~/.config/eca/wrapper is executable, the server is started through it.
  ;; The wrapper is language-agnostic and machine-specific — swap the file per
  ;; machine (bwrap, jai, firejail, ...). Contract it must honour:
  ;;     wrapper [--roots DIR ...] -- COMMAND [ARG ...]
  ;; A documented bash example to copy and adapt: bin/eca-wrapper.example.sh
  (let ((wrapper (expand-file-name "~/.config/eca/wrapper")))
    (if (file-executable-p wrapper)
        (progn
          ;; A sandboxed server's host PID means nothing to the client, and the
          ;; server's parent-process watchdog would shut it down at startup.
          (setq eca-send-process-id nil)
          (setq eca-process-wrapper-function
                (lambda (command roots)
                  (append (list wrapper "--roots")
                          (mapcar #'expand-file-name roots)
                          (list "--")
                          command))))
      (message "eca: %s not found or not executable; launching unwrapped" wrapper))))

(comment
 ;; Not in use right now, but kept here to quickly re-enable without searching through Git history.
 (use-package agent-shell
   :config
   (setq agent-shell-goose-authentication
         (agent-shell-make-goose-authentication :none t)))

 (use-package gptel
   :pin nongnu
   :hook (gptel-mode . gptel-highlight-mode)
   :config
   (when (string= "true" (getenv "EMACS_GPTEL_COPILOT"))
     (setq gptel-model 'claude-sonnet-4.5
           gptel-backend (gptel-make-gh-copilot "Copilot")))
   (setq gptel-default-mode 'org-mode
         gptel-include-tool-results t
         ;;        gptel-confirm-tool-calls t
         gptel-org-branching-context t
         gptel-highlight-methods '(fringe))
   (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "@user\n")
   (setf (alist-get 'org-mode gptel-response-prefix-alist) "@assistant\n")
   (setq gptel-tools
         (list (gptel-make-tool
                :function (lambda (pattern &optional type path limit skip)
                            (let* ((default-directory (if (seq-empty-p path)
                                                          default-directory
                                                        path))
                                   (include-arg (if (seq-empty-p type)
                                                    ""
                                                  (format "-t \"%s\"" type)))
                                   (command (format "rg %s %s ."
                                                    include-arg
                                                    (shell-quote-argument pattern)))
                                   (result (shell-command-to-string command))
                                   (lines (split-string result "\n" t))
                                   (total-lines (length lines))
                                   (skip-count (or skip 0))
                                   (limit-count (or limit 200))
                                   (remaining-after-skip (max 0 (- total-lines skip-count)))
                                   (filtered-lines (seq-take (seq-drop lines skip-count) limit-count))
                                   (shown-lines (length filtered-lines))
                                   (lines-left (max 0 (- remaining-after-skip shown-lines)))
                                   (filtered-result (string-join filtered-lines "\n"))
                                   (info-msg (format "Showing %d lines (skipped: %d, remaining: %d)"
                                                     shown-lines skip-count lines-left)))
                              (if (= total-lines 0)
                                  "No matches found"
                                (if (string-empty-p filtered-result)
                                    (format "No lines to show after skipping %d lines (total matches: %d)"
                                            skip-count total-lines)
                                  (concat filtered-result "\n\n" info-msg)))))
                :name "ripgrep"
                :description "Search for text in file(s) at `path' using regex `pattern' (`ripgrep' based)"
                :args (list '(:name "pattern"
                                    :type string
                                    :description "Regex pattern to search in file contents")
                            '(:name "type"
                                    :type string
                                    :description "File pattern to include in search, accept the same arguments like ripgrep `-t` parameter, eg. `clojure` for clojure")
                            '(:name "path"
                                    :type string
                                    :description "Directory to search in")
                            '(:name "limit"
                                    :type number
                                    :description "limit lines (use with `skip' to paginate results), use 200 lines limit by default")
                            '(:name "skip"
                                    :type number
                                    :description "Skip lines (use with `limit' to paginate results)"))
                :category "filesystem")

               (gptel-make-tool
                :function (lambda (pattern &optional path)
                            (let* ((default-directory (or path default-directory))
                                   (command (format "fd --regex %s ."
                                                    (shell-quote-argument pattern)))
                                   (result (shell-command-to-string command)))
                              (if (string-empty-p result)
                                  "No matches found"
                                result)))
                :name "fd"
                :description "Search for file(s) at `path' using regex `pattern' (`fd' based)"
                :args (list '(:name "pattern"
                                    :type string
                                    :description "Regex pattern to search in file contents")
                            '(:name "path"
                                    :type string
                                    :description "Directory to search in"))
                :category "filesystem")

               (gptel-make-tool
                :function (lambda ()
                            (project-root (project-current)))
                :name "current_project_patch"
                :description "Get path of current project"
                :args (list)
                :category "filesystem")

               (gptel-make-tool
                :function (lambda (filepath)
                            (with-temp-buffer
                              (insert-file-contents (expand-file-name filepath))
                              (buffer-string)))
                :name "read_file"
                :description "Read the contents of a file and return its content as a string."
                :args (list '(:name "filepath"
                                    :type string
                                    :description "Path to the file to read. Supports relative paths and ~."))
                :category "filesystem")

               (gptel-make-tool
                :function (lambda (directory)
                            (mapconcat #'identity
                                       (directory-files directory)
                                       "\n"))
                :name "list_directory"
                :description "List the contents of a given directory. Return file list as string, each directory in new line"
                :args (list '(:name "directory"
                                    :type string
                                    :description "The path to the directory to list"))
                :category "filesystem"))))

 (use-package mcp
   :after gptel
   :hook (gptel-mode . mcp-hub-start-all-server)
   :init
   (require 'gptel-integrations)
   (setq mcp-hub-servers
         `(("ddg-search" .
            ( :command "uvx"
              :args ("duckduckgo-mcp-server")))
           ("playwright" .
            ( :command "npx"
              :args ("@playwright/mcp@latest" "--headless" "--isolated")))
           ("time" .
            ( :command "uvx"
              :args ("mcp-server-time")))
           ("git" .
            ( :command "uvx"
              :args ("mcp-server-git")))
           ("atlassian" .
            ( :command "npx"
              :args ("-y" "mcp-remote"
                     "https://mcp.atlassian.com/v1/mcp"
                     "--transport" "http-first"
                     "--resource" "https://vertexinc.atlassian.net/")))
           ("sequential-thinking" .
            ( :command "uvx"
              :args ("--from" "git+https://github.com/arben-adm/mcp-sequential-thinking"
                     "--with" "portalocker" "mcp-sequential-thinking")))))
   (gptel-mcp-connect '("sequential-thinking" "git" "time")))

 (use-package gptel-quick
   :after embark
   :vc ( :url "https://github.com/karthink/gptel-quick.git"
         :rev :newest)
   :bind (:map embark-general-map
               ("?" . gptel-quick)))

 (use-package gptel-magit
   :custom (gptel-magit-commit-prompt (concat gptel-magit-prompt-zed "
- You should use markdown syntax for fragments of code, names of files, or other parts if it makes sense"))
   :hook (magit-mode . gptel-magit-install)))

;; LSP

(use-package eglot
  :after yasnippet
  :commands (eglot eglot-ensure)
  :hook (((markdown-mode
           dockerfile-mode
           dockerfile-ts-mode
           yaml-mode
           yaml-ts-mode
           clojure-mode
           clojurescript-mode
           typescript-mode
           tsx-ts-mode
           typescript-ts-mode
           js-mode
           js-ts-mode
           python-mode
           python-ts-mode
           lua-mode
           lua-ts-mode
           nxml-mode
           web-mode
           css-mode
           css-ts-mode
           jsonian-mode
           go-mode
           go-ts-mode
           bash-ts-mode
           sh-mode
           elixir-ts-mode)
          . eglot-ensure))
  :bind (("C-c e r" . eglot-rename)
         ("C-c e i" . eglot-code-action-organize-imports)
         ("C-c e e" . eglot-code-action-extract)
         ("C-c e q" . eglot-code-action-quickfix)
         ("C-c e a" . eglot-code-actions)
         ("C-c e f" . eglot-format)
         :map eglot-mode-map
         ("C-M-?" . eglot-find-implementation))
  :custom-face
  (eglot-highlight-symbol-face ((t (:inherit underline :underline t))))
  :init
  (setq eglot-autoshutdown t
        eglot-report-progress t
        eglot-send-changes-idle-time 0.5)
  :config
  (use-package consult-eglot
    :bind (:map eglot-mode-map
                ("C-M-." . consult-eglot-symbols)))

  (defun beetleman--eglot-capf ()
    ;; https://github.com/minad/corfu/wiki#making-a-cape-super-capf-for-eglot
    (setq-local completion-at-point-functions
                ;; Bit of a hack to get Cider and Eglot to play
                (append
                 (when (and (boundp 'cider-mode) cider-mode)
                   (list (cape-capf-super #'cider-complete-at-point)))
                 (list (cape-capf-super #'eglot-completion-at-point)
                       #'cape-file
                       #'cape-keyword))))
  (add-hook 'eglot-managed-mode-hook #'beetleman--eglot-capf)

  ;; clojure-lsp server statistics
  (defun clojure-lsp-server-info ()
    (interactive)
    (if-let* ((server (eglot-current-server)))
        (let* ((info (jsonrpc-request server :clojure/serverInfo/raw nil))
               (buffer (get-buffer-create "*clojure-lsp server info*")))
          (with-current-buffer buffer
            (erase-buffer)
            (insert (json-encode info))
            (jsonian-mode)
            (json-pretty-print-buffer)
            (goto-char (point-min))
            (view-mode 1))
          (pop-to-buffer buffer))
      (message "No Eglot server running")))

  ;; disable semantic tokens
  (setopt eglot-ignored-server-capabilities '(:semanticTokensProvider)
          eglot-connect-timeout 3000             ; seconds (50 min)
          eglot-sync-connect 60
          eglot-code-action-indications nil      ; disable action indicator
          eglot-events-buffer-config '(:size 0 :format full))

  (defun beetleman--json-schemas ()
    "Return the :schemas vector from data/catalog.json, or nil if missing."
    (let ((catalog (expand-file-name "data/catalog.json" user-emacs-directory)))
      (when (file-readable-p catalog)
        (with-temp-buffer
          (insert-file-contents catalog)
          (plist-get (json-parse-buffer :object-type 'plist :array-type 'array)
                     :schemas)))))

  (let ((json-schemas (beetleman--json-schemas)))
    (setq-default eglot-workspace-configuration
                  `(:gopls
                    (:staticcheck t
                                  :usePlaceholders t)
                    ;; https://github.com/microsoft/vscode/blob/main/extensions/json-language-features/server/README.md
                    :json
                    (:validate (:enable t)
                               :schemas ,json-schemas)
                    :yaml (:schemas ,json-schemas))))

  (setf eglot-server-programs
        `(((elixir-mode elixir-ts-mode heex-ts-mode) . ("elixir-ls"))
          ,@eglot-server-programs
          (jsonian-mode . ("vscode-json-language-server" "--stdio" :initializationOptions (:provideFormatter t)))
          (web-mode . ,(eglot-alternatives '(("vscode-html-language-server" "--stdio")
                                             ("html-languageserver" "--stdio"))))
          (nxml-mode . ("java"
                        "-jar"
                        ,(expand-file-name "share/lemminx/org.eclipse.lemminx-uber.jar"
                                           user-emacs-directory))))))
(comment
 (use-package eglot-booster
   :after eglot
   :when (executable-find "emacs-lsp-booster")
   :demand t
   :vc (:url "https://github.com/jdtsmith/eglot-booster.git"
             :rev :newest)
   :init (eglot-booster-mode 1)))

(use-package dape
  :config
  (defun beetleman--dape-elixir-test-fn (config)
    "Narrow CONFIG to the test file at point, or leave it as the whole suite."
    (let* ((project (dape-cwd))
           (file (buffer-file-name))
           (rel (and file (file-relative-name file project))))
      (if (and rel (string-match-p "_test\\.exs\\'" rel))
          (thread-first config
                        (plist-put :taskArgs (vector rel))
                        (plist-put :requireFiles (vector "test/**/test_helper.exs" rel)))
        config)))
  (let ((elixir '(modes (elixir-ts-mode elixir-mode)
                        ensure dape-ensure-command
                        command "elixir-debug-adapter"
                        :type "elixir"
                        :request "launch"
                        :projectDir dape-cwd)))
    (add-to-list 'dape-configs
                 `(elixir-test ,@elixir
                               :task "test"
                               :startApps t
                               :requireFiles ["test/**/test_helper.exs"
                                              "test/**/*_test.exs"]
                               fn beetleman--dape-elixir-test-fn))
    (add-to-list 'dape-configs
                 `(elixir-mix-run ,@elixir
                                  :task "run"
                                  :taskArgs ["--no-halt"]))
    (add-to-list 'dape-configs
                 `(elixir-phx-server ,@elixir
                                     :task "phx.server")))

  (defun beetleman--java-debug-server (config)
    (let ((server (eglot-current-server)))
      (unless server
        (user-error "No eglot server in %s" (current-buffer)))
      (unless (seq-contains-p (eglot-server-capable
                               :executeCommandProvider :commands)
                              "vscode.java.resolveClasspath")
        (user-error "Jdtls instance does not bundle java-debug"))
      server))

  (defun beetleman--dape-java-attach-fn (config)
    (plist-put config 'port (with-no-warnings
                              (eglot-execute-command
                               (beetleman--java-debug-server config)
                               "vscode.java.startDebugSession" nil))))

  (add-to-list 'dape-configs
               `(jdtls-test-attach
                 modes (java-mode java-ts-mode)
                 ensure beetleman--java-debug-server
                 fn beetleman--dape-java-attach-fn
                 host "localhost"
                 :type "java"
                 :request "attach"
                 :hostName "localhost"
                 ;; JDWP port of the test JVM, as in `eglot-java-debug-jvm-arg'.
                 :port 8000)))

(use-package jarchive
  :after eglot
  :config
  (jarchive-setup))

(use-package eglot-java
  :custom
  (eglot-java-eclipse-jdt-args '("-Xmx4G"
                                 "--add-modules=ALL-SYSTEM"
                                 "--add-opens"
                                 "java.base/java.util=ALL-UNNAMED"
                                 "--add-opens"
                                 "java.base/java.lang=ALL-UNNAMED"))
  :hook ((java-mode
          java-ts-mode)
         . eglot-java-mode)
  :preface
  (defun beetleman--eglot-java-init-opts (server eglot-java-eclipse-jdt)
    "Custom options that will be merged with any default settings."
    ;; download from https://repo1.maven.org/maven2/com/microsoft/java/com.microsoft.java.debug.plugin/
    `(:bundles
      [,(expand-file-name "share/dape/com.microsoft.java.debug.plugin.jar"
                          user-emacs-directory)]))
  :config
  (setq eglot-java-user-init-opts-fn 'beetleman--eglot-java-init-opts)
  (let ((java-env (getenv "EGLOT_JAVA_JAVA_PROGRAM")))
    (when java-env
      (let ((java-executable (executable-find java-env)))
        (when java-executable
          (setq eglot-java-java-program java-executable))))))

(use-package apheleia
  :hook ((java-mode
          java-ts-mode
          sql-mode
          sql-ts-mode
          clojure-mode
          clojurescript-mode
          web-mode
          emacs-lisp-mode
          sly-mode)
         . apheleia-mode)
  :config
  (push (lambda ()
          (string= "false"
                   (getenv "EMACS_AUTOFORMAT")))
        apheleia-skip-functions))

;; setup modeline
(use-package doom-modeline
  :custom
  (doom-modeline-vcs-max-length 15)
  (doom-modeline-project-detection 'project)
  (doom-modeline-minor-modes t)
  (doom-modeline-buffer-encoding 'nondefault)
  :hook (after-init . doom-modeline-mode)
  :config
  (setq x-underline-at-descent-line t))

(use-package minions
  :hook (doom-modeline-mode . minions-mode))

(use-package hide-mode-line
  :hook (((treemacs-mode
           eshell-mode
           shell-mode
           term-mode
           mistty-mode
           embark-collect-mode
           pdf-annot-list-mode)
          . turn-on-hide-mode-line-mode)
         (dired-mode . (lambda()
                         (and (bound-and-true-p hide-mode-line-mode)
                              (turn-off-hide-mode-line-mode))))))

;; poppler
(use-package popper
  ;; :preface
  ;; (defun beetleman--fit-window-height (win)
  ;;   "Determine the height of popup window WIN by fitting it to the buffer's content."
  ;;   (fit-window-to-buffer
  ;;    win
  ;;    (floor (frame-height) 2)
  ;;    (floor (frame-height) 3)))
  ;; (defun beetleman--popper-display-function (buffer &optional alist)
  ;;   (let ((window (display-buffer-in-direction buffer
  ;;                                              (append alist
  ;;                                                      `(;;(direction . bottom)
  ;;                                                        (direction . down)
  ;;                                                        (window-height . ,#'beetleman--fit-window-height))))))
  ;;     (select-window window)))
  :custom
  (popper-group-function #'popper-group-by-directory)
  (popper-echo-dispatch-actions t)
  ;; (popper-display-function #'beetleman--popper-display-function)
  :bind (:map popper-mode-map
              ("C-`"  . popper-toggle)
              ("C-<tab>" . popper-cycle)
              ("C-~" . popper-toggle-type))
  :hook (emacs-startup . popper-echo-mode)
  :init
  (setq popper-reference-buffers
        '("^\\*eldoc.*\\*$"
          "\\*Compile-Log\\*$"
          "\\*cider-repl.*\\*$"

          comint-mode
          compilation-mode
          help-mode
          helpful-mode
          tabulated-list-mode
          Buffer-menu-mode
          cider-repl-mode
          sly-mrepl-mode
          flymake-diagnostics-buffer-mode
          mistty-mode

          "^\\*.*eshell.*\\*.*$"
          "^\\*.*shell.*\\*.*$"
          "^\\*.*terminal.*\\*.*$"
          "^\\*.*vterm[inal]*.*\\*.*$"))

  (with-eval-after-load 'doom-modeline
    (setq popper-mode-line
          '(:eval (let ((face (if (doom-modeline--active)
                                  'doom-modeline-emphasis
                                'doom-modeline)))
                    (if (and (bound-and-true-p doom-modeline-icon)
                             (bound-and-true-p doom-modeline-mode))
                        (format " %s "
                                (nerd-icons-octicon "nf-oct-pin" :face face))
                      (propertize " POP " 'face face)))))))


;; reset GC
(use-package gcmh
  :hook (emacs-startup . gcmh-mode)
  :init
  (setq gcmh-idle-delay             'auto  ; default is 15s
        gcmh-auto-idle-delay-factor 30
        gcmh-high-cons-threshold    #x3000000)) ; 48mb

;; config changes made through the customize UI will be stored here
(when (file-exists-p custom-file)
  (load custom-file))

;;; init.el ends here
