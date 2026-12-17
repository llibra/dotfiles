;;;; .emacs - Initialization code of Emacs -*- lexical-binding: t; -*-

;;;; Macros

(defmacro if-windows (then &optional else)
  `(if (eq window-system 'w32)
       ,then ,else))

(defmacro when-windows (&rest body)
  `(if-windows (progn ,@body)))
(put 'when-windows 'lisp-indent-function 0)

(defmacro unless-windows (&rest body)
  `(if-windows nil (progn ,@body)))
(put 'unless-windows 'lisp-indent-function 0)

(defmacro if-x (then &optional else)
  `(if (eq window-system 'x)
       ,then ,else))

(defmacro when-x (&rest body)
  `(if-x (progn ,@body)))
(put 'when-x 'lisp-indent-function 0)

(defmacro if-mac (then &optional else)
  `(if (eq window-system 'ns)
       ,then ,else))

(defmacro when-mac (&rest body)
  `(if-mac (progn ,@body)))
(put 'when-mac 'lisp-indent-function 0)

(defmacro if-wsl (then &optional else)
  `(if (getenv "WSL_INTEROP")
       ,then ,else))

(defmacro when-wsl (&rest body)
  `(if-wsl (progn ,@body)))
(put 'when-wsl 'lisp-indent-function 0)

(defmacro eval-after-load* (file &rest body)
  `(eval-after-load ,file '(progn ,@body)))
(put 'eval-after-load* 'lisp-indent-function 1)

;;;; Functions

(defun set-face-attributes (face frame attrs)
  (let* ((attrs (mapcar (lambda (x) (list (car x) (cdr x))) attrs))
         (attrs (apply 'nconc attrs)))
    (apply 'set-face-attribute face frame attrs)))

(defun true-color-p ()
  (>= (display-color-cells) 16777216))

(defun face-support/true-color-p ()
  (and (featurep 'faces) (true-color-p)))

(defconst tango-colors
  '((butter-1 . "fce94f")
    (butter-2 . "edd400")
    (butter-3 . "c4a000")
    (orange-1 . "fcaf3e")
    (orange-2 . "f57900")
    (orange-3 . "ce5c00")
    (chocolate-1 . "e9b96e")
    (chocolate-2 . "c17d11")
    (chocolate-3 . "8f5902")
    (chameleon-1 . "8ae234")
    (chameleon-2 . "73d216")
    (chameleon-3 . "4e9a06")
    (skyblue-1 . "729fcf")
    (skyblue-2 . "3465a4")
    (skyblue-3 . "204a87")
    (plum-1 . "ad7fa8")
    (plum-2 . "75507b")
    (plum-3 . "5c3566")
    (scarletred-1 . "ef2929")
    (scarletred-2 . "cc0000")
    (scarletred-3 . "a40000")
    (alminium-1 . "eeeeec")
    (alminium-2 . "d3d7cf")
    (alminium-3 . "babdb6")
    (alminium-4 . "888a85")
    (alminium-5 . "555753")
    (alminium-6 . "2e3436")))

(defun tango-color (name)
  (let ((entry (assq name tango-colors)))
    (unless entry (error "%s is unknown color name." name))
    (format "#%s" (cdr entry))))

;;;; Utilities

(defvar alternate-program-table
  (make-hash-table :test 'equal))

(defmacro define-alternate-program (program alt)
  `(puthash ,program ,alt alternate-program-table))

(defun alternate-program (program)
  (gethash program alternate-program-table))

(defadvice start-process (around kludge-for-hard-coding (name buffer program &rest program-args) activate)
  (let* ((alternate (alternate-program program))
         (program (or (if (consp alternate) (car alternate) alternate) program))
         (program-args (if (consp alternate) (append (cdr alternate) program-args) program-args)))
    ad-do-it))

;;;; Languages and encodings

(set-language-environment "Japanese")

(if-windows (progn
              (set-default-coding-systems 'cp932)
              (setq-default buffer-file-coding-system 'utf-8-unix))
            (set-default-coding-systems 'utf-8))

;;;; Variables

(setq inhibit-startup-screen t
      initial-scratch-message nil
      kill-whole-line t
      confirm-kill-emacs 'yes-or-no-p
      image-scaling-factor 1.0
      x-select-enable-clipboard t
      x-select-request-type '(UTF8_STRING text/plain\;charset=utf-8 COMPOUND_TEXT STRING))

(setq-default indent-tabs-mode nil
              tab-width 8
              fill-colmun 80
              line-spacing 0.3
              indicate-empty-lines t)

;;;; Package System

(require 'package nil t)

(when (featurep 'package)
  (setq package-archives
        `(("melpa-stable" . "https://stable.melpa.org/packages/")
          ("melpa" . "https://melpa.org/packages/")
          ,@package-archives)
        package-install-upgrade-built-in t)
  (package-initialize))

;;;; UI

(when window-system
  ;; Font
  (set-face-attribute 'default nil :family "JetBrains Mono" :height 160)

  (let ((fontset (face-attribute 'default :fontset))
        (spec (font-spec :family "Source Han Mono")))
    (set-fontset-font fontset 'latin-jisx0201 spec)
    (set-fontset-font fontset 'katakana-jisx0201 spec)
    (set-fontset-font fontset 'japanese-jisx0208 spec))

  (let* ((ascii-family "Courier Prime")
         (fontset (create-fontset-from-ascii-font ascii-family))
         (spec (font-spec :family "Source Han Serif")))
    (set-fontset-font fontset 'latin-jisx0201 spec)
    (set-fontset-font fontset 'katakana-jisx0201 spec)
    (set-fontset-font fontset 'japanese-jisx0208 spec)
    (set-face-attribute 'fixed-pitch-serif nil :family ascii-family :fontset fontset :height 160))

  (let* ((family "Source Han Sans")
         (fontset (create-fontset-from-ascii-font family))
         (spec (font-spec :family family)))
    (set-fontset-font fontset 'latin-jisx0201 spec)
    (set-fontset-font fontset 'katakana-jisx0201 spec)
    (set-fontset-font fontset 'japanese-jisx0208 spec)
    (set-face-attribute 'variable-pitch nil :family family :weight 'bold :fontset fontset :height 160))

  ;; Frame
  (setq default-frame-alist
        `((fullscreen . maximized)
          (internal-border-width . 10)
          ,@default-frame-alist))

  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (blink-cursor-mode -1))

(menu-bar-mode -1)
(line-number-mode t)
(column-number-mode t)
(add-hook 'prog-mode-hook 'display-line-numbers-mode)

;;;; Fringe

(define-fringe-bitmap 'continuation-left
  [0 24 12 6 3 6 12 24 0]
  nil 8 'center)

(define-fringe-bitmap 'continuation-right
  [0 24 48 96 192 96 48 24 0]
  nil 8 'center)

(define-fringe-bitmap 'empty-line
  [#b10000001
   #b00000011
   #b00000110
   #b00001100
   #b00011000
   #b00110000
   #b01100000
   #b11000000]
  nil 8 '(top t))

(dolist (bitmap '(continuation-left continuation-right empty-line))
  (set-fringe-bitmap-face bitmap 'fringe))

(let ((alist (default-value 'fringe-indicator-alist)))
  (setf (alist-get 'continuation alist)
        '(continuation-left continuation-right)
        (alist-get 'empty-line alist)
        '(empty-line nil)))

;;;; Icon

(use-package nerd-icons :ensure t)

;;;; Mode Line

(use-package moody
  :config
  (moody-replace-mode-line-front-space)
  (moody-replace-mode-line-buffer-identification)
  (moody-replace-vc-mode)
  :ensure t)

;;;; Ansi Color

(eval-after-load* 'ansi-color
  (setq ansi-color-names-vector
        (vector "black"
                (tango-color 'scarletred-1)
                (tango-color 'chameleon-3)
                (tango-color 'butter-1)
                (tango-color 'skyblue-2)
                (tango-color 'plum-1)
                (tango-color 'skyblue-1)
                "white")
        ansi-color-map
        (ansi-color-make-color-map)))

;;;; Key bindings

(global-set-key "\C-h" 'delete-backward-char)

;;;; Awaking functions

;;; Region case conversion
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)

;;; Narrowing
(put 'narrow-to-region 'disabled nil)

;;;; History

(use-package recentf
  :init
  (recentf-mode 1)
  :custom
  (recentf-max-saved-items 20)
  (recentf-auto-cleanup 'never)
  :config
  (run-at-time nil (* 5 60) #'recentf-save-list))

(use-package savehist
  :init
  (savehist-mode))

;;;; Abbrev

(setq save-abbrevs t)

(when (file-exists-p abbrev-file-name)
  (quietly-read-abbrev-file))

;;;; Font lock

(global-font-lock-mode t)

;;;; Dired

(require 'dired-x)

;; h: Enable file size unit.
(setq dired-listing-switches "-alh")

(add-hook 'dired-mode-hook 'dired-omit-mode)

;;;; Diff

(setq diff-switches "-u")

;;;; rainbow-delimiters

(use-package rainbow-delimiters
  :hook
  (prog-mode . rainbow-delimiters-mode)
  :ensure t)

;;;; Theme

(use-package south-theme
  :vc (:url "https://github.com/SophieBosio/south"
       :rev :newest
       :branch "main")
  :config
  (load-theme 'south t))

;;;; Shell

(use-package vterm :ensure t
  :custom
  (vterm-keymap-exceptions '("C-c" "C-x" "C-u" "C-g" "C-l" "M-x" "M-o" "C-y" "M-y")))

;;;; Grep

;; For Cygwin. Prevent addition of NUL as a command line argument for grep.
(when-windows
  (add-hook 'grep-setup-hook
            (lambda ()
              (grep-apply-setting 'grep-use-null-device nil))))

;;;; cygwin-mount.el

(require 'cygwin-mount nil t)

(when (featurep 'cygwin-mount-autoloads)
  (cygwin-mount-activate))

;;;; Evil

(use-package evil :ensure t
  :custom
  (evil-undo-system 'undo-redo)

  ;; For prevent conflict of changing cursor color with SKK.
  (evil-default-cursor t)

  :config
  (evil-set-initial-state 'Info-mode 'emacs)
  (evil-set-initial-state 'special-mode 'emacs)
  (evil-set-initial-state 'vterm-mode 'emacs)
  (evil-set-initial-state 'xref--xref-buffer-mode 'emacs)

  (evil-mode 1))

;;;; Fcitx

(use-package fcitx
  :ensure t
  :after evil
  :custom
  (fcitx-use-dbus 'fcitx5)
  :config
  (fcitx-evil-turn-on))

;;;; Shackle

(use-package shackle :ensure t
  :custom
  (shackle-rules '((magit-status-mode :align left)
                   (xref--xref-buffer-mode :align bottom)))

  :config
  (shackle-mode))

;;;; ace-window

(use-package ace-window :defer t :ensure t)

;;;; avy

(use-package avy :defer t :ensure t
  :custom
  (avy-timeout-seconds 1))

;;;; Completion

(use-package vertico
  :custom
  (vertico-resize t)
  (enable-recursive-minibuffers t)
  (read-extended-command-predicate 'command-completion-default-include-p)
  (minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt))
  :init
  (vertico-mode)
  :hook
  (minibuffer-setup-hook . cursor-intangible-mode)
  :ensure t)

(use-package consult
  :bind (("C-x b" . 'consult-buffer)
         ("C-s". 'consult-line))
  :config
  (setq completion-in-region-function 'consult-completion-in-region)
  :ensure t)

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-category-defaults nil)
  (completion-pcm-leading-wildcard t)
  :ensure t)

;;;; Hydra

(use-package hydra
  :ensure t
  :bind
  ("M-x" . 'hydra-execute/body)
  :config
  (defhydra hydra-flymake (:color blue :hint nil)
    "
_n_: next error   _p_: previous error   _._: error at point
"
    ("n" flymake-goto-next-error)
    ("p" flymake-goto-prev-error)
    ("." display-local-help))

  (defhydra hydra-execute (:color blue :hint nil)
    "
_x_: execute command    _j_: jump to visible text   _w_: select window
_g_: full text search   _m_: magit                  _i_: info
_d_: diagnostics

_C-g_: quit
"
    ("x" execute-extended-command)
    ("j" avy-goto-char-timer)
    ("w" ace-window)
    ("g" consult-ripgrep)
    ("m" magit-status)
    ("i" info)
    ("d" hydra-flymake/body)
    ("C-g" nil)))

;;;; YASnippet

(require 'yasnippet nil t)

(when (featurep 'yasnippet)
  (yas-global-mode 1))

;;;; Git

(setq process-coding-system-alist
      (cons '("git" utf-8 . utf-8) process-coding-system-alist))

(use-package magit :ensure t)

;;;; Flymake

(use-package flymake
  :after nerd-icons
  :init
  (setq flymake-inline-diagnostics nil
        flymake-margin-indicators-string
        `((error
           ,(concat " " (nerd-icons-codicon "nf-cod-error"))
           (:inherit compilation-error :weight normal))
          (warning
           ,(concat " " (nerd-icons-codicon "nf-cod-warning"))
           (:inherit compilation-warning :weight normal))
          (note
           ,(concat " " (nerd-icons-codicon "nf-cod-info"))
           (:inherit compilation-info :weight normal))))
  :custom
  (flymake-indicator-type 'margins)
  (flymake-autoresize-margins nil)
  :hook
  (flymake-mode . (lambda ()
                    (setq-local left-margin-width 3)
                    (set-window-margins (selected-window) left-margin-width right-margin-width))))

;;;; Eglot

(use-package eglot
  :after nerd-icons
  :config
  (setq eglot-code-action-indications '(eldoc-hint nearby))
  (setq eglot-code-action-indicator (nerd-icons-codicon "nf-cod-lightbulb"))
  (set-face-attribute 'eglot-code-action-indicator-face
                      nil :weight 'normal)
  (add-hook 'eglot-managed-mode-hook
            (lambda ()
              (setq-local left-margin-width 3))))

;;;; Nix

(use-package nix-mode
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(nix-mode . ("nil"))))
  :hook
  (nix-mode . eglot-ensure)
  :ensure t)

;;;; C

(add-hook 'c-mode-hook
          (lambda ()
            (c-set-style "bsd")
            (setq c-basic-offset 2)))

;;;; Perl

(let ((perl5lib (getenv "PERL5LIB")))
  (setenv "PERL5LIB" (concat "~/perl5/lib/perl5" perl5lib))
  (setenv "PERL_CPANM_OPT" "--local-lib=~/perl5"))

;;;; PHP

(use-package php-mode :ensure t
  :hook (php-mode . php-enable-psr2-coding-style))

;;;; Ruby

(with-eval-after-load 'ruby-mode
  (add-hook 'ruby-mode-hook
            (lambda ()
              (setq ruby-insert-encoding-magic-comment nil))))

;;;; Emacs Lisp

;;;; Lisp

(setq inferior-lisp-program "sbcl")

(when (featurep 'slime-autoloads)
  (slime-setup '(slime-fancy))

  (add-hook 'lisp-mode-hook 'slime-mode)

  (setq slime-net-coding-system 'utf-8-unix
        slime-lisp-implementations `((sbcl ("sbcl"))
                                     (clisp ("clisp"))))

  (defun slime-space/skk (n)
    (interactive "p")
    (if (and (boundp 'skk-henkan-mode) skk-henkan-mode)
        (skk-insert n)
      (slime-space n)))

  (when (featurep 'skk-autoloads)
    (add-hook 'slime-mode-hook
              (lambda ()
                (define-key slime-mode-map " " 'slime-space/skk)))))

;;;; Scheme

(autoload 'run-scheme "cmuscheme" "Run an inferior Scheme process." t)

(setq scheme-program-name "csi -:c"
      process-coding-system-alist
      `(("fakecygpty" utf-8 . utf-8)
        ("gosh" utf-8 . utf-8)
        ,@process-coding-system-alist))

(put 'receive 'scheme-indent-function 2)
(put 'let1 'scheme-indent-function 2)
(put 'and-let* 'scheme-indent-function 1)
(put 'guard 'scheme-indent-function 1)
(put 'with-error-to-port 'scheme-indent-function 0)
(put 'with-input-from-process 'scheme-indent-function 1)
(put 'with-input-conversion 'scheme-indent-function 1)
(put 'match 'scheme-indent-function 1)
(put 'define-method 'scheme-indent-function 2)

;;; Remote connection

(defvar run-remote-scheme-ssh "fakecygpty"
  "リモート接続に使うSSHコマンド")
(defvar run-remote-scheme-ssh-args "ssh -e none -t"
  "リモート接続に使うSSHコマンドに渡す引数")
(defvar run-remote-scheme-program scheme-program-name
  "リモートで実行するScheme処理系のコマンド")
(defvar run-remote-scheme-default-host "llibra@sigsig"
  "デフォルトで接続するリモートホスト")

(defun run-remote-scheme (host cmd)
  "Run remote scheme process. It doesn't look about not password-less authentication"
  (interactive
   (if current-prefix-arg
       (list (read-string "Hostname: " run-remote-scheme-default-host)
             (read-string "Run Scheme: " run-remote-scheme-program))
     `(,run-remote-scheme-default-host ,run-remote-scheme-program)))
  (let ((scheme-program-name (format "%s %s %s %s"
                                     run-remote-scheme-ssh
                                     run-remote-scheme-ssh-args
                                     host
                                     cmd)))
    (run-scheme scheme-program-name)))

(defun run-remote-scheme-on-other-window (host cmd)
  "Run remote scheme process on other window"
  (interactive
   (if current-prefix-arg
       (list (read-string "Hostname: " run-remote-scheme-default-host)
             (read-string "Run Scheme: " run-remote-scheme-program))
     `(,run-remote-scheme-default-host ,run-remote-scheme-program)))
  (save-excursion (save-window-excursion (run-remote-scheme host cmd)))
  (switch-to-buffer-other-window (get-buffer "*scheme*")))

(defun run-scheme-on-other-window ()
  "Run Scheme process on other window"
  (interactive)
  (switch-to-buffer-other-window
   (get-buffer-create "*scheme*"))
  (run-scheme scheme-program-name))

;;;; OCaml

(use-package envrc
  :hook (after-init . envrc-global-mode)
  :ensure t)

(use-package neocaml
  :hook (neocaml-base-mode . neocaml-repl-minor-mode)
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '((neocaml-mode neocaml-interface-mode) . ("ocamllsp"))))
  :ensure t)

(use-package ocaml-eglot
  :hook
  (neocaml-base-mode . ocaml-eglot-mode)
  (ocaml-eglot-mode . eglot-ensure)
  :ensure t)

;;;; Erlang

(setq erlang-root-dir "C:/Erlang/5.10.4")
(setq load-path (cons (format "%s/lib/tools-2.6.13/emacs" erlang-root-dir) load-path))

(require 'erlang-start nil t)

;;;; Scala

(require 'scala-mode-auto nil t)

;;;; JavaScript

(with-eval-after-load 'js
  (add-hook 'js-mode-hook
            (lambda ()
              (setq js-indent-level 2))))

;;;; web-mode.el

(when (package-installed-p 'web-mode)
  (add-hook 'web-mode-hook
            (lambda ()
              (setq web-mode-markup-indent-offset 2)
              (setq web-mode-css-indent-offset 2)
              (setq web-mode-code-indent-offset 2))))

;;;; SQL

(autoload 'edbi:open-db-viewer "edbi" nil t)

(with-eval-after-load 'sql
  (add-hook 'sql-interactive-mode-hook
            (lambda ()
              (setq truncate-lines t)))

  (if-windows
    (setq sql-mysql-options '("--local-infile" "-C" "-t" "-f" "-n"))
    (setq sql-mysql-options '("--local-infile")))

  (defun sql-get-product (name)
    (let ((connection (assoc 'food-oms sql-connection-alist)))
      (if connection
          (let ((variable (assoc 'sql-product connection)))
            (if variable
                (let ((value (nth 1 (cadr variable))))
                  (if value value sql-product))
              sql-product))
        sql-product)))

  (defun sql-connect* (connection)
    (interactive (list (sql-read-connection "Connection: " nil)))
    (let ((sql-product (sql-get-product connection)))
      (sql-connect connection connection))))

;;;; TRAMP

(require 'tramp)

;;;; Time Stamps

(require 'time-stamp)

(setq time-stamp-line-limit 10
      time-stamp-start "\\Last modified:[ \t]*"
      time-stamp-end "$"
      time-stamp-format "%04y-%02m-%02dT%02H:%02M:%02S+09:00")

(add-hook 'write-file-hooks 'time-stamp)

;;;; nXML

(setq nxml-default-buffer-file-coding-system 'utf-8
      nxml-auto-insert-xml-declaration-flag t
      nxml-slash-auto-complete-flag t
      auto-mode-alist
      `(("\\.xml$" . nxml-mode)
        ("\\.xsl$" . nxml-mode)
        ,@auto-mode-alist))

;;;; Emacsclient

(server-start)

;;;; Browser

(when-wsl
  (use-package browse-url
    :custom
    (browse-url-browser-function #'browse-url-generic)
    (browse-url-generic-program "rundll32.exe")
    (browse-url-generic-args '("url.dll,FileProtocolHandler"))))

;;;; EasyPG

(setq epa-pinentry-mode 'loopback
      epa-file-encrypt-to '("learn.libra@gmail.com"))

;;;; LLM

(use-package gptel
  :config
  (setopt gptel-backend
          `(gptel-gemini "Gemini"
                         :key ,(auth-source-pick-first-password :host "generativelanguage.googleapis.com"
                                                                :user "apikey")
                         :stream t))
  :custom
  (gptel-model 'gemini-flash-latest)
  :defer t
  :ensure t)

(when-wsl
  (defun save-clipboard-image-as-png (file)
    "Save the clipboard image as a PNG in FILE."
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'binary)
            (coding-system-for-write 'binary))
        (unless
            (equal 0
                   (call-process
                    "powershell.exe" nil '(t nil) nil
                    "-NoProfile" "-NonInteractive" "-STA" "-Command"
                    (concat
                     "$ErrorActionPreference = 'Stop'; "
                     "$image = Get-Clipboard -Format Image; "
                     "if ($null -eq $image) { exit 1 }; "
                     "$png = New-Object System.IO.MemoryStream; "
                     "$image.Save($png, [System.Drawing.Imaging.ImageFormat]::Png); "
                     "$png.Position = 0; "
                     "$output = [Console]::OpenStandardOutput(); "
                     "$png.CopyTo($output); "
                     "$output.Flush();")))
          (error "Could not read an image from the clipboard"))
        (write-region (point-min) (point-max) file nil 'silent)))))

(use-package agent-shell
  :ensure t
  :custom
  (agent-shell-inhibit-system-sleep nil)
  (agent-shell-markdown-image-max-width 0.5)
  (agent-shell-session-restore-verbosity 'full)
  (agent-shell-openai-default-model-id "gpt-6.2-sol")
  (agent-shell-openai-default-config-options
   '(("reasoning_effort" . "medium")))
  :config
  (evil-define-key 'insert agent-shell-mode-map (kbd "RET") #'newline)
  (when-wsl
    (add-to-list 'agent-shell-clipboard-image-handlers
                 '((:command . "powershell.exe")
                   (:save . save-clipboard-image-as-png)))))

;;;; Docker

(use-package docker :ensure t)

;;;; Misc

(cd "~")

(load "~/.emacs.d/site.el" t)

;;; Work Around

;;; Custom

(setq custom-file "~/.emacs.d/custom.el")
(load custom-file)
