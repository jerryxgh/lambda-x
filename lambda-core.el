;;; lambda-core.el --- core settings, shared by all other modules -*- lexical-binding: t -*-

;;; Commentary:
;; Core settings, shared by all other modules.

;;; Code:

(require 'lambda-package)
(require 'dired)

(defconst lambda-auto-save-dir (expand-file-name "auto-save-list/"
                                                 user-emacs-directory)
  "This folder stores all the automatically generated save/history-files.")

(make-directory lambda-auto-save-dir t)

(dolist (directory '("packages/non-elpa" "packages/non-elpa/shell-window"))
  (add-to-list 'load-path (expand-file-name directory lambda-package-direcotry)))

(require 'lambda-widget)

;; Import the login-shell environment once, including daemon startup.
(when (eq system-type 'darwin)
  (setq ns-command-modifier 'control
        ns-pop-up-frames nil)
  ;; Batch jobs inherit their caller's environment.
  (unless noninteractive
    (use-package exec-path-from-shell
      :ensure t
      :config
      ;; Zsh reads ~/.zprofile without loading interactive plugins in ~/.zshrc.
      (when (equal (file-name-nondirectory
                    (or exec-path-from-shell-shell-name shell-file-name
                        (getenv "SHELL") ""))
                   "zsh")
        (setq exec-path-from-shell-arguments '("-l")))
      (dolist (name '("GOPATH" "GOBIN"))
        (add-to-list 'exec-path-from-shell-variables name))
      (exec-path-from-shell-initialize)))
  ;; Homebrew can install Emacs.app separately from its matching client.
  ;; exec-directory still points into PREFIX/libexec/emacs/VERSION/ARCH.
  (let ((bin (expand-file-name "../../../../bin" exec-directory)))
    (when (file-executable-p (expand-file-name "emacsclient" bin))
      (add-to-list 'exec-path bin))))

;; Emacs UI about settings =====================================================

;; enable y/n answers
(setq use-short-answers t)

;; diminish keeps the modeline tidy, this package is needed by others, so put
;; this at the beginning -------------------------------------------------------
(use-package diminish
  :ensure t)

(use-package delight
  :ensure t)

;; Load the built-in mode explicitly, including startup without a GUI frame.
(when (require 'tool-bar nil t)
  (tool-bar-mode -1))
(setf (alist-get 'tool-bar-lines default-frame-alist) 0
      (alist-get 'tool-bar-lines initial-frame-alist) 0)
(if (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))

;; disable startup screen
(setq inhibit-startup-screen t)

;; nice scrolling in both keyboard and mouse
(setq mouse-wheel-scroll-amount '(3 ((shift) . 1))
      mouse-wheel-progressive-speed nil
      scroll-step 1
      scroll-preserve-screen-position t
      scroll-margin 0
      scroll-conservatively most-positive-fixnum)

;; resize windows in pixel
(setq window-resize-pixelwise t)

;; mode line settings
(line-number-mode t)
(setq line-number-display-limit-width 1000000000)
(column-number-mode t)
(size-indication-mode t)

;; more useful frame title, that show either a file or a
;; buffer name (if the buffer isn't visiting a file)
(setq frame-title-format
      '("[" invocation-name " lambda-x] - "
        (:eval (if (buffer-file-name)
                   (abbreviate-file-name (buffer-file-name)) "%b"))))

;; show line numbers left side when in prog mode
(add-hook 'prog-mode-hook 'display-line-numbers-mode)
(use-package display-line-numbers
  :ensure nil
  :custom
  (display-line-numbers-grow-only t)
  (display-line-numbers-width-start 100))

;; set language environment ----------------------------------------------------
;; Contrary to what many Emacs users have in their configs, you don't need
;; more than this to make UTF-8 the default coding system:
(set-locale-environment "en_US.UTF-8")
(set-language-environment 'utf-8)
(set-default-coding-systems 'utf-8)
(setq system-time-locale "C") ; Use English date names in Org mode.

;; theme -----------------------------------------------------------------------

(defun lambda-configure-frame (frame)
  "Configure fonts and display parameters for FRAME."
  ;; Completion popups and other child frames must retain their own geometry.
  (unless (frame-parameter frame 'parent-frame)
    (with-selected-frame frame
      (set-frame-parameter frame 'tool-bar-lines 0)
      (if (display-graphic-p frame)
          (progn
            (when (eq system-type 'darwin)
              (set-frame-parameter frame 'ns-appearance 'dark))
            (let* ((override (getenv "LAMBDA_EMACS_FONT"))
                   (size (if (eq system-type 'darwin) 14.0 11.0))
                   (family (pcase system-type
                             ('darwin "Menlo")
                             ('gnu/linux "Source Code Pro")
                             (_ "Consolas")))
                   (font (if override
                             (font-spec :name override)
                           (font-spec :family family :size size))))
              ;; Keep the original point size even if the preferred font is absent.
              (unless override
                (set-face-attribute 'default frame :height (round (* size 10))))
              (when (find-font font frame)
                (set-frame-font font nil (list frame) t)))
            (when (fboundp 'set-fontset-font)
              (let ((family (if (eq system-type 'darwin)
				"PingFang SC" "Noto Sans CJK SC")))
		(when (find-font (font-spec :family family) frame)
                  (set-fontset-font t 'han (font-spec :family family) frame))))
            (unless (frame-parameter frame 'fullscreen)
              (set-frame-parameter frame 'fullscreen 'maximized)))
        (set-frame-parameter frame 'menu-bar-lines 0)))))

(add-hook 'after-make-frame-functions #'lambda-configure-frame)

(defun lambda-load-theme (theme)
  "Load THEME and configure existing frames."
  ;; Preserve the original vertical spacing and line height.
  (setq-default default-text-properties '(line-spacing 3 line-height 18))
  (load-theme theme t)
  (dolist (frame (frame-list))
    (lambda-configure-frame frame)))

;; (use-package spacemacs-theme
;;   :config (lambda-load-theme 'spacemacs-dark))

;; (use-package solarized-theme
;;   :ensure
;;   :config
;;   (lambda-load-theme 'solarized-dark)
;;   )

;; highlight current line
(global-hl-line-mode t)

(use-package zenburn-theme
  :ensure t
  :config
  ;; use variable-pitch fonts for some headings and titles
  (setq zenburn-use-variable-pitch t)
  ;; scale headings in org-mode
  (setq zenburn-scale-org-headlines t)
  ;; scale headings in outline-mode
  (setq zenburn-scale-outline-headlines t)
  (lambda-load-theme 'zenburn))

;; winum
(defun window-numbering-install-mode-line (&optional _position)
  "Do nothing, the display is handled by the spaceline(powerline).
The optional position argument is intentionally ignored.")

(use-package winum
  :ensure t
  :custom
  ;; do not show winum in mode line, let spaceline do it
  (winum-format "")
  :config
  (winum-set-keymap-prefix (kbd "C-w"))
  (winum-mode))

;; mode line theme -------------------------------------------------------------
(use-package powerline
  :ensure t
  :custom
  (powerline-height 23))

(use-package spaceline
  :ensure t
  :config
  (setq spaceline-window-numbers-unicode t
        spaceline-workspace-numbers-unicode t
        powerline-default-separator 'bar
        ;; different color for different evil state in modeline
        spaceline-highlight-face-func 'spaceline-highlight-face-evil-state)
  ;; (spaceline-spacemacs-theme '(buffer-encoding process))
  ;; this require is for spaceline-spacemacs-theme on the first installation of spaceline
  (require 'spaceline-config)
  (spaceline-spacemacs-theme)
  ;; (spaceline-helm-mode)
  (redisplay))

;;; which-key --------------------------------------------------------------------
;; optional if you want which-key integration
(use-package which-key
  :ensure nil
  :delight which-key-mode
  :config
  ;; Allow C-h to trigger which-key before it is done automatically
  (setq which-key-show-early-on-C-h t)
  ;; make sure which-key doesn't show normally but refreshes quickly after it is
  ;; triggered.
  (setq which-key-idle-delay 10000)
  (setq which-key-idle-secondary-delay 0.05)
  (which-key-mode)
  (which-key-setup-side-window-bottom))

;; inhibit annoying warning sound
(setq ring-bell-function 'ignore)

(mouse-avoidance-mode 'none)
;; (show-paren-mode -1)
;; (setq show-paren-style 'mixed)
;; (set-background-color "#CCE8CF")

(setq-default indicate-buffer-boundaries '((top . left) (t . right))
              indicate-empty-lines t)

;; use minibuffer instead of dialog to ask questions
(setq use-dialog-box nil)

;; for woman
(setq woman-fill-frame t)

;; Emacs UI about settings end here ===========================================

;; editor settings ============================================================
;; confirm when quit emacs
(use-package files
  :ensure nil
  :custom
  (confirm-kill-emacs 'y-or-n-p))

;; auto insert newline at end of file if it has none
(setq-default require-final-newline nil)

;; Backups stay disabled; keep crash-recovery autosaves out of system temp.
(defconst lambda-auto-save-files-dir
  (expand-file-name "files/" lambda-auto-save-dir)
  "Directory for buffer autosaves.")
(make-directory lambda-auto-save-files-dir t)
(setq auto-save-file-name-transforms
      `((".*" ,lambda-auto-save-files-dir t)))

;; revert buffers automatically when underlying files are changed externally
(global-auto-revert-mode 1)
(diminish 'auto-revert-mode)
(electric-indent-mode 1)

;; hippie expand is dabbrev expand on steroids
(use-package hippie-exp
  :ensure nil
  :custom
  (hippie-expand-try-functions-list '(try-expand-dabbrev
                                      try-expand-dabbrev-all-buffers
                                      try-expand-dabbrev-from-kill
                                      try-complete-file-name-partially
                                      try-complete-file-name
                                      try-expand-all-abbrevs
                                      try-expand-list
                                      try-expand-line
                                      try-complete-lisp-symbol-partially
                                      try-complete-lisp-symbol)))

;; abbrev-mode settings
(setq abbrev-file-name (expand-file-name "abbrev_defs" lambda-auto-save-dir))
(setq-default abbrev-mode t)
(diminish 'abbrev-mode)
(if (file-exists-p abbrev-file-name)
    (quietly-read-abbrev-file))

;; smartparens -----------------------------------------------------------------
(use-package smartparens
  :ensure t
  :custom
  (sp-autoskip-closing-pair 'always)
  (sp-base-key-bindings 'sp)
  (sp-override-key-bindings
     '(("C-S-<left>" . sp-backward-slurp-sexp)
       ("C-S-<right>" . sp-backward-barf-sexp)
       ("M-<delete>" . nil)
       ("M-<backspace>" . nil)
       ))
  :config
  (smartparens-global-mode t)
  ;; Strict structural editing is useful in Lisp, but intrusive elsewhere.
  (dolist (hook '(emacs-lisp-mode-hook lisp-mode-hook scheme-mode-hook))
    (add-hook hook #'smartparens-strict-mode))
  (show-smartparens-global-mode t)
  (diminish 'smartparens-mode)
   ;; load default config
  (require 'smartparens-config))

;; uniquify --- easy to distinguish same name buffers
(require 'uniquify)
(setq uniquify-buffer-name-style 'post-forward-angle-brackets)
(setq uniquify-after-kill-buffer-flag t)
(setq uniquify-ignore-buffers-re "^\\*") ; don't muck with special buffers

;; use shift + arrow keys to switch between visible buffers
(use-package windmove
  :ensure nil
  :custom
  (windmove-allow-all-windows t)
  :config
  (require 'windmove)
  (windmove-default-keybindings))

;;; imenu
(set-default 'imenu-auto-rescan t)

;; flyspell
(if (eq system-type 'windows-nt)
    (add-to-list 'exec-path "C:/Program Files (x86)/Aspell/bin/"))
(setq ispell-program-name "aspell"
      ispell-extra-args '("--sug-mode=ultra"))
(setq ispell-personal-dictionary (expand-file-name "ispell" lambda-package-direcotry))

;; enable narrowing commands
(put 'narrow-to-region 'disabled nil)
(put 'narrow-to-page 'disabled nil)
(put 'narrow-to-defun 'disabled nil)

;; enabled change region case commands
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

;; enable erase-buffer command
(put 'erase-buffer 'disabled nil)

;; dired - reuse current buffer by pressing 'a'
(put 'dired-find-alternate-file 'disabled nil)

;; How to sort directories first in dired: https://emacs.stackexchange.com/questions/29096/how-to-sort-directories-first-in-dired
(require 'ls-lisp)
(setq ls-lisp-dirs-first t
      ls-lisp-use-insert-directory-program nil)

;;; dired-x
(require 'dired-x)
(cond ((eq system-type 'windows-nt)
       (setq dired-listing-switches "-Al"))
      ((eq system-type 'darwin)
       (if (executable-find "gls")
           (progn
             (setq insert-directory-program (executable-find "gls"))
             (setq dired-listing-switches "-Al --group-directories-first"))
         (setq dired-listing-switches "-Al")))
      (t (setq dired-listing-switches "-Al --group-directories-first")))

(use-package dired
  :ensure nil
  :custom
  (dired-dwim-target t))

;;; bookmark -------------------------------------------------------------------
(use-package bookmark
  :ensure nil
  :custom
  (bookmark-default-file (expand-file-name "bookmarks"
                                           lambda-auto-save-dir)))

;; projectile is a project management mode ------------------------------------
(use-package projectile
  :ensure t
  ;; :delight projectile-mode
  :custom
  (projectile-mode-line-function '(lambda () (format " [%s]" (projectile-project-name))))
  (projectile-enable-caching t)
  ;; (projectile-completion-system 'ivy)
  (projectile-file-exists-remote-cache-expire nil)
  (projectile-cache-file (expand-file-name
                          "projectile.cache"
                          lambda-auto-save-dir))
  (projectile-ignored-projects  '("~/"))
  (projectile-known-projects-file (expand-file-name
                                   "projectile-bookmarks.eld"
                                   lambda-auto-save-dir))
  (projectile-ignored-project-function #'lambda-x-under-gvm-directory-p)

  :config
  (defun lambda-projectile-project-files (original-function project-root
                                                             &rest args)
    "Call ORIGINAL-FUNCTION for PROJECT-ROOT with ARGS unless it is ignored."
    (unless (lambda-x-under-gvm-directory-p project-root)
      (apply original-function project-root args)))
  (advice-add 'projectile-project-files
              :around #'lambda-projectile-project-files)

  (define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
  (projectile-mode t))

(defun lambda-x-under-gvm-directory-p (project-root)
  "When PROJECT-ROOT is under ~/.gvm directory, do not add it to projectile."
  (let ((gvm-dir (file-name-as-directory (expand-file-name "~/.gvm")))
        (true-gvm-dir (file-name-as-directory (file-truename "~/.gvm")))
        (project-root-dir (file-name-as-directory (expand-file-name project-root)))
        (true-project-root-dir (file-name-as-directory (file-truename project-root))))

    (or (string-prefix-p gvm-dir project-root-dir)
        (string-prefix-p true-gvm-dir project-root-dir)
        (string-prefix-p gvm-dir true-project-root-dir)
        (string-prefix-p true-gvm-dir true-project-root-dir))))

(use-package ibuffer-projectile
  :ensure t
  :config
  (add-hook 'ibuffer-hook
    (lambda ()
      (ibuffer-projectile-set-filter-groups)
      (unless (eq ibuffer-sorting-mode 'alphabetic)
        (ibuffer-do-sort-by-alphabetic)))))

;; anzu-mode enhances isearch by showing total matches and current match
;; position --------------------------------------------------------------------
(use-package anzu
  :ensure t
  :custom
  (anzu-cons-mode-line-p nil)
  :config
  (global-anzu-mode 1)
  (diminish 'anzu-mode))

(defvar lambda-ediff-window-configuration nil
  "Window configuration before Ediff starts.")

(defun lambda-ediff-save-windows ()
  "Remember the window layout before Ediff changes it."
  (setq lambda-ediff-window-configuration (current-window-configuration)))

(defun lambda-ediff-restore-windows ()
  "Restore the layout after Ediff has cleaned up its windows."
  (when lambda-ediff-window-configuration
    (set-window-configuration lambda-ediff-window-configuration)))

;; Append to Ediff's default cleanup hooks after they have been initialized.
(with-eval-after-load 'ediff
  (setq ediff-window-setup-function 'ediff-setup-windows-plain)
  (add-hook 'ediff-before-setup-hook #'lambda-ediff-save-windows)
  (add-hook 'ediff-quit-hook #'lambda-ediff-restore-windows t)
  (add-hook 'ediff-suspend-hook #'lambda-ediff-restore-windows t))

;; clean up obsolete buffers automatically
(require 'midnight)
(setq midnight-period 7200) ;; (eq (* 2 60 60) "2 hours")

;; saner regex syntax
(setq reb-re-syntax 'string)

(setq compilation-ask-about-save nil  ; Just save before compiling
      ;; just kill old compile processes before starting the new one
      compilation-always-kill t
      ;; automatically scroll to first error
      compilation-scroll-output 'first-error)

;; Wrap long lines visually, including in narrow side-by-side Ediff windows.
(setq-default truncate-lines nil
              truncate-partial-width-windows nil)
(setq-default indent-tabs-mode nil)
;; set text-mode as the default major mode, instead of fundamental-mode
(setq-default major-mode 'text-mode)

;; enable winner-mode to manage window configurations
(winner-mode 1)

;; editor settings end here ====================================================

;; miscellaneous basic settings ------------------------------------------------
(setq custom-file (expand-file-name "lambda-custom.el" lambda-package-direcotry)
      make-backup-files nil
      resize-mini-windows t
      enable-recursive-minibuffers t
      gc-cons-threshold 20480000)


(diminish 'visual-line-mode)
;; enable to support navigate in camelCase words
(auto-compression-mode t)
(auto-image-file-mode t)

;; enable hs-minor-mode for programming, hide or show code
(add-hook 'prog-mode-hook
          (lambda ()
            (hs-minor-mode t)
            (diminish 'hs-minor-mode)))

(defun lambda-indent-region-or-buffer (start end)
  "Indent the active region from START to END, or the entire buffer."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (indent-region start end))

(global-set-key [remap indent-region] #'lambda-indent-region-or-buffer)

;;; ibuffer
(global-set-key (kbd "C-x C-b") 'ibuffer)
;;(setq ibuffer-never-show-predicates (list "^ ?\\*.*\\*$"))

;;; time-stamp
(setq time-stamp-active t
      time-stamp-warn-inactive t
      time-stamp-format "%:y-%02m-%02d %02H:%02M:%02S %U")
(add-hook 'before-save-hook 'time-stamp)

;;; easypg
(require 'epa)
(require 'epa-file)
(epa-file-enable)
(setq epa-file-encrypt-to nil
      epa-file-select-keys 'silent
      epa-file-cache-passphrase-for-symmetric-encryption t
      epa-file-inhibit-auto-save t)
(setenv "GPG_AGENT_INFO" nil) ; use minibuffer to input passphrase

;; flymake - try best to use built-in package
(use-package flymake
  :ensure nil
  :custom
  (flymake-start-on-save-buffer t)
  (flymake-indicator-type 'auto)
  (flymake-margin-indicator-position 'right-margin)
  :config
  (remove-hook 'flymake-diagnostic-functions 'flymake-proc-legacy-flymake)
  (with-eval-after-load 'prog-mode
    (define-key prog-mode-map (kbd "M-n") #'flymake-goto-next-error)
    (define-key prog-mode-map (kbd "M-p") #'flymake-goto-prev-error)))

(use-package emacs
  :custom
  ;; (mode-require-final-newline nil) ; do't auto insert new line when saving file
  (switch-to-buffer-in-dedicated-window 'pop))

;; sensible undo ---------------------------------------------------------------
(use-package undo-tree
  :ensure t
  :config
  ;; autosave the undo-tree history
  (setq undo-tree-history-directory-alist
        `((".*" . ,temporary-file-directory))
        undo-tree-auto-save-history nil
        ;; https://github.com/syl20bnr/spacemacs/issues/9903
        undo-tree-enable-undo-in-region nil
        ;; undo-tree-visualizer-timestamps t
        )
  (global-undo-tree-mode 1)
  (diminish 'undo-tree-mode))

;;temp-buffer-browse -----------------------------------------------------------
(use-package temp-buffer-browse
  :ensure t
  :config
  (temp-buffer-browse-mode 1))

;; shell configs ---------------------------------------------------------------

(with-eval-after-load 'shell
  (define-key shell-mode-map (kbd "C-j") #'comint-send-input))

;; close *compilation* buffer when compilation success
;; (add-hook 'compilation-start-hook 'kill-buffer-when-shell-command-exit)
;; always insert at the bottom of shell like buffers
(setq comint-scroll-to-bottom-on-input t)
;; (setq shell-cd-regexp "")
;; no duplicates in command history
(setq comint-input-ignoredups t)
(defun lambda-comint-init ()
  "Prevent shell commands from being echoed."
  (setq-local comint-process-echoes t))
(add-hook 'comint-mode-hook 'lambda-comint-init)

;; make a shell script executable automatically on save
(add-hook 'after-save-hook
          'executable-make-buffer-file-executable-if-script-p)
;; .zsh file is shell script too
(add-to-list 'auto-mode-alist '("\\.zsh\\'" . shell-script-mode))

;; term configs ----------------------------------------------------------------
(defun lambda-term-kill-buffer-on-exit (process _event)
  "Kill the terminal buffer when PROCESS exits normally."
  (let ((buffer (process-buffer process)))
    (when (and (eq (process-status process) 'exit)
               (buffer-live-p buffer))
      (kill-buffer buffer))))

(defun lambda-term-install-exit-handler ()
  "Close the terminal buffer after the default sentinel handles exit."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (add-function :after (process-sentinel process)
                  #'lambda-term-kill-buffer-on-exit)))

(with-eval-after-load 'term
  (add-hook 'term-exec-hook #'lambda-term-install-exit-handler))

;; eshell configs --------------------------------------------------------------
(setq eshell-directory-name (expand-file-name
                             "eshell"
                             lambda-auto-save-dir))
;; when input things in eshell, goto the end of the buffer automatically
(setq eshell-scroll-to-bottom-on-input 'this)
(defun lambda-eshell-setup ()
  "Enable documentation and bind input submission in Eshell."
  (eldoc-mode 1)
  (local-set-key (kbd "C-j") #'eshell-send-input))
(add-hook 'eshell-mode-hook #'lambda-eshell-setup)

;; Load saved Custom values from the explicit configuration path.
(load custom-file t)

;;; magit --- use git in emacs--------------------------------------------------
(use-package transient
  :ensure t
  ;; :pin melpa-stable
  :custom
  (auto-revert-buffer-list-filter 'magit-auto-revert-repository-buffer-p)
  (transient-display-buffer-action
   '(display-buffer-below-selected
    (dedicated . t)
    (inhibit-same-window . t)
    (window-parameters (no-other-window . t)))))

(use-package magit
  :ensure t
  ;; :pin melpa-stable
  ;; :bind ("C-c g" . magit-status)
  :custom
  (split-height-threshold 98)                          ; try to split vertically
  (ediff-split-window-function 'split-window-sensibly) ; try to split vertically in ediff
  (magit-refresh-status-buffer nil)
  (magit-ediff-dwim-show-on-hunks t)
  ;; (magit-section-initial-visibility-alist
  ;;  '((stashes . hide)
  ;;    (staged . hide)
  ;;    (unstaged . hide)))
  (magit-bury-buffer-function (lambda (&rest _)
                                (let* ((buf (window-buffer (selected-window)))
                                       (status-buf (magit-get-mode-buffer 'magit-status-mode))
                                       (is-quit-status-buf (eq buf status-buf)))
                                  (magit-mode-quit-window 1)
                                  (if is-quit-status-buf
                                      (mapc #'kill-buffer (magit-mode-get-buffers))))))
  :init
  (use-package with-editor :ensure t)

  :config
  ;; windows support
  (let ((git-executable-windows "C:/Program Files (x86)/Git/bin/git.exe"))
    (when (and (eq system-type 'windows-nt)
               (file-exists-p git-executable-windows))
      (setq magit-git-executable git-executable-windows)
      (setenv "PATH"
              (concat (getenv "PATH") ";c:/Program Files (x86)/Git/bin/"))))

  (defun kill-magit-diff-buffer-in-current-repo (&rest _)
    "Delete the magit-diff buffer related to the current repo"
    (let ((magit-diff-buffer-in-current-repo (magit-get-mode-buffer 'magit-diff-mode)))
      (when (buffer-live-p magit-diff-buffer-in-current-repo)
        (kill-buffer magit-diff-buffer-in-current-repo))))
  ;;
  ;; When 'C-c C-c' or 'C-c C-l' are pressed in the magit commit message buffer,
  ;; delete the magit-diff buffer related to the current repo.
  ;;
  (add-hook 'git-commit-setup-hook
            (lambda ()
              (add-hook 'with-editor-post-finish-hook #'kill-magit-diff-buffer-in-current-repo
                        nil t)
              (add-hook 'with-editor-post-cancel-hook #'kill-magit-diff-buffer-in-current-repo
                        nil t)))
  ;; (remove-hook 'magit-status-sections-hook 'magit-insert-tags-header)
  ;; (remove-hook 'magit-status-sections-hook 'magit-insert-status-headers)
  ;; (remove-hook 'magit-status-sections-hook 'magit-insert-unpushed-to-pushremote)
  ;; (remove-hook 'magit-status-sections-hook 'magit-insert-unpulled-from-pushremote)
  ;; (remove-hook 'magit-status-sections-hook 'magit-insert-unpulled-from-upstream)
  ;; (remove-hook 'magit-status-sections-hook 'magit-insert-unpushed-to-upstream-or-recent)
  )

;;; fill-column ----------------------------------------------------------------
(setq-default fill-column 80)
(add-hook 'prog-mode-hook #'(lambda ()
                              (turn-off-auto-fill)))
;; mode names typically end in "-mode", but for historical reasons
;; auto-fill-mode is named by "auto-fill-function".
(diminish 'auto-fill-function)

;; key-bindings for myself, you can change this to yours -----------------------
(global-set-key (kbd "C-x k") 'kill-current-buffer)

(use-package yasnippet-snippets
  :defer t)

(use-package yasnippet
  :diminish yas-minor-mode
  :config
  (add-to-list 'yas-snippet-dirs
               (expand-file-name "snippets" lambda-package-direcotry))
  (setq yas-snippet-dirs
        (seq-remove (lambda (dir)
                      (and (stringp dir) (not (file-directory-p dir))))
                    yas-snippet-dirs)
        yas-use-menu 'abbreviate)
  (yas-global-mode 1))

(defun lambda-diff-hl-window-margin (window)
  "Reserve one column for Git in WINDOW when it has no left fringe."
  (when (and (zerop (car (window-fringes window)))
             (null (car (window-margins window))))
    (set-window-margins window 1 (cdr (window-margins window)))))

(defun lambda-diff-hl-setup-margins ()
  "Handle both existing windows and new clients showing this buffer."
  (if (not (or (bound-and-true-p diff-hl-mode)
               (bound-and-true-p diff-hl-dired-mode)))
      (remove-hook 'window-buffer-change-functions #'lambda-diff-hl-window-margin t)
    (add-hook 'window-buffer-change-functions #'lambda-diff-hl-window-margin nil t)
    (mapc #'lambda-diff-hl-window-margin (get-buffer-window-list nil nil t))))

(defun lambda-diff-hl-highlight (overlay type shape)
  "Display TYPE and SHAPE per window for a shared Git OVERLAY."
  ;; The default fallback chooses a display when creating the overlay.
  ;; Defer that choice until redisplay, as Flymake does in auto mode.
  (let ((fringe (diff-hl-fringe-spec type shape 'left))
        (margin (alist-get (cons type 'left) (diff-hl-margin-spec-cache)
                           nil nil #'equal)))
    (overlay-put overlay 'before-string
                 (propertize " " 'display
                             `((when (> (car (window-fringes)) 0)
                                 . ,(car (get-text-property 0 'display fringe)))
                               (when (zerop (car (window-fringes)))
                                 . ,(get-text-property 0 'display margin)))))))

(use-package diff-hl
  :demand t
  :hook ((dired-mode . diff-hl-dired-mode-unless-remote)
         (diff-hl-mode . lambda-diff-hl-setup-margins)
         (diff-hl-dired-mode . lambda-diff-hl-setup-margins)
         (magit-pre-refresh . diff-hl-magit-pre-refresh)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (require 'diff-hl-dired)
  (require 'diff-hl-flydiff)
  (require 'diff-hl-margin)
  (setq diff-hl-highlight-function #'lambda-diff-hl-highlight)
  (global-diff-hl-mode 1)
  (diff-hl-flydiff-mode 1))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

;; M-? do not prompt, just use current word
(setq xref-prompt-for-identifier nil)

;; for comment-indent
(setq comment-fill-column 360)
(defun lambda-comment-indent (&rest args)
  "Apply `comment-indent' with ARGS to region lines or the current line."
  (interactive)
  (if (use-region-p)
      (cl-letf (((symbol-function 'execute-kbd-macro)
                 (lambda (&rest _ignore)
                    (interactive)
                    (apply #'comment-indent args))))
        (apply-macro-to-region-lines (region-beginning) (region-end) 'ignore))
    (apply #'comment-indent args)))
(global-set-key (kbd "M-;") 'lambda-comment-indent)

(defun lambda-tmp-buffer ()
  "Create temporary buffer."
  (interactive)
  (let ((buf-name (concat (make-temp-name "scratch-") "." (read-string (concat (propertize "File Format: " 'face '(bold default)))nil nil "json" nil))))
    (switch-to-buffer buf-name)
    (let ((buffer-file-name buf-name))
      (set-auto-mode))))

(use-package gxref
  :commands gxref-xref-backend
  :init
  (add-to-list 'xref-backend-functions #'gxref-xref-backend))

(use-package term/xterm
  :ensure nil ;; when use build-in package, add this to prenvent use-package load package from network
  :custom
  (xterm-max-cut-length 134217728))

(provide 'lambda-core)

;;; lambda-core.el ends here
