;;; init.el --- Modern Emacs Configuration for macOS, Spring Boot, and Next.js Development -*- lexical-binding: t; -*-

;;; Commentary:
;; This is a professional-grade, modern, and clean Emacs configuration designed for macOS.
;; It features:
;; - Theme: Catppuccin Mocha (beautiful, modern aesthetic)
;; - UI: Doom Modeline, Nerd Icons, minimalist workspace (no toolbars/scrollbars)
;; - Completion: Vertico, Marginalia, Orderless, Consult, and Company (in-buffer completion)
;; - Keybindings: Optimized for macOS (Command as Meta, Option as native Alt/Opt for special characters)
;; - Formatting: Apheleia (manual asynchronous formatting using project tools)
;; - Git: Magit (industry standard git interface)
;; - Project: Projectile & Treemacs (visual sidebar and project management)
;; - Terminal: Vterm (blazing-fast native terminal emulator)
;; - Frontend: Next.js (TypeScript, React, TSX, HTML, CSS, Tailwind CSS)
;; - Backend: Spring Boot (Java, Maven/Gradle, automatic Eclipse JDTLS, Lombok, DAP debugger)

;;; Code:

;; =============================================================================
;; 1. PACKAGE SYSTEM BOOTSTRAP
;; =============================================================================

;; Initialize package.el and configure repositories (MELPA, GNU, Non-GNU)
(require 'package)
(setq package-archives '(("melpa" . "https://melpa.org/packages/")
                         ("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")))
(package-initialize)

;; Bootstrap: Automatically refresh package contents on first launch if empty
(unless package-archive-contents
  (package-refresh-contents))

;; Ensure use-package is ready (built-in since Emacs 29, but ensure compatibility)
(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)

;; Keep init.el clean by saving custom GUI changes in a separate file
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file))

;; Mark direct dependencies as selected so package-autoremove preserves them.
(setq package-selected-packages
      '(apheleia
        ace-window
        catppuccin-theme
        company
        consult
        dap-mode
        diff-hl
        doom-modeline
        exec-path-from-shell
        flycheck
        lsp-java
        lsp-mode
        lsp-ui
        magit
        marginalia
        nerd-icons
        orderless
        projectile
        rainbow-delimiters
        treemacs
        treemacs-magit
        treemacs-projectile
        typescript-mode
        vertico
        vterm
        web-mode
        which-key))

;; Keep the elevated early-init threshold limited to startup.
(defun my/restore-gc-settings ()
  "Restore balanced garbage collection settings after startup."
  (setq gc-cons-threshold (* 16 1024 1024)
        gc-cons-percentage 0.1))

(add-hook 'emacs-startup-hook #'my/restore-gc-settings)


;; =============================================================================
;; 2. macOS SPECIFIC SETTINGS
;; =============================================================================

(when (eq system-type 'darwin)
  ;; Map macOS Command key to Emacs Meta (highly ergonomic right next to spacebar)
  (setq mac-command-modifier 'meta)
  ;; Keep Option key as normal (none) so you can still type special characters like [, ], {, }, #, etc.
  (setq mac-option-modifier 'none)
  
  ;; Bind backspace and delete keys explicitly to ensure they always delete backward
  (global-set-key (kbd "<backspace>") 'delete-backward-char)
  (global-set-key (kbd "DEL") 'delete-backward-char)
  (global-set-key (kbd "<delete>") 'delete-backward-char)
  
  ;; macOS Titlebar Transparency & Modern Seamless Appearance
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . dark))
  (setq ns-use-proxy-icon nil)
  (setq frame-title-format nil)
  
  ;; Load macOS shell environment variables (PATH, JAVA_HOME, etc.) into Emacs.
  ;; Crucial for launching GUI Emacs, ensuring it finds node, npm, java, etc.
  (use-package exec-path-from-shell
    :ensure t
    :config
    (exec-path-from-shell-initialize)))

;; Show which external programs this configuration can use without changing PATH.
(defconst my/development-tools
  '(("Node.js" . "node")
    ("npx for project-local formatters" . "npx")
    ("TypeScript language server" . "typescript-language-server")
    ("Tailwind CSS language server" . "tailwindcss-language-server")
    ("clangd" . "clangd")
    ("clang-format" . "clang-format")
    ("clang-tidy" . "clang-tidy")
    ("Cppcheck" . "cppcheck")
    ("Include What You Use" . "include-what-you-use")
    ("CMake" . "cmake")
    ("GDB" . "gdb")
    ("Java runtime (JDK)" . "java")
    ("Java compiler (JDK)" . "javac")
    ("Maven" . "mvn")
    ("Gradle" . "gradle")
    ("Google Java Format" . "google-java-format")))

(defun my/check-development-tools ()
  "Display external development tools available to Emacs."
  (interactive)
  (with-help-window "*Development tools*"
    (princ "External development tools\n\n")
    (dolist (tool my/development-tools)
      (let ((path (executable-find (cdr tool))))
        (princ (format "%-36s %s\n" (car tool) (or path "missing")))))))

;; Enable transparent background globally (keeping text fully opaque)
;; 90 represents 90% opacity (adjust to 85 or 80 if you want more transparency)
(add-to-list 'default-frame-alist '(alpha-background . 90))


;; =============================================================================
;; 3. THEME & AESTHETICS (Catppuccin Mocha)
;; =============================================================================

;; Load Catppuccin theme
(use-package catppuccin-theme
  :ensure t
  :config
  (setq catppuccin-flavor 'mocha) ; mocha is the dark theme you requested
  (load-theme 'catppuccin t))

;; Beautiful developer fonts - fallbacks from JetBrains Mono to SF Mono or standard Mac fonts
(defun my/set-font ()
  (when (display-graphic-p)
    (let ((font (cond
                 ((member "JetBrains Mono" (font-family-list)) "JetBrains Mono")
                 ((member "SF Mono" (font-family-list)) "SF Mono")
                 ((member "Fira Code" (font-family-list)) "Fira Code")
                 ((member "Menlo" (font-family-list)) "Menlo")
                 ((member "Monaco" (font-family-list)) "Monaco"))))
      (when font
        (set-face-attribute 'default nil :font font :height 130)))))

;; Apply the font on startup and frame creation (supports emacs --daemon/client)
(my/set-font)
(add-hook 'server-after-make-frame-hook 'my/set-font)

;; Modern Status Line (Doom Modeline)
(use-package nerd-icons
  :ensure t)

(use-package doom-modeline
  :ensure t
  :init (doom-modeline-mode 1)
  :config
  (setq doom-modeline-icon t)
  (setq doom-modeline-major-mode-icon t)
  (setq doom-modeline-buffer-file-name-style 'truncate-with-project)
  
  ;; Make the modeline background transparent/seamless by clearing backgrounds to 'unspecified
  (defun my/transparent-modeline ()
    "Ensure the modeline faces are transparent and seamless."
    (interactive)
    (set-face-background 'mode-line 'unspecified)
    (set-face-background 'mode-line-inactive 'unspecified)
    (when (facep 'mode-line-active)
      (set-face-background 'mode-line-active 'unspecified)
      (set-face-attribute 'mode-line-active nil :box nil))
    (set-face-attribute 'mode-line nil :box nil)
    (set-face-attribute 'mode-line-inactive nil :box nil)
    (set-face-background 'doom-modeline-bar 'unspecified)
    (set-face-background 'doom-modeline-bar-inactive 'unspecified))
  
  ;; Apply transparent modeline immediately and hook into frame creation
  (my/transparent-modeline)
  (add-hook 'window-setup-hook #'my/transparent-modeline)
  (add-hook 'after-make-frame-functions (lambda (frame) (with-selected-frame frame (my/transparent-modeline)))))


;; =============================================================================
;; 4. MINIMALIST & PRODUCTIVE UI SETTINGS
;; =============================================================================

(setq inhibit-startup-message t)    ; Disable the Emacs splash screen

;; Preserve useful editing state and reflect changes made outside Emacs.
(delete-selection-mode 1)
(global-auto-revert-mode 1)
(setq auto-revert-verbose nil
      global-auto-revert-non-file-buffers t)
(save-place-mode 1)

;; Smooth scrolling for trackpads, mouse wheels, and keyboard navigation.
;; The function is guarded for compatibility with older Emacs builds and
;; terminal-only sessions where pixel scrolling may not be available.
(setq scroll-conservatively 101
      scroll-margin 3
      scroll-preserve-screen-position t
      scroll-step 1
      mouse-wheel-progressive-speed nil
      mouse-wheel-scroll-amount '(3 ((shift) . 1))
      ;; Enable animation for C-v/M-v page scrolling (disabled by default).
      pixel-scroll-precision-interpolate-page t
      pixel-scroll-precision-interpolation-total-time 0.2
      ;; Trackpad inertia feels natural on macOS; keep it short and bounded.
      pixel-scroll-precision-use-momentum (eq system-type 'darwin)
      pixel-scroll-precision-momentum-seconds 0.8)
(when (fboundp 'pixel-scroll-precision-mode)
  (pixel-scroll-precision-mode 1)
  ;; Use the same interpolation for the traditional page-scroll keys.
  (global-set-key (kbd "C-v") #'pixel-scroll-interpolate-down)
  (global-set-key (kbd "M-v") #'pixel-scroll-interpolate-up))

;; Disable graphical-only UI elements safely (guarded with fboundp)
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(when (fboundp 'tooltip-mode) (tooltip-mode -1))
(when (fboundp 'menu-bar-mode) (menu-bar-mode -1))
(when (fboundp 'set-fringe-mode) (set-fringe-mode 10))

;; Force menu-bar, tool-bar, and scroll-bars to be hidden on all frames (including client/new frames)
;; This completely removes the "File Edit Options Buffers..." bar from the Emacs window.
(add-to-list 'default-frame-alist '(menu-bar-lines . 0))
(add-to-list 'default-frame-alist '(tool-bar-lines . 0))
(add-to-list 'default-frame-alist '(vertical-scroll-bars . nil))

;; Enable line numbers globally
(global-display-line-numbers-mode t)

;; Disable line numbers for certain modes where they don't make sense
(dolist (mode '(org-mode-hook
                term-mode-hook
                shell-mode-hook
                eshell-mode-hook
                vterm-mode-hook
                treemacs-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))

;; Highlight current line
(global-hl-line-mode 1)


;; =============================================================================
;; 5. GENERAL EDITOR BEHAVIOR (Parentheses, Tabs, Backups)
;; =============================================================================

;; Tab and spaces setup: Next.js prefers 2 spaces, Java prefers 4. We set 2 as default.
(setq-default indent-tabs-mode nil)
(setq-default tab-width 2)

;; Keep parentheses fully matched and colorized
(show-paren-mode 1)
(electric-pair-mode 1) ; Automatically auto-close brackets/quotes

;; Insert a newline and use the current major mode's indentation rules.
;; Mode-specific Return bindings, such as Org and terminal buffers, still win.
(global-set-key (kbd "RET") #'newline-and-indent)
(global-set-key (kbd "<return>") #'newline-and-indent)

(use-package rainbow-delimiters
  :ensure t
  :hook (prog-mode . rainbow-delimiters-mode))

;; Keyboard helper: Show key bindings overlay as you start typing
(use-package which-key
  :ensure t
  :init (which-key-mode 1))

;; Save file backups safely in a single directory instead of polluting project directories
(defconst my/backup-directory (expand-file-name "saves" user-emacs-directory))
(unless (file-directory-p my/backup-directory)
  (make-directory my/backup-directory t))
(setq backup-directory-alist `(("." . ,my/backup-directory)))
(setq backup-by-copying t)
(setq delete-old-versions t)
(setq kept-new-versions 6)
(setq kept-old-versions 2)
(setq version-control t)


;; =============================================================================
;; 6. COMPLETION FRAMEWORK (Vertico + Orderless + Marginalia + Consult)
;; =============================================================================

;; Vertico: beautiful vertical completion UI in the minibuffer
(use-package vertico
  :ensure t
  :init (vertico-mode 1))

;; Marginalia: rich annotations/descriptions next to command suggestions
(use-package marginalia
  :ensure t
  :init (marginalia-mode 1))

;; Save search history across restarts
(use-package savehist
  :ensure nil
  :init
  (require 'savehist)
  (setq history-length 1000)
  (dolist (variable '(kill-ring search-ring regexp-search-ring))
    (add-to-list 'savehist-additional-variables variable))
  (savehist-mode 1))

;; Restore recently visited files between sessions.
(use-package recentf
  :ensure nil
  :init
  (setq recentf-max-saved-items 200
        recentf-max-menu-items 20)
  (recentf-mode 1))

;; Orderless: powerful out-of-order fuzzy search in the completion minibuffer
(use-package orderless
  :ensure t
  :init
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))))

;; Consult: modern search and buffer navigation commands
(use-package consult
  :ensure t
  :bind (("C-s" . consult-line)                     ; Fast search in current buffer
         ("C-x b" . consult-buffer)                 ; Interactive buffer switcher
         ("C-c s r" . consult-ripgrep)               ; Search with ripgrep
         ("M-y" . consult-yank-pop)                 ; Browse clipboard history
         ("M-g g" . consult-goto-line)              ; Jump to line
         ("M-g M-g" . consult-goto-line)))

;; Company: fast, IDE-style in-buffer auto-completion
(use-package company
  :ensure t
  :init
  (add-hook 'after-init-hook 'global-company-mode)
  :config
  (setq company-minimum-prefix-length 1)
  (setq company-idle-delay 0.15)
  (setq company-tooltip-align-annotations t)
  (setq company-selection-wrap-around t)
  ;; Bind Tab to cycle completions
  (define-key company-active-map (kbd "<tab>") 'company-complete-common-or-cycle)
  (define-key company-active-map (kbd "TAB") 'company-complete-common-or-cycle))


;; =============================================================================
;; 7. PROJECT & VERSION CONTROL (Projectile, Magit, Treemacs)
;; =============================================================================

;; Projectile: complete project-based workspace awareness
(use-package projectile
  :ensure t
  :init
  (projectile-mode +1)
  :bind-keymap
  ("C-c p" . projectile-command-map)
  :config
  (setq projectile-project-search-path '("~/Projects" "~/Workspace" "~/work")))

;; Magit: the absolute best Git client ever created
(use-package magit
  :ensure t
  :bind ("C-x g" . magit-status))

;; Show uncommitted changes in the fringe and in Dired buffers.
(use-package diff-hl
  :ensure t
  :init
  (global-diff-hl-mode 1)
  (diff-hl-flydiff-mode 1)
  :config
  (add-hook 'dired-mode-hook #'diff-hl-dired-mode))

(use-package ace-window
  :ensure t
  :bind ("M-o" . ace-window))

;; Treemacs: blazing fast sidebar folder tree with file icons
(use-package treemacs
  :ensure t
  :defer t
  :bind
  (:map global-map
        ("M-0"       . treemacs-select-window)
        ("C-x t t"   . treemacs)
        ("C-x t B"   . treemacs-bookmark)
        ("C-x t C-t" . treemacs-find-file)))

(use-package treemacs-projectile
  :ensure t
  :after (treemacs projectile))

(use-package treemacs-magit
  :ensure t
  :after (treemacs magit))


;; =============================================================================
;; 8. MANUAL FORMATTING (Apheleia)
;; =============================================================================

;; Apheleia remains available for manual formatting, but never runs on save.
(use-package apheleia
  :ensure t
  :config
  ;; Respect project .clang-format files for both classic and tree-sitter modes.
  (dolist (mode '(c-mode c++-mode c-ts-mode c++-ts-mode))
    (setf (alist-get mode apheleia-mode-alist) 'clang-format)))


;; =============================================================================
;; 9. LANGUAGE SERVER PROTOCOL CORE (LSP & LSP-UI)
;; =============================================================================

(use-package lsp-mode
  :ensure t
  :init
  (setq lsp-keymap-prefix "C-c l")
  ;; Enable built-in Tailwind CSS support as an add-on server
  (setq lsp-tailwindcss-add-on-mode t)
  :commands (lsp lsp-deferred)
  :hook ((typescript-mode . lsp-deferred)
         (js-mode . lsp-deferred))
  :config
  ;; LSP performance optimizations (crucial for Java JDTLS and TypeScript vtsls)
  (setq read-process-output-max (* 1024 1024)) ; 1MB chunks
  (setq lsp-idle-delay 0.2)
  (setq lsp-completion-provider :capf)
  (setq lsp-headerline-breadcrumb-enable nil)
  
  ;; Performance: Disable watches in huge node_modules or build folders
  (setq lsp-enable-file-watchers nil)
  (setq lsp-enable-folding t)
  (setq lsp-enable-snippet t))

;; Beautiful popup windows, hovers, and actions inline
(use-package lsp-ui
  :ensure t
  :commands lsp-ui-mode
  :config
  (setq lsp-ui-doc-enable t)
  (setq lsp-ui-doc-position 'at-point)
  (setq lsp-ui-doc-show-with-cursor t)
  (setq lsp-ui-sideline-enable t)
  (setq lsp-ui-sideline-show-code-actions t))

;; Real-time syntax and error highlighting
(use-package flycheck
  :ensure t
  :init (global-flycheck-mode))


;; =============================================================================
;; 10. FRONTEND ENVIRONMENT (Next.js, TSX, JS, CSS, Tailwind)
;; =============================================================================

;; TypeScript Mode
(use-package typescript-mode
  :ensure t
  :mode ("\\.\\(?:ts\\|mts\\|cts\\)\\'" . typescript-mode)
  :config
  (setq typescript-indent-level 2))

;; Only React files use web-mode with the TypeScript language server.
;; HTML and JSON retain their standard language IDs and do not start a TS server.
(defun my/lsp-deferred-for-react ()
  "Start LSP for JSX and TSX buffers opened in web-mode."
  (when (member (downcase (or (file-name-extension (or buffer-file-name "")) ""))
                '("jsx" "tsx"))
    (lsp-deferred)))

;; Web Mode: for React TSX/JSX layouts, HTML, CSS, JSON
(use-package web-mode
  :ensure t
  :mode ("\\.tsx\\'" "\\.jsx\\'" "\\.html\\'" "\\.json\\'")
  :hook (web-mode . my/lsp-deferred-for-react)
  :config
  ;; React & Frontend spaces configuration
  (setq web-mode-markup-indent-offset 2)
  (setq web-mode-css-indent-offset 2)
  (setq web-mode-code-indent-offset 2)
  (setq web-mode-enable-auto-quoting t)
  (setq web-mode-enable-auto-pairing t)
  (setq web-mode-enable-current-element-highlight t)
  (setq web-mode-enable-current-column-highlight t))




;; =============================================================================
;; 11. BACKEND ENVIRONMENT (Spring Boot & Java)
;; =============================================================================

;; LSP-Java: seamless IDE-like experience for Java in Emacs
(use-package lsp-java
  :ensure t
  :hook (java-mode . lsp-deferred)
  :config
  ;; Spring Boot heavily uses Lombok. This flag instructs lsp-java to automatically
  ;; download and attach Lombok to the JVM running the language server.
  (setq lsp-java-lombok-enabled t)
  
  ;; Java development prefers 4 spaces
  (add-hook 'java-mode-hook
            (lambda ()
              (setq c-basic-offset 4
                    tab-width 4
                    indent-tabs-mode nil))))

;; DAP-Mode: Real debugging with breakpoints, stepping, variables, and watch list
(use-package dap-mode
  :ensure t
  :after lsp
  :config
  (dap-mode 1)
  (dap-ui-mode 1)
  (dap-tooltip-mode 1)
  ;; Load Java debugging tools
  (require 'dap-java))


;; =============================================================================
;; 12. C/C++ ENVIRONMENT (clangd, clang-format, build, GDB)
;; =============================================================================

;; Use Emacs's built-in Eglot client for clangd in C/C++ buffers.
(use-package eglot
  :ensure nil
  :commands (eglot eglot-ensure)
  :config
  (add-to-list 'eglot-server-programs
               '((c-mode c++-mode c-ts-mode c++-ts-mode)
                 "clangd"
                 "--background-index"
                 "--header-insertion-decorators=0"
                 "--clang-tidy")))

;; Tree-sitter grammars are installed per machine and remain available for
;; explicit use.  C/C++ keep the established CC Mode by default because its
;; indentation behavior is more predictable for the current workflow.
(require 'treesit)
(dolist (source '((c "https://github.com/tree-sitter/tree-sitter-c"
                    nil "src" "cc" "c++")
                  (cpp "https://github.com/tree-sitter/tree-sitter-cpp"
                      nil "src" "cc" "c++")))
  (add-to-list 'treesit-language-source-alist source))

(defun my/disable-c-cpp-tree-sitter-remapping ()
  "Keep C and C++ files in their standard major modes by default."
  (setq major-mode-remap-alist
        (delete '(c-mode . c-ts-mode)
                (delete '(c++-mode . c++-ts-mode)
                        major-mode-remap-alist))))

(defun my/install-c-cpp-tree-sitter-grammars ()
  "Install the C and C++ tree-sitter grammars for the current machine."
  (interactive)
  (dolist (language '(c cpp))
    (unless (treesit-ready-p language t)
      (treesit-install-language-grammar language)))
  (my/disable-c-cpp-tree-sitter-remapping))

(my/disable-c-cpp-tree-sitter-remapping)

(defun my/c-cpp-mode-setup ()
  "Configure editing and Eglot support for C and C++ buffers."
  (setq-local c-basic-offset 4
              tab-width 4
              indent-tabs-mode nil)
  (electric-indent-local-mode 1)
  (when (bound-and-true-p lsp-mode)
    (lsp-disconnect))
  (when (bound-and-true-p flycheck-mode)
    (flycheck-mode -1))
  (eglot-ensure))

;; Support classic CC Mode and Emacs 29+ tree-sitter C/C++ modes.
(dolist (hook '(c-mode-hook c++-mode-hook c-ts-mode-hook c++-ts-mode-hook))
  (add-hook hook #'my/c-cpp-mode-setup))

(defun my/compile-from-project-root ()
  "Run `compile` from the current project's root directory."
  (interactive)
  (let ((project (project-current nil)))
    (let ((default-directory (if project (project-root project) default-directory)))
      (call-interactively #'compile))))

(defun my/c-cpp-switch-header-source ()
  "Switch between a C/C++ source file and a same-directory header."
  (interactive)
  (unless-let ((file (buffer-file-name)))
    (user-error "Current buffer does not visit a file"))
  (let* ((base (file-name-sans-extension file))
         (extension (downcase (or (file-name-extension file) "")))
         (candidates
          (if (member extension '("h" "hh" "hpp" "hxx"))
              '("c" "cc" "cpp" "cxx")
            '("h" "hh" "hpp" "hxx")))
         (other-file
          (seq-find #'file-exists-p
                    (mapcar (lambda (candidate)
                              (concat base "." candidate))
                            candidates))))
    (if other-file
        (find-file other-file)
      (user-error "No matching C/C++ header or source file found"))))

;; GDB's built-in MI frontend works with the locally installed GDB 12.
(use-package gdb-mi
  :ensure nil
  :commands gdb
  :init
  (setq gdb-many-windows t
        gdb-show-main t))

(with-eval-after-load 'cc-mode
  ;; CC Mode's native newline cooperates with electric indentation rules.
  (define-key c-mode-base-map (kbd "RET") #'newline)
  (define-key c-mode-base-map (kbd "<return>") #'newline)
  (define-key c-mode-base-map (kbd "C-c c b") #'my/compile-from-project-root)
  (define-key c-mode-base-map (kbd "C-c c d") #'gdb)
  (define-key c-mode-base-map (kbd "C-c c o") #'my/c-cpp-switch-header-source))


;; =============================================================================
;; 13. HIGH-PERFORMANCE TERMINAL EMULATION (Vterm)
;; =============================================================================

;; Blazing fast, native terminal running directly inside an Emacs buffer
(use-package vterm
  :ensure t
  :commands vterm
  :config
  (setq vterm-max-scrollback 10000))


(provide 'init.el)
;;; init.el ends here
