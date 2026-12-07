;; -*- lexical-binding: t -*-

;; Updated for emacs 31

;; Make personal code available
(add-to-list 'load-path "~/.emacs.d/lisp/")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;                              GUI Setup
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(scroll-bar-mode -1)
(tool-bar-mode -1)
(menu-bar-mode -1)
(add-to-list 'default-frame-alist '(width  . 180))
(add-to-list 'default-frame-alist '(height . 55))
(add-to-list 'default-frame-alist '(top . 25))
(add-to-list 'default-frame-alist '(left . 80))
(setq visible-bell nil)
(setq ring-bell-function 'ignore)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;                              Editor Setup
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'grep)
(require 'paren)
(require 'self)

(prefer-coding-system 'utf-8)
(show-paren-mode 1)
(global-hl-line-mode 1)
(global-set-key (kbd "M-/") 'complete-symbol)
(setq apropos-do-all 1)
(setq-default line-spacing 0.2)
(setq-default indent-tabs-mode nil)
(setq show-paren-when-point-inside-paren t)
(setq-default tab-width 4)
(setq backup-directory-alist
      `(("." . ,(concat user-emacs-directory "backups"))))
(setq dired-listing-switches "-alh")

(dolist (dir '("~/.local/bin"))
  (add-to-list 'exec-path dir))

;; Environment variables that need to be re-imported into emacs.
(let ((sep (if (eq system-type 'windows-nt) ";" ":")))
  (setenv "PATH" (concat "~/.local/bin" sep (getenv "PATH"))))

(grep-apply-setting 'grep-template "rg --vimgrep -w <R> <F>")
(grep-apply-setting 'grep-command "rg --vimgrep -w ")
(grep-apply-setting 'grep-use-null-device nil)

(add-hook 'prog-mode-hook 'auto-revert-mode)

(when (not (fboundp 'seq-keep))
  (defun seq-keep (fn seq)
    (delq nil (seq-map fn seq))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;                           Comma Mode Setup
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(require 'comma-mode)

;; Ensure comma-mode is activated when visiting a new buffer.
(dolist (hook '(emacs-lisp-mode-hook
                org-mode-hook
                prog-mode-hook
                text-mode-hook))
  (add-hook hook 'comma-mode))

;; Bind comma-mode to "C-," unless we are operating in a terminal enviroment
;; where "C-," is not recognized as control character.  Need a better solution
;; for this.
(if (display-graphic-p)
    (global-set-key (kbd "C-,") 'comma-mode)
  (progn
    (load-theme 'misterioso t)
    (global-set-key (kbd "C-c ,") 'comma-mode)))

(defmacro comma-mode-override (&rest body)
  "Allow a major mode to override comma-mode's keymap when used
with a `use-package' declaration.  For example, in Go code the
keybinding 'g f' will call 'go fmt' but in Rust code it is set
call 'cargo fmt'."
  `(lambda ()
     (let ((oldmap (cdr (assoc 'comma-mode minor-mode-map-alist)))
           (newmap (make-sparse-keymap)))
       (set-keymap-parent newmap oldmap)
       ,@body
       (make-local-variable 'minor-mode-overriding-map-alist)
       (push `(comma-mode . ,newmap) minor-mode-overriding-map-alist))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;                             Packages
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Setup MELPA
(require 'package)
(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)
(when (< emacs-major-version 24)
  ;; For important compatibility libraries like cl-lib
  (add-to-list 'package-archives '("gnu" . "http://elpa.gnu.org/packages/")))
(when (< emacs-major-version 27)
  ;; This is to get use-package for older versions of emacs.
  (unless (fboundp 'package-activate-all) (package-initialize)))
(package-initialize)

;; Check for `use-package' manually as it will download and setup
;; all the other packages.
(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(use-package which-key
  :ensure t
  :init (which-key-mode))

(use-package ace-window
  :ensure t
  :init
  (setq aw-dispatch-always t)
  (global-set-key (kbd "M-o") 'ace-window))

(use-package ivy
  :ensure t
  :bind (:map comma-mode-map
              ("x b" . ivy-switch-buffer)))

(use-package ivy-rich
  :ensure t
  :hook (after-init . ivy-rich-mode))

(use-package highlight-numbers
  :ensure t
  :hook (prog-mode . highlight-numbers-mode))

(use-package magit :ensure t)
(use-package hydra :ensure t)
(use-package all-the-icons :ensure t)
(use-package all-the-icons-dired
  :ensure t
  :init (add-hook 'dired-mode-hook 'all-the-icons-dired-mode))

(use-package doom-themes
  :ensure t
  :config
  (setq doom-themes-enable-bold t
        doom-themes-enable-italic t)
  (doom-themes-visual-bell-config)
  (doom-themes-org-config)
  ;; (load-theme 'doom-one t)
  )

(use-package doom-modeline
  :ensure t
  :hook (after-init . doom-modeline-mode))

(use-package ef-themes
  :ensure t
  ;; Bind keys globally so they work even before a theme is manually switched
  :bind (("<f5>" . ef-themes-rotate)
         ("C-<f5>" . ef-themes-select))
  :init
  (load-theme 'ef-trio-dark t) ;; Load your preferred initial theme at startup
  :config
  ;; Customize which themes <f5> (ef-themes-rotate) cycles through.
  ;; Leave commented out to cycle through all 35+ ef-themes.
  (setq ef-themes-to-rotate
        '(ef-winter
          ef-dream
          ef-night
          ef-trio-dark
          ef-symbiosis
          ef-maris-dark
          ef-elea-dark
          ef-rosa))
  ;; Optional: customize headings and mixed-pitch fonts
  (setq ef-themes-mixed-fonts t
        ef-themes-variable-pitch-ui t))

(use-package eat
  :ensure t
  :commands eat
  :custom
  ;; Close the buffer automatically when the shell exits
  (eat-kill-buffer-on-exit t)
  ;; Optional: Increase scrollback history (in characters, default is 131072)
  (eat-term-scrollback-size 500000)
  :hook
  ;; Enable running full-screen terminal apps (like htop/vim) inside Eshell
  (eshell-load . eat-eshell-mode))

;;
;; Programming Language Specifics
;;

(global-font-lock-mode 1)

(use-package treesit
  :ensure nil
  :custom
  ;; Automatically prefer built-in *-ts-mode variants (such as js-ts-mode)
  (treesit-enabled-modes t)
  ;; Automatically download and compile missing Tree-sitter grammars
  (treesit-auto-install-grammar 'always)
  ;; Enable full Level 4 Tree-sitter syntax highlighting
  (treesit-font-lock-level 4)
  :config
  ;; Remap standard go-mode to built-in Tree-sitter go-ts-mode
  (add-to-list 'major-mode-remap-alist '(go-mode . go-ts-mode))
  (add-to-list 'major-mode-remap-alist '(go-mod-mode . go-mod-ts-mode))
  (add-to-list 'major-mode-remap-alist '(js-mode . js-ts-mode)))

(use-package flymake
  :ensure nil
  :custom
  (flymake-show-diagnostics-at-end-of-line nil)
  (flymake-indicator-type 'fringes)
  (flymake-suppress-zero-counter t)
  :config
  (set-face-attribute 'flymake-note nil
                      :underline nil
                      :foreground 'unspecified
                      :background 'unspecified
                      :inherit 'default)
  ;; Hide the note fringe bitmap visually without triggering the inline "!" fallback
  (set-face-attribute 'flymake-note-echo nil :foreground 'unspecified)
  (setq flymake-note-bitmap '(exclamation-mark shadow)))

(use-package eglot
  :ensure nil
  :hook
  ((go-ts-mode . eglot-ensure)
   (go-ts-mode . my/go-eglot-setup)
   (js-ts-mode . eglot-ensure)
   (tsx-ts-mode . eglot-ensure)
   (typescript-ts-mode . eglot-ensure))
  :custom
  (eglot-autoshutdown t)
  (eglot-sync-connect nil)
  ;; Use Emacs 31's Tree-sitter Markdown mode for hover docs
  (eglot-documentation-renderer #'markdown-ts-view-mode)
  :bind (:map comma-mode-map
              ("g f"     . eglot-format-buffer)
              ("c l x r" . xref-find-references)
              ("c l x d" . xref-find-definitions)
              ("c l e r" . eglot-rename)
              ("c l e c" . eglot-code-actions)
              ("c l e o" . eglot-code-action-organize-imports))
  :config
  (add-hook 'eglot-managed-mode-hook #'eglot-semantic-tokens-mode)
  (add-hook 'eglot-managed-mode-hook #'my/eglot-filter-tokens)
  ;; Use TypeScript 7's native LSP server for JS/TS modes
  (add-to-list 'eglot-server-programs
               '((js-mode js-ts-mode typescript-mode typescript-ts-mode tsx-ts-mode)
                 . ("tsc" "--lsp" "--stdio")))
  ;; Configure gopls settings (inlay hints, staticcheck, etc.)
  (setq-default eglot-workspace-configuration
                '(:gopls (:usePlaceholders t
                          :semanticTokens t
                          :staticcheck t
                          :analyses (:S1000 :json-false
                                     :ST1000 :json-false
                                     :ST1003 :json-false)))))

(defun my/go-eglot-setup ()
  (add-hook 'before-save-hook #'eglot-format-buffer -10 t)
  (add-hook 'before-save-hook
            (lambda ()
              (call-interactively 'eglot-code-action-organize-imports))
            nil t))

(defun my/eglot-filter-tokens ()
  "Strip noisy semantic tokens in Go, but keep full tokens in other languages."
  (when (derived-mode-p 'go-mode 'go-ts-mode)
    (setq-local eglot-semantic-token-types
                (seq-difference eglot-semantic-token-types
                                '("variable" "parameter" "namespace")))))

(use-package go-ts-mode
  :ensure nil
  :mode (("\\.go\\'" . go-ts-mode)
         ("/go\\.mod\\'" . go-mod-ts-mode)))

(use-package js
  :ensure nil
  :mode (("\\.m?js\\'" . js-ts-mode)
         ("\\.jsx\\'" . js-ts-mode))
  :hook (js-ts-mode . eglot-ensure)
  :custom
  (js-indent-level 4))

;; This package makes many commands work on Mac OSX
;; emacs variables don't agree with the shell's variables.
(use-package exec-path-from-shell
  :ensure t
  :init
  (when (memq window-system '(mac ns x pgtk))
    (exec-path-from-shell-initialize)))

(use-package org
  :init
  (add-hook 'org-mode-hook
            (comma-mode-override))
  :bind (:map org-mode-map
              ("C-," . 'comma-mode)))

(use-package markdown-mode
  :ensure t
  :mode ("README\\.md\\'" . gfm-mode)
  :init (setq markdown-command '("pandoc" "--from=markdown" "--to=html5")))

(use-package mhtml-mode
  :bind (:map comma-mode-map
              ("M-o" . ace-window)))

(use-package counsel
  :ensure t
  :init
  (counsel-mode 1)
  (ivy-mode 1)
  (setq ivy-use-virtual-buffers t)
  (setq ivy-count-format "(%d/%d) ")
  (global-set-key (kbd "C-s") 'swiper)
  (global-set-key (kbd "C-r") 'swiper)
  (global-set-key (kbd "C-c g") 'counsel-git)
  (global-set-key (kbd "C-c G") 'counsel-git-grep)
  :bind (:map comma-mode-map
              ("c f" . counsel-rg)
              ;; ("c m" . project-compile)
              ("c m" . counsel-compile)
              ("x F" . counsel-buffer-or-recentf)
              ("x r l" . counsel-bookmark)))

(use-package agent-shell
  :ensure t
  :bind (:map comma-mode-map
         ("c l a s" . agent-shell)
         ("c l a o" . agent-shell-opencode-start-agent)
         ("c l a c" . agent-shell-prompt-compose))
  :custom
  ;; Make `M-x agent-shell' default straight to OpenCode without prompting
  (agent-shell-preferred-agent-config '(auto . opencode))
  ;; Use credentials already stored by `opencode auth login'
  (agent-shell-opencode-authentication
   (agent-shell-opencode-make-authentication :none t))
  ;; Pefer to always interact through a dedicated compose buffer by pressing
  ;; (kbd "r").  Pressing (kbd "R") does the same but also quotes the agent's
  ;; reply.
  (agent-shell-prefer-viewport-interaction t)
  ;; Prompt you to pick a previous project session or start a new one
  ;; (Use 'latest instead of 'prompt to always auto-resume the last session)
  (agent-shell-session-strategy 'prompt)
  ;; Replay the full conversation back into the Emacs buffer on resume
  (agent-shell-prefer-session-resume nil)
  (agent-shell-session-restore-verbosity 'full)
  ;; Optional: default to read-only `plan' mode and your org's model
  (agent-shell-opencode-default-config-options
   '(("model" . "nasachat-claude/aws-bedrock-claude-haiku-5-5-gov")
     ("mode"  . "plan"))))

(use-package gptel
  :ensure t
  :bind (:map comma-mode-map
         ("c l l d" . my/gptel-document-defun)
         ("c l l t" . my/gptel-test-defun)
         ("c l l v" . my/gptel-review-defun)
         ("c l l e" . my/gptel-explain-diagnostic)
         ("c l l RET" . gptel-send)
         ("c l l m" . gptel-menu)
         ("c l l r" . gptel-rewrite)
         ("c l l g" . gptel))

  :config
  ;; Stop all reasoning text.
  (setq gptel-include-reasoning nil)

  ;; Connect to your local IPEX-LLM Ollama server
  (setq gptel-model 'qwen2.5-coder:14b
        gptel-backend (gptel-make-ollama "Ollama"
                        :host "localhost:11434"
                        :stream t
                        :models '((qwen2.5-coder:32b)
                                  (qwen2.5-coder:14b)
                                  (qwen3:30b-a3b :request-params (:think :json-false))
                                  (qwen3:8b :request-params (:think :json-false)))))
  ;; Keep responses concise and focused on Go & JavaScript
  (setf (alist-get 'rewrite gptel-directives)
        "You are a code editor. Output ONLY the replacement code itself. Do NOT wrap your response in Markdown code fences (no ```), and do NOT include explanations or conversational text.")
  (setq-default gptel-system-message
                "You are a concise pair-programming assistant specializing in Go, JavaScript, and HTML. When rewriting code, output raw code only without Markdown code fences (```) or surrounding prose.")

  (add-hook 'gptel-post-rewrite-functions #'my/gptel-strip-markdown-fences)

  (defun my/gptel-strip-markdown-fences (beg end)
    "Strip leading and trailing Markdown code fences between BEG and END."
    (save-excursion
      (save-restriction
        (narrow-to-region beg end)
        ;; Remove leading ```<lang> line if present
        (goto-char (point-min))
        (when (looking-at "^[ \t]*```[a-zA-Z0-9_-]*[ \t]*\n")
          (delete-region (match-beginning 0) (match-end 0)))
        ;; Remove trailing ``` line if present
        (goto-char (point-max))
        (skip-chars-backward " \t\n")
        (beginning-of-line)
        (when (looking-at "^[ \t]*```[ \t]*$")
          (delete-region (point) (point-max))))))

  (defun my/gptel--defun-bounds ()
    "Return trimmed `(BEG . END)' bounds of the active region or defun at point."
    (let* ((bounds (if (use-region-p)
                       (cons (region-beginning) (region-end))
                     (save-excursion
                       (when (save-excursion
                               (beginning-of-line)
                               (looking-at-p "^[ \t]*\\(func\\|function\\|export\\|async\\)\\b"))
                         (end-of-line))
                       (bounds-of-thing-at-point 'defun))))
           (beg (car bounds))
           (end (cdr bounds)))
      (unless (and beg end)
        (user-error "No function found at point"))
      (save-excursion
        (goto-char beg)
        (skip-chars-forward " \t\n")
        (beginning-of-line)
        (setq beg (point))
        (goto-char end)
        (skip-chars-backward " \t\n")
        (setq end (point)))
      (cons beg end)))

  (defun my/gptel-document-defun ()
    "Generate idiomatic documentation for the defun at point via `gptel-rewrite'."
    (interactive)
    (let ((bounds (my/gptel--defun-bounds)))
      (goto-char (car bounds))
      (set-mark (cdr bounds))
      (activate-mark)
      (let ((gptel--rewrite-directive
             "Add idiomatic documentation comments (Godoc for Go, JSDoc for JS) to this function. Preserve the exact function code unchanged. Output raw code only without Markdown code fences."))
        (call-interactively #'gptel-rewrite))))

  (defun my/gptel-test-defun ()
    "Generate idiomatic unit tests for the region or defun at point into a side buffer."
    (interactive)
    (let* ((bounds (my/gptel--defun-bounds))
           (code (buffer-substring-no-properties (car bounds) (cdr bounds)))
           (src-buf (current-buffer))
           (mode major-mode)
           (file-name (or (buffer-file-name) (buffer-name)))
           (prompt (format
                    "Write comprehensive, idiomatic unit tests for the following function from `%s`.\n- For Go: write table-driven tests using the standard `testing` package (`Test...`) covering normal cases, edge cases, and error paths.\n- For JavaScript/TypeScript: write clean unit tests using standard `node:test` or Jest/Vitest `describe`/`test` blocks covering normal and edge cases.\n- Output ONLY raw test code without Markdown code fences (```) or prose explanations.\n\n%s"
                    (file-name-nondirectory file-name)
                    code)))
      (message "Generating unit tests via %s..." gptel-model)
      (gptel-request
       prompt
       :buffer src-buf
       :callback
       (lambda (response _info)
         (if (not (stringp response))
             (message "gptel test generation failed or returned no text.")
           (let ((out-buf (get-buffer-create "*gptel-unit-tests*")))
             (with-current-buffer out-buf
               (erase-buffer)
               (insert response)
               (my/gptel-strip-markdown-fences (point-min) (point-max))
               (funcall mode)
               (goto-char (point-min)))
             (display-buffer out-buf '((display-buffer-reuse-window
                                        display-buffer-pop-up-window)))))))))

  (defun my/gptel-review-defun ()
    "Review the active region or defun at point for edge cases and idioms in a side buffer."
    (interactive)
    (let* ((bounds (my/gptel--defun-bounds))
           (code (buffer-substring-no-properties (car bounds) (cdr bounds)))
           (src-buf (current-buffer))
           (file-name (or (buffer-file-name) (buffer-name)))
           (prompt (format
                    "Perform a concise, actionable code review of the following function from `%s`.
Focus strictly on:
1. Edge cases, nil/undefined handling, boundary conditions, and error propagation.
2. Language-specific idioms and best practices (Go: error wrapping, context usage, zero values, allocations; JS/TS: async/await error handling, immutability, type safety).
3. Potential bugs or concurrency/race conditions.

Skip praise and filler. Use short bullet points with minimal code snippets only where a concrete fix is needed."
                    (file-name-nondirectory file-name)
                    code)))
      (message "Reviewing code via %s..." gptel-model)
      (gptel-request
       prompt
       :buffer src-buf
       :callback
       (lambda (response _info)
         (if (not (stringp response))
             (message "gptel code review failed or returned no text.")
           (let ((out-buf (get-buffer-create "*gptel-code-review*")))
             (with-current-buffer out-buf
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert response)
                 (when (fboundp 'markdown-mode)
                   (markdown-mode))
                 (view-mode 1)
                 (goto-char (point-min))))
             (display-buffer out-buf '((display-buffer-reuse-window
                                        display-buffer-pop-up-window)))))))))

  (defun my/gptel-explain-diagnostic ()
    "Explain the `flymake'/`eglot' diagnostic at point and suggest a fix in a side buffer."
    (interactive)
    (unless (bound-and-true-p flymake-mode)
      (user-error "Flymake is not active in this buffer"))
    (let* ((diags (flymake-diagnostics (point)))
           ;; Fall back to diagnostics anywhere on the current line if point isn't directly on the span
           (diags (or diags
                      (flymake-diagnostics (line-beginning-position)
                                           (line-end-position)))))
      (unless diags
        (user-error "No Flymake/Eglot diagnostic on the current line"))
      (let* ((diag-text (mapconcat
                         (lambda (d)
                           (format "[%s] %s"
                                   (flymake-diagnostic-type d)
                                   (flymake-diagnostic-text d)))
                         diags "\n"))
             (line-num (line-number-at-pos (point)))
             (line-str (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position)))
             ;; Grab enclosing function for context if inside one, otherwise ±10 lines
             (context (condition-case nil
                          (let ((b (my/gptel--defun-bounds)))
                            (buffer-substring-no-properties (car b) (cdr b)))
                        (error
                         (save-excursion
                           (buffer-substring-no-properties
                            (progn (forward-line -10) (line-beginning-position))
                            (progn (forward-line 20) (line-end-position)))))))
             (src-buf (current-buffer))
             (file-name (or (buffer-file-name) (buffer-name)))
             (prompt (format
                      "Explain the following compiler/LSP diagnostic in `%s` (line %d) and provide the exact minimal fix.

Diagnostic:
%s

Offending line (%d):
%s

Surrounding code context:

Keep the explanation brief (1-3 sentences) followed by the corrected snippet."
                      (file-name-nondirectory file-name)
                      line-num
                      diag-text
                      line-num
                      line-str
                      context)))
        (message "Analyzing diagnostic via %s..." gptel-model)
        (gptel-request
            prompt
          :buffer src-buf
          :callback
          (lambda (response _info)
            (if (not (stringp response))
                (message "gptel diagnostic explanation failed or returned no text.")
              (let ((out-buf (get-buffer-create "*gptel-diagnostic*")))
                (with-current-buffer out-buf
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert response)
                    (when (fboundp 'markdown-mode)
                      (markdown-mode))
                    (view-mode 1)
                    (goto-char (point-min))))
                (display-buffer out-buf '((display-buffer-reuse-window
                                           display-buffer-pop-up-window))))))))))
  )


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;                          Personal Code
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(require 'hail-hydra)

(when (eq system-type 'windows-nt)
  (require 'windows))

;; MacOS specific setups
(when (eq system-type 'darwin)
  (setq python-shell-interpreter "python3")
  (setq mac-command-modifier 'meta)
  (setq mac-option-modifier 'super))

;; ====================> BEG COMMA-MODE KEYMAP DEFINITIONS <====================

(define-key comma-mode-map (kbd "c g")   'self-grep-symbol-at-point)
(define-key comma-mode-map (kbd "c G")   'grep)
(define-key comma-mode-map (kbd "c o")   'self-occur-symbol-at-point)
(define-key comma-mode-map (kbd "c O")   'occur)
(define-key comma-mode-map (kbd "c t")   'xref-find-apropos)
(define-key comma-mode-map (kbd "c s")   'magit-status)
(define-key comma-mode-map (kbd "c S")   'magit-dispatch)
(define-key comma-mode-map (kbd "c b")   'magit-blame)
(define-key comma-mode-map (kbd "c a")   'align)
(define-key comma-mode-map (kbd "c r")   'align-regexp)
(define-key comma-mode-map (kbd "c i")   'imenu)
;; (define-key comma-mode-map (kbd "c :")   (comma-mode-align-with ":"))
;; (define-key comma-mode-map (kbd "c =")   (comma-mode-align-with "="))
(define-key comma-mode-map (kbd "c x")   'self-compile)
(define-key comma-mode-map (kbd "c w")   'toggle-truncate-lines)
(define-key comma-mode-map (kbd "c c")   'comment-region)
(define-key comma-mode-map (kbd "c u")   'uncomment-region)
(define-key comma-mode-map (kbd "c q")   'self-send-quit-other-window)
(define-key comma-mode-map (kbd "c M-p") 'beginning-of-buffer-other-window)
(define-key comma-mode-map (kbd "c M-n") 'end-of-buffer-other-window)
(define-key comma-mode-map (kbd "c v")   'hydra-scroll/body)

;; ====================> END COMMA-MODE KEYMAP DEFINITIONS <====================

;; END: Stays within init.el


(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(ansi-color-faces-vector
   [default default default italic underline success warning error])
 '(ansi-term-color-vector
   [unspecified "#f8f8f8" "#ab4642" "#538947" "#f79a0e" "#7cafc2"
                "#96609e" "#7cafc2" "#383838"] t)
 '(c-basic-offset 4)
 '(c-default-style
   '((c++-mode . "stroustrup") (java-mode . "java") (awk-mode . "awk")
     (other . "stroustrup")))
 '(c-doc-comment-style
   '((c-mode . javadoc) (c++-mode . javadoc) (java-mode . javadoc)
     (pike-mode . autodoc)))
 '(c-hanging-braces-alist 'set-from-style)
 '(c-offsets-alist
   '((extern-lang-open . 0) (namespace-open . 0) (extern-lang-close . 0)
     (namespace-close . 0) (inextern-lang . +) (innamespace . +)))
 '(column-number-mode t)
 '(compilation-error-regexp-alist
   '(absoft ada aix ant bash borland python-tracebacks-and-caml comma
            cucumber msft edg-1 edg-2 epc ftnchek iar ibm irix java
            jikes-file maven jikes-line gcc-include ruby-Test::Unit
            gnu lcc makepp mips-1 mips-2 msft omake oracle perl php
            rxp sparc-pascal-file sparc-pascal-line
            sparc-pascal-example sun sun-ada watcom 4bsd gcov-file
            gcov-header gcov-nomark gcov-called-line gcov-never-called
            perl--Pod::Checker perl--Test perl--Test2
            perl--Test::Harness weblint guile-file guile-line nim))
 '(compilation-message-face 'default)
 '(custom-safe-themes
   '("f2f42f0b7c53736840fc3ff5751235e3b87cc535b04ddaf3423e2926548bfbb4"
     "bb18b6d5982beeb76a37ced9211e972f84e8e76af9579456aa8cef794ae0bcb9"
     "d377dfcca68cbe7044425f87de873a0007a96187c1cbefa2b9ec360f2108ad78"
     "725195e919c94667dfbe186161d63f11799b93d74e846ec1404900f34d320c79"
     "b89b6d95670712b8742f4391416483a29d4315323a218600590160e132c70ec8"
     "2b0531a540f4b51e524f551ed7374099f9d743b4de458ade0c52ba18ee6bfe46"
     "f76e34f676ac1fbce608c5f38033c35e370509619b9a3acd02a518ef58b01107"
     "c4df9006b9eb32599d758800a32f3487c2cdf13826084511783b47d419024af2"
     "7bf34d114ec815e05a1ecb7f1acfd61ef453bfd27d12cc4c2babfa08ca1314da"
     "9cda0155ffd0cddac60729f5e821ba7955e1623ec7bcb12ca8e7219c33747e0f"
     "aad354ecde2ba0f811443573c9e6b8a45cd4a1d413cfbe7e3766b7598359a68e"
     "c8863bf29722cf36c5d293ac723fe9698e16f778326d791516dd717951ea8cd6"
     "0325a6b5eea7e5febae709dab35ec8648908af12cf2d2b569bedc8da0a3a81c1"
     "720838034f1dd3b3da66f6bd4d053ee67c93a747b219d1c546c41c4e425daf93"
     default))
 '(fci-rule-color "#373b41")
 '(flycheck-checker-error-threshold 800)
 '(highlight-changes-colors '("#FD5FF0" "#AE81FF"))
 '(highlight-tail-colors
   '(("#3C3D37" . 0) ("#679A01" . 20) ("#4BBEAE" . 30) ("#1DB4D0" . 50)
     ("#9A8F21" . 60) ("#A75B00" . 70) ("#F309DF" . 85)
     ("#3C3D37" . 100)))
 '(hl-sexp-background-color "#efebe9")
 '(inhibit-startup-screen t)
 '(magit-diff-use-overlays nil)
 '(package-selected-packages
   '(ace-window agent-shell all-the-icons-dired atom-one-dark-theme
                base16-theme bison-mode cargo catppuccin-theme
                cmake-mode counsel csharp-mode doom-modeline
                doom-themes ef-themes exec-path-from-shell go-imenu
                go-mode go-scratch gptel highlight-numbers
                highlight-quoted hydra ivy-rich js2-mode kaolin-theme
                lsp-ivy lsp-mode lua-mode magit magit-find-file
                magit-popup monokai-theme omnisharp org-roam
                org-roam-ui quickrun rust-mode toml-mode treesit-auto
                use-package which-key yaml-mode))
 '(pos-tip-background-color "#A6E22E")
 '(pos-tip-foreground-color "#272822")
 '(tool-bar-mode nil)
 '(vc-annotate-background nil)
 '(vc-annotate-color-map
   '((20 . "#F92672") (40 . "#CF4F1F") (60 . "#C26C0F") (80 . "#E6DB74")
     (100 . "#AB8C00") (120 . "#A18F00") (140 . "#989200")
     (160 . "#8E9500") (180 . "#A6E22E") (200 . "#729A1E")
     (220 . "#609C3C") (240 . "#4E9D5B") (260 . "#3C9F79")
     (280 . "#A1EFE4") (300 . "#299BA6") (320 . "#2896B5")
     (340 . "#2790C3") (360 . "#66D9EF")))
 '(vc-annotate-very-old-color nil))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:family "DejaVu Sans Mono" :foundry "PfEd" :slant normal :weight bold :height 98 :width normal))))
 '(eglot-inlay-hint-face ((t (:foreground "#5B6268" :slant italic))))
 '(font-lock-bracket-face ((t (:foreground "#abb2bf"))))
 '(font-lock-escape-face ((t (:foreground "#56b6c2"))))
 '(font-lock-function-call-face ((t (:foreground "#61afef"))))
 '(font-lock-number-face ((t (:foreground "#da8548"))))
 '(font-lock-property-name-face ((t (:foreground "#e06c75"))))
 '(font-lock-property-use-face ((t (:foreground "#e06c75"))))
 '(font-lock-punctuation-face ((t (:foreground "#abb2bf")))))
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)
