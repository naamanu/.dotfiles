;;; init.el --- Mostly-stock Emacs: evil, FP tooling, notes -*- lexical-binding: t; -*-

;;; Commentary:
;; Deliberately close to `emacs -Q': the default theme, mode line and keys,
;; plus only what Emacs lacks for this work --
;;   - evil (Vim keys) and vertico/consult for finding things,
;;   - Haskell and OCaml tooling (eglot with hls / ocamllsp, the same servers
;;     Neovim uses; GHCi, utop, dune), plus simple Python (basedpyright, ruff)
;;     C/C++ (clangd) and Go (gopls, dape + Delve for debugging) setups,
;;   - notes: Denote over ~/notes (shared with Neovim) and Org agenda/capture.
;; The previous, larger modular config is in the dotfiles git history.

;;; Code:

;; `emacs --batch -l init.el' (the validation command) implies -q, which
;; skips early-init.el and package activation.  Catch up so the check loads
;; what a real session does.
(unless (bound-and-true-p package-quickstart)
  (load (expand-file-name "early-init" user-emacs-directory) nil 'nomessage)
  (package-activate-all))

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file nil 'nomessage))

(require 'use-package)
(setq use-package-always-ensure t)

;; --- Basics ----------------------------------------------------------------

(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 64 1024 1024)
                           gc-cons-percentage 0.1)))
;; Language servers send large JSON messages.
(setq read-process-output-max (* 1024 1024))

;; Backups, auto-saves and other state under var/, not next to every file.
(defconst my/var-dir (expand-file-name "var/" user-emacs-directory))
(make-directory (expand-file-name "auto-save/" my/var-dir) t)
(setq backup-directory-alist `(("." . ,(expand-file-name "backup/" my/var-dir)))
      auto-save-file-name-transforms `((".*" ,(expand-file-name "auto-save/" my/var-dir) t))
      create-lockfiles nil
      indent-tabs-mode nil)

;; Same face and on-screen size as Ghostty: Menlo 16pt on macOS; on Linux
;; SauceCodePro Nerd Font at 12pt, since GTK renders points at 96 DPI (1.33px)
;; where macOS uses 72 DPI.  Applies to every frame, including those
;; emacsclient opens on a daemon.
(if (eq system-type 'darwin)
    (set-face-attribute 'default nil :height 160)
  (set-face-attribute 'default nil :height 120
                      :family "SauceCodePro Nerd Font Mono"))

;; Remember minibuffer history, recent files and the place in each file.
(setq savehist-file (expand-file-name "history" my/var-dir)
      recentf-save-file (expand-file-name "recentf" my/var-dir)
      save-place-file (expand-file-name "places" my/var-dir))
(savehist-mode 1)
(recentf-mode 1)
(save-place-mode 1)

;; GUI Emacs on macOS does not inherit the shell PATH; without this ghc,
;; hls, opam, ocamllsp and utop are invisible.
(use-package exec-path-from-shell
  :if (memq window-system '(mac ns))
  :config
  (setq exec-path-from-shell-arguments '("-l"))
  (add-to-list 'exec-path-from-shell-variables "OPAM_SWITCH_PREFIX")
  (exec-path-from-shell-initialize))

;; monokai-theme.el lacks the `lexical-binding' cookie Emacs 31 warns about
;; on every load (the theme does not depend on it); silence that one warning.
(require 'warnings)
(add-to-list 'warning-suppress-types '(files missing-lexbind-cookie))
(add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie))

;; Monokai (the classic TextMate port), matching Ghostty's Monokai Classic and
;; Neovim's Monokai.  Dark in both modes, like the terminal.
(defun my/drop-unspecified-box-style (spec)
  "Return face SPEC without `:style unspecified' pairs.
monokai-theme 3.5.3 boxes the mode line with `:style unspecified', which
Emacs 31 rejects in graphical frames (\"Invalid face box\"), so enabling the
theme failed and Emacs stayed on the stock look."
  (cond ((not (consp spec)) spec)
        ((and (eq (car spec) :style) (eq (car-safe (cdr spec)) 'unspecified))
         (my/drop-unspecified-box-style (cddr spec)))
        (t (cons (my/drop-unspecified-box-style (car spec))
                 (my/drop-unspecified-box-style (cdr spec))))))

(use-package monokai-theme
  :config
  ;; Load without enabling, repair the face specs, then enable.
  (load-theme 'monokai t t)
  (dolist (setting (get 'monokai 'theme-settings))
    (when (eq (car setting) 'theme-face)
      (setcar (nthcdr 3 setting) (my/drop-unspecified-box-style (nth 3 setting)))))
  (enable-theme 'monokai))

;; theme-mode(1) pushes the shared light/dark mode to every editor.  Monokai
;; has no light variant, so there is nothing to switch.
(defun my/apply-theme-mode (_mode)
  "No-op: Monokai is used regardless of the shared mode."
  nil)

;; --- Vim keys --------------------------------------------------------------

;; Pinned to MELPA: the NonGNU ELPA release predates Emacs 31 and errors with
;; (void-variable evil-mode-buffers) on every command.
(use-package evil
  :pin melpa
  :init
  ;; evil-collection needs these before evil loads.
  (setq evil-want-integration t
        evil-want-keybinding nil
        evil-want-C-u-scroll t
        evil-want-Y-yank-to-eol t
        evil-undo-system 'undo-redo
        evil-search-module 'isearch)
  :config
  (evil-set-leader '(normal visual motion) (kbd "SPC"))
  (evil-mode 1))

(use-package evil-collection
  :after evil
  :custom (evil-collection-setup-minibuffer nil) ; keep vertico's keys
  :config (evil-collection-init))

(use-package evil-surround
  :after evil
  :config (global-evil-surround-mode 1))

(use-package evil-commentary
  :after evil
  :config (evil-commentary-mode 1))

(use-package evil-org
  :after (evil org)
  :hook (org-mode . evil-org-mode)
  :config
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

;; --- Finding things --------------------------------------------------------

(use-package vertico
  :init (vertico-mode 1))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  :init (marginalia-mode 1))

(use-package consult
  :init
  (setq xref-show-definitions-function #'consult-xref
        xref-show-xrefs-function #'consult-xref)
  ;; TAB / C-M-i completion (LSP candidates included) through the minibuffer.
  (setq completion-in-region-function #'consult-completion-in-region)
  :bind (("C-x b"   . consult-buffer)
         ("M-y"     . consult-yank-pop)
         ("M-g g"   . consult-goto-line)
         ("M-g i"   . consult-imenu)
         ("M-g f"   . consult-flymake)
         ("M-s l"   . consult-line)
         ("M-s r"   . consult-ripgrep)
         ("M-s f"   . consult-fd)))

;; Built-in (Emacs 30+): the top candidate as inline ghost text; TAB accepts.
(global-completion-preview-mode 1)

;; --- Python and C/C++ ------------------------------------------------------

;; Python: basedpyright (the server Neovim uses) through Eglot, ruff for
;; formatting, the built-in REPL (C-c C-p starts it, C-c C-c sends the
;; buffer, C-c C-r the region).
(defun my/ruff-format-buffer ()
  "Format the buffer with `ruff format', keeping it untouched on errors."
  (when (executable-find "ruff")
    (let ((out (generate-new-buffer " *ruff*"))
          (file (or buffer-file-name "stdin.py")))
      (unwind-protect
          (when (zerop (call-process-region (point-min) (point-max) "ruff" nil out nil
                                            "format" "--stdin-filename" file "-"))
            (replace-buffer-contents out))
        (kill-buffer out)))))

(defun my/python-mode-defaults ()
  "Defaults for Python buffers."
  (setq-local compile-command
              (if (locate-dominating-file default-directory "pyproject.toml")
                  "uv run pytest"
                "python3 -m pytest"))
  (add-hook 'before-save-hook #'my/ruff-format-buffer nil t)
  (my/eglot-ensure-when-executable "basedpyright-langserver"))
(add-hook 'python-mode-hook #'my/python-mode-defaults)
(add-hook 'python-ts-mode-hook #'my/python-mode-defaults)

;; C/C++: clangd through Eglot (it reads compile_commands.json; generate one
;; with `bear -- make' or CMake's -DCMAKE_EXPORT_COMPILE_COMMANDS=ON).
;; M-x compile runs `make' by default.
(defun my/c-mode-defaults ()
  "Defaults for C and C++ buffers."
  (setq-local c-basic-offset 4)
  (my/eglot-ensure-when-executable "clangd"))
(dolist (hook '(c-mode-hook c++-mode-hook c-ts-mode-hook c++-ts-mode-hook))
  (add-hook hook #'my/c-mode-defaults))

;; Go: built-in go-ts-mode with gopls through Eglot (Eglot's default server
;; list already maps it).  gopls formats with gofumpt on save and organizes
;; imports first -- the settings Neovim's lsp/gopls.lua sends.  M-x compile
;; runs `go build ./...'; C-u M-x compile to edit it (e.g. `go test ./...').
(when (treesit-language-available-p 'go)
  (add-to-list 'auto-mode-alist '("\\.go\\'" . go-ts-mode)))
(when (treesit-language-available-p 'gomod)
  (add-to-list 'auto-mode-alist '("/go\\.mod\\'" . go-mod-ts-mode)))

(setq-default eglot-workspace-configuration
              '(:gopls (:gofumpt t :staticcheck t :usePlaceholders t
                        :analyses (:unusedparams t :unusedwrite t :nilness t :shadow t)
                        :hints (:assignVariableTypes t :compositeLiteralFields t
                                :constantValues t :functionTypeParameters t
                                :parameterNames t :rangeVariableTypes t))))

(defun my/go-organize-imports ()
  "Apply gopls's organize-imports action; a no-op when there is none."
  (when (eglot-managed-p)
    (ignore-errors (eglot-code-action-organize-imports (point-min) (point-max)))))

(defun my/go-mode-defaults ()
  "Defaults for Go buffers."
  (setq-local compile-command "go build ./...")
  (setq-local indent-tabs-mode t)
  ;; Depth -10: before `eglot-format-buffer', which my/eglot-format-on-save adds.
  (add-hook 'before-save-hook #'my/go-organize-imports -10 t)
  (my/eglot-ensure-when-executable "gopls"))
(add-hook 'go-ts-mode-hook #'my/go-mode-defaults)
(add-hook 'go-mod-ts-mode-hook #'my/go-mode-defaults)

;; Debugging: dape, with Delve's DAP server for Go (the adapter Neovim's
;; nvim-dap uses).  `dape' prompts for a configuration: `dlv' debugs the
;; package, `dlv-test' its tests, `dlv-test-at-point' the test around point.
;; Keys live under C-x C-a (dape's prefix) and SPC d.
(defun my/go-test-at-point-args ()
  "`-test.run' arguments selecting the Go test function around point."
  (save-excursion
    (end-of-line)
    (if (re-search-backward "^func \\(\\(?:Test\\|Benchmark\\|Fuzz\\)[[:alnum:]_]*\\)(" nil t)
        (vector "-test.run" (format "^%s$" (match-string-no-properties 1)))
      [])))

(use-package dape
  :defer t
  :commands (dape dape-breakpoint-toggle)
  :custom
  (dape-buffer-window-arrangement 'right)
  (dape-inlay-hints t)
  :config
  (dape-breakpoint-global-mode 1)
  ;; Test configs run the package of the current file, not the project root.
  (dolist (spec '((dlv-test :mode "test" :program my/go-buffer-package)
                  (dlv-test-at-point :mode "test" :program my/go-buffer-package
                                     :args my/go-test-at-point-args)))
    (let ((plist (copy-tree (alist-get 'dlv dape-configs))))
      (cl-loop for (key value) on (cdr spec) by #'cddr
               do (setq plist (plist-put plist key value)))
      (setf (alist-get (car spec) dape-configs) plist))))

(defun my/go-buffer-package ()
  "The directory (Go package) of the current buffer's file."
  (file-name-directory (expand-file-name (or buffer-file-name default-directory))))

;; --- Haskell and OCaml -----------------------------------------------------

(defun my/eglot-ensure-when-executable (command)
  "Start Eglot only when COMMAND is on PATH, so buffers stay usable without it."
  (when (executable-find command)
    (eglot-ensure)))

;; Format through the server on save where the server can format: ormolu
;; via hls, ocamlformat via ocamllsp (with an .ocamlformat), clang-format via
;; clangd.  basedpyright cannot, so Python uses ruff below instead.
(defun my/eglot-format-on-save ()
  "Format through Eglot before saving, when the server supports it."
  (when (eglot-server-capable :documentFormattingProvider)
    (add-hook 'before-save-hook #'eglot-format-buffer nil t)))

(use-package eglot
  :ensure nil
  :defer t
  :custom
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0 :format short))
  :hook (eglot-managed-mode . my/eglot-format-on-save)
  :config
  ;; Pin basedpyright: the built-in list would also accept ruff's server.
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) . ("basedpyright-langserver" "--stdio"))))

(defun my/haskell-mode-defaults ()
  "Defaults for Haskell buffers."
  (setq-local compile-command "cabal build all")
  (my/eglot-ensure-when-executable "haskell-language-server-wrapper"))

;; interactive-haskell-mode: C-c C-l loads into GHCi, C-c C-z switches to it.
(use-package haskell-mode
  :hook ((haskell-mode . my/haskell-mode-defaults)
         (haskell-mode . interactive-haskell-mode)))

;; utop.el and dune.el ship with the opam packages of the same name, so the
;; elisp always matches the installed binaries.
(defconst my/opam-site-lisp
  (when-let* ((share (and (executable-find "opam")
                          (car (ignore-errors (process-lines "opam" "var" "share"))))))
    (let ((dir (expand-file-name "emacs/site-lisp" share)))
      (and (file-directory-p dir) dir)))
  "Emacs site-lisp directory of the active opam switch, or nil.")
(when my/opam-site-lisp
  (add-to-list 'load-path my/opam-site-lisp))

(defun my/ocaml-mode-defaults ()
  "Defaults for OCaml buffers."
  (setq-local compile-command "dune build")
  ;; Project libraries in utop inside a dune project, bare utop elsewhere.
  (setq-local utop-command
              (if (locate-dominating-file default-directory "dune-project")
                  "opam exec -- dune utop . -- -emacs"
                "opam exec -- utop -- -emacs"))
  (my/eglot-ensure-when-executable "ocamllsp"))

(use-package tuareg
  :mode (("\\.ml\\'" . tuareg-mode)
         ("\\.mli\\'" . tuareg-mode))
  :hook (tuareg-mode . my/ocaml-mode-defaults))

;; Merlin features plain Eglot lacks: construct (fill a typed hole), destruct
;; (exhaustive match arms), typed-hole and enclosing-type navigation, type
;; search.  Keys on its own C-c C-* map.
(use-package ocaml-eglot
  :hook (tuareg-mode . ocaml-eglot-mode))

;; C-c C-e evaluates the phrase at point in utop, C-c C-b the buffer.
(use-package utop
  :ensure nil
  :if (and my/opam-site-lisp (locate-library "utop"))
  :hook (tuareg-mode . utop-minor-mode))

(use-package dune
  :ensure nil
  :if (and my/opam-site-lisp (locate-library "dune"))
  :mode ("\\(?:\\`\\|/\\)dune\\(?:-project\\|-workspace\\)?\\'" . dune-mode))

;; Home-grown, from ~/workspace/elisp: inline evaluation results for OCaml
;; and Haskell REPLs, and a Magit-style dune menu (C-c b).
(use-package fp-repl
  :ensure nil
  :if (file-directory-p "~/workspace/elisp/fp-repl")
  :load-path "~/workspace/elisp/fp-repl"
  :hook ((tuareg-mode haskell-mode) . fp-repl-mode))

;; Home-grown: mli-lens (the signature ocamllsp infers for this .ml, diffed
;; against the .mli you wrote) and osk-spec (odoc spec comments for a val).
(use-package ocaml-spec-kit
  :ensure nil
  :if (file-directory-p "~/workspace/elisp/ocaml-spec-kit")
  :load-path "~/workspace/elisp/ocaml-spec-kit"
  :hook (tuareg-mode . mli-lens-mode)
  :commands (mli-lens-show mli-lens-diff mli-lens-insert osk-spec-insert)
  :init
  (with-eval-after-load 'tuareg
    (define-key tuareg-mode-map (kbd "C-c i i") #'mli-lens-show)
    (define-key tuareg-mode-map (kbd "C-c i d") #'mli-lens-diff)
    (define-key tuareg-mode-map (kbd "C-c i w") #'mli-lens-insert)
    (define-key tuareg-mode-map (kbd "C-c i q") #'mli-lens-quit)
    (define-key tuareg-mode-map (kbd "C-c i s") #'osk-spec-insert)))

(use-package dune-transient
  :ensure nil
  :if (file-directory-p "~/workspace/elisp/dune-transient")
  :load-path "~/workspace/elisp/dune-transient"
  :commands dune-transient
  :init
  (with-eval-after-load 'tuareg
    (define-key tuareg-mode-map (kbd "C-c b") #'dune-transient)))

;; --- Notes -----------------------------------------------------------------

(defconst my/notes-directory
  (file-name-as-directory (expand-file-name (or (getenv "NOTES_DIR") "~/notes")))
  "Directory of Denote notes; $NOTES_DIR overrides the default ~/notes.")

(defconst my/org-directory (file-name-as-directory (expand-file-name "~/org"))
  "Org agenda and capture files.")

(defun my/org-file (name)
  "Return the path of NAME inside `my/org-directory'."
  (expand-file-name name my/org-directory))

(use-package org
  :ensure nil
  :custom
  (org-directory my/org-directory)
  (org-default-notes-file (my/org-file "inbox.org"))
  (org-agenda-files (list (my/org-file "inbox.org")
                          (my/org-file "projects.org")
                          (my/org-file "journal.org")))
  (org-todo-keywords
   '((sequence "TODO(t)" "NEXT(n)" "WAIT(w@)" "|" "DONE(d)" "CANCELLED(c@)")))
  (org-log-done 'time)
  (org-log-into-drawer t)
  (org-capture-templates
   `(("t" "Todo" entry (file+headline ,(my/org-file "inbox.org") "Tasks")
      "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n%i\n%a")
     ("i" "Idea" entry (file+headline ,(my/org-file "inbox.org") "Ideas")
      "* %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n%i\n%a")
     ("p" "Project task" entry (file+headline ,(my/org-file "projects.org") "Active")
      "* NEXT %^{Task}\n:PROPERTIES:\n:CREATED: %U\n:END:\n%a\n\n** Notes\n%?")))
  :hook (org-mode . visual-line-mode))

;; The notes are Markdown files.
(use-package markdown-mode
  :hook (markdown-mode . visual-line-mode))

;; Markdown notes with YAML front matter: the exact format Neovim writes.
(use-package denote
  :custom
  (denote-directory my/notes-directory)
  (denote-file-type 'markdown-yaml)
  (denote-known-keywords
   '("ocaml" "haskell" "racket" "sml" "python" "ml" "c" "systems" "research" "reading"))
  (denote-prompts '(title keywords))
  :config (make-directory denote-directory t))

;; [title](denote:ID) links in Markdown.
(use-package denote-markdown
  :after denote)

;; One entry per day under journal/, tag `journal' (C-c n j).
(use-package denote-journal
  :after denote)

(use-package consult-denote
  :after denote
  :config (consult-denote-mode 1))

(defvar my/notes-map (make-sparse-keymap) "Notes, capture and agenda.")
(global-set-key (kbd "C-c n") my/notes-map)
(define-key my/notes-map (kbd "n") #'denote)
(define-key my/notes-map (kbd "j") #'denote-journal-new-or-existing-entry)
(define-key my/notes-map (kbd "f") #'consult-denote-find)
(define-key my/notes-map (kbd "s") #'consult-denote-grep)
(define-key my/notes-map (kbd "l") #'denote-link)
(define-key my/notes-map (kbd "b") #'denote-backlinks)
(define-key my/notes-map (kbd "r") #'denote-rename-file-using-front-matter)
(global-set-key (kbd "C-c a") #'org-agenda)
(global-set-key (kbd "C-c c") #'org-capture)

;; --- Leader (SPC in normal/visual state) -----------------------------------

(defun my/dape-prefix ()
  "Load dape and hand the following key to `dape-global-map'."
  (interactive)
  (require 'dape)
  (set-transient-map dape-global-map))

(with-eval-after-load 'evil
  (evil-define-key '(normal visual motion) 'global
    (kbd "<leader> SPC") #'execute-extended-command
    (kbd "<leader> .")   #'find-file
    (kbd "<leader> ,")   #'consult-recent-file
    (kbd "<leader> b")   #'consult-buffer
    (kbd "<leader> /")   #'consult-ripgrep
    (kbd "<leader> p")   project-prefix-map
    (kbd "<leader> n")   my/notes-map
    (kbd "<leader> d")   #'my/dape-prefix
    (kbd "<leader> a")   #'org-agenda
    (kbd "<leader> c")   #'org-capture))

(provide 'init)
;;; init.el ends here
