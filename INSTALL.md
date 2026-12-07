# Installation Guide

## One-Command Setup

```sh
bash <(curl --proto '=https' --tlsv1.2 -fsSL https://raw.githubusercontent.com/naamanu/.dotfiles/main/setup.sh)
```

This single command will:

1. **Install chezmoi** (dotfile manager)
2. **Clone and deploy dotfiles** (SSH when a GitHub key is set up, HTTPS otherwise)
3. **Install development tools** (platform-appropriate)
4. **Post-install setup**: TPM and the tmux plugins it manages, set fish as default shell

The script is safe to re-run on an already-configured machine: every step checks for the tool first and collects failures into a summary instead of aborting.

## What's Managed by Chezmoi

Chezmoi manages all configuration files. The setup script only installs packages — it never writes config files.

| Config | Source path in chezmoi |
| :--- | :--- |
| fish shell | `dot_config/fish/` |
| ghostty | `dot_config/ghostty/` |
| aerospace | `dot_config/aerospace/` |
| starship | `dot_config/starship.toml` |
| neovim | `dot_config/nvim/` |
| tmux | `dot_tmux.conf`, `dot_config/tmux/` (palettes) |
| git | `dot_gitconfig.tmpl`, `dot_gitignore_global` |
| emacs | `dot_emacs.d/` |
| ocamlformat | `dot_config/ocamlformat` |
| zsh login shell (macOS) | `dot_zprofile` |
| Claude Code / Codex | `dot_claude/`, `dot_codex/` |
| bin scripts | `private_dot_local/private_bin/` (`theme-mode`, `dev-doctor`, `keys`, `menu`, desktop scripts) |

To edit a config: `chezmoi edit ~/.config/fish/config.fish --apply`

## What Gets Installed

### Both Platforms
- Core: build tools, git, curl, wget, cmake
- Shell: fish, tmux, starship, zoxide, xsel (clipboard backend for tmux-yank;
  wl-clipboard instead on a Wayland session — tmux-yank prefers wl-copy over
  xsel without checking the session type, so only one of the two is installed)
- CLI: neovim, ripgrep, fd, fzf, bat, eza, jq, yq (mikefarah), tldr (tealdeer on Linux), age, btop, yazi, atuin, glow, dust, procs, hyperfine, tokei, just, watchexec, ast-grep, xh, hurl, Slack CLI
  (on Debian/Ubuntu, neovim and the tree-sitter CLI come from official GitHub
  release binaries into `~/.local` — the apt packages are too old for this
  config, which needs Neovim ≥ 0.12 and tree-sitter CLI ≥ 0.22; Emacs likewise
  comes from the classic snap, since apt ships 29 and the config targets 30)
- Languages: Node.js (fnm), Python (uv), Rust (rustup, with rust-analyzer/clippy/rustfmt), Go (gopls, delve, goimports, gofumpt, golangci-lint; both editors use gopls, and debug through Delve: nvim-dap / dape), Lua
- Java: OpenJDK 21, Maven, Gradle, Eclipse JDT LS (Homebrew on macOS; install JDT LS separately on Linux). Both editors use JDT LS; project wrappers take precedence for builds/tests.
- C/C++: clang/clangd, clang-format, bear, lldb, valgrind (Linux)
- FP: OCaml (opam only: the compiler, dune, ocaml-lsp, odoc and utop all
  come from the opam switch; no Homebrew/distro `ocaml` or `dune`), Haskell
  (ghc, cabal, HLS, ormolu), Racket (minimal-racket), Standard ML (SML/NJ, millet), Lisp (sbcl), Idris 2
- Proof assistants: Rocq (`rocq-prover` from opam); Isabelle Emacs build
  (`Isabelle2025-2-vsce`) with downloaded components and a built HOL image. This first-time build is substantial. Idris 2 is an
  optional distro package on Linux if available.
- Emacs proof interfaces: Proof General (MELPA), idris-mode (MELPA), and
  isar-mode + lsp-isar with lsp-mode/session-async. Isabelle checkouts live in
  `~/workspace/tools/isabelle-emacs` and `~/workspace/elisp/isar-mode`; the
  command is `isabelle-emacs`, keeping it distinct from stock Isabelle.
- ML/AI & Scientific: jupyterlab and ipython (uv tools), pandoc, typst, ollama, dvisvgm (Org LaTeX previews)
- MLOps (via uv tool): mlflow, dvc, tensorboard
- LSP/Formatters: language servers, prettier, sql-formatter, stylua, ruff, basedpyright, jupytext, cmake-language-server and cmake-format (uv tools), texlab (macOS), marksman (Markdown/notes), tinymist + typstyle (Typst), hoogle (cabal, local Haskell search), shellcheck, enchant (spellcheck)
- Emacs pdf-tools build deps: poppler, automake
- Treesitter: tree-sitter CLI (parser compilation for Neovim)
- CLI extras: dust, procs, tokei, glow, hurl (Homebrew on macOS; distro package or cargo/go fallback on Linux)
- tmux: sesh session picker (`prefix s`; Homebrew on macOS, `go install` on Linux)
- Git: gh, lazygit, git-delta, difftastic (`git dft`), jj (jujutsu), git-absorb, git-lfs, pre-commit (uv tool); gh-dash extension (post-install, after `gh auth login`)
- Databases: PostgreSQL, SQLite
- Containers: Docker + lazydocker — **opt-in**, set `INSTALL_DOCKER=1`
- Fonts: Source Code Pro Nerd Font (editor and terminal face), Symbols Nerd Font (icons), plus Iosevka Comfy, JetBrains Mono, Fira Code, Hack, Inconsolata and Commit Mono Nerd Fonts for optional manual font selection
- Home-grown Emacs packages (cloned into `~/workspace/elisp/`, not
  chezmoi-managed): `fp-repl`, `dune-transient`, `mli-lens`. The Emacs config
  is guarded on these directories, so it starts fine without them — the
  features simply stay off.

### macOS Only
- Homebrew (installed automatically)
- Emacs: `emacs-app` cask (native-comp build), linked into `~/.local/bin` as `emacs`/`emacsclient`
- GNU coreutils (`gls` for Emacs Dired)
- Cloud/DevOps: awscli, terraform, kubectl, k9s
- LaTeX: MacTeX (mactex-no-gui)
- Window management: AeroSpace (tiling WM)
- Menu bar: Ice
- Apps: Ghostty (cask), Raycast, Zotero + Skim (papers; vimtex forward/inverse search)

## Post-Install Checklist

- [ ] Restart terminal (or log out/in)
- [ ] `nvim` — first start installs the plugins (vim.pack), treesitter parsers and mason tools; blink.cmp and codediff fetch their prebuilt libraries
- [ ] Log out/in for Docker group changes (Linux, only if `INSTALL_DOCKER=1`)
- [ ] `gh auth login` — authenticate GitHub CLI
- [ ] Optional: in Neovim, `:LspCopilotSignIn` (in any file) — enables Copilot inline suggestions; needs a GitHub Copilot plan
- [ ] `gh auth refresh -s admin:ssh_signing_key && gh ssh-key add ~/.ssh/id_ed25519.pub --type signing` — commits are SSH-signed when `~/.ssh/id_ed25519.pub` exists; this makes GitHub show them as Verified
- [ ] `gh extension install dlvhdr/gh-dash` — PR/issue dashboard (tmux `prefix G`)
- [ ] Zotero: install the Better BibTeX plugin; *Export Library → Better BibLaTeX*, "Keep updated", to `~/notes/references.bib` (Emacs citar reads it)
- [ ] macOS: grant Ghostty Accessibility so `cmd-\`` (quick terminal) works from any app
- [ ] `slack login` — authorize Slack CLI when developing or managing a Slack app
- [ ] `jupyter-lab --version` — verify the uv-installed JupyterLab works
- [ ] `mlenv test-project ml` — test ML project bootstrapping
- [ ] Linux/GNOME: log out and back in so the desktop extensions load
- [ ] Linux/GNOME: `desktop-theme --check` — confirm every desktop part installed
- [ ] Try `menu` (actions) and `keys` (keybinding cheatsheet)

## Troubleshooting

### macOS: Command not found after installation
```sh
source ~/.zprofile
```

### Linux: Docker permission denied
Log out and back in, then:
```sh
docker run hello-world
```

### Neovim: Plugins not loading
```sh
nvim '+lua vim.pack.update()'   # review, then :write to apply
```

### tmux: Plugin not loading
Plugins declared with `set -g @plugin` install themselves the next time the
config is read, and the config is re-sourced automatically once the clone
finishes — no `prefix + I`. If one is still missing, run the installer by hand
and reload:
```sh
~/.tmux/plugins/tpm/bin/install_plugins
tmux source-file ~/.tmux.conf
```

### Neovim: `attempt to index field 'pack'` or `'uv' (a nil value)` on startup
The running nvim is older than 0.12 (typically the distro package shadowing
the tarball install); `dev-doctor` reports it as `OLD` under "Version floors".
Check `nvim --version` and that `~/.local/bin` precedes `/usr/bin` in `$PATH`;
re-run setup.sh to install the official tarball.

## Updating

Pull the latest dotfiles and re-apply:
```sh
chezmoi update
```

Update installed packages:
```sh
# macOS
brew update && brew upgrade

# Ubuntu/Debian
sudo apt update && sudo apt upgrade

# Fedora
sudo dnf upgrade

# Arch
sudo pacman -Syu
```

## Shared editor toolchain

Emacs uses the PATH-visible language servers and formatters. Neovim installs most of its servers, formatters and debugpy with mason (`:Mason`, never auto-updated; `:MasonToolsUpdate`); clangd, ocamllsp, hls and jdtls come from their toolchains for both editors.

```sh
./setup.sh --check       # read-only bootstrap check
dev-doctor --all        # complete shared capability report
dev-doctor --json       # machine-readable report
```

Resolution order is project environment, `~/.local/bin`, then system PATH. Use project lockfiles and direnv for project-specific versions; global tools follow stable releases while editor plugins remain pinned.

### Java workflow

Open a fresh shell after setup; restart Emacs/Neovim to pick up `JAVA_HOME`.
Java 21 is the default in fish and zsh; project `.envrc` files may select another JDK.
Homebrew also installs JDK dependencies for its tooling. On macOS the Java 21 JDK
is registered under `~/Library/Java/JavaVirtualMachines` for `java_home` discovery.

- Neovim: jdtls (Homebrew's) provides completion, diagnostics and navigation.
  Current JDT LS needs JDK 25+ to run, so it runs on Homebrew's newest
  `openjdk` (a jdtls dependency) and checks code against `$JAVA_HOME`
  (JDK 21). `SPC o b` builds, `SPC o n` tests, and `,r` opens JShell.
  Maven/Gradle wrappers are preferred when present.
- Emacs: `java-ts-mode` + Eglot provide completion, diagnostics and navigation.
  `C-c l f` formats; `M-x compile` runs the detected Maven/Gradle test command.
  Java build files also identify projects outside Git. Use `M-x ansi-term`
  with `jshell` for a Java REPL.
- Editor debugging adapters and JUnit test-explorer extensions are not installed;
  run tests through Maven/Gradle and use the JDK's `jdb` when needed.
- Linux bootstrap installs distribution JDK/build tools; install Eclipse JDT LS
  separately, expose its `bin/jdtls` launcher on PATH, and give it a JDK 25+
  (`JAVA_HOME` in `after/lsp/jdtls.lua`'s `cmd_env` points at Homebrew's on
  macOS).
