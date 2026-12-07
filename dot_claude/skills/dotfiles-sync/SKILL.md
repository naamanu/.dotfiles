---
name: dotfiles-sync
description: Use when changing any chezmoi-managed dotfile on this machine — Emacs, Neovim, fish, tmux, ghostty, aerospace, starship, git, or Claude Code config. Covers the edit → verify → chezmoi sync loop, per-tool validation commands, and what must never be imported into the source tree. Also use when `chezmoi status`/`diff` shows unexplained drift.
---

# Syncing chezmoi-managed dotfiles

The chezmoi source tree lives at `$(chezmoi source-path)` (usually
`~/.local/share/chezmoi`). Every managed file exists twice: source copy there,
applied copy in `$HOME`. A change is not done until both match.

## Workflow

1. **Check for pre-existing drift first**: `chezmoi status`. If files you are
   NOT about to touch show as modified, report that to the user before
   proceeding — do not fold someone else's drift into your change.
2. **Edit the live target in `$HOME`** (preferred — it can be tested
   immediately). Editing source-first is fine too; then apply with a targeted
   path only: `chezmoi apply ~/.config/nvim`, never a bare `chezmoi apply`.
3. **Verify** with the matching command:
   - Emacs: `emacs --batch -l ~/.emacs.d/init.el` → exit 0, no warnings
   - Neovim: `nvim --headless +qa`, then
     `nvim --headless "+luafile $(chezmoi source-path)/.github/scripts/nvim-modules.lua" +qa`
     (the first exits 0 even when a module fails to load)
   - fish: `fish -n <changed file>`
   - tmux: `tmux -L test -f /dev/null new-session -d; tmux -L test source-file ~/.tmux.conf; tmux -L test kill-server`
     — `source-file` must exit 0 (`start-server` exits 0 even on a broken config)
   - shell scripts: `bash -n <script>`, plus `shellcheck` if available
4. **Sync back**: `chezmoi add <target-path>` for each changed file.
5. **Confirm clean**: `chezmoi status` shows nothing for the touched paths.
6. **Commit** in the source repo only when asked: short imperative subject,
   one tool per commit (`fix: restore python lsp config`).

## Never import into chezmoi

`~/.emacs.d/custom.el`, `elpa/`, `var/`,
`tree-sitter/`; `fish_variables`; caches; `.DS_Store`; `~/.claude` state
(projects, history, shell-snapshots — see `.chezmoiignore`). If `chezmoi add`
is about to pick one of these up, stop.

## Editor-specific rules

The root `AGENTS.md` in the chezmoi source repo has a section per editor —
read the relevant one before editing:

- **Emacs**: one small `init.el` (stock look, evil, Haskell/OCaml, notes).
  New packages also go in `package-selected-packages` in machine-local
  `custom.el`.
- **Neovim**: near-stock; every plugin is in `core/plugins.lua`
  (`vim.pack`). After a plugin change restart Neovim and `chezmoi add`
  `core/plugins.lua` AND `nvim-pack-lock.json`. Native LSP API only.
