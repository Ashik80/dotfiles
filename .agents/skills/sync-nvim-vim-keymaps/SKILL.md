---
name: sync-nvim-vim-keymaps
description: Port or swap leader keymaps between Neovim (~/.config/nvim/init.lua) and Vim (~/dotfiles/.vimrc on laptop) so both editors stay in sync. Use when adding, moving, or interchanging VimProject/VimAgents/SQL leader mappings.
---

# Sync Neovim ↔ Vim leader keymaps

Use when a leader mapping change must land in both the Neovim and Vim configs, especially when swapping two keys (e.g. `lf` ↔ `lw`).

## Files

- Neovim: `~/.config/nvim/init.lua` (on the laptop)
- Vim: `~/dotfiles/.vimrc` (laptop; symlinked to `~/.vimrc`)

## Workflow

1. Read the relevant mapping block in `init.lua` to get the current Neovim state (plugin maps, option buffer-local SQL maps, etc.).
2. Update `init.lua` first, then mirror the exact same `<leader>` keys in `~/dotfiles/.vimrc` using `:VimProject...<CR>`-style commands.
3. When replacing old mapping families (e.g. old `<leader>f*` or `<leader>l*`), remove the old ones so there are no duplicates.
4. For swaps, change both directions in both files in one pass (`A → B`, `B → A`) and re-read to confirm.

## Verify

- Start Vim with the real symlinked config and confirm mappings register without conflicts:
  - `vim -u ~/.vimrc -c 'verbose map <leader>lf'` (also check the swapped key and neighbours like `lg`, `lv`).
  - For Neovim, run `nvim --headless` with the real `init.lua` or inspect `:map` in a live session.
- A pre-existing `E154: Duplicate tag "colorhighlighter.txt"` warning from an old Vim plugin doc is harmless and unrelated to keymaps.
- Report uncommitted file changes explicitly since `~/.vimrc` lives in `~/dotfiles`.
