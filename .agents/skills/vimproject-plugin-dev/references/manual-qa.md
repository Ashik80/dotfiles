# Manual QA of VimProject in real Vim / Neovim (laptop)

Run this after config-level changes (tabline, rename, mappings) instead of trusting unit tests alone.

## Setup
- Run inside tmux + real Alacritty/Terminal (GNOME session) over ssh; never headless `nvim -l`.
- Use the user's real config both ways: Vim 9.1 (`vim`) and Neovim 0.13 (`nvim`), plus gVim when GUI options matter.
- Save a numbered screenshot at each checkpoint to `~/Documents/VimProject/screenshots-task11/` (nvim-*.png, vim-*.png, gvim-*.png) so the user can re-verify.

## Checklist (checkpoints)
1. Bare startup (no project): empty buffer, label `user 1 [No Name]`.
2. Project A: `:tabe` files → buffer-name labels, session numbers; `VimProjectTabRename` and `TabNameFromCwd` override labels; custom label with spaces displays intact.
3. Switch to Project B → only B's workspace name/tabs.
4. Return to A → lands on last-used tab, custom label preserved.
5. Motions: `gt`, `gT`, `2gt`, `2gT`, `g0`, `g$`, `:tabmove -1`; then clicking a tab.
6. Search/grep runs in tab-local project cwd (A results all under A, B find under B).
7. Shell buffer keeps running while visiting another project and after returning.
8. Closing a tab keeps the active workspace.
9. Tabline highlight groups match the config theme (`:hi TabLine`, `TabLineFill`, `TabLineSel` bold).
10. gVim: `:set guioptions?` shows no `e`; text tabline shows only the current workspace.

## Pitfalls
- `xdotool` synthetic clicks are blocked on GNOME Wayland: verify tab clicking with real Neovim mouse input and a mouse click in the Vim terminal buffer, not xdotool.
- Rename callers must pass the raw name (no `fnameescape()`), otherwise spaces render as escaped; verify with a label containing a space.
- If a subagent gets stuck after applying edits, inspect `git diff` yourself, re-run the editor checks, and report what it left unverified instead of rerunning the task.
