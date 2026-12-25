---
name: vimproject-plugin-dev
description: "Develop/test the VimProject Vim plugin (tabbed project workspaces) on the laptop: implement TASKS.md items, keep workspace-tab behavior consistent, run the sh test suite in both Vim and Neovim, and report uncommitted changes. Use whenever working on ~/src/vim-plugin/VimProject (tabline, vimproject#tab*, terminals, VimProjectTabRename/Move)."
---

# VimProject plugin development

Repo lives on the laptop: `~/src/vim-plugin/VimProject` (run over `ssh laptop`, never locally). Spec/queue: `~/Documents/VimProject/WORKSPACES.md` and `TASKS.md` (Part A = core plugin, Part B = config/maps/QA).

## Workflow
- Read the TASKS.md item first; implement one task per sequential subagent, do not change existing test expectations.
- Plugin layout: `plugin/vimproject.vim` (commands, defaults/g:flags, load-time setup) and `autoload/vimproject.vim` (functions: `vimproject#tabs()`, `#cd()`, `#pin()`, `#tabnext()/#tabprev()/#tabfirst()/#tablast()`, `#tabmove`, `#tabline()`).
- Workspace-tab model: tabs belonging to the current workspace are identified by tab cwd; `t:vimproject_seen` (set on TabLeave) tracks last-active workspace tab; `t:vimproject_tabdir`/TabLeave+TabEnter pairing is used so closing a non-current tab does not steal focus.
- Feature flags: default-on behaviors must be opt-out via `g:vimproject_<name> = 0` (e.g. `g:vimproject_tabline`), and `:VimProjectTabRename` is registered with `-nargs=?` with a `[No Name]` fallback.
- Tabline strings: use `%#TabLineSel#`/`%#TabLine#`/`%#TabLineFill#`, real tab numbers as click targets, visible workspace-relative positions, and double `%` in buffer names.

## Verification
- Run `sh tests/run.sh` (or the suite's runner) and require exit 0 in BOTH Vim 9.1 and Neovim 0.13, on repeated runs (flaky failures hide real ones).
- Add regression tests for each task before/alongside implementation; terminal and picker tests are sensitive to which tab/split is current.
- Known pre-existing flake: fzf-based `:VimProjectRemove` tests test-suite line ~185 fails on baseline; confirm on baseline before blaming your change.
- Leave work uncommitted unless asked; report per-task bullet summary of what changed and that tests passed in both editors.
