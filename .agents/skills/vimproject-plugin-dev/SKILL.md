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
- New commands (e.g. `:VimProjectClose` / `:VimProjectClose!`, implemented via `vimproject#close(force)`): before implementing, confirm semantics with the user (scope: current workspace vs fzf-picked workspace; behavior when only open workspace; modified buffers forced via `!` or not) and give one clear recommendation. Adopted semantics: close current workspace's tabs, jump to another workspace's last-active tab, warn if only workspace, refuse modified buffers without `!`, leave files/`.project` markers/saved-project registry untouched; tests cover each case.
- Tabline overflow: when tabs exceed `&columns`, keep the active tab fully visible by computing visible width of workspace header + tab labels and rendering a contiguous window around the active tab (take neighbours right then left as fit), keeping real tab numbers/positions. Required look (user preference after correction): show `<` when tabs are hidden on the left, `>` when hidden on the right (both when hidden on both sides), and clip edge tabs mid-label (truncated) rather than dropping whole tabs; when everything fits, output is unchanged. Fixed-width clipping — no ellipsis outside those arrows. Verify: add tests for active-only-fits, first+followers, last+predecessors, return to tab 1; run `sh tests/run.sh` exit 0 in Vim 9.1 + Neovim 0.13; check in real `vim`/`nvim` at `set columns=60` with ~8 long-named tabs on tab 1, middle, last, then back to 1; update README.

## Verification
- Run `sh tests/run.sh` (or the suite's runner) and require exit 0 in BOTH Vim 9.1 and Neovim 0.13, on repeated runs (flaky failures hide real ones).
- Add regression tests for each task before/alongside implementation; terminal and picker tests are sensitive to which tab/split is current.
- Known pre-existing flake: fzf-based `:VimProjectRemove` tests test-suite line ~185 fails on baseline; confirm on baseline before blaming your change.
- Leave work uncommitted unless asked; report per-task bullet summary of what changed and that tests passed in both editors.
- Style experiments (tabline colors/padding/separators): commit the current good state first (user prefers "commit before making any change"), keep the experiment uncommitted until approved, update tests+README, then refresh screenshots to `~/Documents/VimProject/tabline-{vim,nvim}.png` and copy to phone `~/storage/shared/Pictures/VimProject/`.
- Tabline highlight styling: never hardcode colors. Derive new highlight groups at load from existing groups (`hi! default`/`hi` copy, e.g. `VimProjectWorkspaceSel` = DiffText + bold for the active workspace `[n name]` brackets) and re-derive them on `ColorScheme`. Put click targets (`%T`..`%T` / tab numbers) before any padding so the whole segment stays clickable; keep `%<` truncation. A tabline segment can use only one highlight group, so per-segment bold/extra attrs require a custom derived group (e.g. `VimProjectWorkspaceSel` = copy of resolved `DiffText` + bold, re-derived on `ColorScheme`); after a manual `:hi DiffText ...` run `:doautocmd ColorScheme` to refresh. When changing tabline layout, update README + tabline tests together and require `sh tests/run.sh` exit 0 in Vim 9.1 + Neovim 0.13.
