# VimProject manual QA checklist (real editors)

Run in real Vim (9.x) and Neovim with the user's actual config, tmux + real terminal (Alacritty), plus gVim.

1. Startup from ~: empty buffer, `ashik 1 [No Name]`.
2. Project A with `:tabe`: buffer-name labels, visible positions; `VimProjectTabRename` / `TabNameFromCwd` override labels (custom label with spaces must show intact).
3. Project B shows only its own workspace name/tabs.
4. Return to A: lands on last-used tab, custom label intact.
5. `gt`, `gT`, `2gt`, `2gT`, `g0`, `g$`, `:tabmove -1`; clicking a tab.
6. Search/grep use tab-local project cwd (A results under A, B find/cwd under B).
7. Shell in A keeps running while visiting B and after return.
8. Closing a tab in A keeps active workspace in A.
9. Tabline highlight groups match theme (`:hi TabLine TabLineFill TabLineSel`).
10. gVim: `guioptions` has no `e`, text tabline shows only current workspace.

Pitfalls:
- xdotool synthetic clicks are blocked on GNOME Wayland → drive mouse via real terminal input / gVim, or use tmux + manual click.
- If a subagent stalls after applying edits, read the diff yourself and finish the verification rather than re-running it.
- Save checkpoint screenshots to ~/Documents/VimProject/screenshots-taskNN/ (nvim-, vim-, gvim- prefixes); copy to phone with `scp`/laptop → `~/storage/shared/VimProject-screenshots-taskNN/`.
