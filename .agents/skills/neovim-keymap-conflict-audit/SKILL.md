---
name: neovim-keymap-conflict-audit
description: "Audit Neovim leader keymaps for conflicts/shadowing after adding or moving maps (init.lua, ftplugin, plugin-supplied maps). Use when the user changes keymaps and asks 'how about now', or before committing keymap edits."
---

# Neovim keymap conflict audit

When the user adds/moves `leader` maps in their Neovim config (init.lua, after/ftplugin/*, plugin spec files), verify before declaring it clean.

## Checklist

1. **List what changed** — the new/removed mapping(s) and their normal/visual/x mode and whether they are global or buffer-local (`after/ftplugin/<ft>.lua`, `nvim_buf_set_keymap`).
2. **Global collision check**: grep the whole config for the full leader sequence, not just the sub-prefix (e.g. a new `<leader>pc` clashes with `<leader>pc = plugger.clean` at init.lua:518).
3. **Buffer-local shadowing is silent**: a buffer-local map wins over a global one in that buffer. Always open a real buffer of the filetype (e.g. `nvim some.sql`) and dump `maparg('<leader>xx','n',false,true)` / `:nmap <leader>` there to see the effective set. Also list pre-existing ftplugin maps so they aren't mistaken for new conflicts.
4. **Commented-out / dormant plugins still count**: note them as caveats instead of conflicts (e.g. `require("sessionizer")` commented at init.lua:603 would collide `lf`/`ls` if re-enabled).
5. **Check relocation leftovers**: when moving a plugin's maps to a new prefix (VimAgents `lp/lP` → `a*`), grep for the old prefix to confirm nothing stale remains.
6. **Real-buffer verification is mandatory** — don't conclude from grep alone; report what the sql/ft buffer actually resolved.

## Fix pattern

Pick an unused sibling of the same prefix (`pc` occupied → `pb`, `pd` free) rather than redesigning the mapping scheme, then re-run steps 2–4. Report: what is clean, what remains, and the single suggested one-key fix.

## Reporting

Terse bullets: conflicts gone, remaining conflicts with file:line of the occupier, dormant caveats last, one recommended fix.
