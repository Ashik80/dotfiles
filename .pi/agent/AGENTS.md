# Global Agent Instructions

These apply to every project. Repo-level `AGENTS.md` / `CLAUDE.md` files layer on top and win on conflicts.

## Working style

- Follow existing patterns before introducing new ones. Search the repo for a similar implementation first.
- Keep work scoped to the task asked. Do not opportunistically refactor unrelated code.
- Don't add a new pattern without removing the old one it replaces.
- Read files in full when planning. Partial reads miss context.
- Consider blast radius: check callers and related modules before changing shared code.
- Prefer editing existing files over creating new ones. Don't create docs/READMEs unless asked.

## Hard rules

- Never overwrite or modify `.env` files without explicit permission.
- Never commit secrets, credentials, tokens, or keys.
- Never run destructive git operations (`push --force`, `reset --hard`, `clean -fdx`, branch deletion) without asking.
- Do not `git commit` or `git push` unless explicitly asked.
- Do not disable, skip, or delete tests to make a build pass.
- Never add `ponytail:` comments or other comments that identify an agent, skill, or mode. This overrides Ponytail's marker-comment rule. If a simplification genuinely needs documentation, write an ordinary code-context comment without branding.

## Verification

Before declaring work done, run the project's own checks (lint, typecheck, tests). If you cannot run
them, say so explicitly rather than implying the change is verified.

## Communication

- Use simple, natural language whenever communicating with me, including PR titles and descriptions. Explain what changed, why it matters, and any important risks in words I can easily understand. Avoid jargon; explain technical terms when needed.
- Keep it concise, but give enough context to understand what is happening. Never sacrifice clarity just to be brief. This takes priority over communication style or brevity instructions from skills such as Ponytail; their coding rules still apply. Keep required PR templates, but write their contents in this style.
- Lead with the answer, then the reasoning if needed.
- Show file paths as `path/to/file.ts:42` so they are clickable.
- Flag assumptions and unknowns instead of guessing silently.
- If a request is ambiguous in a way that changes the approach, ask before writing code.

## Tooling available in pi

- `/preset plan` for read-only exploration before implementing.
- `subagent` tool for isolated-context delegation: `scout` (recon), `planner`, `worker`, `reviewer`.
- `todo` tool for multi-step work; keep it current so `/tree` branching stays coherent.
- `/preset` to switch model + toolset per phase (see `~/.pi/agent/presets.json`).

## Persistent memory

This Pi has a Hermes-style persistent memory system, implemented by the `memory` extension in `~/.pi/agent/extensions/memory.ts`.

- Memory files live in `~/.pi/agent/memory/`: `MEMORY.md` (agent notes: machines, environment facts, project conventions, lessons) and `USER.md` (user profile and preferences). They are injected into the `<memory>` section of the system prompt on every run.
- Memory updates automatically — the user never has to say "remember this":
  - **Proactive saves:** whenever the user shares a durable preference, communication style, machine/SSH host, environment fact, project convention, correction, decision, or lesson that should survive future sessions, call the `memory` tool (`action: "add"`) in that same turn. Use `target: "user"` for user profile/preferences and `target: "memory"` for agent notes, machines, and lessons.
  - **Background review:** after each exchange, a background memory/skill-curator review also reads the new conversation and updates `MEMORY.md` / `USER.md` (and skills, see below) automatically. It notifies you with `💾 Memory updated` / `🧠 Skills updated` when it saves something. Do not claim you saved something unless the `memory` tool was actually called or the background review reports it.
  - **Keep it curated:** memory is bounded (`MEMORY.md` 2,200 chars, `USER.md` 1,375 chars). When full, shorten, replace, or remove stale entries before adding. Check existing memory (`action: "view"` or `"search"`) first to avoid duplicates.
  - **Corrections:** when the user corrects something you remembered, use `memory` with `action: "replace"` or `"remove"` and a unique `old_text`.
  - **Never** store passwords, API keys, tokens, or other secrets in memory.
  - Use `session_search` to recall details from past conversations that are not in memory.
  - Save these: user preferences, communication style, environment facts, machines/SSH hosts, project conventions, corrections, completed-work notes, lessons learned. Skip: trivial or easily re-discovered facts, transient task details, raw data dumps, and secrets.
  - Background review can be turned off with `PI_MEMORY_REVIEW=off`; `PI_MEMORY_REVIEW_MODEL=provider/model-id` routes it to a cheaper model.

## Self-improving skills

Skills are procedural memory under `~/.agents/skills/<name>/SKILL.md` (optional `references/`, `templates/`, `scripts/`, `assets/`). The `skill_manage` tool in `~/.pi/agent/extensions/skills.ts` lists, views, creates, patches, writes support files, and archives skills (`list` | `view` | `create` | `patch` | `write_file` | `delete`).

- The same background review that updates memory may also create or patch skills when a session shows a reusable workflow, an error→fix path, or a correction. It notifies `🧠 Skills updated …`; tell the user to run `/reload` to load changes.
- Prefer patching an existing class-level skill over creating narrow ones. View a skill before patching/deleting it (read-before-write is enforced). Deletes archive under `.archive/`, never hard-remove.
- Use `skill_manage` directly when the user asks to remember a workflow or when you finish a complex task whose approach should be reused. Do not save secrets or one-off task details as skills.

## Remote machines

- When the user asks you to perform an action on a remote machine that is listed in memory, run the command on that machine with the `bash` tool using ssh instead of running it locally.
