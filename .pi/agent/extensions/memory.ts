/**
 * Hermes-style persistent memory for Pi.
 *
 * - MEMORY.md: the agent's durable notes (machines, project facts, lessons).
 * - USER.md: the user's profile and preferences.
 *
 * Both files are injected into the system prompt as the <memory> section on
 * every run, and can be edited with the `memory` tool. `session_search`
 * recalls details from earlier conversations stored under the agent sessions
 * directory.
 */

import { Type } from "typebox";
import { StringEnum, uuidv7 } from "@earendil-works/pi-ai";
import {
	getAgentDir,
	withFileMutationQueue,
	type ExtensionAPI,
	type ExtensionContext,
} from "@earendil-works/pi-coding-agent";
import { createReadStream, readFileSync } from "node:fs";
import { mkdir, readFile, readdir, stat, writeFile } from "node:fs/promises";
import { createInterface } from "node:readline";
import { join } from "node:path";
import {
	applyReviewSkillOps,
	skillIndexForReview,
	viewedSkillContentsForReview,
	type ReviewSkillOp,
} from "./skills.ts";

type Target = "memory" | "user";
type Details = { action: string; target: string | null; changed: boolean };

const HEADERS: Record<Target, string> = {
	memory: "# Memory\n\nDurable notes written by the agent. Each entry is a `- ` bullet.\n\n",
	user: "# User\n\nUser profile and preferences. Each entry is a `- ` bullet.\n\n",
};

const LIMITS: Record<Target, number> = {
	memory: 2200,
	user: 1375,
};

function memoryDir(): string {
	return join(getAgentDir(), "memory");
}

function memoryFile(target: Target): string {
	return join(memoryDir(), target === "user" ? "USER.md" : "MEMORY.md");
}

async function ensureMemoryFiles(): Promise<void> {
	await mkdir(memoryDir(), { recursive: true });
	for (const target of ["memory", "user"] as Target[]) {
		const file = memoryFile(target);
		try {
			await readFile(file, "utf8");
		} catch (error) {
			if ((error as NodeJS.ErrnoException).code !== "ENOENT") throw error;
			await writeFile(file, HEADERS[target], "utf8");
		}
	}
}

async function readTarget(target: Target): Promise<string> {
	await ensureMemoryFiles();
	return readFile(memoryFile(target), "utf8");
}

function normalizeEntry(content: string): string {
	return content.trim().replace(/\r?\n/g, " ").replace(/\s+/g, " ");
}

function requireText(value: string | undefined, name: string): string {
	const text = value?.trim();
	if (!text) throw new Error(`Missing "${name}".`);
	return text;
}

function fileName(target: Target): string {
	return target === "user" ? "USER.md" : "MEMORY.md";
}

function countEntryChars(text: string): number {
	return text
		.split("\n")
		.filter((line) => line.startsWith("- "))
		.join("\n").length;
}

async function addEntry(target: Target, content: string): Promise<{ changed: boolean; note: string; text: string }> {
	const entry = normalizeEntry(content);
	if (!entry) throw new Error("Content is empty.");

	const file = memoryFile(target);
	return withFileMutationQueue(file, async () => {
		await ensureMemoryFiles();
		let text = await readFile(file, "utf8");
		const line = `- ${entry}`;
		const already = text
			.split("\n")
			.map((l) => l.trim())
			.some((l) => l === line || l === entry);
		if (already) {
			return { changed: false, note: "Already in memory; no change made.", text };
		}
		if (!text.endsWith("\n")) text += "\n";
		const next = `${text}${line}\n`;
		const nextChars = countEntryChars(next);
		if (nextChars > LIMITS[target]) {
			throw new Error(
				`${fileName(target)} is full (${nextChars}/${LIMITS[target]} chars, over by ${nextChars - LIMITS[target]}). Shorten or remove an existing entry first, then retry.`,
			);
		}
		await writeFile(file, next, "utf8");
		return { changed: true, note: `Added to ${fileName(target)}.`, text: next };
	});
}

async function replaceEntry(
	target: Target,
	oldText: string,
	content: string,
): Promise<{ changed: boolean; note: string; text: string }> {
	const needle = requireText(oldText, "old_text");
	let replacement = normalizeEntry(content);
	if (!replacement) throw new Error("Replacement content is empty.");
	if (needle.startsWith("- ") && !replacement.startsWith("- ")) replacement = `- ${replacement}`;

	const file = memoryFile(target);
	return withFileMutationQueue(file, async () => {
		await ensureMemoryFiles();
		const text = await readFile(file, "utf8");
		const first = text.indexOf(needle);
		if (first === -1) throw new Error(`Text not found in ${target} memory: ${needle}`);
		if (text.indexOf(needle, first + needle.length) !== -1) {
			throw new Error("Text appears more than once; pass a longer, unique old_text.");
		}
		const next = text.slice(0, first) + replacement + text.slice(first + needle.length);
		if (next === text) {
			return { changed: false, note: "Memory already matches; no change made.", text };
		}
		const nextChars = countEntryChars(next);
		if (nextChars > LIMITS[target]) {
			throw new Error(
				`${fileName(target)} is full (${nextChars}/${LIMITS[target]} chars, over by ${nextChars - LIMITS[target]}). Shorten the replacement or remove an entry first.`,
			);
		}
		await writeFile(file, next, "utf8");
		return { changed: true, note: `Updated ${fileName(target)}.`, text: next };
	});
}

async function removeEntry(target: Target, oldText: string): Promise<{ changed: boolean; note: string; text: string }> {
	const needle = requireText(oldText, "old_text");
	const file = memoryFile(target);
	return withFileMutationQueue(file, async () => {
		await ensureMemoryFiles();
		const text = await readFile(file, "utf8");
		const lines = text.split("\n");
		const matches: number[] = [];
		for (let i = 0; i < lines.length; i++) {
			if (lines[i].includes(needle)) matches.push(i);
		}
		if (matches.length === 0) throw new Error(`Text not found in ${target} memory: ${needle}`);
		if (matches.length > 1) {
			throw new Error(`Text matches ${matches.length} lines; pass a longer, unique old_text.`);
		}
		lines.splice(matches[0], 1);
		const next = lines.join("\n");
		await writeFile(file, next, "utf8");
		return { changed: true, note: `Removed from ${fileName(target)}.`, text: next };
	});
}

function searchEntries(targets: Target[], query: string): string {
	const terms = query.toLowerCase().split(/\s+/).filter(Boolean);
	const output: string[] = [];
	for (const target of targets) {
		const file = memoryFile(target);
		let text = "";
		try {
			text = readFileSync(file, "utf8");
		} catch {
			continue;
		}
		for (const line of text.split("\n")) {
			const lower = line.toLowerCase();
			if (line.trim() && terms.every((term) => lower.includes(term))) {
				output.push(`${target === "user" ? "USER.md" : "MEMORY.md"}: ${line.trim()}`);
			}
		}
	}
	return output.length > 0 ? output.join("\n") : "No matching memory entries.";
}

function sectionFor(sectionName: string, content: string): string {
	const trimmed = content.trim();
	if (!trimmed) return "";
	const body = trimmed
		.split("\n")
		.filter((line) => !line.startsWith("# "))
		.join("\n")
		.trim();
	return body ? `## ${sectionName}\n${body}` : "";
}

function extractMessageText(content: unknown): string {
	if (typeof content === "string") return content;
	if (!Array.isArray(content)) return "";
	const parts: string[] = [];
	for (const part of content) {
		if (typeof part === "string") parts.push(part);
		else if (part && typeof part === "object" && "text" in part && typeof (part as { text?: unknown }).text === "string") {
			parts.push((part as { text: string }).text);
		}
	}
	return parts.join(" ");
}

async function listSessionFiles(root: string): Promise<{ path: string; mtime: number }[]> {
	const files: { path: string; mtime: number }[] = [];
	let entries;
	try {
		entries = await readdir(root, { withFileTypes: true });
	} catch {
		return files;
	}
	for (const entry of entries) {
		const full = join(root, entry.name);
		if (entry.isDirectory()) {
			files.push(...(await listSessionFiles(full)));
		} else if (entry.isFile() && entry.name.endsWith(".jsonl")) {
			try {
				const info = await stat(full);
				files.push({ path: full, mtime: info.mtimeMs });
			} catch {
				// Ignore files that disappear while scanning.
			}
		}
	}
	return files;
}

function snippetAround(text: string, index: number): string {
	const flat = text.replace(/\s+/g, " ").trim();
	const ratio = text.length > 0 ? index / text.length : 0;
	const at = Math.floor(flat.length * ratio);
	const width = 320;
	let start = Math.max(0, at - width / 2);
	const end = Math.min(flat.length, start + width);
	start = Math.max(0, end - width);
	let snippet = flat.slice(start, end);
	if (start > 0) snippet = `…${snippet}`;
	if (end < flat.length) snippet = `${snippet}…`;
	return snippet;
}

async function searchSessions(
	query: string,
	limit: number,
	role: "all" | "user" | "assistant",
): Promise<string> {
	const terms = query.toLowerCase().split(/\s+/).filter(Boolean);
	if (terms.length === 0) throw new Error("Query is empty.");
	const maxResults = Math.min(Math.max(Math.floor(limit), 1), 20);
	const files = (await listSessionFiles(join(getAgentDir(), "sessions")))
		.sort((a, b) => b.mtime - a.mtime)
		.slice(0, 60);

	const results: string[] = [];
	const perFile = new Map<string, number>();

	for (const file of files) {
		if (results.length >= maxResults) break;
		const stream = createReadStream(file.path, { encoding: "utf8" });
		const rl = createInterface({ input: stream, crlfDelay: Infinity });
		try {
			for await (const line of rl) {
				if (!line.includes('"type":"message"')) continue;
				if (line.length > 2_000_000) continue;
				let record: any;
				try {
					record = JSON.parse(line);
				} catch {
					continue;
				}
				if (record?.type !== "message") continue;
				const msgRole = record.message?.role;
				if (msgRole !== "user" && msgRole !== "assistant") continue;
				if (role !== "all" && msgRole !== role) continue;
				const text = extractMessageText(record.message?.content);
				if (!text) continue;
				const lower = text.toLowerCase();
				if (!terms.every((term) => lower.includes(term))) continue;
				const index = lower.indexOf(terms[0]);
				const name = file.path.split("/").pop() ?? file.path;
				const key = `${name}:${msgRole}`;
				const used = perFile.get(key) ?? 0;
				if (used >= 2) continue;
				perFile.set(key, used + 1);
				const stamp = typeof record.timestamp === "string" ? record.timestamp : "";
				results.push(`[${name}${stamp ? ` @ ${stamp}` : ""}] ${msgRole}: ${snippetAround(text, index)}`);
				if (results.length >= maxResults) break;
			}
		} finally {
			rl.close();
			stream.destroy();
		}
	}

	return results.length > 0 ? results.join("\n\n") : "No matching past conversations found.";
}

type ReviewOp = {
	action?: unknown;
	target?: unknown;
	content?: unknown;
	old_text?: unknown;
};

type ReviewTask = {
	ctx: ExtensionContext;
	conversation: string;
	sessionId: string;
};

const reviewedThrough = new Map<string, string>();
const reviewQueue: ReviewTask[] = [];
let reviewDraining = false;

function reviewEnabled(): boolean {
	const setting = (process.env.PI_MEMORY_REVIEW ?? process.env.PIPKIN_MEMORY_REVIEW)?.trim().toLowerCase();
	return !(setting === "0" || setting === "off" || setting === "false");
}

function selectReviewModel(ctx: ExtensionContext) {
	const spec = (process.env.PI_MEMORY_REVIEW_MODEL ?? process.env.PIPKIN_MEMORY_REVIEW_MODEL)?.trim();
	if (spec) {
		const slash = spec.indexOf("/");
		if (slash > 0) {
			const configured = ctx.modelRegistry.find(spec.slice(0, slash), spec.slice(slash + 1));
			if (configured) return configured;
		}
	}
	return ctx.model;
}

function collectNewConversation(ctx: ExtensionContext): { text: string; sessionId: string } | null {
	const sessionId = ctx.sessionManager.getSessionId();
	const branch = ctx.sessionManager.getBranch();
	const previous = reviewedThrough.get(sessionId);
	let start = 0;
	if (previous) {
		const index = branch.findIndex((entry) => entry.id === previous);
		if (index >= 0) start = index + 1;
	}
	const lastEntry = branch[branch.length - 1];
	if (lastEntry) reviewedThrough.set(sessionId, lastEntry.id);

	const from = start > 0 ? Math.max(0, start - 1) : 0;
	const lines: string[] = [];
	for (const entry of branch.slice(from)) {
		if (entry.type !== "message") continue;
		const role = entry.message.role;
		if (role !== "user" && role !== "assistant") continue;
		const text = extractMessageText(entry.message.content).trim();
		if (!text) continue;
		lines.push(`${role === "user" ? "User" : "Assistant"}: ${text}`);
	}
	const text = lines.slice(-16).join("\n\n").slice(-14000).trim();
	return text ? { text, sessionId } : null;
}

function buildMemoryReviewPrompt(
	conversation: string,
	memoryText: string,
	userText: string,
	skillIndex: string,
	viewedSkills: string,
): string {
	const viewedBlock = viewedSkills.trim()
		? `\nSkills viewed this session (full current text; only these may be patched):\n<viewed_skills>\n${viewedSkills.trim()}\n</viewed_skills>\n`
		: "\nNo skills were viewed this session, so you may only create a brand-new skill or add a new support file to an existing skill.\n";
	return `You are the background memory and skill curator for Pi, an AI coding assistant.
Review the new conversation excerpt and update persistent memory and the skill library so durable facts and reusable procedures survive future sessions. The user does not have to ask.

Current memory:
<MEMORY_MD chars="${countEntryChars(memoryText)}/${LIMITS.memory}">
${memoryText.trim()}
</MEMORY_MD>

<USER_MD chars="${countEntryChars(userText)}/${LIMITS.user}">
${userText.trim()}
</USER_MD>

Existing skills:
<skills>
${skillIndex.trim()}
</skills>
${viewedBlock}
New conversation:
<conversation>
${conversation}
</conversation>

MEMORY rules:
- target "user": user profile, preferences, communication style, expectations.
- target "memory": agent notes, environment facts, machines/SSH hosts, project conventions, lessons learned.
- Save compact, information-dense single-line entries. Skip transient task details, obvious facts, secrets/passwords/API keys/tokens, and anything already saved.
- If an existing entry is wrong or incomplete, use "replace" with a unique old_text substring from that entry and the full replacement content. Use "remove" only for entries no longer true.
- Respect the character limits shown above. If near full, output remove/replace operations before adds.
- Only propose changes directly supported by the new conversation.

SKILL rules:
- Skills are procedural memory: a class-level how-to (workflow with pitfalls and verification steps), not a diary entry. Only propose a skill op when the conversation showed a reusable workflow, an error→fix path, or a user correction that will help future sessions. Skip one-off task details.
- Prefer improving an existing skill: "patch" with a unique old_text. You may ONLY patch a skill or overwrite an existing support file that is shown in <viewed_skills>. Never guess old_text for skills you did not view; never delete a skill.
- "create" a new skill only when no existing skill covers the class of work. Provide a concrete description saying what it does and when to use it, and a SKILL.md body (instructions only, no frontmatter).
- Optional supporting files: action "write_file" with file_path under references/, templates/, scripts/ or assets/. New files only, or files shown in <viewed_skills>.
- At most 2 skill operations. Most turns need zero.
- Only propose changes directly supported by the new conversation.

Output ONLY valid JSON, no markdown or code fences:
{"operations":[{"action":"add"|"replace"|"remove","target":"memory"|"user","content":"...","old_text":"..."}],"skill_operations":[{"action":"create"|"patch"|"write_file","name":"...","description":"...","old_text":"...","file_path":"...","content":"..."}]}
Omit fields that do not apply. If nothing durable was learned, output {"operations":[],"skill_operations":[]}`;
}

function parseReviewOps(text: string): ReviewOp[] {
	const cleaned = text
		.trim()
		.replace(/^```(?:json)?\s*/i, "")
		.replace(/\s*```$/, "");
	let parsed: unknown;
	try {
		parsed = JSON.parse(cleaned);
	} catch {
		const start = cleaned.indexOf("{");
		const end = cleaned.lastIndexOf("}");
		if (start < 0 || end <= start) return [];
		try {
			parsed = JSON.parse(cleaned.slice(start, end + 1));
		} catch {
			return [];
		}
	}
	if (!parsed || typeof parsed !== "object") return [];
	const operations = (parsed as { operations?: unknown }).operations;
	if (!Array.isArray(operations)) return [];
	return operations.filter((op): op is ReviewOp => Boolean(op) && typeof op === "object").slice(0, 12);
}

function parseReviewSkillOps(text: string): ReviewSkillOp[] {
	const cleaned = text
		.trim()
		.replace(/^```(?:json)?\s*/i, "")
		.replace(/\s*```$/, "");
	let parsed: unknown;
	try {
		parsed = JSON.parse(cleaned);
	} catch {
		const start = cleaned.indexOf("{");
		const end = cleaned.lastIndexOf("}");
		if (start < 0 || end <= start) return [];
		try {
			parsed = JSON.parse(cleaned.slice(start, end + 1));
		} catch {
			return [];
		}
	}
	if (!parsed || typeof parsed !== "object") return [];
	const operations = (parsed as { skill_operations?: unknown }).skill_operations;
	if (!Array.isArray(operations)) return [];
	return operations.filter((op): op is ReviewSkillOp => Boolean(op) && typeof op === "object").slice(0, 4);
}

async function processReviewTask(task: ReviewTask): Promise<void> {
	const { ctx, conversation, sessionId } = task;
	const model = selectReviewModel(ctx);
	if (!model || !ctx.modelRegistry.hasConfiguredAuth(model)) return;

	const cwd = ctx.cwd;
	const [memoryText, userText, skillIndex, viewedSkills] = await Promise.all([
		readTarget("memory"),
		readTarget("user"),
		skillIndexForReview(cwd),
		viewedSkillContentsForReview(sessionId, cwd),
	]);
	const prompt = buildMemoryReviewPrompt(conversation, memoryText, userText, skillIndex, viewedSkills);

	let response;
	try {
		response = await ctx.modelRegistry.complete(
			model,
			{
				messages: [
					{
						role: "user",
						content: [{ type: "text", text: prompt }],
						timestamp: Date.now(),
					},
				],
			},
			{
				maxTokens: 2600,
				reasoningEffort: "low",
				cacheRetention: "none",
				sessionId: uuidv7(),
				signal: AbortSignal.timeout(30_000),
			},
		);
	} catch {
		return;
	}

	const reply = response.content
		.filter((part): part is { type: "text"; text: string } => part.type === "text")
		.map((part) => part.text)
		.join("\n");
	const ops = parseReviewOps(reply);
	const skillOps = parseReviewSkillOps(reply);
	if (ops.length === 0 && skillOps.length === 0) return;

	const priority = (op: ReviewOp): number => (op.action === "remove" ? 0 : op.action === "replace" ? 1 : 2);
	const ordered = [...ops].sort((a, b) => priority(a) - priority(b));
	let changed = 0;

	for (const op of ordered) {
		const action = typeof op.action === "string" ? op.action : "";
		const target: Target | null =
			op.target === "user" ? "user" : op.target === "memory" ? "memory" : null;
		if (!target) continue;
		try {
			if (action === "remove" && typeof op.old_text === "string") {
				const outcome = await removeEntry(target, op.old_text);
				if (outcome.changed) changed++;
			} else if (
				action === "replace" &&
				typeof op.old_text === "string" &&
				typeof op.content === "string"
			) {
				const outcome = await replaceEntry(target, op.old_text, op.content);
				if (outcome.changed) changed++;
			} else if (action === "add" && typeof op.content === "string") {
				const outcome = await addEntry(target, op.content);
				if (outcome.changed) changed++;
			}
		} catch {
			// Skip invalid or over-limit operations; the next review can fix them.
		}
	}

	let skillChanged: string[] = [];
	if (skillOps.length > 0) {
		try {
			const result = await applyReviewSkillOps(sessionId, cwd, skillOps);
			skillChanged = result.changed;
		} catch {
			// Skill ops must never break the review.
		}

	}

	if (changed > 0 || skillChanged.length > 0) {
		try {
			if (ctx.hasUI && ctx.sessionManager.getSessionId() === sessionId) {
				if (changed > 0) {
					ctx.ui.notify(`💾 Memory updated (${changed} change${changed === 1 ? "" : "s"})`, "info");
				}
				if (skillChanged.length > 0) {
					ctx.ui.notify(
						`🧠 Skills updated (${skillChanged.join(", ")}) — run /reload to load changes`,
						"info",
					);
				}
			}
		} catch {
			// Notification is best-effort.
		}
	}
}

function enqueueReview(task: ReviewTask): void {
	reviewQueue.push(task);
	if (reviewQueue.length > 6) reviewQueue.splice(0, reviewQueue.length - 6);
	if (reviewDraining) return;
	reviewDraining = true;
	void (async () => {
		try {
			while (reviewQueue.length > 0) {
				const next = reviewQueue.shift();
				if (!next) break;
				try {
					await processReviewTask(next);
				} catch {
					// Background review must never break the session.
				}
			}
		} finally {
			reviewDraining = false;
		}
	})();
}

const memoryToolSchema = Type.Object({
	action: StringEnum(["view", "add", "replace", "remove", "search"] as const),
	target: Type.Optional(
		StringEnum(["memory", "user"] as const, {
			description: "Which store: 'memory' for agent notes (default), 'user' for the user profile.",
		}),
	),
	content: Type.Optional(
		Type.String({ description: "Entry text for add, or replacement text for replace." }),
	),
	old_text: Type.Optional(
		Type.String({ description: "Exact existing text to replace or remove; must match uniquely." }),
	),
	query: Type.Optional(Type.String({ description: "Search terms for action 'search'." })),
});

const sessionSearchSchema = Type.Object({
	query: Type.String({ description: "Words to look for in past conversations (all words must appear)." }),
	limit: Type.Optional(Type.Number({ description: "Maximum matches to return (default 5, max 20)." })),
	role: Type.Optional(
		StringEnum(["all", "user", "assistant"] as const, {
			description: "Restrict matches to messages from this role (default all).",
		}),
	),
});

export default function memoryExtension(pi: ExtensionAPI) {
	pi.registerTool({
		name: "memory",
		label: "Memory",
		description:
			"Read and edit persistent memory stored in MEMORY.md (agent notes) and USER.md (user profile). Memory is automatically injected into the <memory> section of the system prompt.",
		promptSnippet: "Read or edit persistent memory (view/add/replace/remove/search)",
		promptGuidelines: [
			"Proactively save durable facts with memory action 'add' without waiting for the user to ask — as soon as the user shares a preference, communication style, machine/SSH host, environment fact, project convention, correction, or decision that should survive future sessions. Put user preferences/profile in target 'user' and environment/machines/project notes/lessons in target 'memory'.",
			"A background review also updates memory after each exchange. Check the <memory> section before adding so you do not duplicate entries; use memory action 'replace' or 'remove' with a unique old_text substring when a remembered fact is corrected or no longer true.",
			"Use memory with action 'view' or 'search' when you need to check what is already remembered beyond the injected <memory> section.",
			"Never store passwords, API keys, tokens, or other secrets in memory. Memory is bounded (MEMORY.md 2200 chars, USER.md 1375 chars); consolidate or remove stale entries when full.",
			"Use the bash tool with ssh (for example `ssh laptop '<command>'`) to run commands on a remote machine listed in memory, rather than running them locally.",
		],
		parameters: memoryToolSchema,
		async execute(_toolCallId, params, _signal, _onUpdate, _ctx) {
			const action = params.action;
			const targets: Target[] = params.target ? [params.target] : ["memory", "user"];

			if (action === "view") {
				const sections: string[] = [];
				for (const target of targets) {
					const text = await readTarget(target);
					sections.push(`### ${target === "user" ? "USER.md" : "MEMORY.md"}\n${text.trim()}`);
				}
				return {
					content: [{ type: "text", text: sections.join("\n\n") }],
					details: { action, target: params.target ?? null, changed: false } satisfies Details,
				};
			}

			if (action === "search") {
				const query = requireText(params.query ?? params.content ?? params.old_text, "query");
				const result = searchEntries(targets, query);
				return {
					content: [{ type: "text", text: result }],
					details: { action, target: params.target ?? null, changed: false } satisfies Details,
				};
			}

			const target: Target = params.target ?? "memory";
			if (action === "add") {
				const outcome = await addEntry(target, requireText(params.content, "content"));
				return {
					content: [{ type: "text", text: outcome.note }],
					details: { action, target, changed: outcome.changed } satisfies Details,
				};
			}
			if (action === "replace") {
				const outcome = await replaceEntry(
					target,
					requireText(params.old_text, "old_text"),
					requireText(params.content, "content"),
				);
				return {
					content: [{ type: "text", text: outcome.note }],
					details: { action, target, changed: outcome.changed } satisfies Details,
				};
			}
			if (action === "remove") {
				const outcome = await removeEntry(target, requireText(params.old_text, "old_text"));
				return {
					content: [{ type: "text", text: outcome.note }],
					details: { action, target, changed: outcome.changed } satisfies Details,
				};
			}

			throw new Error(`Unknown action: ${String(action)}`);
		},
	});

	pi.registerTool({
		name: "session_search",
		label: "Session Search",
		description:
			"Search earlier Pi conversations stored on disk for a keyword or phrase. Useful for recalling details that were discussed before but are not in MEMORY.md.",
		promptSnippet: "Search past conversations for a keyword or phrase",
		promptGuidelines: [
			"Use session_search when the user refers to something discussed in an earlier conversation and it is not in the <memory> section.",
		],
		parameters: sessionSearchSchema,
		async execute(_toolCallId, params, _signal, _onUpdate, _ctx) {
			const text = await searchSessions(
				params.query,
				params.limit ?? 5,
				(params.role ?? "all") as "all" | "user" | "assistant",
			);
			return {
				content: [{ type: "text", text }],
				details: { action: "session_search", target: null, changed: false } satisfies Details,
			};
		},
	});

	pi.on("before_agent_start", async (event) => {
		try {
			const [mem, user] = await Promise.all([readTarget("memory"), readTarget("user")]);
			const parts = [
				sectionFor(
					`Agent memory (MEMORY.md) [${countEntryChars(mem)}/${LIMITS.memory} chars]`,
					mem,
				),
				sectionFor(`User profile (USER.md) [${countEntryChars(user)}/${LIMITS.user} chars]`, user),
			].filter(Boolean);
			if (parts.length > 0) {
				event.systemPromptOptions.sections.memory = parts.join("\n\n");
			} else {
				delete event.systemPromptOptions.sections.memory;
			}
		} catch {
			// Memory failure should never block a run.
		}
	});

	pi.on("agent_settled", (_event, ctx) => {
		if (!reviewEnabled()) return;
		try {
			const collected = collectNewConversation(ctx);
			if (!collected) return;
			enqueueReview({ ctx, conversation: collected.text, sessionId: collected.sessionId });
		} catch {
			// Background review must never break the session.
		}
	});

	pi.registerCommand("memory", {
		description: "Show persistent memory files (optional: memory | user | review)",
		handler: async (args, ctx) => {
			const which = args.trim().toLowerCase();
			if (which === "review") {
				reviewedThrough.delete(ctx.sessionManager.getSessionId());
				ctx.ui.notify("Running memory review on the current session…", "info");
				const collected = collectNewConversation(ctx);
				if (collected) {
					enqueueReview({ ctx, conversation: collected.text, sessionId: collected.sessionId });
				} else {
					ctx.ui.notify("Nothing in this session to review.", "info");
				}
				return;
			}
			const targets: Target[] =
				which === "memory" || which === "user" ? [which] : ["memory", "user"];
			const parts: string[] = [];
			for (const target of targets) {
				parts.push(`=== ${target === "user" ? "USER.md" : "MEMORY.md"} ===\n${(await readTarget(target)).trim()}`);
			}
			ctx.ui.notify(parts.join("\n\n"), "info");
		},
	});
}
