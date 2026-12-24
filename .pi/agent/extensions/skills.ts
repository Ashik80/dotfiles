/**
 * Hermes-style skill library for Pi.
 *
 * Skills are procedural memory: a SKILL.md plus optional supporting files under
 * `~/.agents/skills/<name>/` (pi's Agent Skills location) or `./.agents/skills/`.
 *
 * - `skill_manage` tool: list/view/create/patch/write_file/delete.
 * - Guards mirror Hermes: read-before-write (view a skill before patching it),
 *   name/description validation, paths confined to the skills dirs, deletes are
 *   archived (never hard-removed). Background review may only create/patch/write
 *   files — never delete — and only patches skills that were viewed this session.
 */

import { Type } from "typebox";
import { StringEnum } from "@earendil-works/pi-ai";
import {
	withFileMutationQueue,
	type ExtensionAPI,
	type ExtensionContext,
} from "@earendil-works/pi-coding-agent";
import { mkdir, readFile, readdir, rename, stat, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { basename, dirname, isAbsolute, join, relative, resolve, sep } from "node:path";

const MAX_SKILLS = 80;
const MAX_DESCRIPTION = 1024;
const MAX_FILE_CHARS = 120_000;
const NAME_PATTERN = /^[a-z0-9]+(?:-[a-z0-9]+)*$/;
const SUPPORT_DIRS = new Set(["references", "templates", "scripts", "assets"]);
const REVIEW_OPS_MAX = 4;

type Details = { action: string; name: string | null; changed: boolean; path?: string };

type SkillRecord = {
	name: string;
	description: string;
	skillDir: string;
	skillFile: string;
	root: string;
};

type ViewedState = {
	/** sessionId -> absolute paths viewed this session */
	viewed: Map<string, Set<string>>;
};

// Shared across module instances so an import from memory.ts sees the same marks.
const VIEW_STATE: ViewedState = ((globalThis as { __pipkinSkillViewState?: ViewedState })
	.__pipkinSkillViewState ??= { viewed: new Map() });

function markViewed(sessionId: string, absPath: string): void {
	if (VIEW_STATE.viewed.size > 50) VIEW_STATE.viewed.clear();
	let set = VIEW_STATE.viewed.get(sessionId);
	if (!set) {
		set = new Set();
		VIEW_STATE.viewed.set(sessionId, set);
	}
	set.add(absPath);
}

function wasViewed(sessionId: string, absPath: string): boolean {
	return VIEW_STATE.viewed.get(sessionId)?.has(absPath) ?? false;
}

export function userSkillsRoot(): string {
	return join(homedir(), ".agents", "skills");
}

function normalizeName(raw: string | undefined): string {
	const name = (raw ?? "").trim().toLowerCase();
	if (!name) throw new Error('Missing "name".');
	if (name.length > 64) throw new Error(`Skill name is too long (${name.length}/64).`);
	if (!NAME_PATTERN.test(name)) {
		throw new Error(
			`Invalid skill name "${name}": use lowercase letters, numbers and single hyphens (max 64 chars).`,
		);
	}
	return name;
}

function normalizeDescription(raw: string | undefined): string {
	const desc = (raw ?? "").replace(/\s+/g, " ").trim();
	if (!desc) throw new Error('Missing "description".');
	if (desc.length < 15) {
		throw new Error(
			'Description is too short: state what the skill does AND when the model should use it.',
		);
	}
	if (desc.length > MAX_DESCRIPTION) {
		throw new Error(`Description is too long (${desc.length}/${MAX_DESCRIPTION}).`);
	}
	return desc;
}

function yamlScalar(value: string): string {
	if (/[:#\[\]{}&*!|>'"%@`\n]|^\s|\s$/.test(value)) return JSON.stringify(value);
	return value;
}

function unquote(value: string): string {
	const text = value.trim();
	if (text.startsWith('"') && text.endsWith('"')) {
		try {
			return String(JSON.parse(text));
		} catch {
			return text.slice(1, -1);
		}
	}
	if (text.startsWith("'") && text.endsWith("'")) return text.slice(1, -1);
	return text;
}

function parseSkillFile(text: string): { name: string; description: string; body: string } {
	const normalized = text.replace(/\r\n/g, "\n");
	if (!normalized.startsWith("---\n")) {
		return { name: "", description: "", body: normalized };
	}
	const end = normalized.indexOf("\n---", 4);
	if (end === -1) return { name: "", description: "", body: normalized };
	const head = normalized.slice(4, end);
	const body = normalized.slice(end + 4).replace(/^\n+/, "");
	let name = "";
	let description = "";
	for (const line of head.split("\n")) {
		const match = /^([A-Za-z0-9_-]+):\s*(.*)$/.exec(line);
		if (!match) continue;
		if (match[1] === "name") name = unquote(match[2]);
		if (match[1] === "description") description = unquote(match[2]);
	}
	return { name, description, body };
}

function formatSkillFile(name: string, description: string, body: string): string {
	const trimmedBody = body.trim().replace(/\r\n/g, "\n");
	return `---\nname: ${name}\ndescription: ${yamlScalar(description)}\n---\n\n${trimmedBody}\n`;
}

function rootsForCwd(cwd: string): string[] {
	const roots: string[] = [];
	const add = (dir: string) => {
		if (!roots.includes(dir)) roots.push(dir);
	};
	add(userSkillsRoot());
	let current = resolve(cwd);
	for (;;) {
		add(join(current, ".agents", "skills"));
		const parent = dirname(current);
		if (parent === current) break;
		current = parent;
	}
	return roots;
}

async function pathExists(path: string): Promise<boolean> {
	try {
		await stat(path);
		return true;
	} catch {
		return false;
	}
}

async function discoverSkills(cwd: string): Promise<SkillRecord[]> {
	const records: SkillRecord[] = [];
	const seenNames = new Set<string>();
	for (const root of rootsForCwd(cwd)) {
		if (!(await pathExists(root))) continue;
		const walk = async (dir: string, depth: number): Promise<void> => {
			if (depth > 4) return;
			let entries;
			try {
				entries = await readdir(dir, { withFileTypes: true });
			} catch {
				return;
			}
			const hasSkill = entries.some((e) => e.isFile() && e.name === "SKILL.md");
			if (hasSkill && depth > 0) {
				const skillFile = join(dir, "SKILL.md");
				let parsed = { name: "", description: "" };
				try {
					parsed = parseSkillFile(await readFile(skillFile, "utf8"));
				} catch {
					return;
				}
				const dirName = basename(dir);
				const name = (parsed.name || dirName).trim();
				if (
					name &&
					parsed.description &&
					NAME_PATTERN.test(name) &&
					name.length <= 64 &&
					!seenNames.has(name)
				) {
					seenNames.add(name);
					records.push({
						name,
						description: parsed.description,
						skillDir: dir,
						skillFile,
						root,
					});
				}
				// Do not descend into a skill dir for more skills.
				return;
			}
			for (const entry of entries) {
				if (!entry.isDirectory()) continue;
				if (entry.name.startsWith(".") || entry.name === "node_modules") continue;
				await walk(join(dir, entry.name), depth + 1);
			}
		};
		await walk(root, 0);
	}
	return records.sort((a, b) => a.name.localeCompare(b.name));
}

async function findSkill(cwd: string, name: string): Promise<SkillRecord> {
	const skills = await discoverSkills(cwd);
	const skill = skills.find((s) => s.name === name);
	if (!skill) {
		const known = skills.map((s) => s.name).join(", ") || "(none)";
		throw new Error(`Unknown skill "${name}". Known skills: ${known}`);
	}
	return skill;
}

function resolveSupportPath(skill: SkillRecord, filePath: string): string {
	const cleaned = filePath.trim().replace(/\\/g, "/");
	if (!cleaned) throw new Error('Missing "file_path".');
	if (isAbsolute(cleaned)) throw new Error("file_path must be relative to the skill directory.");
	const first = cleaned.split("/")[0];
	if (!SUPPORT_DIRS.has(first)) {
		throw new Error(
			`file_path must start with one of: ${[...SUPPORT_DIRS].join(", ")}/ (got "${cleaned}").`,
		);
	}
	const target = resolve(skill.skillDir, cleaned);
	const rel = relative(resolve(skill.skillDir), target);
	if (rel.startsWith("..") || isAbsolute(rel) || rel.split(sep).includes("..")) {
		throw new Error("file_path escapes the skill directory.");
	}
	return target;
}

async function writeChecked(path: string, content: string): Promise<void> {
	if (content.length > MAX_FILE_CHARS) {
		throw new Error(`Content is too large (${content.length}/${MAX_FILE_CHARS} chars).`);
	}
	if (!content.trim()) throw new Error('Missing "content".');
	await mkdir(dirname(path), { recursive: true });
	await withFileMutationQueue(path, async () => {
		await writeFile(path, content.endsWith("\n") ? content : `${content}\n`, "utf8");
	});
}

async function createSkill(
	cwd: string,
	rawName: string | undefined,
	rawDescription: string | undefined,
	rawBody: string | undefined,
): Promise<SkillRecord> {
	const name = normalizeName(rawName);
	const description = normalizeDescription(rawDescription);
	const body = (rawBody ?? "").trim();
	if (!body) {
		throw new Error(
			'Missing "content": provide the SKILL.md body with concrete instructions, pitfalls, and verification steps.',
		);
	}
	const existing = await discoverSkills(cwd);
	if (existing.some((s) => s.name === name)) {
		throw new Error(`Skill "${name}" already exists. Use action "view" then "patch".`);
	}
	if (existing.length >= MAX_SKILLS) {
		throw new Error(
			`Skill library is full (${existing.length}/${MAX_SKILLS}). Consolidate or delete a skill first.`,
		);
	}
	const root = userSkillsRoot();
	const skillDir = join(root, name);
	const skillFile = join(skillDir, "SKILL.md");
	if (await pathExists(skillFile)) {
		throw new Error(`Skill file already exists at ${skillFile}.`);
	}
	const text = formatSkillFile(name, description, body);
	await mkdir(skillDir, { recursive: true });
	await writeChecked(skillFile, text);
	return { name, description, skillDir, skillFile, root };
}

async function patchSkillFile(
	skill: SkillRecord,
	oldText: string | undefined,
	replacement: string | undefined,
): Promise<void> {
	const needle = (oldText ?? "").trim();
	if (!needle) throw new Error('Missing "old_text".');
	const next = (replacement ?? "").trim();
	if (!next) throw new Error('Missing "content" (replacement text).');
	const current = await readFile(skill.skillFile, "utf8");
	const first = current.indexOf(needle);
	if (first === -1) throw new Error(`old_text not found in ${skill.name}/SKILL.md.`);
	if (current.indexOf(needle, first + needle.length) !== -1) {
		throw new Error("old_text appears more than once; pass a longer, unique old_text.");
	}
	const updated = current.slice(0, first) + next + current.slice(first + needle.length);
	if (updated === current) return;
	if (updated.length > MAX_FILE_CHARS) {
		throw new Error(`SKILL.md would be too large (${updated.length}/${MAX_FILE_CHARS} chars).`);
	}
	await withFileMutationQueue(skill.skillFile, async () => {
		await writeFile(skill.skillFile, updated, "utf8");
	});
}

async function archiveSkill(skill: SkillRecord): Promise<string> {
	const archiveRoot = join(skill.root, ".archive");
	await mkdir(archiveRoot, { recursive: true });
	const stamp = new Date().toISOString().replace(/[:.]/g, "-");
	let target = join(archiveRoot, `${skill.name}-${stamp}`);
	let n = 1;
	while (await pathExists(target)) target = join(archiveRoot, `${skill.name}-${stamp}-${n++}`);
	await rename(skill.skillDir, target);
	return target;
}

/** Compact index of existing skills for the background review prompt. */
export async function skillIndexForReview(cwd: string): Promise<string> {
	const skills = await discoverSkills(cwd);
	if (skills.length === 0) return "(no skills yet)";
	const lines = skills.map((s) => `- ${s.name}: ${s.description}`);
	const text = lines.join("\n");
	return text.length > 8000 ? `${text.slice(0, 8000)}\n...` : text;
}

/** Full SKILL.md text of skills viewed during this session, for grounded review patches. */
export async function viewedSkillContentsForReview(
	sessionId: string,
	cwd: string,
	maxChars = 8000,
): Promise<string> {
	const skills = await discoverSkills(cwd);
	const parts: string[] = [];
	let used = 0;
	for (const skill of skills) {
		if (!wasViewed(sessionId, skill.skillFile)) continue;
		let text = "";
		try {
			text = await readFile(skill.skillFile, "utf8");
		} catch {
			continue;
		}
		const block = `### ${skill.name} (${skill.skillFile})\n${text.trim()}`;
		if (used + block.length > maxChars) {
			parts.push(`### ${skill.name} (${skill.skillFile})\n${text.trim().slice(0, maxChars - used)}...`);
			break;
		}
		parts.push(block);
		used += block.length;
	}
	return parts.join("\n\n");
}

export type ReviewSkillOp = {
	action?: unknown;
	name?: unknown;
	description?: unknown;
	content?: unknown;
	old_text?: unknown;
	file_path?: unknown;
};

/**
 * Apply skill operations proposed by the background review.
 * Never deletes; patches/overwrites require the target to have been viewed this session.
 */
export async function applyReviewSkillOps(
	sessionId: string,
	cwd: string,
	ops: ReviewSkillOp[],
): Promise<{ changed: string[]; errors: string[] }> {
	const changed: string[] = [];
	const errors: string[] = [];
	let count = 0;
	for (const op of ops) {
		if (count >= REVIEW_OPS_MAX) break;
		count++;
		const action = typeof op.action === "string" ? op.action : "";
		const rawName = typeof op.name === "string" ? op.name : undefined;
		try {
			if (action === "delete") {
				throw new Error("background review may not delete skills");
			}
			if (action === "create") {
				const skill = await createSkill(
					cwd,
					rawName,
					typeof op.description === "string" ? op.description : undefined,
					typeof op.content === "string" ? op.content : undefined,
				);
				changed.push(`created ${skill.name}`);
				continue;
			}
			if (action === "patch") {
				const skill = await findSkill(cwd, normalizeName(rawName));
				if (!wasViewed(sessionId, skill.skillFile)) {
					throw new Error(
						`${skill.name} was not viewed this session; read-before-write required`,
					);
				}
				await patchSkillFile(
					skill,
					typeof op.old_text === "string" ? op.old_text : undefined,
					typeof op.content === "string" ? op.content : undefined,
				);
				changed.push(`patched ${skill.name}`);
				continue;
			}
			if (action === "write_file") {
				const skill = await findSkill(cwd, normalizeName(rawName));
				const filePath = typeof op.file_path === "string" ? op.file_path : "";
				const target = resolveSupportPath(skill, filePath);
				const exists = await pathExists(target);
				if (exists && !wasViewed(sessionId, target)) {
					throw new Error(
						`${skill.name}/${filePath} already exists and was not viewed this session`,
					);
				}
				const content = typeof op.content === "string" ? op.content : "";
				if (!content.trim()) throw new Error('Missing "content".');
				await writeChecked(target, content);
				changed.push(`wrote ${skill.name}/${filePath}`);
				continue;
			}
			throw new Error(`unsupported action "${action}"`);
		} catch (error) {
			errors.push(error instanceof Error ? error.message : String(error));
		}
	}
	return { changed, errors };
}

const skillManageSchema = Type.Object({
	action: StringEnum(["list", "view", "create", "patch", "write_file", "delete"] as const),
	name: Type.Optional(Type.String({ description: "Skill name (lowercase-hyphen)." })),
	description: Type.Optional(
		Type.String({ description: "For create: what the skill does AND when to use it (max 1024 chars)." }),
	),
	content: Type.Optional(
		Type.String({
			description:
				"For create: SKILL.md body. For patch: replacement text. For write_file: file content.",
		}),
	),
	old_text: Type.Optional(
		Type.String({ description: "For patch: exact existing text in SKILL.md, must match uniquely." }),
	),
	file_path: Type.Optional(
		Type.String({
			description:
				"For write_file/view: path relative to the skill dir under references/, templates/, scripts/ or assets/.",
		}),
	),
	query: Type.Optional(Type.String({ description: "For list: optional substring filter." })),
});

export default function skillsExtension(pi: ExtensionAPI) {
	pi.registerTool({
		name: "skill_manage",
		label: "Skills",
		description:
			"Read and edit reusable skills stored as SKILL.md under ~/.agents/skills (procedural memory: how to do a class of task). New/updated skills become part of Pi's skills list after /reload or next session.",
		promptSnippet: "List, view, create, patch or archive procedural skills (SKILL.md)",
		promptGuidelines: [
			"Skills are procedural memory: capture a repeatable workflow, an error→fix path, or a user correction as a skill when it will help a future session. Prefer patching an existing umbrella skill (view it first, then patch with a unique old_text) over creating narrow one-off skills.",
			"Before patch, write_file overwrite, or delete, call skill_manage action 'view' on the target in this session — read-before-write is enforced. Deletes are archived under .archive/, never hard-removed.",
			"Keep descriptions concrete: state what the skill does AND when the model should load it. Put supporting files under references/, templates/, scripts/ or assets/ via action 'write_file'.",
			"After creating or changing a skill, tell the user to run /reload (or it loads next session) for it to appear in the skills list.",
		],
		parameters: skillManageSchema,
		async execute(_toolCallId, params, _signal, _onUpdate, ctx: ExtensionContext) {
			const action = params.action;
			const sessionId = ctx.sessionManager.getSessionId();
			const cwd = ctx.cwd;

			if (action === "list") {
				const skills = await discoverSkills(cwd);
				const query = params.query?.trim().toLowerCase();
				const filtered = query
					? skills.filter(
							(s) =>
								s.name.includes(query) || s.description.toLowerCase().includes(query),
						)
					: skills;
				const text =
					filtered.length === 0
						? "No matching skills."
						: filtered.map((s) => `- ${s.name}: ${s.description} (${s.skillFile})`).join("\n");
				return {
					content: [{ type: "text", text }],
					details: { action, name: null, changed: false } satisfies Details,
				};
			}

			if (action === "view") {
				const name = normalizeName(params.name);
				const skill = await findSkill(cwd, name);
				let file = skill.skillFile;
				if (params.file_path?.trim()) {
					file = resolveSupportPath(skill, params.file_path);
				}
				let text: string;
				try {
					text = await readFile(file, "utf8");
				} catch {
					throw new Error(`File not found: ${relative(skill.skillDir, file)}`);
				}
				markViewed(sessionId, file);
				return {
					content: [{ type: "text", text: `# ${skill.name} (${file})\n\n${text}` }],
					details: { action, name, changed: false, path: file } satisfies Details,
				};
			}

			if (action === "create") {
				const skill = await createSkill(cwd, params.name, params.description, params.content);
				markViewed(sessionId, skill.skillFile);
				return {
					content: [
						{
							type: "text",
							text: `Created skill "${skill.name}" at ${skill.skillFile}. It appears in the skills list after /reload or next session.`,
						},
					],
					details: { action, name: skill.name, changed: true, path: skill.skillFile } satisfies Details,
				};
			}

			if (action === "patch") {
				const name = normalizeName(params.name);
				const skill = await findSkill(cwd, name);
				if (!wasViewed(sessionId, skill.skillFile)) {
					throw new Error(
						`Read-before-write: view skill "${name}" first with action "view", then retry the patch.`,
					);
				}
				await patchSkillFile(skill, params.old_text, params.content);
				return {
					content: [{ type: "text", text: `Patched ${skill.name}/SKILL.md.` }],
					details: { action, name, changed: true, path: skill.skillFile } satisfies Details,
				};
			}

			if (action === "write_file") {
				const name = normalizeName(params.name);
				const skill = await findSkill(cwd, name);
				const filePath = params.file_path ?? "";
				const target = resolveSupportPath(skill, filePath);
				const exists = await pathExists(target);
				if (exists && !wasViewed(sessionId, target)) {
					throw new Error(
						`Read-before-write: view ${skill.name}/${filePath} first with action "view" and file_path, then retry.`,
					);
				}
				await writeChecked(target, params.content ?? "");
				markViewed(sessionId, target);
				return {
					content: [
						{
							type: "text",
							text: `${exists ? "Updated" : "Created"} ${skill.name}/${filePath}.`,
						},
					],
					details: { action, name, changed: true, path: target } satisfies Details,
				};
			}

			if (action === "delete") {
				const name = normalizeName(params.name);
				const skill = await findSkill(cwd, name);
				if (!wasViewed(sessionId, skill.skillFile)) {
					throw new Error(
						`Read-before-write: view skill "${name}" first with action "view", then retry delete.`,
					);
				}
				const archived = await archiveSkill(skill);
				return {
					content: [
						{
							type: "text",
							text: `Archived skill "${name}" to ${archived} (not hard-deleted). Run /reload to update the skills list.`,
						},
					],
					details: { action, name, changed: true, path: archived } satisfies Details,
				};
			}

			throw new Error(`Unknown action: ${String(action)}`);
		},
	});

	pi.registerCommand("skills", {
		description: "List available skills (optional substring filter)",
		handler: async (args, ctx) => {
			const query = args.trim().toLowerCase();
			const skills = await discoverSkills(ctx.cwd);
			const filtered = query
				? skills.filter(
						(s) => s.name.includes(query) || s.description.toLowerCase().includes(query),
					)
				: skills;
			const text =
				filtered.length === 0
					? "No matching skills."
					: filtered.map((s) => `- ${s.name}: ${s.description}`).join("\n");
			ctx.ui.notify(text, "info");
		},
	});
}
