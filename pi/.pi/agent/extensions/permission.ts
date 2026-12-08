import type {
	ExtensionAPI,
	ToolCallEvent,
	BashToolCallEvent,
	EditToolCallEvent,
	WriteToolCallEvent,
	ExtensionContext,
} from "@earendil-works/pi-coding-agent";
import { matchesKey, Key, truncateToWidth } from "@earendil-works/pi-tui";
import * as fs from "node:fs";
import * as path from "node:path";
import * as os from "node:os";

// ---------------------------------------------------------------------------
// State
// ---------------------------------------------------------------------------

interface PermissionState {
	editFiles: string[];
	writeFiles: string[];
	bashCommands: string[];
	/**
	 * "YOLO" mode.
	 *
	 * When enabled, permission prompts get a YOLO grace period (see
	 * `yoloDelaySeconds`):
	 * - No action before the timeout => the tool call is allowed, exactly as if the
	 *   user had chosen "Yes".
	 * - An explicit choice behaves as normal (including "Always allow").
	 * - Escape makes `ctx.ui.select` resolve with a nullish value, so that must still
	 *   mean "no", never "timed out". For that reason the prompt is dismissed manually
	 *   through `signal` instead of using the dialog's `timeout` option.
	 *
	 * "Always allow" is unaffected: already-allowed tool calls are never prompted, so
	 * they never see the timeout.
	 *
	 * When disabled, prompting behaves exactly as it always has (waits for an answer).
	 *
	 * Persisted alongside the allowlist, so resuming a session (or navigating the
	 * session tree) restores the mode that was in effect at that point.
	 */
	dangerouslyAllowAllToolCalls: boolean;
	/**
	 * YOLO grace period in seconds, applied to permission prompts while YOLO mode is
	 * enabled. 0 means no prompt at all: permission prompts are auto-allowed
	 * immediately. Negative values are treated as 0.
	 */
	yoloDelaySeconds: number;
}

// YOLO mode: default grace period (seconds) before a permission prompt auto-allows
const DEFAULT_YOLO_DELAY_SECONDS = 3;

const DEFAULT_STATE: PermissionState = {
	editFiles: [],
	writeFiles: [],
	bashCommands: [],
	dangerouslyAllowAllToolCalls: false,
	yoloDelaySeconds: DEFAULT_YOLO_DELAY_SECONDS,
};

const ALLOWLIST_TYPE = "permission-allowlist";

// Footer status slot that shows the current permission mode
const YOLO_STATUS_KEY = "yolo";
const YOLO_STATUS_ON = "Permissions: YOLO";
const YOLO_STATUS_OFF = "Permissions: Ask";

// Sensitive directories that block new-file bypass
const SENSITIVE_DIRS = [
	".git",
	"node_modules",
	".pi",
	".svn",
	".hg",
	".DS_Store",
];

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

function normalizeToAbsolute(filePath: string, cwd: string): string {
	// Handle ~ prefix
	if (filePath.startsWith("~")) {
		filePath = filePath.replace(/^~/, os.homedir());
	}
	// Resolve to absolute path
	return path.resolve(cwd, filePath);
}

function normalizeToRelative(filePath: string, cwd: string): string {
	// Resolve to absolute, then back to relative from cwd
	const absolute = path.resolve(cwd, filePath);
	const relative = path.relative(cwd, absolute);
	// Normalize: remove leading ./, ensure forward slashes
	return relative.replace(/^\.\//, "").replace(/\\/g, "/");
}

function isSensitivePath(filePath: string): boolean {
	const parts = filePath.split("/");
	return parts.some((part) => SENSITIVE_DIRS.includes(part));
}

// ---------------------------------------------------------------------------
// Session state management
// ---------------------------------------------------------------------------

function restoreFromBranch(state: PermissionState, ctx: {
	sessionManager: { getBranch: () => Array<{ type: string; customType?: string; data?: unknown }> };
}): void {
	const branchEntries = ctx.sessionManager.getBranch();
	let lastAllowlistEntry: PermissionState | undefined;

	for (const entry of branchEntries) {
		if (entry.type === "custom" && entry.customType === ALLOWLIST_TYPE) {
			lastAllowlistEntry = entry.data as PermissionState | undefined;
		}
	}

	if (lastAllowlistEntry) {
		state.editFiles = lastAllowlistEntry.editFiles ?? [];
		state.writeFiles = lastAllowlistEntry.writeFiles ?? [];
		state.bashCommands = lastAllowlistEntry.bashCommands ?? [];
		// Older entries predate YOLO mode, so default them to "Ask".
		state.dangerouslyAllowAllToolCalls = lastAllowlistEntry.dangerouslyAllowAllToolCalls ?? false;
		state.yoloDelaySeconds = lastAllowlistEntry.yoloDelaySeconds ?? DEFAULT_YOLO_DELAY_SECONDS;
	}
}

function persistState(state: PermissionState, pi: ExtensionAPI): void {
	pi.appendEntry<PermissionState>(ALLOWLIST_TYPE, {
		editFiles: [...state.editFiles],
		writeFiles: [...state.writeFiles],
		bashCommands: [...state.bashCommands],
		dangerouslyAllowAllToolCalls: state.dangerouslyAllowAllToolCalls,
		yoloDelaySeconds: state.yoloDelaySeconds,
	});
}

function updateYoloStatus(ctx: ExtensionContext, enabled: boolean): void {
	if (!ctx.hasUI) return;
	ctx.ui.setStatus(YOLO_STATUS_KEY, enabled ? YOLO_STATUS_ON : YOLO_STATUS_OFF);
}

function isInAllowlist(state: PermissionState, tool: string, target: string): boolean {
	switch (tool) {
		case "edit":
			return state.editFiles.includes(target);
		case "write":
			return state.writeFiles.includes(target);
		case "bash":
			return state.bashCommands.includes(target);
		default:
			return false;
	}
}

function addToAllowlist(state: PermissionState, tool: string, target: string): void {
	switch (tool) {
		case "edit":
			if (!state.editFiles.includes(target)) {
				state.editFiles.push(target);
			}
			// Also allow writes to the same file
			if (!state.writeFiles.includes(target)) {
				state.writeFiles.push(target);
			}
			break;
		case "write":
			if (!state.writeFiles.includes(target)) {
				state.writeFiles.push(target);
			}
			break;
		case "bash":
			if (!state.bashCommands.includes(target)) {
				state.bashCommands.push(target);
			}
			break;
	}
}

// ---------------------------------------------------------------------------
// Extension
// ---------------------------------------------------------------------------

export default function (pi: ExtensionAPI) {
	registerPermissionAllowlistCommand(pi);

	// In-memory state
	const state: PermissionState = { ...DEFAULT_STATE };

	registerYoloCommand(pi, state);

	// Restore on session start
	pi.on("session_start", async (_event, ctx) => {
		restoreFromBranch(state, ctx);
		updateYoloStatus(ctx, state.dangerouslyAllowAllToolCalls);
	});

	// Restore on tree navigation
	pi.on("session_tree", async (_event, ctx) => {
		restoreFromBranch(state, ctx);
		updateYoloStatus(ctx, state.dangerouslyAllowAllToolCalls);
	});

	// Clear on shutdown
	pi.on("session_shutdown", async (_event, ctx) => {
		state.editFiles.length = 0;
		state.writeFiles.length = 0;
		state.bashCommands.length = 0;
		state.dangerouslyAllowAllToolCalls = false;
		state.yoloDelaySeconds = DEFAULT_YOLO_DELAY_SECONDS;
		if (ctx.hasUI) ctx.ui.setStatus(YOLO_STATUS_KEY, undefined);
	});

	// Permission gate for dangerous tools
	pi.on("tool_call", async (event, ctx) => {
		if (!REQUIRES_PERMISSION.includes(event.toolName)) {
			return undefined;
		}

		if (!ctx.hasUI) {
			return { block: true, reason: "Dangerous tool call blocked (no UI for confirmation)" };
		}

		// ---- write: new-file bypass ----
		if (isWriteTool(event)) {
			const absPath = normalizeToAbsolute(event.input.path, ctx.cwd);
			if (!fs.existsSync(absPath) && !isSensitivePath(absPath)) {
				// New file, not in sensitive dir — bypass and add to allowlist
				addToAllowlist(state, "write", absPath);
				addToAllowlist(state, "edit", absPath);
				persistState(state, pi);
				return undefined;
			}
		}

		// ---- Check allowlist ----
		const toolName = event.toolName;
		let target: string;

		if (isBashTool(event)) {
			target = event.input.command;
		} else if (isEditTool(event) || isWriteTool(event)) {
			target = normalizeToAbsolute(event.input.path, ctx.cwd);
		} else {
			target = "";
		}

		if (isInAllowlist(state, toolName, target)) {
			return undefined;
		}

		// Auto expand tool calls during confirmation, then restore later
		const wasExpanded = ctx.ui.getToolsExpanded();
		if (!wasExpanded) {
			ctx.ui.setToolsExpanded(true);
		}

		let choice: PromptChoice;
		try {
			choice = await showPermissionPrompt(
				event,
				ctx,
				toolName,
				target,
				state.dangerouslyAllowAllToolCalls,
				state.yoloDelaySeconds,
			);
		} finally {
			ctx.ui.setToolsExpanded(wasExpanded);
		}

		if (choice === "always") {
			addToAllowlist(state, toolName, target);
			persistState(state, pi);
			return undefined;
		}

		if (choice !== "yes") {
			let reason = "Blocked by user";
			if (toolName === "write" || toolName === 'edit') {
				reason = "Blocked by user. File state unchanged.";
			}
			return { block: true, reason };
		}

		return undefined;
	});
}

function registerYoloCommand(pi: ExtensionAPI, state: PermissionState) {
	pi.registerCommand("yolo", {
		description: `Toggle YOLO mode, or set its delay in seconds: auto-allow permission prompts (usage: /yolo [delay|on|off|status])`,
		handler: async (args, ctx) => {
			const arg = args.trim().toLowerCase();

			if (arg === "status") {
				ctx.ui.notify(
					`YOLO mode is ${state.dangerouslyAllowAllToolCalls ? "on" : "off"} (delay: ${describeDelay(state.yoloDelaySeconds)})`,
					"info",
				);
				return;
			}

			// Numeric argument: set the delay (negative values clamp to 0).
			if (/^-?\d+$/.test(arg)) {
				const seconds = Math.max(0, parseInt(arg, 10));
				state.yoloDelaySeconds = seconds;
				state.dangerouslyAllowAllToolCalls = true;
				persistState(state, pi);
				updateYoloStatus(ctx, state.dangerouslyAllowAllToolCalls);
				ctx.ui.notify(
					`YOLO mode on: permission prompts ${seconds === 0 ? "auto-allow immediately" : `auto-allow after ${seconds}s`}`,
					"warning",
				);
				return;
			}

			switch (arg) {
				case "":
				case "toggle":
					state.dangerouslyAllowAllToolCalls = !state.dangerouslyAllowAllToolCalls;
					break;
				case "on":
				case "enable":
				case "true":
				case "yes":
					state.dangerouslyAllowAllToolCalls = true;
					break;
				case "off":
				case "disable":
				case "false":
				case "no":
					state.dangerouslyAllowAllToolCalls = false;
					break;
				default:
					ctx.ui.notify("Usage: /yolo [delay|on|off|status] (delay in seconds, 0 = no prompt)", "warning");
					return;
			}

			persistState(state, pi);
			updateYoloStatus(ctx, state.dangerouslyAllowAllToolCalls);
			ctx.ui.notify(
				state.dangerouslyAllowAllToolCalls
					? `YOLO mode on: permission prompts ${describeDelay(state.yoloDelaySeconds)}`
					: "YOLO mode off: permission prompts wait for an answer",
				state.dangerouslyAllowAllToolCalls ? "warning" : "info",
			);
		},
	});
}

function describeDelay(seconds: number): string {
	return seconds === 0 ? "auto-allow immediately" : `auto-allow after ${seconds}s`;
}

function registerPermissionAllowlistCommand(pi: ExtensionAPI) {
	pi.registerCommand("permission-allowlist", {
		description: "Show permission allowlist entries",
		handler: async (_args, ctx) => {
			const state: PermissionState = { ...DEFAULT_STATE };
			restoreFromBranch(state, ctx);

			await ctx.ui.custom((tui, theme, _kb, done) => {
				let selectedTool = 0; // 0=edit, 1=write, 2=bash

				const renderLines = (width: number): string[] => {
					const lines: string[] = [];
					const title = theme.fg("accent", theme.bold("Permission Allowlist"));
					lines.push(title);
					lines.push("");

					// Tool tabs
					const tools = ["edit", "write", "bash"];
					let tabLine = "  ";
					for (let i = 0; i < tools.length; i++) {
						const prefix = i === selectedTool ? "> " : "  ";
						const color = i === selectedTool ? "accent" : "muted";
						tabLine += prefix + theme.fg(color, tools[i]);
						if (i < tools.length - 1) tabLine += "   ";
					}
					lines.push(tabLine);
					lines.push(theme.fg("border", "─".repeat(Math.max(0, width - 4))));
					lines.push("");

					// Get current tool's entries
					let entries: string[];
					switch (selectedTool) {
						case 0: entries = state.editFiles; break;
						case 1: entries = state.writeFiles; break;
						case 2: entries = state.bashCommands; break;
						default: entries = [];
					}

					if (entries.length === 0) {
						lines.push(theme.fg("muted", "  No entries"));
					} else {
						const maxWidth = Math.max(0, width - 4);
						for (const entry of entries) {
							let display = entry;
							// Truncate bash commands for display
							if (selectedTool === 2 && entry.length > 60) {
								display = entry.slice(0, 60) + "…";
							}
							lines.push("  " + truncateToWidth(display, maxWidth));
						}
					}

					lines.push("");
					lines.push(theme.fg("dim", "←→ switch tool • esc close"));

					return lines;
				};

				const component = {
					render: renderLines,
					invalidate() {},
					handleInput(data: string) {
						if (matchesKey(data, Key.left) || matchesKey(data, Key.right)) {
							if (matchesKey(data, Key.left) && selectedTool > 0) {
								selectedTool--;
							} else if (matchesKey(data, Key.right) && selectedTool < 2) {
								selectedTool++;
							}
							tui.requestRender();
						} else if (matchesKey(data, Key.escape)) {
							done(undefined);
						}
					},
				};

				return component;
			});
		},
	});
}

// ---------------------------------------------------------------------------
// Prompt display
// ---------------------------------------------------------------------------

type PromptChoice = "yes" | "no" | "always";

async function showPermissionPrompt(
	event: ToolCallEvent,
	ctx: ExtensionContext,
	toolName: string,
	target: string,
	yoloEnabled: boolean,
	yoloDelaySeconds: number,
): Promise<PromptChoice> {
	let title = "⚠️ Dangerous tool call:\n\nAllow?";

	let displayTarget: string | null = null;
	if (isBashTool(event)) {
		const command = event.input.command;
		// Truncate very long commands for display
		const displayCmd = command.length > 120 ? command.slice(0, 120) + "…" : command;
		title = `⚠️ Dangerous command:\n\n  ${displayCmd}\n\nAllow?`;
	} else if (target) {
		displayTarget = normalizeToRelative(target, ctx.cwd)
		title = `⚠️ Dangerous tool call:\n\n  ${displayTarget}\n\nAllow?`;
	}

	const options = buildOptions(toolName, displayTarget ?? target);

	if (!yoloEnabled) {
		return toChoice(await ctx.ui.select(title, options), options);
	}

	const yoloDelayMs = Math.max(0, yoloDelaySeconds) * 1000;

	if (yoloDelayMs === 0) {
		// No grace period: auto-allow without showing a prompt.
		return "yes";
	}

	// YOLO: auto-allow once the grace period elapses.
	// The dialog's own `timeout` option is deliberately unused: it dismisses with a
	// nullish result, indistinguishable from Escape ("no"). Aborting through `signal`
	// keeps the timeout distinguishable from a cancel.
	const controller = new AbortController();
	let timedOut = false;
	const timer = setTimeout(() => {
		timedOut = true;
		controller.abort();
	}, yoloDelayMs);

	const yoloTitle = `${title}\n\nAuto-allowing in ${Math.round(yoloDelayMs / 1000)}s (YOLO)`;

	try {
		const choice = await ctx.ui.select(yoloTitle, options, { signal: controller.signal });
		if (choice) return toChoice(choice, options);
		// Nullish: either the grace period elapsed (allow) or the user cancelled (block).
		return timedOut ? "yes" : "no";
	} finally {
		clearTimeout(timer);
	}
}

function toChoice(choice: string | undefined, options: string[]): PromptChoice {
	// Nullish means the dialog was cancelled (or timed out); the caller decides
	// whether a timeout means "yes", so here it stays "no".
	if (!choice) return "no";
	if (choice === options[0]) return "yes";
	if (options[2] !== undefined && choice === options[2]) return "always";
	return "no";
}

function buildOptions(toolName: string, target: string): string[] {
	switch (toolName) {
		case "edit":
			return ["Yes", "No", `Always allow edits to ${target}`];
		case "write":
			return ["Yes", "No", `Always allow writes to ${target}`];
		case "bash":
			return ["Yes", "No", "Always allow running this command (verbatim)"];
		default:
			return ["Yes", "No"];
	}
}

// ---------------------------------------------------------------------------
// Type guards
// ---------------------------------------------------------------------------

const REQUIRES_PERMISSION = ["bash", "edit", "write"];

function isBashTool(event: ToolCallEvent): event is BashToolCallEvent {
	return event.toolName === "bash";
}

function isEditTool(event: ToolCallEvent): event is EditToolCallEvent {
	return event.toolName === "edit";
}

function isWriteTool(event: ToolCallEvent): event is WriteToolCallEvent {
	return event.toolName === "write";
}
