/**
 * Append an OpenRouter routing variant (`:floor`, `:nitro`, ...) to outgoing
 * request model IDs, with a per-session override via `/openrouter-variant`.
 */
import type { ExtensionAPI, ExtensionContext, ModelSelectEvent } from "@earendil-works/pi-coding-agent";

const ENTRY_TYPE = "openrouter-variant";
const DEFAULT_VARIANT = "floor";
const VARIANTS = ["floor", "nitro", "online", "exacto"] as const;
const OPENROUTER_PROVIDERS = new Set(["openrouter"]);

type Variant = (typeof VARIANTS)[number];
type Route = Variant | "none";

function isVariant(value: string): value is Variant {
	return (VARIANTS as readonly string[]).includes(value);
}

function isOpenRouter(model: ExtensionContext["model"]): boolean {
	if (!model) return false;
	return OPENROUTER_PROVIDERS.has(model.provider) || /openrouter\.ai/i.test(String(model.baseUrl ?? ""));
}

function overrideFromBranch(ctx: ExtensionContext): Route | undefined {
	const branch = ctx.sessionManager.getBranch();
	for (let i = branch.length - 1; i >= 0; i--) {
		const entry = branch[i];
		if (entry.type !== "custom" || entry.customType !== ENTRY_TYPE) continue;
		const variant = (entry.data as { variant?: unknown } | undefined)?.variant;
		if (variant === "none" || (typeof variant === "string" && isVariant(variant))) return variant;
		return undefined;
	}
	return undefined;
}

function resolveRoute(ctx: ExtensionContext): Route {
	return overrideFromBranch(ctx) ?? DEFAULT_VARIANT;
}

function refreshStatus(ctx: ExtensionContext, model: ExtensionContext["model"] = ctx.model): void {
	if (!ctx.hasUI) return;
	ctx.ui.setStatus("openrouter-variant", isOpenRouter(model) ? `or:${resolveRoute(ctx)}` : undefined);
}

export default function openrouterVariant(pi: ExtensionAPI): void {
	pi.on("session_start", (_event, ctx) => refreshStatus(ctx));
	pi.on("model_select", (event: ModelSelectEvent, ctx) => refreshStatus(ctx, event.model));

	pi.on("before_provider_request", (event, ctx) => {
		const route = resolveRoute(ctx);
		if (route === "none" || !isOpenRouter(ctx.model)) return;
		const payload = event.payload as { model?: unknown } | null;
		if (!payload || typeof payload !== "object") return;
		const model = payload.model;
		if (typeof model !== "string" || model.length === 0 || model.includes(":")) return;
		return { ...payload, model: `${model}:${route}` };
	});

	pi.registerCommand("openrouter-variant", {
		description: "Set the OpenRouter routing variant for this session (floor, nitro, online, exacto, none)",
		getArgumentCompletions: (prefix) =>
			[...VARIANTS, "none", "reset"]
				.filter((value) => value.startsWith(prefix))
				.map((value) => ({ value, label: value })),
		handler: async (args, ctx) => {
			const arg = args.trim().toLowerCase();
			if (!arg) {
				ctx.ui.notify(
					`OpenRouter variant: ${resolveRoute(ctx)}${overrideFromBranch(ctx) ? " (session)" : " (default)"}`,
					"info",
				);
				return;
			}
			if (arg !== "reset" && arg !== "none" && !isVariant(arg)) {
				ctx.ui.notify(`Unknown variant: ${arg}. Use ${[...VARIANTS, "none", "reset"].join(", ")}`, "error");
				return;
			}
			pi.appendEntry(ENTRY_TYPE, { variant: arg === "reset" ? null : arg });
			refreshStatus(ctx);
			ctx.ui.notify(`OpenRouter variant: ${resolveRoute(ctx)}`, "info");
		},
	});
}
