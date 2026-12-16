import assert from "node:assert/strict";
import openrouterVariant from "./index.ts";

function harness({ entries = [], model = { provider: "openrouter", baseUrl: "https://openrouter.ai/api/v1" } } = {}) {
	const handlers = new Map();
	const commands = new Map();
	const statuses = [];
	const pi = {
		on: (name, handler) => handlers.set(name, handler),
		registerCommand: (name, def) => commands.set(name, def),
		appendEntry: (customType, data) => entries.push({ type: "custom", customType, data }),
	};
	openrouterVariant(pi);
	const ctx = {
		model,
		hasUI: true,
		sessionManager: { getBranch: () => entries },
		ui: { setStatus: (key, text) => statuses.push(text), notify: () => {} },
	};
	const request = (payload, m = model) => handlers.get("before_provider_request")({ type: "before_provider_request", payload }, { ...ctx, model: m });
	return { request, commands, ctx, entries, statuses };
}

{
	const h = harness();
	assert.deepEqual(h.request({ model: "z-ai/glm-5.4", temperature: 0 }), { model: "z-ai/glm-5.4:floor", temperature: 0 });
	assert.equal(h.request({ model: "z-ai/glm-5.4:free" }), undefined, "explicit suffix passes through");
	assert.equal(h.request({ model: "gpt-5" }, { provider: "openai" }), undefined, "other providers untouched");
	assert.equal(
		h.request({ model: "gpt-5" }, { provider: "acme", baseUrl: "https://api.acme.example/v1" }),
		undefined,
		"other providers with their own baseUrl untouched",
	);
	assert.equal(
		h.request({ model: "openai/gpt-5" }, { provider: "acme", baseUrl: "https://openrouter.ai/api/v1" }).model,
		"openai/gpt-5:floor",
		"providers pointed at openrouter.ai are rewritten",
	);
	assert.equal(h.request({ model: "x:batch" }), undefined);
	assert.equal(h.request({ model: 42 }), undefined);
	assert.equal(h.request(null), undefined);
}

{
	const h = harness();
	await h.commands.get("openrouter-variant").handler("nitro", h.ctx);
	assert.equal(h.request({ model: "z-ai/glm-5.4" }).model, "z-ai/glm-5.4:nitro");
	assert.equal(h.statuses.at(-1), "or:nitro");
	await h.commands.get("openrouter-variant").handler("none", h.ctx);
	assert.equal(h.request({ model: "z-ai/glm-5.4" }), undefined);
	await h.commands.get("openrouter-variant").handler("reset", h.ctx);
	assert.equal(h.request({ model: "z-ai/glm-5.4" }).model, "z-ai/glm-5.4:floor");
	await h.commands.get("openrouter-variant").handler("bogus", h.ctx);
	assert.equal(h.entries.length, 3, "invalid variant is not persisted");
}

{
	const entries = [{ type: "custom", customType: "openrouter-variant", data: { variant: "exacto" } }];
	const h = harness({ entries: [...entries, { type: "message" }] });
	assert.equal(h.request({ model: "z-ai/glm-5.4" }).model, "z-ai/glm-5.4:exacto", "override restored from branch");
}

{
	const h = harness({ model: { provider: "openrouter", baseUrl: "https://openrouter.ai/api/v1" } });
	await h.commands.get("openrouter-variant").handler("", h.ctx);
	assert.equal(h.entries.length, 0);
}

console.log("openrouter-variant: all checks passed");
