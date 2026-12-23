// Checks this site's additions to the assistant's AI choice (assets/ai-providers.js).
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import test from "node:test";
import { FreeModelFallback, PacketwraithProvider } from "../assets/ai-providers.js";

test("the wallet option names the site's app, wallet, gateway and free model", () => {
  assert.deepEqual(PacketwraithProvider.wallet(), {
    app: "portfolio",
    wallet: "https://pay.packetwraith.site",
    router: "https://llm.packetwraith.site/v1",
    model: "openrouter/free",
    services: ["llm"],
  });
});

test("a free OpenRouter model gets the free router as its fallback", () => {
  const body = (model, extra = {}) => JSON.stringify({ model, messages: [{ role: "user", content: "hi" }], stream: true, ...extra });
  const busy = JSON.parse(FreeModelFallback.withFallback(body("google/gemma-4-31b-it:free")));
  assert.deepEqual(busy.models, ["google/gemma-4-31b-it:free", "openrouter/free"]);
  assert.equal(busy.model, "google/gemma-4-31b-it:free");
  assert.equal(busy.stream, true);
  // A paid model, the free router itself and a request that lists its own models stay as they are.
  for (const text of [body("openai/gpt-5.5"), body("openrouter/free"), body("x/y:free", { models: ["x/y:free"] }), "not json"]) {
    assert.equal(FreeModelFallback.withFallback(text), text);
  }
});

test("the fallback changes only chat requests to OpenRouter", async () => {
  const sent = [];
  const win = { fetch: async (input, init) => { sent.push([input, init]); return { ok: true }; } };
  const wrapped = FreeModelFallback.install(win);
  assert.equal(FreeModelFallback.install(win), wrapped, "install() wrapped fetch twice.");
  const body = JSON.stringify({ model: "nvidia/nemotron:free", messages: [] });
  await win.fetch("https://openrouter.ai/api/v1/chat/completions", { method: "POST", body, headers: { Authorization: "Bearer k" } });
  await win.fetch("https://llm.packetwraith.site/v1/chat/completions", { method: "POST", body });
  await win.fetch("https://openrouter.ai/api/v1/models", { method: "GET" });
  assert.deepEqual(JSON.parse(sent[0][1].body).models, ["nvidia/nemotron:free", "openrouter/free"]);
  assert.deepEqual(sent[0][1].headers, { Authorization: "Bearer k" });
  assert.equal(sent[1][1].body, body);
  assert.deepEqual(sent[2], ["https://openrouter.ai/api/v1/models", { method: "GET" }]);
});
