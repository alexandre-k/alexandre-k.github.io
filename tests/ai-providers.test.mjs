// Checks this site's additions to the AI model settings (assets/ai-providers.js).
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import test from "node:test";
import { ModelPicker, OtariIssuer, PacketwraithProvider } from "../assets/ai-providers.js";

const OPENROUTER_LIST = {
  data: [
    {
      id: "google/gemma-4-31b-it:free",
      name: "Google: Gemma 4 31B (free)",
      pricing: { prompt: "0", completion: "0" },
      architecture: { output_modalities: ["text"] },
      supported_parameters: ["tools", "temperature"],
    },
    {
      id: "meta/llama-free-chat",
      name: "Meta: Llama chat",
      pricing: { prompt: "0", completion: "0" },
      architecture: { output_modalities: ["text"] },
      supported_parameters: ["temperature"],
    },
    {
      id: "openai/gpt-5.5",
      name: "OpenAI: GPT-5.5",
      pricing: { prompt: "0.000005", completion: "0.00002" },
      supported_parameters: ["tools"],
    },
    {
      id: "acme/image-maker:free",
      name: "Acme: Image maker (free)",
      pricing: { prompt: "0", completion: "0" },
      architecture: { output_modalities: ["image"] },
    },
    {
      id: "openrouter/auto",
      name: "Auto router",
      pricing: { prompt: "-1", completion: "-1" },
    },
  ],
};

/**
 * Make a fetch stand-in that answers with a body and records each call.
 *
 * :param body: The JSON body to answer with.
 * :param ok: Whether the answer is a success.
 * :return: The stand-in, with a `calls` list.
 */
function fakeFetch(body, ok = true) {
  const calls = [];
  const fetchFn = async (url, options) => {
    calls.push({ url, options });
    return { ok, json: async () => body };
  };
  fetchFn.calls = calls;
  return fetchFn;
}

test("OpenRouter's free text models are listed, tool-capable ones first", () => {
  const models = ModelPicker.freeOpenRouterModels(OPENROUTER_LIST);
  assert.deepEqual(models.map((model) => model.id), ["google/gemma-4-31b-it:free", "meta/llama-free-chat"]);
  assert.equal(models[1].label, "Meta: Llama chat (no tool use)");
});

test("OpenRouter's list is read without the visitor's key", async () => {
  const fetchFn = fakeFetch(OPENROUTER_LIST);
  const models = await ModelPicker.listModels("https://openrouter.ai/api/v1", "sk-or-secret", fetchFn);
  assert.equal(models.length, 2);
  assert.equal(fetchFn.calls[0].url, ModelPicker.OPENROUTER_MODELS_URL);
  assert.deepEqual(fetchFn.calls[0].options.headers, {});
});

test("the gateway's models are listed with the visitor's key, and only with one", async () => {
  const fetchFn = fakeFetch({ data: [{ id: "qwen3-8b" }, { id: "openrouter/free" }, { id: "qwen3-8b" }] });
  assert.equal(await ModelPicker.listModels(PacketwraithProvider.ROUTER, "", fetchFn), null);
  assert.equal(fetchFn.calls.length, 0);
  const models = await ModelPicker.listModels(`${PacketwraithProvider.ROUTER}/`, "bk_test", fetchFn);
  assert.deepEqual(models.map((model) => model.id), ["openrouter/free", "qwen3-8b"]);
  assert.equal(fetchFn.calls[0].url, "https://llm.packetwraith.site/v1/models");
  assert.equal(fetchFn.calls[0].options.headers.Authorization, "Bearer bk_test");
});

test("a provider that refuses or has no list gives no picker", async () => {
  assert.equal(await ModelPicker.listModels(PacketwraithProvider.ROUTER, "bk_bad", fakeFetch({}, false)), null);
  assert.equal(await ModelPicker.listModels("https://api.example/v1", "key", fakeFetch({ data: [] })), null);
  const failing = async () => { throw new Error("offline"); };
  assert.equal(await ModelPicker.listModels("https://api.example/v1", "key", failing), null);
});

test("the gateway is added to the provider list once, without a provider link", () => {
  const providers = [{ name: "Groq", keyPrefixes: ["gsk_"] }];
  PacketwraithProvider.register(providers);
  PacketwraithProvider.register(providers);
  assert.equal(providers.length, 2);
  assert.equal(providers[1].router, "https://llm.packetwraith.site/v1");
  assert.deepEqual(providers[1].keyPrefixes, ["bk_"]);
  assert.equal(providers[1].button, false);
});

test("the wallet popup asks for an llm key for this origin", () => {
  const url = new URL(PacketwraithProvider.connectUrl("https://me.packetwraith.site"));
  assert.equal(url.origin, "https://pay.packetwraith.site");
  assert.equal(url.searchParams.get("connect"), "portfolio");
  assert.equal(url.searchParams.get("origin"), "https://me.packetwraith.site");
  assert.equal(url.searchParams.get("services"), "llm");
});

test("only the wallet's own answer to this page gives a key", () => {
  const popup = {};
  const good = {
    origin: "https://pay.packetwraith.site",
    source: popup,
    data: { type: "billing:connected", app: "portfolio", api_key: " bk_abc " },
  };
  assert.equal(PacketwraithProvider.keyFromMessage(good, popup), "bk_abc");
  assert.equal(PacketwraithProvider.keyFromMessage({ ...good, origin: "https://evil.example" }, popup), "");
  assert.equal(PacketwraithProvider.keyFromMessage({ ...good, source: {} }, popup), "");
  assert.equal(PacketwraithProvider.keyFromMessage({ ...good, data: { ...good.data, app: "news" } }, popup), "");
  assert.equal(PacketwraithProvider.keyFromMessage({ ...good, data: { ...good.data, api_key: "sk-other" } }, popup), "");
});

test("Otari's reply may name either of its addresses, and nothing else", () => {
  const fresh = () => ({ ISSUER: "https://otari.ai" });
  assert.equal(OtariIssuer.prepare(fresh(), "?code=x&state=y&iss=https://api.otari.ai"), "https://api.otari.ai");
  assert.equal(OtariIssuer.prepare(fresh(), "?code=x&state=y&iss=https%3A%2F%2Fotari.ai"), "https://otari.ai");
  assert.equal(OtariIssuer.prepare(fresh(), "?code=x&state=y&iss=https://evil.example"), "https://otari.ai");
  assert.equal(OtariIssuer.prepare(fresh(), ""), "https://otari.ai");
});

test("a sign-in that Otari answers from https://api.otari.ai now connects", async () => {
  const { OtariConnect } = await import("../runtime/otari-connect.js");
  const storage = () => {
    const items = new Map();
    return {
      getItem: (key) => (items.has(key) ? items.get(key) : null),
      setItem: (key, value) => items.set(key, String(value)),
      removeItem: (key) => items.delete(key),
    };
  };
  globalThis.sessionStorage = storage();
  globalThis.localStorage = storage();
  globalThis.history = { replaceState() {} };
  globalThis.document = { cookie: "" };
  const reply = "?code=one-time&state=s1&iss=https://api.otari.ai";
  globalThis.location = { origin: "https://me.packetwraith.site", pathname: "/", search: reply, hash: "", protocol: "https:" };
  globalThis.fetch = async () => ({ ok: true, json: async () => ({ access_token: "otk_test" }) });
  const pending = { verifier: "v", state: "s1", path: "/", search: "", hash: "", startedAt: Date.now() };
  const saved = OtariConnect.ISSUER;
  try {
    // Without the fix, the runtime refuses the reply.
    sessionStorage.setItem(OtariConnect.PENDING_ITEM, JSON.stringify(pending));
    assert.match((await OtariConnect.finish()).message, /did not come from otari\.ai/);
    sessionStorage.setItem(OtariConnect.PENDING_ITEM, JSON.stringify(pending));
    OtariIssuer.prepare(OtariConnect, location.search);
    const result = await OtariConnect.finish();
    assert.equal(result.status, "connected", result.message);
  } finally {
    OtariConnect.ISSUER = saved;
  }
});

/**
 * Just enough of a DOM element for the picker and the Connect button.
 */
class FakeElement {
  constructor(tag) {
    this.tag = tag;
    this.children = [];
    this.listeners = {};
    this.value = "";
    this.textContent = "";
    this.hidden = false;
    this.inserted = [];
  }

  append(...nodes) {
    this.children.push(...nodes);
  }

  replaceChildren(...nodes) {
    this.children = nodes;
  }

  before(node) {
    this.inserted.push(["before", node]);
  }

  after(node) {
    this.inserted.push(["after", node]);
  }

  addEventListener(name, handler) {
    (this.listeners[name] ||= []).push(handler);
  }

  dispatchEvent(event) {
    for (const handler of this.listeners[event.type] || []) handler(event);
  }

  click() {
    this.dispatchEvent({ type: "click" });
  }
}

/**
 * Build the parts of the settings panel the add-on uses, and a window around them.
 *
 * :param fetchFn: The window's fetch.
 * :return: {root, els, win, messages, opened}
 */
function fakePanel(fetchFn) {
  const els = {};
  for (const name of [".ns-start-actions", "#ns-key", "#ns-router", "#ns-model", "#ns-profile", "#ns-apply"]) {
    els[name] = new FakeElement(name);
  }
  const root = {
    querySelector: (selector) => els[selector] || null,
    querySelectorAll: () => [],
  };
  const messageHandlers = [];
  const opened = [];
  const popup = {};
  const win = {
    document: { createElement: (tag) => new FakeElement(tag) },
    location: { origin: "https://me.packetwraith.site" },
    fetch: fetchFn,
    Event: class { constructor(type) { this.type = type; } },
    setTimeout: (fn) => { fn(); return 1; },
    clearTimeout() {},
    open: (...args) => { opened.push(args); return popup; },
    addEventListener: (name, handler) => messageHandlers.push(handler),
    removeEventListener: (name, handler) => messageHandlers.splice(messageHandlers.indexOf(handler), 1),
  };
  return { root, els, win, messageHandlers, opened, popup };
}

test("the picker lists the gateway's models and fills in the Model field", async () => {
  const { root, els, win } = fakePanel(fakeFetch({ data: [{ id: "qwen3-8b" }, { id: "openrouter/free" }] }));
  els["#ns-router"].value = PacketwraithProvider.ROUTER;
  els["#ns-key"].value = "bk_test";
  els["#ns-model"].value = "openrouter/free";
  let typed = 0;
  els["#ns-model"].addEventListener("input", () => typed++);
  const refresh = ModelPicker.mount(root, win);
  await refresh();
  const box = els[".ns-start-actions"].inserted[0][1];
  assert.equal(box.hidden, false);
  const select = box.children[0].children[1];
  assert.deepEqual(select.children.map((option) => option.value), ["", "openrouter/free", "qwen3-8b"]);
  assert.equal(select.value, "openrouter/free");
  select.value = "qwen3-8b";
  select.dispatchEvent({ type: "change" });
  assert.equal(els["#ns-model"].value, "qwen3-8b");
  assert.equal(typed, 1);
  // Without a key, the gateway is not asked and the picker hides.
  els["#ns-key"].value = "";
  await refresh();
  assert.equal(box.hidden, true);
});

test("Connect with Packetwraith fills in the wallet's key and saves the setup", () => {
  const { root, els, win, messageHandlers, opened, popup } = fakePanel(fakeFetch({}));
  let saved = 0;
  els["#ns-apply"].addEventListener("click", () => saved++);
  let keyInput = 0;
  els["#ns-key"].addEventListener("input", () => keyInput++);
  PacketwraithProvider.mountButton(root, win);
  const button = els[".ns-start-actions"].children[1];
  button.click();
  assert.match(opened[0][0], /^https:\/\/pay\.packetwraith\.site\/\?connect=portfolio/);
  // A message from anywhere else is ignored.
  messageHandlers[0]({ origin: "https://evil.example", source: popup, data: { type: "billing:connected", app: "portfolio", api_key: "bk_x" } });
  assert.equal(saved, 0);
  messageHandlers[0]({ origin: "https://pay.packetwraith.site", source: popup, data: { type: "billing:connected", app: "portfolio", api_key: "bk_x" } });
  assert.equal(els["#ns-key"].value, "bk_x");
  assert.equal(keyInput, 1);
  assert.equal(saved, 1);
  assert.equal(messageHandlers.length, 0);
});
