// Checks this site's additions to the AI model settings (assets/ai-providers.js).
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import test from "node:test";
import { ConnectedLabel, FreeModelFallback, ModelPicker, ModelSwitch, OtariIssuer, PacketwraithProvider, SettingsLayout } from "../assets/ai-providers.js";
import { InUseLine } from "../runtime/in-use-line.js";
import { effectiveModel, normalizeModelName } from "../runtime/model.js";
import { API_KEY_PROVIDERS } from "../runtime/ui.js";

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

/**
 * Build a ModelSwitch over a fake engine and panel, with stand-ins for the runtime's
 * storage functions that record what they save.
 *
 * :param form: The key and Provider URL in the form.
 * :return: {modelSwitch, engine, els, saved}
 */
function fakeSwitch(form) {
  const { root, els } = fakePanel(fakeFetch({}));
  els["#ns-in-use"] = new FakeElement("#ns-in-use");
  els["#ns-key"].value = form.key;
  els["#ns-router"].value = form.router;
  const engine = {
    byokKey: "sk-or-v1-0000000000004abf",
    modelOverride: "google/gemma-4-31b-it:free",
    publisherFundedLLM: false,
    top: { llm: { baseUrl: "https://openrouter.ai/api/v1" } },
  };
  const saved = { tab: [], profiles: [] };
  const selected = { id: "p1", name: "OpenRouter", key: engine.byokKey, router: "https://openrouter.ai/api/v1", model: engine.modelOverride };
  const modelSwitch = new ModelSwitch(engine, root, {
    saveTabByokSetup: (setup) => saved.tab.push(setup),
    upsertByokProfile: (profile, options) => saved.profiles.push([profile, options]),
    getSelectedByokProfile: () => selected,
    portableByokRouter: (router) => router,
    guessByokProfileName: () => "OpenRouter",
    resolveByokRouter: (router) => router,
    normalizeModelName,
    effectiveModel,
    InUseLine,
    API_KEY_PROVIDERS,
  });
  return { modelSwitch, engine, els, saved };
}

test("picking a model with the same key and provider uses it at once", () => {
  const { modelSwitch, engine, els, saved } = fakeSwitch({ key: "sk-or-v1-0000000000004abf", router: "https://openrouter.ai/api/v1/" });
  let pressed = 0;
  els["#ns-apply"].addEventListener("click", () => pressed++);
  assert.equal(modelSwitch.apply("nvidia/nemotron-3.5-lightning:free"), "applied");
  assert.equal(engine.modelOverride, "nvidia/nemotron-3.5-lightning:free");
  assert.equal(pressed, 0, "It reloaded the page through Save and start.");
  assert.deepEqual(saved.tab, [{ key: "sk-or-v1-0000000000004abf", router: "https://openrouter.ai/api/v1/", model: "nvidia/nemotron-3.5-lightning:free" }]);
  assert.equal(saved.profiles[0][0].id, "p1");
  assert.equal(saved.profiles[0][0].model, "nvidia/nemotron-3.5-lightning:free");
  assert.deepEqual(saved.profiles[0][1], { select: true });
  assert.match(els["#ns-in-use"].textContent, /^In use: OpenRouter · nvidia\/nemotron-3\.5-lightning:free · key ending …4abf$/);
});

test("picking a model with a new key saves the setup through Save and start", () => {
  const { modelSwitch, engine, els, saved } = fakeSwitch({ key: "bk_new", router: PacketwraithProvider.ROUTER });
  let pressed = 0;
  els["#ns-apply"].addEventListener("click", () => pressed++);
  assert.equal(modelSwitch.apply("openrouter/free"), "saving");
  assert.equal(pressed, 1);
  assert.equal(engine.modelOverride, "google/gemma-4-31b-it:free");
  assert.deepEqual(saved, { tab: [], profiles: [] });
  // With no key yet, nothing happens.
  els["#ns-key"].value = "";
  assert.equal(modelSwitch.apply("openrouter/free"), "unchanged");
  assert.equal(pressed, 1);
});

test("the picker hands each pick to the switch and says it applies at once", async () => {
  const { root, els, win } = fakePanel(fakeFetch(OPENROUTER_LIST));
  els["#ns-router"].value = "https://openrouter.ai/api/v1";
  const picks = [];
  const refresh = ModelPicker.mount(root, win, (model) => picks.push(model));
  await refresh();
  const box = els[".ns-start-actions"].inserted[0][1];
  assert.match(box.children[1].textContent, /used from your next message/);
  const select = box.children[0].children[1];
  select.value = "google/gemma-4-31b-it:free";
  select.dispatchEvent({ type: "change" });
  assert.deepEqual(picks, ["google/gemma-4-31b-it:free"]);
  assert.equal(els["#ns-model"].value, "google/gemma-4-31b-it:free");
});

test("the panel shows the model first and hides the saved-setup list", () => {
  const label = { style: {} };
  const profile = { closest: (selector) => (selector === "label" ? label : null) };
  const moved = [];
  const inUse = { after: (node) => moved.push(node) };
  const picker = {};
  const root = {
    querySelector: (selector) => ({ "#ns-profile": profile, "#ns-in-use": inUse, ".pw-model-picker": picker })[selector] || null,
  };
  SettingsLayout.arrange(root);
  assert.equal(label.style.display, "none");
  assert.deepEqual(moved, [picker]);
  // A panel without those parts is left alone.
  SettingsLayout.arrange({ querySelector: () => null });
});

test("the provider in use reads Connected with, and the others Connect with", () => {
  const buttons = {};
  for (const selector of Object.keys(ConnectedLabel.BUTTONS)) {
    const names = new Set();
    buttons[selector] = { textContent: "", title: "", classList: { toggle: (name, on) => (on ? names.add(name) : names.delete(name)), has: (name) => names.has(name) } };
  }
  const root = { querySelector: (selector) => buttons[selector] || null };
  const engine = { byokKey: "sk-or-v1-0000000000004abf" };
  const label = InUseLine.providerLabel("https://openrouter.ai/api/v1", API_KEY_PROVIDERS, false);
  assert.equal(ConnectedLabel.mark(root, engine, label), "OpenRouter");
  assert.equal(buttons["#ns-connect-openrouter"].textContent, "✓ Connected with OpenRouter");
  assert.ok(buttons["#ns-connect-openrouter"].classList.has("pw-connected"));
  assert.equal(buttons["#ns-connect-otari"].textContent, "Connect with Otari");
  assert.equal(buttons["#pw-connect"].textContent, "Connect with Packetwraith");
  // Otari EU counts as Otari.
  assert.equal(ConnectedLabel.mark(root, engine, "Otari EU"), "Otari");
  assert.equal(buttons["#ns-connect-openrouter"].textContent, "Connect with OpenRouter");
  assert.ok(!buttons["#ns-connect-openrouter"].classList.has("pw-connected"));
  // No key means nothing is connected, and a missing button is skipped.
  assert.equal(ConnectedLabel.mark(root, { byokKey: "" }, "OpenRouter"), "");
  assert.equal(ConnectedLabel.mark({ querySelector: () => null }, engine, "OpenRouter"), "");
});
