// Checks the connect-llm-provider panel and its sign-ins (assets/llm-connect.js).
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import test from "node:test";

/**
 * A Storage stand-in.
 *
 * :return: An object with getItem, setItem and removeItem.
 */
function storage() {
  const items = new Map();
  return {
    getItem: (key) => (items.has(key) ? items.get(key) : null),
    setItem: (key, value) => items.set(key, String(value)),
    removeItem: (key) => items.delete(key),
    items,
  };
}

/**
 * Give the package and the runtime the browser globals they read: storage, the address,
 * history, window.open and window message events.
 *
 * :param search: The page address's query string.
 * :return: The opened windows, the assigned addresses and the message listeners.
 */
function browser(search = "") {
  const opened = [];
  const assigned = [];
  const listeners = new Set();
  globalThis.localStorage = storage();
  globalThis.sessionStorage = storage();
  globalThis.isSecureContext = true;
  globalThis.history = { state: null, replaceState(state, title, url) { globalThis.location.replaced = url; } };
  globalThis.document = { cookie: "" };
  globalThis.location = {
    origin: "https://me.packetwraith.site",
    host: "me.packetwraith.site",
    protocol: "https:",
    pathname: "/",
    search,
    hash: "",
    assign: (url) => assigned.push(url),
  };
  globalThis.addEventListener = (type, fn) => { if (type === "message") listeners.add(fn); };
  globalThis.removeEventListener = (type, fn) => listeners.delete(fn);
  globalThis.open = (url, name, features) => {
    // A blocked window for OAuth sign-ins (they then run in this tab), a real one for the wallet.
    if (!url) return null;
    const win = { url, name, features, closed: false, close() { this.closed = true; }, focus() {} };
    opened.push(win);
    return win;
  };
  return { opened, assigned, listeners };
}

const { ProviderConnect } = await import("../assets/llm-connect.js");
const { PacketwraithProvider } = await import("../assets/ai-providers.js");
const byok = await import("../runtime/byok.js");
const { startSignIn } = await import("../assets/vendor/connect-llm-provider@0.4.1/src/headless.js");
const provider = (id) => ProviderConnect.providers().find((p) => p.id === id);

test("the panel offers Otari, OpenRouter and Packetwraith with the site's models", () => {
  const providers = ProviderConnect.providers();
  assert.deepEqual(providers.map((p) => p.id), ["otari", "openrouter", "packetwraith-pay"]);
  const [otariP, openrouterP, wallet] = providers;
  assert.equal(otariP.model, "alibaba/qwen3.8-flash");
  assert.equal(openrouterP.model, "google/gemma-4-31b-it:free");
  assert.equal(wallet.name, "Packetwraith");
  assert.equal(wallet.router, PacketwraithProvider.ROUTER);
  assert.equal(wallet.model, PacketwraithProvider.MODEL);
  assert.equal(wallet.origin, "https://pay.packetwraith.site");
  const url = new URL(wallet.url({ siteOrigin: "https://me.packetwraith.site" }));
  assert.equal(url.origin, "https://pay.packetwraith.site");
  assert.equal(url.searchParams.get("connect"), "portfolio");
  assert.equal(url.searchParams.get("origin"), "https://me.packetwraith.site");
  assert.equal(url.searchParams.get("services"), "llm");
  // Only the wallet's answer for this site gives a key.
  assert.equal(wallet.accept({ type: "billing:connected", app: "portfolio", api_key: " bk_abc " }), "bk_abc");
  assert.equal(wallet.accept({ type: "billing:connected", app: "news", api_key: "bk_abc" }), null);
  assert.equal(wallet.accept({ type: "other", app: "portfolio", api_key: "bk_abc" }), null);
});

test("Connect with Packetwraith saves the wallet's key where the runtime reads it", async () => {
  const { opened, listeners } = browser();
  let connected = null;
  const signIn = startSignIn(provider("packetwraith-pay"), { siteName: ProviderConnect.SITE_NAME });
  signIn.done.then((result) => { connected = result; });
  assert.equal(opened.length, 1);
  assert.match(opened[0].url, /^https:\/\/pay\.packetwraith\.site\/\?connect=portfolio&origin=https%3A%2F%2Fme\.packetwraith\.site&services=llm$/);
  const send = (event) => { for (const fn of [...listeners]) fn(event); };
  // A message from another origin or window is ignored.
  send({ origin: "https://evil.example", source: opened[0], data: { type: "billing:connected", app: "portfolio", api_key: "bk_x" } });
  send({ origin: "https://pay.packetwraith.site", source: {}, data: { type: "billing:connected", app: "portfolio", api_key: "bk_x" } });
  assert.equal(connected, null);
  send({ origin: "https://pay.packetwraith.site", source: opened[0], data: { type: "billing:connected", app: "portfolio", api_key: "bk_x" } });
  await signIn.done;
  assert.equal(connected.status, "connected");
  assert.equal(ProviderConnect.describe(connected), "Connected to Packetwraith. Your key is saved, encrypted, in this browser.");
  assert.equal(listeners.size, 0);
  // The runtime reads the new setup for this tab and as the selected saved setup.
  assert.deepEqual(byok.loadTabByokSetup(), { key: "bk_x", router: PacketwraithProvider.ROUTER, model: PacketwraithProvider.MODEL });
  assert.equal(byok.getSelectedByokProfile().key, "bk_x");
  assert.equal(byok.getSelectedByokProfile().name, "Packetwraith");
});

test("an Otari EU account signs in on Otari's EU host, and its reply connects", async () => {
  const { assigned } = browser();
  // With the window blocked, the sign-in continues in this tab.
  startSignIn(provider("otari"), { regionId: "eu", siteName: ProviderConnect.SITE_NAME });
  await new Promise((resolve) => setTimeout(resolve, 20));
  assert.equal(assigned.length, 1);
  const url = new URL(assigned[0]);
  assert.equal(url.origin + url.pathname, "https://eu.api.otari.ai/api/v1/oauth/apps/authorize");
  assert.equal(url.searchParams.get("client_id"), "https://me.packetwraith.site");
  assert.equal(url.searchParams.get("redirect_uri"), "https://me.packetwraith.site/");
  assert.equal(url.searchParams.get("code_challenge_method"), "S256");
  assert.equal(url.searchParams.get("limit"), "5");
  assert.equal(url.searchParams.get("expiration"), "30-days");
  const state = url.searchParams.get("state");
  // Otari sends the visitor back with a one-time code; the page swaps it for a key.
  location.search = `?code=one-time&state=${state}&iss=https://eu.api.otari.ai`;
  const posted = [];
  const fetchFn = async (input, init) => {
    posted.push([String(input), String(init.body)]);
    return { ok: true, json: async () => ({ access_token: "otk_v1_eu_test" }) };
  };
  const result = await ProviderConnect.finish({ fetch: fetchFn });
  assert.equal(result.status, "connected");
  assert.equal(posted[0][0], "https://eu.api.otari.ai/api/v1/oauth/apps/token");
  assert.match(posted[0][1], /code=one-time/);
  assert.equal(location.replaced, "/");
  assert.deepEqual(byok.loadTabByokSetup(), { key: "otk_v1_eu_test", router: "https://eu.api.otari.ai/api/v1", model: "alibaba/qwen3.8-flash" });
  assert.equal(ProviderConnect.describe(result), "Connected to Otari. Your key is saved, encrypted, in this browser.");
});

test("a reply that names the wrong issuer is refused", async () => {
  const { assigned } = browser();
  startSignIn(provider("otari"), { regionId: "us" });
  await new Promise((resolve) => setTimeout(resolve, 20));
  const state = new URL(assigned[0]).searchParams.get("state");
  location.search = `?code=one-time&state=${state}&iss=https://evil.example`;
  const result = await ProviderConnect.finish({ fetch: async () => { throw new Error("no token request expected"); } });
  assert.equal(result.code, "wrong_issuer");
  assert.match(ProviderConnect.describe(result), /didn't come from Otari's sign-in/);
  assert.equal(byok.getSelectedByokProfile(), null);
});

test("a page that isn't coming back from a sign-in finishes nothing", async () => {
  browser("?lang=ja");
  assert.equal(await ProviderConnect.finish(), null);
  assert.equal(ProviderConnect.describe(null), "");
});

/**
 * Just enough of the DOM for mount(): elements with attributes, hidden, events and
 * before(), and a root that finds them by selector.
 */
class FakeNode {
  constructor(tag) {
    this.tagName = tag;
    this.attrs = {};
    this.hidden = false;
    this.handlers = {};
    this.shown = [];
    this.classList = { contains: (name) => (this.className || "").split(" ").includes(name) };
  }

  setAttribute(name, value) { this.attrs[name] = value; }

  addEventListener(type, fn) { (this.handlers[type] ||= []).push(fn); }

  dispatch(type) {
    const event = { type, defaultPrevented: false, preventDefault() { this.defaultPrevented = true; } };
    for (const fn of this.handlers[type] || []) fn(event);
    return event;
  }

  before(node) { this.inserted = node; this.root.els[`#${node.id}`] = node; }

  showResult(result, opts) { this.shown.push([result, opts]); }
}

function fakeRoot() {
  const root = { els: {}, querySelector: (selector) => root.els[selector] || null };
  const actions = new FakeNode("div");
  actions.root = root;
  const hint = new FakeNode("div");
  hint.className = "ns-hint";
  actions.nextElementSibling = hint;
  root.els[".ns-start-actions"] = actions;
  root.els[".pw-oidc-intro"] = new FakeNode("div");
  return root;
}

test("the panel takes the place of the runtime's Connect buttons", async () => {
  const root = fakeRoot();
  let defined = 0;
  let saved = 0;
  const doc = { createElement: (tag) => new FakeNode(tag) };
  const result = { providerId: "openrouter", status: "cancelled", code: "denied" };
  const panel = await ProviderConnect.mount(root, { doc, define: () => defined++, onSaved: () => saved++, result });
  assert.equal(defined, 1);
  assert.equal(panel.tagName, "connect-llm-provider");
  assert.equal(root.els[".ns-start-actions"].inserted, panel);
  assert.equal(panel.attrs["site-name"], "Alexandre Krispin's assistant");
  assert.equal(panel.attrs.theme, "dark");
  assert.equal(panel.attrs["hide-saved"], "");
  assert.equal(panel.attrs["no-auto-finish"], "");
  assert.deepEqual(panel.providers.map((p) => p.id), ["otari", "openrouter", "packetwraith-pay"]);
  // The runtime's buttons (with Connect with Otari (EU)), the old heading and the hint are hidden.
  assert.equal(root.els[".ns-start-actions"].hidden, true);
  assert.equal(root.els[".pw-oidc-intro"].hidden, true);
  assert.equal(root.els[".ns-start-actions"].nextElementSibling.hidden, true);
  // A returning sign-in's result shows in the panel, which applies nothing itself.
  assert.deepEqual(panel.shown, [[result, { apply: false }]]);
  // A new setup, a Disconnect and a removed setup reload the page through onSaved(), not the panel.
  assert.equal(panel.dispatch("llm-apply").defaultPrevented, true);
  panel.dispatch("llm-disconnect");
  panel.dispatch("llm-remove");
  assert.equal(saved, 3);
  // Mounting again keeps the same panel.
  assert.equal(await ProviderConnect.mount(root, { doc, define: () => defined++ }), panel);
  assert.equal(defined, 1);
});

test("with no Connect buttons, there is nothing to replace", async () => {
  const root = { querySelector: () => null };
  assert.equal(await ProviderConnect.mount(root, { define: () => { throw new Error("not needed"); } }), null);
});
