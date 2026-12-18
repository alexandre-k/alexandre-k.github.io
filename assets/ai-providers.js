// ai-providers.js — this site's additions to the assistant's ⚙ AI model settings.
//
// The runtime in runtime/ is a copy of agentic-web that a weekly pull request replaces,
// so this site does not edit it. This file adds, from the site's own code:
//
// - Packetwraith, Alexandre's own LLM gateway (https://llm.packetwraith.site/v1), with a
//   Connect button that gets a key from the Packetwraith wallet in a popup.
// - A model picker that lists the models the chosen provider offers: every model of the
//   Packetwraith gateway, and every free model of OpenRouter. Picking one switches the
//   chat to it at once (ModelSwitch).
// - A simpler panel: the model first, and no "Saved setup" choice (SettingsLayout).
// - A free OpenRouter model that is busy falls back to another free one
//   (FreeModelFallback), instead of failing with HTTP 429.
//
// site.js calls PacketwraithProvider.register() and FreeModelFallback.install() before the
// runtime builds the panel, and ModelPicker.mount(), PacketwraithProvider.mountButton() and
// SettingsLayout.arrange() after it.

/**
 * Alexandre's LLM gateway. Its keys start with "bk_" and come from the Packetwraith
 * wallet at pay.packetwraith.site, which also holds the visitor's credit.
 */
export class PacketwraithProvider {
  /**
   * The provider's name in the panel and in saved setups.
   */
  static NAME = "Packetwraith";

  /**
   * The gateway's OpenAI-compatible API.
   */
  static ROUTER = "https://llm.packetwraith.site/v1";

  /**
   * Every gateway key starts with this.
   */
  static KEY_PREFIX = "bk_";

  /**
   * The model a new setup uses. The gateway prices it at zero, and the visitor can pick
   * another one in the model picker.
   */
  static MODEL = "openrouter/free";

  /**
   * The wallet, where visitors make an account, add credit and manage their keys.
   */
  static WALLET_URL = "https://pay.packetwraith.site";

  /**
   * This site's id in the wallet's app list (APPS_JSON in homelab-gitops). The wallet
   * sends a key back only to the origins listed there.
   */
  static APP_ID = "portfolio";

  /**
   * The wallet services the key may use.
   */
  static SERVICES = "llm";

  /**
   * Return the provider entry for the runtime's API_KEY_PROVIDERS list.
   *
   * It has no provider link in the panel, because the Connect button is how a visitor adds
   * it. A pasted "bk_" key is still recognized and gets the gateway's settings.
   *
   * :return: The provider entry.
   */
  static entry() {
    return {
      name: PacketwraithProvider.NAME,
      keyUrl: PacketwraithProvider.WALLET_URL,
      router: PacketwraithProvider.ROUTER,
      model: PacketwraithProvider.MODEL,
      keyPrefixes: [PacketwraithProvider.KEY_PREFIX],
      accessNote: "Free models included",
      button: false,
    };
  }

  /**
   * Add the gateway to the runtime's provider list, once.
   *
   * :param providers: The runtime's API_KEY_PROVIDERS array.
   */
  static register(providers) {
    if (providers.some((provider) => provider.name === PacketwraithProvider.NAME)) return;
    providers.push(PacketwraithProvider.entry());
  }

  /**
   * Return the wallet page that asks the visitor to approve a key for this site.
   *
   * :param origin: This page's origin, where the wallet sends the key.
   * :return: The popup's URL.
   */
  static connectUrl(origin) {
    const url = new URL(PacketwraithProvider.WALLET_URL + "/");
    url.searchParams.set("connect", PacketwraithProvider.APP_ID);
    url.searchParams.set("origin", origin);
    url.searchParams.set("services", PacketwraithProvider.SERVICES);
    return url.toString();
  }

  /**
   * Read a key from a wallet message, after checking where it came from.
   *
   * :param event: A "message" event.
   * :param popup: The wallet window this page opened.
   * :return: The key, or "" when the message is not the wallet's answer to this page.
   */
  static keyFromMessage(event, popup) {
    if (event.origin !== PacketwraithProvider.WALLET_URL) return "";
    if (popup && event.source !== popup) return "";
    const data = event.data;
    if (data?.type !== "billing:connected" || data.app !== PacketwraithProvider.APP_ID) return "";
    const key = typeof data.api_key === "string" ? data.api_key.trim() : "";
    return key.startsWith(PacketwraithProvider.KEY_PREFIX) ? key : "";
  }

  /**
   * Add the Connect with Packetwraith button next to the panel's other Connect buttons.
   *
   * :param root: The assistant's mount element.
   * :param win: The window, for tests.
   */
  static mountButton(root, win = globalThis) {
    const actions = root.querySelector(".ns-start-actions");
    if (!actions || root.querySelector("#pw-connect")) return;
    const or = win.document.createElement("span");
    or.className = "ns-or";
    or.textContent = "or";
    const button = win.document.createElement("button");
    button.id = "pw-connect";
    button.type = "button";
    button.textContent = "Connect with Packetwraith";
    actions.append(or, button);
    const hint = win.document.createElement("div");
    hint.className = "ns-hint";
    hint.textContent = "Connect with Packetwraith: approve a key for this site in the Packetwraith wallet, "
      + "with nothing to copy. It includes free models. You can also paste a key that starts with bk_.";
    actions.after(hint);
    button.addEventListener("click", PacketwraithProvider.connect.bind(null, root, hint, win));
  }

  /**
   * Open the wallet in a popup and, when it sends a key, apply it as Save and start does.
   *
   * :param root: The assistant's mount element.
   * :param hint: The element that shows what happens.
   * :param win: The window, for tests.
   */
  static connect(root, hint, win = globalThis) {
    const popup = win.open(
      PacketwraithProvider.connectUrl(win.location.origin),
      "packetwraith-wallet",
      "popup,width=480,height=720",
    );
    if (!popup) {
      hint.textContent = "Your browser blocked the Packetwraith window. Allow pop-ups for this site, then try again.";
      return;
    }
    hint.textContent = "Approve the key in the Packetwraith window. This page fills it in for you.";
    const onMessage = (event) => {
      const key = PacketwraithProvider.keyFromMessage(event, popup);
      if (!key) return;
      win.removeEventListener("message", onMessage);
      const keyEl = root.querySelector("#ns-key");
      keyEl.value = key;
      // The panel recognizes the "bk_" key and fills in the gateway and its model.
      keyEl.dispatchEvent(new win.Event("input", { bubbles: true }));
      hint.textContent = "Connected to Packetwraith. Saving your setup...";
      root.querySelector("#ns-apply")?.click();
    };
    win.addEventListener("message", onMessage);
  }
}

/**
 * A list of the models the chosen provider offers, shown above the Save and start button.
 * Picking one fills in the panel's Model field.
 */
export class ModelPicker {
  /**
   * OpenRouter's public model list. It needs no key.
   */
  static OPENROUTER_MODELS_URL = "https://openrouter.ai/api/v1/models";

  /**
   * The id of the picker's select element.
   */
  static SELECT_ID = "pw-model-picker";

  /**
   * Wait this long after the last key or address change before asking for the list.
   */
  static DEBOUNCE_MS = 400;

  /**
   * Tell whether a provider address is OpenRouter's.
   *
   * :param router: The Provider URL.
   * :return: True for OpenRouter.
   */
  static isOpenRouter(router) {
    return ModelPicker.host(router) === "openrouter.ai";
  }

  /**
   * Tell whether a provider address is the Packetwraith gateway.
   *
   * :param router: The Provider URL.
   * :return: True for the gateway.
   */
  static isPacketwraith(router) {
    return ModelPicker.host(router) === new URL(PacketwraithProvider.ROUTER).host;
  }

  /**
   * Return an address's host, or "" when it is not a URL.
   *
   * :param router: The address.
   * :return: The host.
   */
  static host(router) {
    try {
      return new URL(String(router || "").trim()).host;
    } catch {
      return "";
    }
  }

  /**
   * Pick OpenRouter's free models from its model list.
   *
   * A model is free when both its prompt and completion prices are zero. Models that only
   * make images or audio are left out. The assistant uses tools, so a model that cannot
   * call them is marked.
   *
   * :param body: OpenRouter's /models reply.
   * :return: A list of {id, label}, sorted with tool-capable models first, then by name.
   */
  static freeOpenRouterModels(body) {
    const models = [];
    for (const item of Array.isArray(body?.data) ? body.data : []) {
      const id = typeof item?.id === "string" ? item.id : "";
      if (!id) continue;
      const prompt = Number(item.pricing?.prompt);
      const completion = Number(item.pricing?.completion);
      const free = id.endsWith(":free") || (prompt === 0 && completion === 0);
      if (!free) continue;
      const outputs = item.architecture?.output_modalities;
      if (Array.isArray(outputs) && !outputs.includes("text")) continue;
      const params = item.supported_parameters;
      const tools = !Array.isArray(params) || params.includes("tools");
      const name = typeof item.name === "string" && item.name ? item.name : id;
      models.push({ id, label: tools ? name : `${name} (no tool use)`, tools });
    }
    models.sort((a, b) => (b.tools - a.tools) || a.label.localeCompare(b.label));
    return models.map(({ id, label }) => ({ id, label }));
  }

  /**
   * Read the model ids from an OpenAI-style /models reply.
   *
   * :param body: The reply.
   * :return: A list of {id, label}, sorted by id.
   */
  static listedModels(body) {
    const ids = new Set();
    for (const item of Array.isArray(body?.data) ? body.data : []) {
      if (typeof item?.id === "string" && item.id) ids.add(item.id);
    }
    return [...ids].sort().map((id) => ({ id, label: id }));
  }

  /**
   * Ask a provider which models it offers.
   *
   * OpenRouter's list is public, so it needs no key. Any other provider, the gateway
   * included, is asked with the visitor's key, which goes only to that provider.
   *
   * :param router: The Provider URL.
   * :param key: The visitor's key, or "".
   * :param fetchFn: fetch, or a stand-in for tests.
   * :return: A list of {id, label}, or null when the provider gave no list.
   */
  static async listModels(router, key, fetchFn = globalThis.fetch) {
    const address = String(router || "").trim().replace(/\/$/, "");
    if (!address) return null;
    const openRouter = ModelPicker.isOpenRouter(address);
    if (!openRouter && !key) return null;
    const url = openRouter ? ModelPicker.OPENROUTER_MODELS_URL : `${address}/models`;
    try {
      const response = await fetchFn(url, {
        cache: "no-store",
        headers: openRouter ? {} : { Authorization: `Bearer ${key}` },
      });
      if (!response.ok) return null;
      const body = await response.json();
      const models = openRouter ? ModelPicker.freeOpenRouterModels(body) : ModelPicker.listedModels(body);
      return models.length ? models : null;
    } catch {
      return null;
    }
  }

  /**
   * Add the picker to the settings panel and keep it in step with the key and provider.
   *
   * :param root: The assistant's mount element.
   * :param win: The window, for tests.
   * :param onPick: Called with the model id when the visitor picks one, so it can be
   *   applied at once (ModelSwitch.apply). Leave it out to only fill in the Model field.
   * :return: The picker's refresh function, or null when the panel is missing.
   */
  static mount(root, win = globalThis, onPick = null) {
    const actions = root.querySelector(".ns-start-actions");
    const keyEl = root.querySelector("#ns-key");
    const routerEl = root.querySelector("#ns-router");
    const modelEl = root.querySelector("#ns-model");
    if (!actions || !keyEl || !routerEl || !modelEl) return null;
    const doc = win.document;
    const box = doc.createElement("div");
    box.className = "pw-model-picker";
    box.hidden = true;
    const label = doc.createElement("label");
    const select = doc.createElement("select");
    select.id = ModelPicker.SELECT_ID;
    label.append("Model ", select);
    const hint = doc.createElement("div");
    hint.className = "ns-hint";
    box.append(label, hint);
    actions.before(box);

    let request = 0;
    const refresh = async () => {
      const mine = ++request;
      const router = routerEl.value.trim();
      const key = keyEl.value.trim();
      const models = await ModelPicker.listModels(router, key, win.fetch?.bind(win));
      // A newer key or address may have started another request meanwhile.
      if (mine !== request) return;
      if (!models) {
        box.hidden = true;
        select.replaceChildren();
        return;
      }
      const current = modelEl.value.trim();
      select.replaceChildren();
      const placeholder = doc.createElement("option");
      placeholder.value = "";
      placeholder.textContent = current ? `${current} (current)` : "Choose a model";
      select.append(placeholder);
      for (const model of models) {
        const option = doc.createElement("option");
        option.value = model.id;
        option.textContent = model.label;
        select.append(option);
      }
      select.value = models.some((model) => model.id === current) ? current : "";
      const free = ModelPicker.isOpenRouter(router) ? "free " : "";
      const provider = ModelPicker.isPacketwraith(router) ? "Packetwraith" : ModelPicker.isOpenRouter(router) ? "OpenRouter" : "your provider";
      hint.textContent = onPick
        ? `${models.length} ${free}models from ${provider}. The one you choose is used from your next message.`
        : `${models.length} ${free}models from ${provider}. After you choose one, select Save and start.`;
      box.hidden = false;
    };
    let timer = 0;
    const later = () => {
      win.clearTimeout(timer);
      timer = win.setTimeout(refresh, ModelPicker.DEBOUNCE_MS);
    };
    select.addEventListener("change", () => {
      if (!select.value) return;
      modelEl.value = select.value;
      // The panel updates its setup name and hints as if the visitor had typed it.
      modelEl.dispatchEvent(new win.Event("input", { bubbles: true }));
      if (onPick) onPick(select.value);
    });
    keyEl.addEventListener("input", later);
    routerEl.addEventListener("input", later);
    root.querySelector("#ns-profile")?.addEventListener("change", later);
    // The provider links fill in the address without an input event.
    for (const link of root.querySelectorAll("[data-ns-provider]")) {
      link.addEventListener("click", later);
    }
    refresh();
    return refresh;
  }
}

/**
 * Switches the chat to the model the visitor picks, without Save and start.
 *
 * The runtime applies a model only through Save and start, which saves the setup and
 * reloads the page, so a pick from the list looked ignored: the "In use" line kept the old
 * model and the chat kept using it. When the key and provider in the form are the ones the
 * chat already uses, only the model changes, so this applies it at once, as Save and start
 * would after its reload: the engine, this tab's setup, the saved setup and the "In use"
 * line. With another key or provider in the form, it presses Save and start instead.
 */
export class ModelSwitch {
  /**
   * :param engine: The runtime's engine.
   * :param root: The assistant's mount element.
   * :param runtime: The runtime functions it uses: saveTabByokSetup, upsertByokProfile,
   *   getSelectedByokProfile, portableByokRouter, guessByokProfileName and
   *   resolveByokRouter (byok.js), normalizeModelName and effectiveModel (model.js),
   *   InUseLine (in-use-line.js) and API_KEY_PROVIDERS (ui.js).
   */
  constructor(engine, root, runtime) {
    this.engine = engine;
    this.root = root;
    this.runtime = runtime;
  }

  /**
   * The Provider URL the chat calls now.
   *
   * :return: The address, or "".
   */
  activeRouter() {
    return this.engine.top?.llm?.baseUrl || "";
  }

  /**
   * Tell whether the form's key and provider are the ones the chat uses now.
   *
   * :param key: The key in the form.
   * :param router: The Provider URL in the form.
   * :return: True when only the model would change.
   */
  sameConnection(key, router) {
    const { resolveByokRouter } = this.runtime;
    const strip = (url) => String(resolveByokRouter(url || "") || "").trim().replace(/\/$/, "");
    return !!key && key === this.engine.byokKey && !!router && strip(router) === strip(this.activeRouter());
  }

  /**
   * The model the site's front agent declares, for the "In use" line.
   *
   * :return: The model name, or "".
   */
  siteModel() {
    const network = this.engine.top?.network;
    if (!network) return "";
    const front = network.getAgentSpec?.(network.findFrontMan?.());
    return this.runtime.effectiveModel("", front?.llm_config?.model_name, network.config?.llm_config?.model_name);
  }

  /**
   * Use a model from the visitor's next message on.
   *
   * :param picked: The model id from the picker.
   * :return: "applied" when it changed at once, "saving" when Save and start was pressed,
   *   or "unchanged" when there was nothing to do.
   */
  apply(picked) {
    const rt = this.runtime;
    const model = rt.normalizeModelName(picked);
    if (!model) return "unchanged";
    const key = this.root.querySelector("#ns-key")?.value.trim() || "";
    const router = this.root.querySelector("#ns-router")?.value.trim() || "";
    if (!this.sameConnection(key, router)) {
      // A new key or provider needs the runtime's own Save and start, which reloads.
      if (!key) return "unchanged";
      this.root.querySelector("#ns-apply")?.click();
      return "saving";
    }
    this.engine.modelOverride = model;
    rt.saveTabByokSetup({ key, router, model });
    const selected = rt.getSelectedByokProfile();
    const sameSetup = selected && selected.key === key;
    rt.upsertByokProfile(sameSetup
      ? { ...selected, model }
      : { key, model, router: rt.portableByokRouter(router), name: rt.guessByokProfileName({ router, model }), runner: false },
    { select: true });
    const inUse = this.root.querySelector("#ns-in-use");
    if (inUse) {
      inUse.textContent = rt.InUseLine.text({
        mock: false,
        publisherFunded: this.engine.publisherFundedLLM,
        key,
        router: this.activeRouter(),
        model,
        siteModel: this.siteModel(),
        providers: rt.API_KEY_PROVIDERS,
        viaThisSite: false,
      });
    }
    return "applied";
  }
}

/**
 * Puts the model first in ⚙ AI model settings and hides the choices visitors don't need.
 *
 * The runtime's panel opens with a "Saved setup" list that switches between setups kept
 * in this browser. A visitor here needs one setup, which the panel still saves, so the list
 * is hidden. The model picker moves right under the "In use" line.
 */
export class SettingsLayout {
  /**
   * Rearrange the panel once the runtime and the picker have built it.
   *
   * :param root: The assistant's mount element.
   */
  static arrange(root) {
    const profile = root.querySelector("#ns-profile");
    const profileLabel = profile?.closest?.("label");
    // The runtime styles its labels, so the hidden attribute alone would not hide it.
    if (profileLabel) profileLabel.style.display = "none";
    const inUse = root.querySelector("#ns-in-use");
    const picker = root.querySelector(".pw-model-picker");
    if (inUse && picker) inUse.after(picker);
  }
}

/**
 * Says which provider the chat is connected to on its Connect button.
 *
 * Once a visitor has connected, the runtime still offers "Connect with OpenRouter", which
 * reads as if nothing happened. The button of the provider the chat uses now reads
 * "Connected with OpenRouter" instead. It still works, to get a new key.
 */
export class ConnectedLabel {
  /**
   * Each Connect button, by its id, with the provider name it connects.
   */
  static BUTTONS = {
    "#ns-connect-openrouter": "OpenRouter",
    "#ns-connect-otari": "Otari",
    "#pw-connect": "Packetwraith",
  };

  /**
   * Relabel the button of the provider in use, and put back the others.
   *
   * :param root: The assistant's mount element.
   * :param engine: The runtime's engine.
   * :param providerName: The name of the provider the chat calls, from the "In use"
   *   line's providerLabel(), or "" when no key is in use.
   * :return: The name of the provider marked connected, or "".
   */
  static mark(root, engine, providerName) {
    const key = String(engine?.byokKey || "");
    const inUse = key && key !== "demo" ? String(providerName || "") : "";
    let marked = "";
    for (const [selector, name] of Object.entries(ConnectedLabel.BUTTONS)) {
      const button = root.querySelector(selector);
      if (!button) continue;
      // "Otari EU" is still Otari.
      const connected = !!inUse && (inUse === name || inUse.startsWith(`${name} `));
      button.textContent = connected ? `✓ Connected with ${name}` : `Connect with ${name}`;
      button.title = connected ? `This chat uses your ${name} key. Select it to connect again with a new key.` : "";
      button.classList?.toggle("pw-connected", connected);
      if (connected) marked = name;
    }
    return marked;
  }
}

/**
 * Lets a busy free OpenRouter model fall back to another free model.
 *
 * Free models on OpenRouter share small limits with every other user, so one is often
 * busy, and OpenRouter answers HTTP 429 "Provider returned error". OpenRouter tries each
 * model of a request's "models" list in turn when one is rate-limited or down. For a chat
 * request to OpenRouter with a free model, this adds "openrouter/free", OpenRouter's own
 * router that picks a free model with the features the request needs, such as tool calls.
 * Both are free, so the visitor is never charged for the fallback. Paid models, other
 * providers and requests that already list models are sent unchanged.
 *
 * The runtime sends its requests with the page's fetch, so this wraps fetch once, before
 * the runtime starts.
 */
export class FreeModelFallback {
  /**
   * OpenRouter's router over its free models.
   */
  static FALLBACK = "openrouter/free";

  /**
   * Tell whether a model is one of OpenRouter's free models.
   *
   * :param model: The model id.
   * :return: True for a ":free" model or the free router.
   */
  static isFree(model) {
    return typeof model === "string" && (model.endsWith(":free") || model === FreeModelFallback.FALLBACK);
  }

  /**
   * Tell whether an address is OpenRouter's chat endpoint.
   *
   * :param url: The request address.
   * :return: True for https://openrouter.ai/api/v1/chat/completions.
   */
  static isOpenRouterChat(url) {
    try {
      const parsed = new URL(String(url));
      return parsed.protocol === "https:" && parsed.host === "openrouter.ai"
        && parsed.pathname.replace(/\/$/, "") === "/api/v1/chat/completions";
    } catch {
      return false;
    }
  }

  /**
   * Add the fallback to a chat request's body when it asks a free model.
   *
   * :param text: The request body as JSON text.
   * :return: The body to send: changed, or the same text.
   */
  static withFallback(text) {
    let body;
    try {
      body = JSON.parse(text);
    } catch {
      return text;
    }
    if (!body || typeof body !== "object" || Array.isArray(body.models)) return text;
    const model = body.model;
    if (!FreeModelFallback.isFree(model) || model === FreeModelFallback.FALLBACK) return text;
    return JSON.stringify({ ...body, models: [model, FreeModelFallback.FALLBACK] });
  }

  /**
   * Wrap the window's fetch once.
   *
   * :param win: The window.
   * :return: The wrapped fetch.
   */
  static install(win = globalThis) {
    if (win.fetch?.freeModelFallback) return win.fetch;
    const original = win.fetch.bind(win);
    const wrapped = (input, init) => {
      const url = typeof input === "string" || input instanceof URL ? input : input?.url;
      if (init && String(init.method || "").toUpperCase() === "POST" && typeof init.body === "string"
          && FreeModelFallback.isOpenRouterChat(url)) {
        return original(input, { ...init, body: FreeModelFallback.withFallback(init.body) });
      }
      return original(input, init);
    };
    wrapped.freeModelFallback = true;
    win.fetch = wrapped;
    return wrapped;
  }
}

/**
 * Lets the copied runtime's Connect with Otari accept the reply Otari sends today.
 *
 * The runtime (runtime/otari-connect.js) checks that Otari's reply names "https://otari.ai"
 * as its sender (`iss`), but Otari now names "https://api.otari.ai", so every sign-in
 * failed with "the reply did not come from otari.ai". This accepts either of Otari's two
 * addresses and still refuses any other. The state and PKCE checks are unchanged. Remove
 * this once agentic-web's runtime accepts the new address.
 */
export class OtariIssuer {
  /**
   * The addresses Otari's sign-in reply may name as its sender.
   */
  static ACCEPTED = ["https://otari.ai", "https://api.otari.ai"];

  /**
   * Before the runtime finishes a sign-in, expect the sender the reply names when it is
   * one of Otari's own addresses.
   *
   * :param otariConnect: The runtime's OtariConnect class.
   * :param search: The page address's query string.
   * :return: The sender the runtime will expect.
   */
  static prepare(otariConnect, search) {
    const issuer = new URLSearchParams(search || "").get("iss") || "";
    if (OtariIssuer.ACCEPTED.includes(issuer)) otariConnect.ISSUER = issuer;
    return otariConnect.ISSUER;
  }
}
