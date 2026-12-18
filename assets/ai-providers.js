// ai-providers.js — this site's additions to the assistant's ⚙ AI model settings.
//
// The runtime in runtime/ is a copy of agentic-web that a weekly pull request replaces,
// so this site does not edit it. This file adds, from the site's own code:
//
// - Packetwraith, Alexandre's own LLM gateway (https://llm.packetwraith.site/v1), with a
//   Connect button that gets a key from the Packetwraith wallet in a popup.
// - A model picker that lists the models the chosen provider offers: every model of the
//   Packetwraith gateway, and every free model of OpenRouter.
//
// site.js calls PacketwraithProvider.register() before the runtime builds the panel, and
// ModelPicker.mount() and PacketwraithProvider.mountButton() after it.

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
   * :return: The picker's refresh function, or null when the panel is missing.
   */
  static mount(root, win = globalThis) {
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
      hint.textContent = `${models.length} ${free}models from ${provider}. After you choose one, select Save and start.`;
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
