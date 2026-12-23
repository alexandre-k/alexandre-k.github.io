// ai-providers.js — this site's additions to the assistant's AI choice.
//
// The assistant is the page-side-agent package (assets/vendor/page-side-agent@<version>/),
// a copy of its npm release that the weekly dependency update replaces, so this site does
// not edit it. This file adds, from the site's own code:
//
// - Packetwraith, Alexandre's own LLM gateway (https://llm.packetwraith.site/v1) and its
//   wallet: the wallet option that puts it in connect-llm-provider's sign-in list, beside
//   Otari and OpenRouter (PacketwraithProvider.wallet()).
// - A free OpenRouter model that is busy falls back to another free one
//   (FreeModelFallback), instead of failing with HTTP 429.
//
// site.js calls these before the assistant boots.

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
   * The model a new setup uses. The gateway prices it at zero.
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
   * The wallet option of page-side-agent: the Packetwraith Pay sign-in that
   * connect-llm-provider offers beside Otari and OpenRouter.
   *
   * :return: {app, wallet, router, model, services}.
   */
  static wallet() {
    return {
      app: PacketwraithProvider.APP_ID,
      wallet: PacketwraithProvider.WALLET_URL,
      router: PacketwraithProvider.ROUTER,
      model: PacketwraithProvider.MODEL,
      services: [PacketwraithProvider.SERVICES],
    };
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
