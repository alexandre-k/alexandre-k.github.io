// llm-connect.js — connecting the assistant to an AI provider, with the
// connect-llm-provider package (https://www.npmjs.com/package/connect-llm-provider).
//
// The package is copied unchanged into assets/vendor/connect-llm-provider@<version>/, so
// the site keeps no build step and loads no third-party script. Its <connect-llm-provider>
// panel is the only way to connect: one tile per provider (Otari, with its US or EU
// account choice, OpenRouter and the Packetwraith wallet), each with its own Connect
// button, and a notice for what a sign-in came to. It replaces the runtime's Connect
// buttons (runtime/ui.js), which stay in the page but hidden.
//
// The package saves the key where the runtime in runtime/ reads it
// (nsweb-byok-profiles-v1 and this tab's setup), through the encrypted storage of
// assets/key-vault.js, so the runtime picks the new setup up after a reload.
//
// site.js calls ProviderConnect.finish() before the runtime boots, and
// ProviderConnect.mount() once the runtime has built its panel.

import { PacketwraithProvider } from "./ai-providers.js";
import {
  finishSignIn,
  messageFor,
  openrouter,
  otari,
  packetwraithPay,
  signInHost,
} from "./vendor/connect-llm-provider@0.4.1/src/headless.js";

/**
 * Shows the connect-llm-provider panel and finishes the sign-ins it starts.
 */
export class ProviderConnect {
  /**
   * The site's name in the label of the key a provider makes, as the runtime named it
   * (agent-manifest.json "brand").
   */
  static SITE_NAME = "Alexandre Krispin's assistant";

  /**
   * The providers the panel offers, with the models and limits the site used before.
   *
   * :return: The package's provider objects.
   */
  static providers() {
    return [
      // Otari's sign-in suggests a $5 limit and a 30-day key, as the runtime did.
      otari({ model: "alibaba/qwen3.8-flash", limit: "5", expiration: "30-days" }),
      openrouter({ model: "google/gemma-4-31b-it:free" }),
      {
        ...packetwraithPay({
          app: PacketwraithProvider.APP_ID,
          wallet: PacketwraithProvider.WALLET_URL,
          router: PacketwraithProvider.ROUTER,
          model: PacketwraithProvider.MODEL,
          services: [PacketwraithProvider.SERVICES],
        }),
        // The name the panel and the "Connected · ..." badge already use.
        name: PacketwraithProvider.NAME,
      },
    ];
  }

  /**
   * Finish a sign-in this page is coming back from. Run it before the runtime boots, so
   * the one-time code has left the address and the new setup is saved when the runtime
   * reads it.
   *
   * In the small window a sign-in opened, this hands the reply to the tab that started
   * the sign-in and closes the window ("relayed").
   *
   * :param opts: Optional { providers, store, fetch } for tests.
   * :return: The package's result, or null when no sign-in was waiting.
   */
  static finish(opts = {}) {
    return finishSignIn({ providers: opts.providers || ProviderConnect.providers(), ...opts });
  }

  /**
   * Say what a sign-in came to, in one sentence for the status line.
   *
   * :param result: A result from finish().
   * :param providers: The provider list, to name the provider.
   * :return: The sentence, or "" when there is nothing to say.
   */
  static describe(result, providers = ProviderConnect.providers()) {
    if (!result || result.status === "relayed") return "";
    const provider = providers.find((p) => p.id === result.providerId);
    const name = provider?.name || result.providerId || "the provider";
    if (result.status === "connected") return `Connected to ${name}. Your key is saved, encrypted, in this browser.`;
    const site = provider ? provider.site || signInHost(provider) : "";
    if (result.code === "cancelled" && !result.reason) return `The ${name} sign-in was cancelled. Nothing changed.`;
    return messageFor(result.code || "unknown", { name, site, reason: result.reason || "no reason given" });
  }

  /**
   * The id of the panel element.
   */
  static PANEL_ID = "pw-llm-provider";

  /**
   * Put the package's <connect-llm-provider> panel where the runtime's Connect buttons
   * were, and hide those buttons.
   *
   * A setup the panel saves (a new sign-in, a new model, or Use on a saved setup), a
   * Disconnect and a removed setup only change storage, so onSaved() reloads the page for
   * the runtime to read it.
   *
   * :param root: The assistant's mount element.
   * :param opts: { onSaved(), result: a finish() result to show, providers, doc,
   *   define: registers the element (the package's defineConnectLlmProvider) }.
   * :return: The panel, or null when the runtime built no Connect buttons.
   */
  static async mount(root, opts = {}) {
    const doc = opts.doc || root.ownerDocument;
    const actions = root.querySelector(".ns-start-actions");
    if (!actions) return null;
    let panel = root.querySelector(`#${ProviderConnect.PANEL_ID}`);
    if (!panel) {
      // The element extends HTMLElement, so it is loaded only in a browser.
      const define = opts.define
        || (await import("./vendor/connect-llm-provider@0.4.1/src/element.js")).defineConnectLlmProvider;
      define();
      panel = doc.createElement("connect-llm-provider");
      panel.id = ProviderConnect.PANEL_ID;
      panel.setAttribute("site-name", ProviderConnect.SITE_NAME);
      panel.setAttribute("theme", "dark");
      // A visitor here needs one setup, as SettingsLayout.arrange() decided.
      panel.setAttribute("hide-saved", "");
      // site.js finishes a returning sign-in before the runtime boots.
      panel.setAttribute("no-auto-finish", "");
      panel.providers = opts.providers || ProviderConnect.providers();
      const onSaved = opts.onSaved || (() => {});
      panel.addEventListener("llm-apply", (event) => {
        // The page reloads itself, after the encrypted key is written.
        event.preventDefault();
        onSaved();
      });
      // Disconnect (the setup stays saved) and removing a saved setup.
      panel.addEventListener("llm-disconnect", () => onSaved());
      panel.addEventListener("llm-remove", () => onSaved());
      actions.before(panel);
    }
    // The runtime's buttons, the site's old heading over them and the Packetwraith hint.
    actions.hidden = true;
    for (const el of [actions, root.querySelector(".pw-oidc-intro"), actions.nextElementSibling?.classList?.contains("ns-hint") ? actions.nextElementSibling : null]) {
      if (el) el.hidden = true;
    }
    if (opts.result && opts.result.status !== "relayed") panel.showResult(opts.result, { apply: false });
    return panel;
  }
}
