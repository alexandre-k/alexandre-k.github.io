// llm-connect.js — the assistant's "Connect an LLM provider" cards, run by the
// connect-llm-provider package (https://www.npmjs.com/package/connect-llm-provider).
//
// The package is copied unchanged into assets/vendor/connect-llm-provider@<version>/, so
// the site keeps no build step and loads no third-party script. It does the sign-ins:
// Otari (US and EU accounts) and OpenRouter over OAuth with PKCE, and the Packetwraith
// wallet in a popup. It saves the key where the runtime in runtime/ reads it
// (nsweb-byok-profiles-v1 and this tab's setup), through the encrypted storage of
// assets/key-vault.js, so the runtime picks the new setup up after a reload.
//
// The cards keep the look of SettingsLayout.decorateOidc(). Only what a click does
// changes: each card starts the package's sign-in instead of the runtime's own
// (runtime/otari-connect.js, runtime/openrouter-connect.js) or the site's old wallet popup.
//
// site.js calls ProviderConnect.finish() before the runtime boots, and
// ProviderConnect.wire() once the panel and the Packetwraith card exist.

import { PacketwraithProvider } from "./ai-providers.js";
import {
  availability,
  finishSignIn,
  messageFor,
  openrouter,
  otari,
  packetwraithPay,
  signInHost,
  startSignIn,
} from "./vendor/connect-llm-provider@0.1.1/src/headless.js";

/**
 * Starts and finishes the sign-ins behind the assistant's provider cards.
 */
export class ProviderConnect {
  /**
   * The site's name in the label of the key a provider makes, as the runtime named it
   * (agent-manifest.json "brand").
   */
  static SITE_NAME = "Alexandre Krispin's assistant";

  /**
   * Each card, by its id, with the provider it signs in with and, for Otari, the account
   * region.
   */
  static BUTTONS = {
    "#ns-connect-otari": { provider: "otari", region: "us" },
    "#ns-connect-otari-eu": { provider: "otari", region: "eu" },
    "#ns-connect-openrouter": { provider: "openrouter" },
    "#pw-connect": { provider: "packetwraith-pay" },
  };

  /**
   * The sign-in that is running, so a second click cancels it first.
   */
  static current = null;

  /**
   * The providers the cards offer, with the models and limits the site used before.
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
   * :param result: A result from finish() or a card's sign-in.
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
   * Make each provider card start the package's sign-in.
   *
   * The runtime's own Connect buttons already have its click handlers, so each one is
   * swapped for a copy without them. A card whose sign-in can't run on this page (http,
   * inside a frame) stays, and its click explains why.
   *
   * :param root: The assistant's mount element.
   * :param opts: { onStatus(text), onConnected(result), win, providers, store }.
   * :return: The cards that were wired, by id.
   */
  static wire(root, opts = {}) {
    const providers = opts.providers || ProviderConnect.providers();
    const onStatus = opts.onStatus || (() => {});
    const wired = {};
    for (const [selector, spec] of Object.entries(ProviderConnect.BUTTONS)) {
      const old = root.querySelector(selector);
      const provider = providers.find((p) => p.id === spec.provider);
      if (!old || !provider) continue;
      const button = old.cloneNode(true);
      old.replaceWith(button);
      button.addEventListener("click", () => ProviderConnect.start(provider, spec.region, { ...opts, onStatus, providers }));
      wired[selector] = button;
    }
    return wired;
  }

  /**
   * Run one card's sign-in and report it. Call it from the click, because it opens a
   * window.
   *
   * :param provider: The package provider.
   * :param region: The Otari account region, or undefined.
   * :param opts: As for wire().
   * :return: The sign-in's result.
   */
  static async start(provider, region, opts = {}) {
    const onStatus = opts.onStatus || (() => {});
    const avail = availability(provider);
    if (!avail.ok) {
      const text = messageFor(avail.reason, { name: provider.name });
      onStatus(text);
      return { providerId: provider.id, status: "failed", code: avail.reason };
    }
    ProviderConnect.current?.cancel();
    const site = provider.site || signInHost(provider, region);
    onStatus(`Approve the key on ${site} in the window that opened. This page updates when you do.`);
    const signIn = startSignIn(provider, { regionId: region, siteName: ProviderConnect.SITE_NAME, store: opts.store });
    ProviderConnect.current = signIn;
    const result = await signIn.done;
    // A newer click took over; its own result reports.
    if (ProviderConnect.current !== signIn) return result;
    ProviderConnect.current = null;
    onStatus(ProviderConnect.describe(result, opts.providers || ProviderConnect.providers()));
    if (result.status === "connected") await opts.onConnected?.(result);
    return result;
  }
}
