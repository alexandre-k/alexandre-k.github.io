// connect-llm-provider.js - connect-llm-provider (https://github.com/alexandre-k/connect-llm-provider)
// as the settings panel's AI provider: sign-in with Otari, OpenRouter or a credits wallet,
// and pasted keys for Anthropic and OpenAI.
//
// page-side-agent does not depend on connect-llm-provider: this file imports nothing from
// it. The site passes the package in, so it picks the version and where it loads from:
//
//   import * as clp from "connect-llm-provider";
//   import { connectLlmProvider } from "page-side-agent/connect-llm-provider";
//   panel.provider = connectLlmProvider(clp, { wallet: { app: "news" } });
//
// It is also an example of a provider: mount() draws the picker, finishSignIn() ends an
// OAuth sign-in when the page loads, and returningFromSignIn() tells the panel to open.

const PENDING_ITEM = "connect-llm-provider-pending-v1";

/**
 * Make a provider from the connect-llm-provider module.
 *
 * :param clp: The connect-llm-provider module (import * as clp from "connect-llm-provider").
 * :param opts.wallet: {app} for a credits wallet (Packetwraith Pay), or null.
 * :param opts.ownProviders: The paste-a-key providers under "Use my own model", by name of
 *   their connect-llm-provider function (default ["anthropic", "openai"]).
 * :return: A provider for the panel's provider option.
 */
export function connectLlmProvider(clp, { wallet = null, ownProviders = ["anthropic", "openai"] } = {}) {
  if (typeof clp?.defineConnectLlmProvider !== "function" || typeof clp?.finishSignIn !== "function") {
    throw new Error("connectLlmProvider needs the connect-llm-provider module: import it in the page (import * as clp) and pass it in, as connectLlmProvider(clp).");
  }
  const signInProviders = () => [clp.otari(), clp.openrouter(), ...(wallet?.app ? [clp.packetwraithPay(wallet)] : [])];
  const own = () => ownProviders.map((n) => (typeof clp[n] === "function" ? clp[n]() : null)).filter(Boolean);
  return {
    name: "connect-llm-provider",
    setupMessage: "To start, choose your AI. In ⚙ Assistant settings, sign in with an AI account such as Otari or OpenRouter, or paste an API key. Your key is saved in this browser.",
    returningFromSignIn(loc, store) {
      const q = new URLSearchParams(loc.search);
      if (!q.has("state") || !(q.has("code") || q.has("error"))) return false;
      if (q.get("state").startsWith("bcp.")) return true;
      try { return !!store.getItem(PENDING_ITEM); } catch { return false; }
    },
    finishSignIn() {
      return clp.finishSignIn({ providers: [clp.otari(), clp.openrouter()] });
    },
    mount(container, ctx) {
      const doc = container.ownerDocument;
      clp.defineConnectLlmProvider();
      const el = doc.createElement("connect-llm-provider");
      el.id = "ns-byok";
      el.tabIndex = -1;
      el.setAttribute("site-name", ctx.siteName);
      // The site's own helper, shown above the accounts as coming later.
      const soon = doc.createElement("div");
      soon.slot = "before-account";
      soon.className = "ns-soon";
      soon.setAttribute("aria-disabled", "true");
      const title = doc.createElement("span");
      title.className = "ns-soon-title";
      const name = doc.createElement("span");
      name.id = "ns-site-name";
      name.textContent = `Built-in ${ctx.siteName} helper`;
      const badge = doc.createElement("span");
      badge.className = "ns-soon-badge";
      badge.id = "ns-site-soon";
      badge.textContent = "Coming soon";
      title.append(name, " ", badge);
      const desc = doc.createElement("span");
      desc.className = "ns-soon-desc";
      desc.id = "ns-site-desc";
      desc.textContent = "Works right away. This site pays for it.";
      soon.append(title, desc);
      el.append(soon);
      const providers = [...signInProviders(), ...own()];
      el.setAttribute("max-own-providers", String(own().length));
      el.providers = providers;
      container.append(el);
      // Side by side once the settings are wide enough for two cards.
      const fitLayout = () => {
        const w = container.getBoundingClientRect().width || 0;
        if (w >= 560) el.setAttribute("layout", "horizontal");
        else el.removeAttribute("layout");
      };
      if (typeof ResizeObserver === "function") new ResizeObserver(fitLayout).observe(container);
      fitLayout();
      // The panel saves the setup where page-side-agent reads it (the nsweb-byok items).
      el.addEventListener("llm-apply", (ev) => {
        const router = ev.detail?.setup?.router || "";
        // A visitor's key never goes to the route this site pays for.
        if (ctx.isSiteRoute(router)) {
          ev.preventDefault();
          ctx.setHint("That setup points at this site's own model route, which takes no key. Remove it and sign in again.", "warn");
          return;
        }
        ctx.useSaved();
      });
      el.addEventListener("llm-remove", (ev) => { if (ev.detail?.wasActive) ctx.useSaved(); });
      // A sign-in finished: back to the chat, which says so. One that did not finish keeps
      // the panel open, where it shows why.
      el.addEventListener("llm-signin", (ev) => {
        if (ev.detail?.status !== "connected") return;
        const p = providers.find((x) => x.id === ev.detail.providerId);
        ctx.connected({ name: p?.name || ev.detail.providerId });
      });
      // The sign-in that finishSignIn() ended before the panel existed.
      if (ctx.signInResult?.providerId) {
        el.showResult(ctx.signInResult, { apply: false });
        if (ctx.signInResult.status !== "connected") ctx.openSettings();
      }
    },
  };
}
