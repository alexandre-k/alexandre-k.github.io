// page-side-agent: an AI assistant in a panel beside your page. It reads the page, uses
// the site's own actions as tools (asking before anything irreversible), and runs on
// the visitor's own AI account or key, chosen with the AI provider the site plugs in (the
// built-in form for an OpenAI-compatible server, connect-llm-provider, or its own).
//
// The assistant is an agent network the site publishes (agent-manifest.json and its
// network file, as the agentic-web "agentify-website" skill builds them). The runtime
// that runs it in the browser is in ./runtime (from nsdeploy, Apache-2.0, edited; see
// runtime/README.md).

import { SidePanel } from "./panel.js";
import { mountAgent, drawStarters } from "./mount.js";

export { SidePanel, LABELS, buildPanel, clamp, drawerMax, fill, DRAWER_MIN, DRAWER_MAX, SHEET_MIN, SHEET_MAX } from "./panel.js";
export { mountAgent, drawStarters, dialogContent, openDialog } from "./mount.js";

export { ownServerProvider } from "./providers/own-server.js";

/**
 * Tell whether this page load is the end of an AI provider's sign-in, so the panel
 * should open and let the runtime finish it. Only the provider can tell.
 *
 * :param loc: The page's location.
 * :param store: sessionStorage.
 * :param provider: The panel's AI provider.
 */
export function returningFromSignIn(loc, store, provider = null) {
  if (typeof provider?.returningFromSignIn !== "function") return false;
  try { return !!provider.returningFromSignIn(loc, store); } catch { return false; }
}

/**
 * Add the side panel to the page. The assistant boots the first time it opens.
 *
 * :param options.agentBase: The folder that holds agent-manifest.json and the network
 *   (default: the page's own folder).
 * :param options.name: What the assistant is called ("Ask Altera", "Alexandre's concierge"):
 *   the panel's title and, unless provenance says otherwise, the site's name in
 *   "How this answer was made".
 * :param options.opener: A button, or its selector, that opens and closes the panel.
 * :param options.labels: The panel's words (see LABELS), e.g. {title: "Ask about my work"}.
 * :param options.greeting: The chat's first message once it can answer.
 * :param options.welcome: A sentence on the welcome card above the starters.
 * :param options.starters: One-tap questions: [{label, prompt}] or [{label, run(panel)}].
 * :param options.dialogs: The confirmation dialog's words for each irreversible action:
 *   {action: {title, sentence, confirm, decline}}.
 * :param options.reviewDetails: (action, args) => details by label, or {refusal: reason}.
 * :param options.guard: async (engine) => void, run before partner sites are contacted
 *   (for example Agent Customs). If it throws, partner calls are refused.
 * :param options.provenance: {siteName, agents, tools} for "How this answer was made",
 *   or false to leave it out.
 * :param options.provider: The AI provider whose picker fills the settings: {mount(container,
 *   context), finishSignIn?(), returningFromSignIn?(location, sessionStorage)}. Default: the
 *   built-in form for an OpenAI-compatible server. For connect-llm-provider, pass
 *   connectLlmProvider(clp, {wallet}) from "page-side-agent/connect-llm-provider".
 * :param options.renderProvider: (container, context) => void to draw a picker, or false for none.
 * :param options.partners: Partners the assistant may ask, each after the visitor's OK:
 *   [{name, mcp | network, use}], e.g. {name: "DeepWiki", mcp: "https://mcp.deepwiki.com/mcp",
 *   use: "questions about this project's code"}. See runtime/partners.js.
 * :param options.onTurn: Called with each turn's record (question, steps, reply), never the key.
 * :param options.onReady: Called with the runtime's engine once the assistant can answer.
 * :param options.storageKey: Prefix of what the panel keeps in localStorage ("psa").
 * :param options.settingsExtra: Nodes added to the settings sheet.
 * :param options.openOnSignIn: Open by itself when the page is the end of a sign-in (true).
 * :return: {panel, open(prefill), close(), toggle(), ready(): Promise of the engine or null}.
 */
export function createSidePanel(options = {}) {
  let booting = null;
  let engine = null;
  let watcher = null;
  const start = () => {
    if (booting) return booting;
    booting = (async () => {
      if (!panel.q("#ns-msgs")) panel.say(panel.labels.connecting);
      try {
        // Options are read now, at the first open, so a framework may set them after creating the panel.
        const opts = options.name && options.provenance !== false
          ? { ...options, provenance: { siteName: options.name, ...(options.provenance || {}) } }
          : options;
        const booted = await mountAgent(panel, opts);
        if (!booted || booted.relayed) return null;
        engine = booted.engine;
        const redraw = () => {
          panel.status();
          const msgs = panel.doc.getElementById("ns-msgs");
          if (msgs && !msgs.querySelector(".psa-start")) drawStarters(panel, opts.welcome || "", opts.starters || []);
        };
        const input = panel.doc.getElementById("ns-input");
        if (input) { input.placeholder = panel.labels.placeholder; input.setAttribute("aria-label", panel.labels.placeholder); }
        redraw();
        let queued = false;
        watcher = new MutationObserver(() => {
          if (queued) return;
          queued = true;
          requestAnimationFrame(() => { queued = false; redraw(); });
        }).observe(panel.q("#agent-app"), { subtree: true, childList: true, attributes: true, attributeFilter: ["class", "data-turn-active"] });
        if (opts.onReady) opts.onReady(engine);
        return engine;
      } catch (e) {
        console.error("Assistant startup failed", e);
        panel.say(panel.labels.failed, "warn");
        booting = null;
        return null;
      }
    })();
    return booting;
  };
  const panel = new SidePanel({ ...options, onOpen: () => { start(); } });
  const api = {
    panel,
    /** Open the panel; with text, put it in the chat box for the visitor to send or change. */
    async open(prefill = "") {
      if (!panel.isOpen) panel.open();
      const ready = await start();
      if (ready && prefill) {
        const input = panel.doc.getElementById("ns-input");
        if (input) {
          input.value = prefill;
          input.dispatchEvent(new Event("input", { bubbles: true }));
          input.focus();
        }
      }
      return ready;
    },
    close: () => panel.close(),
    /** Take the panel off the page. The runtime keeps one assistant per page load. */
    destroy() { watcher?.disconnect(); panel.destroy(); },
    toggle: () => panel.toggle(),
    ready: () => start(),
    get engine() { return engine; },
  };
  const win = panel.win;
  if (options.openOnSignIn !== false && returningFromSignIn(win.location, win.sessionStorage, options.provider)) api.open();
  return api;
}

export default createSidePanel;
