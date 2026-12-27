// The "Ask" section's assistant: the page-side-agent package's <page-side-agent> panel,
// which slides in on the right of the page. index.html holds the element:
//
//   <page-side-agent id="concierge" agent-base="./" opener="#ask-launch" …></page-side-agent>
//
// The package and connect-llm-provider, which it uses for the visitor's AI choice, are
// copies of their npm releases in assets/vendor/. The import map in index.html, written by
// scripts/stamp-cache.py from .github/js-dependencies.json, maps "page-side-agent/…" to
// the copy in use, so a new version needs no change here.
//
// This file gives the panel what an attribute cannot hold: the confirmation dialog's words
// and details, the one-tap questions, the Packetwraith wallet and the partners it may ask. It also keeps the
// visitor's saved key encrypted (assets/key-vault.js), and the section's own questions
// open the panel with the question filled in.
import { App } from "./assets/app.js";
import { FreeModelFallback, PacketwraithProvider } from "./assets/ai-providers.js";
import { EncryptedKeyVault } from "./assets/key-vault.js";

/**
 * Sets up the page's <page-side-agent> panel.
 */
export class AssistantMount {
  /**
   * The id of the <page-side-agent> element in index.html.
   */
  static ELEMENT_ID = "concierge";
  /** Section buttons that open the panel, besides the header icon the element opens itself. */
  static OPEN_BUTTONS = "#ask-open";

  /**
   * The first chat message once the visitor has an AI chosen: what the assistant can do here.
   */
  static GREETING = "Hi! I can tell you about Alexandre's projects, experience, hackathons and skills, show matching projects on the page, and open a message to him in your email app.";

  /**
   * The one-tap questions on the panel's welcome card. The section's own buttons
   * (.prompt-starter) ask the same.
   */
  static STARTERS = [
    { label: "Rust & systems projects", prompt: "Summarize Alexandre's Rust and systems engineering projects." },
    { label: "Hackathon wins", prompt: "Which hackathons did Alexandre win and what did he build?" },
    { label: "Write to him about a role", prompt: "Draft an intro email to Alexandre about a senior backend role." },
  ];

  /**
   * The confirmation dialog's words for each irreversible action. Name each button after
   * what it does, so that "Cancel" never has two meanings. With no irreversible action,
   * leave this empty.
   */
  static DIALOGS = {
    "draft_email": {
      title: "Open this email in your email app?",
      sentence: "Your email app opens with this message to Alexandre Krispin. Nothing is sent until you press Send there.",
      confirm: "Open in my email app",
      decline: "Don't open it",
    },
  };

  /**
   * Readable names for the "How this answer was made" list under each reply. Tools are
   * keyed by the name the agents call (portfolio.network.json). The panel lists a label
   * after "reading", or, when it starts with a word such as "drafted", as something done
   * after the visitor confirmed.
   */
  static PROVENANCE = {
    siteName: "Alexandre Krispin's portfolio",
    agents: {
      portfolio_guide: "Portfolio guide",
      contact_helper: "Contact helper",
    },
    tools: {
      website_get_profile: "his profile",
      website_list_projects: "the project list",
      website_get_project: "project details",
      website_show_projects: "projects shown on the page",
      website_get_github_activity: "his GitHub activity",
      website_read_live_page: "a live project page",
      website_draft_email: "drafted an email in your email app",
    },
  };

  /**
   * The partners the assistant may ask, each only after the visitor agrees on a card.
   * Altera News allows browsers to call its MCP server. The others are reached through
   * the site's relay on Cloudflare Pages (functions/ext-mcp/[server].js), by the name in
   * its path, because their servers may not let a browser on this site read their answers.
   */
  static PARTNERS = [
    { name: "Altera News", mcp: "https://news.packetwraith.site/mcp", use: "Altera News, Alexandre's news site: today's stories, what is confirmed or disputed, and how rival countries report them" },
    { name: "DeepWiki", relay: "deepwiki", use: "how one of Alexandre's public GitHub repositories works (owner alexandre-k): its code, architecture and design. Name it as alexandre-k/<repo>" },
    { name: "GitMCP", relay: "gitmcp", use: "the README, docs and code of one of Alexandre's public GitHub repositories (owner alexandre-k), for exact details" },
    { name: "Cloudflare docs", relay: "cloudflare-docs", use: "how a Cloudflare product works (Pages, Workers, R2, Tunnel), when the visitor asks about the Cloudflare services his sites run on" },
  ];

  /**
   * The partners for this page. The relay runs only where Cloudflare Pages serves the
   * site, not on GitHub Pages, so there only the partners reached directly are offered.
   *
   * :param loc: The page's location.
   * :return: [{name, mcp, use}], as page-side-agent's partners option takes them.
   */
  static partners(loc = location) {
    const relayed = !/\.github\.io$/i.test(loc.hostname);
    return AssistantMount.PARTNERS
      .filter((p) => p.mcp || relayed)
      .map((p) => ({ name: p.name, mcp: p.mcp || new URL(`/ext-mcp/${p.relay}`, loc.origin).href, use: p.use }));
  }

  /**
   * Set the panel up and load the package. The assistant itself boots the first time the
   * panel opens, so the page loads none of its runtime before then.
   *
   * :return: The <page-side-agent> element, or null when the package could not load.
   */
  static async start() {
    const status = document.querySelector("#assistant-status");
    try {
      // Encrypt stored BYOK / OIDC keys before the assistant reads localStorage / sessionStorage.
      await EncryptedKeyVault.install(window);
      // A busy free OpenRouter model falls back to another free one instead of failing.
      FreeModelFallback.install(window);
      AssistantMount.loadStyles(document);
      const { definePageSideAgent } = await import("page-side-agent/element");
      // The AI provider is read when the panel builds, so it is ready before the element upgrades.
      const provider = await AssistantMount.provider();
      // The element in the page upgrades here. It builds its panel a moment later, so the
      // properties below are in place before it does, and well before the first open.
      definePageSideAgent();
      const element = document.getElementById(AssistantMount.ELEMENT_ID);
      AssistantMount.configure(element, provider);
      AssistantMount.bindPromptStarters(element);
      AssistantMount.bindOpenButtons(element);
      element.addEventListener("psa-ready", (event) => {
        status.textContent = AssistantMount.needsKey(event.detail.engine)
          ? "Choose your AI in the assistant's settings to start chatting."
          : "Assistant connected to this page.";
      });
      status.textContent = "";
      return element;
    } catch (error) {
      // The page must keep working without the assistant.
      status.textContent = "The assistant could not load. You can still use the page directly.";
      console.error("Assistant startup failed", error);
      return null;
    }
  }

  /**
   * Add the package's stylesheet, from the copy the import map points at, before the
   * site's own stylesheets so that the site's --psa-* colours win.
   *
   * :param doc: The document.
   */
  static loadStyles(doc) {
    const href = import.meta.resolve("page-side-agent/panel.css");
    if (doc.querySelector(`link[href="${href}"]`)) return;
    const link = doc.createElement("link");
    link.rel = "stylesheet";
    link.href = href;
    const first = doc.querySelector('link[rel="stylesheet"][href^="assets/"]');
    if (first) first.before(link);
    else doc.head.append(link);
  }

  /**
   * The settings' AI provider: connect-llm-provider with the Packetwraith wallet.
   * page-side-agent 0.3 and later take it as the provider option; 0.2 drew the same panel
   * by itself and has no adapter to import, so this gives null there.
   *
   * :return: The provider, or null with page-side-agent 0.2.
   */
  static async provider() {
    try {
      const [{ connectLlmProvider }, clp] = await Promise.all([
        import("page-side-agent/connect-llm-provider"),
        import("connect-llm-provider"),
      ]);
      return connectLlmProvider(clp, { wallet: PacketwraithProvider.wallet() });
    } catch {
      return null;
    }
  }

  /**
   * Give the element the options an attribute cannot hold.
   *
   * :param element: The <page-side-agent> element.
   * :param provider: The AI provider from provider(), or null.
   * :return: The element.
   */
  static configure(element, provider = null) {
    // Set before the panel first opens: the runtime reads them when it boots.
    element.greeting = AssistantMount.GREETING;
    element.starters = AssistantMount.STARTERS;
    element.dialogs = AssistantMount.DIALOGS;
    element.reviewDetails = AssistantMount.reviewDetails;
    element.provenance = AssistantMount.PROVENANCE;
    if (provider) element.provider = provider;
    // page-side-agent 0.2 reads the wallet itself; 0.3 takes it through the provider.
    else element.wallet = PacketwraithProvider.wallet();
    element.partners = AssistantMount.partners();
    return element;
  }

  /**
   * Tell whether the chat needs the visitor's key before it can answer. This is the same
   * test as the runtime's "API key required" badge.
   *
   * :param engine: The runtime's engine.
   * :return: True when the site uses a real model, does not pay for it, and has no key.
   */
  static needsKey(engine) {
    return !engine.mockLLM
      && !engine.publisherFundedLLM
      && (!engine.byokKey || engine.byokKey === "demo");
  }

  /**
   * The header's icon is the panel's own opener. The section's "Open the assistant"
   * button opens and closes the same panel, and says whether it is open.
   *
   * :param element: The <page-side-agent> element.
   * :param doc: The document.
   */
  static bindOpenButtons(element, doc = document) {
    for (const button of doc.querySelectorAll(AssistantMount.OPEN_BUTTONS)) {
      // Bind once, even if start() runs again.
      if (button.dataset.psaOpener) continue;
      button.dataset.psaOpener = "true";
      button.setAttribute("aria-controls", "psa-panel");
      button.setAttribute("aria-expanded", "false");
      button.addEventListener("click", () => element.toggle());
    }
    const mark = (open) => {
      for (const button of doc.querySelectorAll(AssistantMount.OPEN_BUTTONS)) {
        button.setAttribute("aria-expanded", String(open));
      }
    };
    element.addEventListener("psa-open", () => mark(true));
    element.addEventListener("psa-close", () => mark(false));
  }

  /**
   * The section's question buttons open the panel with their question in the chat box,
   * and send it when the visitor already has an AI chosen.
   *
   * :param element: The <page-side-agent> element.
   */
  static bindPromptStarters(element) {
    for (const button of document.querySelectorAll(".prompt-starter")) {
      button.addEventListener("click", async () => {
        const prompt = button.dataset.prompt || "";
        if (!prompt) return;
        const engine = await element.open(prompt);
        const send = document.querySelector("#ns-send");
        if (engine && !AssistantMount.needsKey(engine) && send && !send.disabled) send.click();
      });
    }
  }

  /**
   * Give the readable details of one irreversible action, such as items, total, name,
   * email and what undoing it would cost, from the page's own read-only operations, so
   * no rule is copied here. When the operation's own check refuses the call, return
   * {refusal: reason}, and the panel opens no dialog.
   *
   * :param action: The action name.
   * :param args: The action's arguments.
   * :return: Details by label, {refusal: reason}, or {} when the action has none.
   */
  static reviewDetails(action, args) {
    if (action === "draft_email") {
      const check = App.page.checkEmail(args);
      if (!check.ok) {
        return {refusal: check.reason};
      }
      return {
        "To": check.to,
        "Subject": check.subject,
        "Message": check.body,
      };
    }
    return {};
  }
}

// Boot only in a browser. Node tests import this file to check the dialog's words.
if (typeof window !== "undefined") {
  await AssistantMount.start();
}
