// element.js: <page-side-agent>, the panel as a custom element, for plain HTML and for
// any framework (React, Vue, Angular, Svelte…). The element itself stays where you put
// it and shows nothing; the panel it adds is fixed to the right of the window.
//
// Standard reused:
// - W3C Custom Elements / Web Components (`HTMLElement`, `customElements.define`,
//   `observedAttributes`, `connectedCallback`): makes the panel reusable across
//   plain HTML and any frontend framework without coupling to a framework runtime.
//   Settings UI slot children use standard `slot="settings"` semantics.
//
//   <button id="ask">Ask</button>
//   <page-side-agent name="Ask Altera" opener="#ask" agent-base="/agent/"></page-side-agent>
//
// Attributes (all optional): name, subtitle, agent-base, opener (a selector), welcome,
// greeting, storage-key, sandbox-worker-url, open (opens it), no-provenance, partners (a
// JSON list, as the partners property takes it), no-visitor-partners (visitors may not add
// partner sites of their own).
// Properties for what an attribute cannot hold: labels, starters, dialogs, reviewDetails,
// guard, provider, provenance, onTurn, partners. Set them before the panel first opens.
// Children with slot="settings" move into the settings sheet, under the AI choice.
// Events: psa-open, psa-close, psa-ready (detail: {engine}), psa-turn (detail: the
// turn's record).

import { createSidePanel } from "./index.js";

const PROPS = ["labels", "starters", "dialogs", "reviewDetails", "guard", "provider", "provenance", "onTurn", "onExport", "renderProvider", "sandboxWorkerUrl", "partners", "visitorPartners"];

const Base = typeof HTMLElement === "function" ? HTMLElement : class {};

export class PageSideAgentElement extends Base {
  static get observedAttributes() { return ["name", "subtitle", "open", "accent", "theme", "default-width", "mobile-margin", "no-history", "no-copy"]; }

  constructor() {
    super();
    this._props = {};
    this._api = null;
  }

  connectedCallback() {
    // Wait a turn, so a framework can set properties and children right after adding the element.
    queueMicrotask(() => { if (this.isConnected && !this._api) this._build(); });
  }

  disconnectedCallback() {
    queueMicrotask(() => {
      if (this.isConnected || !this._api) return;
      this._api.destroy();
      this._api = null;
    });
  }

  attributeChangedCallback(name, _old, value) {
    if (!this._api) return;
    const root = this._api.panel.root;
    if (name === "name") root.querySelector("#psa-heading").textContent = value || this._api.panel.labels.title;
    else if (name === "subtitle") {
      const sub = root.querySelector(".psa-sub");
      if (sub) sub.textContent = value || "";
    } else if (name === "open") {
      if (value !== null) this._api.open();
      else this._api.close();
    } else if (name === "accent") {
      this._api.panel.setAccent(value || "");
    } else if (name === "theme") {
      this._api.panel.setTheme(value || "auto");
    } else if (name === "default-width") {
      this._api.panel.setDefaultWidth(value);
    } else if (name === "mobile-margin") {
      this._api.panel.setMobileMargin(value);
    } else if (name === "no-history") {
      this._api.panel.setShowHistory(value === null);
    } else if (name === "no-copy") {
      this._api.panel.setShowCopy(value === null);
    }
  }

  /** The options for createSidePanel(), from attributes and properties. */
  options() {
    const a = (n) => this.getAttribute(n);
    const labels = { ...(this._props.labels || {}) };
    if (a("subtitle") !== null) labels.subtitle = a("subtitle");
    const opts = {
      ...this._props,
      labels,
      name: a("name") || undefined,
      agentBase: a("agent-base") || undefined,
      opener: a("opener") || undefined,
      welcome: a("welcome") || this._props.welcome,
      greeting: a("greeting") || this._props.greeting,
      storageKey: a("storage-key") || undefined,
      accent: a("accent") || undefined,
      theme: a("theme") || undefined,
      defaultWidth: a("default-width") ? parseInt(a("default-width"), 10) : undefined,
      mobileMargin: a("mobile-margin") || undefined,
      showCopy: !this.hasAttribute("no-copy"),
      showHistory: !this.hasAttribute("no-history"),
      sandboxWorkerUrl: a("sandbox-worker-url") || this._props.sandboxWorkerUrl,
      partners: this._props.partners || a("partners") || undefined,
      visitorPartners: this._props.visitorPartners ?? (a("no-visitor-partners") === null),
      settingsExtra: [...this.querySelectorAll(':scope > [slot="settings"]')],
      onTurn: (detail) => {
        this.dispatchEvent(new CustomEvent("psa-turn", { detail, bubbles: true }));
        if (this._props.onTurn) this._props.onTurn(detail);
      },
      onExport: (detail) => {
        if (this._props.onExport) return this._props.onExport(detail);
      },
      onReady: (engine) => this.dispatchEvent(new CustomEvent("psa-ready", { detail: { engine }, bubbles: true })),
    };
    if (this.hasAttribute("no-provenance")) opts.provenance = false;
    return opts;
  }

  _build() {
    const opts = this.options();
    const api = createSidePanel(opts);
    // Later property sets reach the options the first open reads.
    this._live = opts;
    this._api = api;
    const panel = api.panel;
    panel.root.addEventListener("psa-export", (ev) => {
      this.dispatchEvent(new CustomEvent("psa-export", { detail: ev.detail, bubbles: true }));
    });
    const was = panel.setOpen.bind(panel);
    panel.setOpen = (open) => {
      was(open);
      this.dispatchEvent(new CustomEvent(open ? "psa-open" : "psa-close", { bubbles: true }));
    };
    if (this.hasAttribute("open")) api.open();
  }

  /** Open the panel; with text, put it in the chat box. Resolves to the engine or null. */
  open(prefill = "") { return this._api ? this._api.open(prefill) : Promise.resolve(null); }

  close() { this._api?.close(); }

  toggle() { this._api?.toggle(); }

  /** The runtime's engine once the assistant has booted, else null. */
  get engine() { return this._api?.engine || null; }

  /** The SidePanel, for anything the attributes do not cover. */
  get panel() { return this._api?.panel || null; }
}

for (const name of PROPS.concat(["welcome", "greeting"])) {
  Object.defineProperty(PageSideAgentElement.prototype, name, {
    get() { return this._props[name]; },
    set(value) {
      this._props[name] = value;
      if (this._live && name !== "onTurn") this._live[name] = value;
      // The words are drawn when the panel is built: build it again if nothing has booted yet.
      if (name === "labels" && this._api && !this._api.engine) {
        this._api.destroy();
        this._api = null;
        this._build();
      }
    },
  });
}

/**
 * Register the element. Call it once; pass another tag to name it your own way.
 *
 * :param tag: The element's name, with a dash ("page-side-agent").
 * :return: The class registered under that name.
 */
export function definePageSideAgent(tag = "page-side-agent") {
  const existing = customElements.get(tag);
  if (existing) return existing;
  // One class per tag: the registry refuses a class twice.
  const Cls = tag === "page-side-agent" ? PageSideAgentElement : class extends PageSideAgentElement {};
  customElements.define(tag, Cls);
  return Cls;
}
