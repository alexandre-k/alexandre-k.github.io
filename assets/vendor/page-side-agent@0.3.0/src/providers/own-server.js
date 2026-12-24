// own-server.js - the settings panel's default AI provider: an OpenAI-compatible server
// the visitor names (its address, an API key if it needs one, and a model). It needs no
// other package. A site that wants sign-in with AI accounts plugs in another provider,
// for example connect-llm-provider (see ./connect-llm-provider.js).
//
// A provider is an object with mount(container, context), and optionally
// finishSignIn() and returningFromSignIn(location, sessionStorage). See index.d.ts
// (Provider, ProviderContext).

/**
 * The built-in provider: a short form for an OpenAI-compatible server.
 *
 * :param opts.router: The address shown at first, e.g. "https://api.openai.com/v1".
 * :param opts.model: The model shown at first.
 * :return: A provider for the panel's provider option.
 */
export function ownServerProvider({ router = "", model = "" } = {}) {
  return {
    name: "Your own server",
    mount(container, ctx) {
      const doc = container.ownerDocument;
      const el = (tag, props = {}, kids = []) => {
        const n = doc.createElement(tag);
        for (const [k, v] of Object.entries(props)) {
          if (k === "text") n.textContent = v;
          else n.setAttribute(k, v);
        }
        n.append(...kids);
        return n;
      };
      const saved = ctx.savedSetup();
      const field = (id, label, value, attrs = {}) => {
        const input = el("input", { id, value: value || "", autocomplete: "off", spellcheck: "false", ...attrs });
        return [input, el("label", { for: id, text: label }), input];
      };
      const [routerIn, ...routerRow] = field("ns-own-router", "Server address", saved.router || router, { type: "url", placeholder: "https://api.example.com/v1" });
      const [keyIn, ...keyRow] = field("ns-own-key", "API key (if it needs one)", "", { type: "password", placeholder: saved.key ? "Saved in this browser" : "" });
      const [modelIn, ...modelRow] = field("ns-own-model", "Model", saved.model || model, { type: "text" });
      const save = el("button", { type: "submit", class: "ns-own-save", text: "Save and use" });
      const form = el("form", { class: "ns-own-server", "aria-label": "Your own AI server" }, [
        el("h3", { text: "Your own AI server" }),
        el("p", { class: "ns-hint", text: "Any OpenAI-compatible server. The key stays in this browser and goes only to that address." }),
        ...routerRow, ...keyRow, ...modelRow, save,
      ]);
      form.addEventListener("submit", (ev) => {
        ev.preventDefault();
        const address = routerIn.value.trim();
        let url = null;
        try { url = new URL(address); } catch {}
        const local = url && ["localhost", "127.0.0.1", "[::1]"].includes(url.hostname);
        if (!url || !(url.protocol === "https:" || (local && url.protocol === "http:"))) {
          ctx.setHint("Enter the server's https address, such as https://api.example.com/v1.", "warn");
          return;
        }
        if (url.username || url.password || url.search) {
          ctx.setHint("Put the key in its own box, not in the address.", "warn");
          return;
        }
        const key = keyIn.value.trim() || (saved.router === address ? saved.key : "");
        const setup = { router: address.replace(/\/+$/, ""), key, model: modelIn.value.trim() };
        if (ctx.saveSetup(setup)) {
          keyIn.value = "";
          ctx.connected({ name: url.host, model: setup.model });
        }
      });
      container.append(form);
    },
  };
}
