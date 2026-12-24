<div align="center">

# page-side-agent

### Give any website its own AI agent. One tag. No backend. No API bill.

[![npm](https://img.shields.io/npm/v/page-side-agent)](https://www.npmjs.com/package/page-side-agent)
[![license](https://img.shields.io/badge/license-Apache--2.0-blue)](LICENSE)
[![tests](https://github.com/alexandre-k/page-side-agent/actions/workflows/test.yml/badge.svg)](https://github.com/alexandre-k/page-side-agent/actions/workflows/test.yml)
![types](https://img.shields.io/badge/types-included-blue)
![frameworks](https://img.shields.io/badge/React%20%C2%B7%20Vue%20%C2%B7%20Angular%20%C2%B7%20HTML-ready-brightgreen)

</div>

A chat panel slides in beside your page. It **reads what's on screen**, **calls your site's
own functions as tools**, asks before anything it can't undo, and **runs on your visitor's
own AI** (Otari, OpenRouter, or a key they paste). You ship static files. Your visitors bring
the model.

```html
<button id="ask">Ask</button>
<page-side-agent name="Ask about my work" opener="#ask" agent-base="/agent/"></page-side-agent>
```

That's the whole integration. It's the assistant that runs on [Altera News](https://github.com/alexandre-k/altera-news),
a live news site, packaged for yours.

<p align="center">
  <table>
    <tr>
      <td align="center">
        <a href="docs/screenshots/panel-chat.png">
          <img src="docs/screenshots/panel-chat.png" width="260" alt="Side panel with conversation history sidebar" />
        </a><br />
        <sub><b>Chat &amp; history sidebar</b> (click to enlarge)</sub>
      </td>
      <td align="center">
        <a href="docs/screenshots/panel-mentions.png">
          <img src="docs/screenshots/panel-mentions.png" width="260" alt="Agent autocomplete menu triggered by typing @" />
        </a><br />
        <sub><b><code>@agent</code> autocomplete</b> (click to enlarge)</sub>
      </td>
      <td align="center">
        <a href="docs/screenshots/panel-settings.png">
          <img src="docs/screenshots/panel-settings.png" width="260" alt="Assistant settings sheet with provider sign-in" />
        </a><br />
        <sub><b>Assistant settings</b> (click to enlarge)</sub>
      </td>
    </tr>
  </table>
</p>

## Why you'll like it

- 🧠 **An agent, not a chatbot.** Your page's actions (search, fill a form, book, send) become
  tools the model calls on its own. Read-only ones run instantly; ones you mark
  `irreversible` stop at a confirmation dialog **you** write, with the exact details shown.
- 💸 **$0 inference, any provider.** Visitors use their own AI. Out of the box they point the
  panel at an OpenAI-compatible server (OpenAI, Ollama on their computer, a gateway) with
  their key. Or plug in a provider: for sign-in with an AI account, pass
  [connect-llm-provider](https://github.com/alexandre-k/connect-llm-provider) in (see
  [Providers](#providers)), or write your own in a few lines. page-side-agent depends on none
  of them, and keys never leave the visitor's browser.
- 🧩 **Drops into your stack.** A standard custom element, so it works everywhere, plus real
  `<PageSideAgent>` components for **React** and **Vue**, and first-class use in **Angular**.
- 🎨 **Looks like your site, not ours.** Themes for **Tailwind CSS, Bootstrap, Bulma,
  Foundation and Pico** pick up your colours and dark mode. Or set ~20 `--psa-*` variables.
- 🏷️ **Your name on it.** Call it "Alexandre's concierge" or "Ask Altera". Every word is a
  label you can change or translate, and you can even register it under your own tag.
- 📐 **Feels native everywhere.** Resizable side panel, "beside the page" mode that reflows
  your layout, a draggable bottom sheet on phones, keyboard and screen-reader friendly.
- 🔍 **Shows its work.** Under each answer, "How this answer was made" lists the agents, what
  they read, which partner sites answered and which model wrote it.

## 30-second start

```html
<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/page-side-agent@0.3/src/panel.css">
<script type="module" src="https://cdn.jsdelivr.net/npm/page-side-agent@0.3/src/define.js"></script>

<button id="ask">Ask</button>
<page-side-agent name="Ask about my work" opener="#ask" agent-base="/agent/"
  welcome="Ask me about my projects, or leave me a note."></page-side-agent>
```

`agent-base` is the folder with your `agent-manifest.json`: the agent network that says what
your assistant knows and which of your functions it may call. Copy
[examples/site/](examples/site/) (three small files: one agent, two actions) and edit it, or let the
[agentify-website](https://github.com/alexandre-k/agentic-web) skill build one for your whole
site.

## Providers

The ⚙ Assistant settings hold the AI provider's picker. page-side-agent has no provider
package of its own: by default the panel shows a short form for an OpenAI-compatible server
(address, key, model), and you can plug in any other.

**connect-llm-provider** (sign-in with Otari or OpenRouter, a credits wallet, pasted keys).
Install it yourself and pass the module in, so you choose its version:

```js
import * as clp from "connect-llm-provider";
import { connectLlmProvider } from "page-side-agent/connect-llm-provider";

document.querySelector("page-side-agent").provider =
  connectLlmProvider(clp, { wallet: { app: "my-site" } });   // wallet is optional
```

**Your own.** A provider is an object with `mount(container, context)`: draw your picker in
`container`, then call `context.saveSetup({ router, key, model })` (or `applySetup` for this
tab only) and `context.connected({ name })`. Add `finishSignIn()` and
`returningFromSignIn(location, sessionStorage)` if it signs in by redirect. See
[`Provider` and `ProviderContext`](index.d.ts) and
[src/providers/connect-llm-provider.js](src/providers/connect-llm-provider.js) as an example.
`renderProvider: (container, context) => {}` is a shorthand, and `renderProvider: false`
leaves the picker out.

**Moving from 0.2.** Until 0.2, page-side-agent installed connect-llm-provider and showed it
by default. From 0.3 it shows the built-in form instead. To keep connect-llm-provider, install
it and set `provider` as above. The `wallet` option moved into it:
`connectLlmProvider(clp, { wallet })`. Set `provider` before the panel first opens.

## How it compares

| | page-side-agent | Chat UI kits (deep-chat, CopilotKit's sidebar) | [byok-ai](https://www.npmjs.com/package/@kevinwang15/byok-ai) | [page-agent](https://www.npmjs.com/package/page-agent) |
|---|---|---|---|---|
| Whose AI | ✅ the visitor's: sign-in or key | you connect an API | ✅ the visitor's key | you configure the model |
| Your site's functions | ✅ as tools, with your own confirmation dialogs | you wire tools yourself | ✅ page and MCP tools | drives the page's buttons and forms |
| Works in | HTML, React, Vue, Angular | depends on the kit | React | any page, one script |
| Themes for Tailwind, Bootstrap, Bulma, Foundation, Pico | ✅ | — | — (unstyled) | — |
| Agent networks and partner sites | ✅ | — | — | — |

## Install

```sh
npm install page-side-agent
```

```js
import "page-side-agent/define";          // registers <page-side-agent>
import "page-side-agent/panel.css";
import "page-side-agent/themes/tailwind.css"; // optional: one of five themes
```

## Name it, and say it your way

| What | How |
|---|---|
| The assistant's name | `name="Alexandre's concierge"` (the panel's title) |
| The line under it | `subtitle="Ask about my projects."` |
| Every other word | `el.labels = { close: "Fermer", beside: "À côté", … }` (see `LABELS` in [src/panel.js](src/panel.js)) |
| The first message | `greeting="Hi! Ask me about…"` |
| A welcome card and one-tap questions | `welcome="…"` and `el.starters = [{ label, prompt }]` |
| The confirmation dialog for each irreversible action | `el.dialogs = { draft_email: { title, sentence, confirm, decline } }` and `el.reviewDetails = (action, args) => ({ To: args.to })` |
| Your own cards in the settings sheet | children with `slot="settings"` |
| Partners it may ask (each after the visitor's OK) | `el.partners = [{ name: "DeepWiki", mcp: "https://mcp.deepwiki.com/mcp", use: "questions about this project's code" }]` |
| The element's own tag | `definePageSideAgent("my-concierge")`, then `<my-concierge>` |
| Colours, fonts, corners | the `--psa-*` variables, or a theme (below) |

`reviewDetails` can also refuse an action before the dialog opens, with
`{ refusal: "Sign in first." }`; the assistant is told why.

## Frameworks

### React (18 and 19)

```jsx
import { PageSideAgent } from "page-side-agent/react";
import "page-side-agent/panel.css";

const agent = useRef(null);
<button onClick={() => agent.current.open("What did you build with Rust?")}>Ask</button>
<PageSideAgent ref={agent} name="Ask about my work" agentBase="/agent/"
  starters={[{ label: "Your Rust projects?" }]} dialogs={dialogs}
  onReady={(engine) => {}} settings={<p>My own card</p>} />
```

### Vue 3

```vue
<script setup>
import { PageSideAgent } from "page-side-agent/vue";
import "page-side-agent/panel.css";
</script>
<template>
  <PageSideAgent ref="agent" name="Ask about my work" agent-base="/agent/" :starters="starters" @ready="onReady">
    <p>My own card in the settings sheet</p>
  </PageSideAgent>
</template>
```

Tell Vue's compiler that the tag is a custom element:
`vue({ template: { compilerOptions: { isCustomElement: (tag) => tag === "page-side-agent" } } })`.

### Angular

Angular uses the element as it is: add `CUSTOM_ELEMENTS_SCHEMA`, call `definePageSideAgent()`,
and bind its options with `[starters]`, `[dialogs]` and `[reviewDetails]`, and its events with
`(psa-ready)`. Copy the runtime's sandbox worker with your assets and point
`sandbox-worker-url` at it (see [examples/angular](examples/angular/)), because Angular's
builder does not copy it by itself. Vite and webpack do.

### Plain JavaScript

```js
import { createSidePanel } from "page-side-agent";
const agent = createSidePanel({ name: "Ask about my work", opener: "#ask", agentBase: "/agent/" });
agent.open("A question for the visitor to send or change");
```

## Themes

Load one after `panel.css`. Each maps the framework's own variables to the panel's, so the
panel follows the page's colours and its light or dark mode.

| Framework | File | Takes |
|---|---|---|
| Tailwind CSS v4 | `themes/tailwind.css` | `--color-primary` (else indigo), zinc greys, `--font-sans`, `--radius-xl`; `html.dark` |
| Bootstrap 5.3 | `themes/bootstrap.css` | `--bs-primary`, `--bs-body-*`, `--bs-border-*`; `data-bs-theme` |
| Bulma 1 | `themes/bulma.css` | `--bulma-primary-h/s/l`, `--bulma-scheme-*`, `--bulma-text-*`; `data-theme` |
| Foundation 6 | `themes/foundation.css` | Foundation's default palette (it keeps colours in Sass): set `--psa-accent` to your `$primary-color` |
| Pico CSS 2 | `themes/pico.css` | `--pico-primary-*`, `--pico-background-color`, `--pico-muted-*`; `data-theme` |

Any other site sets the variables itself: `--psa-bg`, `--psa-s1` to `--psa-s3` (surfaces),
`--psa-ink`, `--psa-mute`, `--psa-line`, `--psa-outline`, `--psa-accent`, `--psa-on-accent`,
`--psa-ok`, `--psa-busy`, `--psa-warn`, `--psa-bad`, `--psa-font`, `--psa-font-display`,
`--psa-font-mono`, `--psa-radius` and `--psa-pill`.

## Options

| Attribute | Property / option | What it does |
|---|---|---|
| `name` | `name` | The assistant's name: the panel's title |
| `subtitle` | `labels.subtitle` | The line under the title |
| `agent-base` | `agentBase` | The folder with `agent-manifest.json` |
| `opener` | `opener` | A button (selector) that opens and closes the panel |
| `welcome`, `greeting` | `welcome`, `greeting` | The welcome card, and the chat's first message |
| `storage-key` | `storageKey` | Prefix of what the panel keeps in localStorage (`psa`) |
| `sandbox-worker-url` | `sandboxWorkerUrl` | Where the runtime's sandbox worker is served |
| `open` | | Present: the panel is open |
| `no-provenance` | `provenance: false` | Leaves out "How this answer was made" |
| `partners` | `partners` | Partners the assistant may ask: `[{ name, mcp \| network, use }]`, as JSON in the attribute. Each joins the front agent with a line on when to use it, its origin is allowed, and the consent card and "How your assistant works" show its name. The visitor still approves each contact, and may turn a partner off in the settings |
| `no-visitor-partners` | `visitorPartners: false` | Visitors may not add partner sites of their own (they may by default; each one still needs their OK before every contact) |
| | `labels` | Every word of the panel |
| | `starters` | One-tap questions: `{label, prompt}`, or `{label, run(panel)}` |
| | `dialogs`, `reviewDetails` | The confirmation dialog for irreversible actions |
| | `guard` | `async (engine) => …` before any partner site is called; if it throws, partner calls are off |
| | `provenance` | `{ siteName, agents, tools }`: readable names for your agents and tools |
| | `provider` | The AI provider in the settings (see [Providers](#providers)); default: a form for an OpenAI-compatible server |
| | `onTurn` | Each turn's record (question, steps, reply): for your own logs. Never the key |

Events: `psa-open`, `psa-close`, `psa-ready` (`detail.engine`), `psa-turn`.
Methods: `open(prefill)`, `close()`, `toggle()`; `engine` and `panel` for the rest.

One panel per page: the runtime gives its chat fixed ids.

## Examples

| Example | Run it |
|---|---|
| [minimal/](examples/minimal/) | `python3 -m http.server 8000` in this folder, then http://localhost:8000/examples/minimal/ |
| [css/](examples/css/): Tailwind, Bootstrap, Bulma, Foundation, Pico | the same server, then `/examples/css/tailwind.html` and the others |
| [react/](examples/react/), [vue/](examples/vue/) | `npm install && npm run dev` in its folder |
| [angular/](examples/angular/) | `npm install && npm start` in its folder |

## Documentation

- [HOWTO.md](HOWTO.md) — step-by-step setup, customization, choosing or writing an AI provider, and plugging in MCP / Hermes / federated agents
- [docs/api.md](docs/api.md) — full API reference, options, events, and public RFCs / MVS details
- [ARCHITECTURE.md](ARCHITECTURE.md) — module layout, routing flows, and standards overview
- [STATUS.md](STATUS.md) — current implementation status, test results, and known issues
- [docs/agent-with-curl.md](docs/agent-with-curl.md) — replay one conversation by hand with `curl`
- [docs/publishing.md](docs/publishing.md) — how a release reaches npm

## Develop

```sh
npm install
bun test
```

The tests run in happy-dom: the panel, the element, the React and Vue components, the
confirmation dialog, provenance, the themes, and a whole boot of the runtime on the demo site
with its mock model.

## License

Apache License 2.0. `src/runtime/` comes from
[nsdeploy](https://github.com/cognizant-ai-lab/nsdeploy) (Apache 2.0), with the edits that
[runtime/README.md](src/runtime/README.md) lists. See [NOTICE](NOTICE).
