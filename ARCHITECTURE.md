# Architecture

This is a static, zero-build portfolio site (`index.html` + plain ES modules + CSS) hosted on GitHub Pages / Cloudflare Pages, with a browser-local multi-agent assistant: the `page-side-agent` npm package's side panel, copied into `assets/vendor/`.

## Repository Map

| Path | Role | Edit? |
|---|---|---|
| `index.html` | Single-page markup, Google Fonts (`Afacad Flux`, `Instrument Sans`, `Noto Sans JP`), full-bleed `#sphere-stage` canvas, `#assistant` section with the `<page-side-agent>` element, script loading, and the import map that `scripts/stamp-cache.py` writes. | Yes (not the import map) |
| `site.js` | `AssistantMount.start()`: installs `EncryptedKeyVault` and `FreeModelFallback`, loads the package's `panel.css`, defines `<page-side-agent>`, gives it `GREETING`, `STARTERS`, `DIALOGS`, `reviewDetails` and the Packetwraith `wallet`, and wires the section's `.prompt-starter` buttons to `element.open(prompt)`. | Yes |
| `assets/globe.js` | Full-bleed interactive 2D-canvas Particle Earth engine (dark-only, responsive DPR, satellites, auroras, magnetic field, solar wind, ocean ripples, land pulses, long-press drag spin). See [GLOBE.md](GLOBE.md) for the full beginner-friendly math & animation guide. | Yes |
| `assets/app.js` | Renders sections from `assets/data.js` and `assets/i18n.js`, manages language switching (`en`, `fr`, `ja`, `pt`), enforces dark theme only (`data-theme="dark"`, `.dark`), exports `App.page`. | Yes |
| `assets/ai-providers.js` | `PacketwraithProvider` (gateway constants and `wallet()`, the page-side-agent wallet option) and `FreeModelFallback`. | Yes |
| `assets/vendor/page-side-agent@<version>/`, `assets/vendor/connect-llm-provider@<version>/` | Unchanged copies of the npm packages (Apache 2.0). page-side-agent carries its own runtime (`src/runtime/`) and imports `connect-llm-provider` by name, which the import map resolves. | **Do not edit**; the `Update JavaScript dependencies` workflow replaces them (README) |
| `assets/key-vault.js` | `EncryptedKeyVault`: Web Crypto AES-256-GCM + IndexedDB non-extractable key wrapper for BYOK/OIDC storage keys. | Yes |
| `assets/style.css` | Base layout, dark-only CSS custom properties, typography, section grids, and `@media print` résumé styles. | Yes |
| `assets/redesign.css` | Loaded after `assets/style.css`. Owns the full-bleed hero layering, `#work` top fade & `.live` pill badges, mobile `.brand` overrides, the `#assistant` section, and the panel's dark palette (`--psa-*` on `.psa-panel`, `.psa-review`). | Yes |
| `assets/data.js`, `assets/i18n.js` | Structured portfolio content and UI translations (`en`, `ja`, `fr`, `pt`). | Yes |
| `docs/index.html`, `.github/books.json`, `.github/workflows/update-books.yml`, `.github/scripts/*-books.sh` | The books at `/docs/<book>/`. The built books live on the `books` branch (one commit, replaced by the workflow) and both deploys copy it into `dist/docs`. See README "Books". | Yes (not the `books` branch) |
| `site-actions.js`, `action-definitions.js`, `portfolio.hocon`, `portfolio.network.json`, `agent-manifest.json` | Agent-callable read-only & `draft_email` action definitions and network manifest. | As needed |
| `runtime/` | Upstream copy of `agentic-web` runtime. Used by the action bridge (`bridge/`) and the network tests, not by the page's assistant. | **Do not edit** |
| `tests/` | Node test runner suites (`agentified.test.mjs`, `ai-providers.test.mjs`, `vendor.test.mjs`, `version.test.mjs`, `sync-portfolio.test.mjs`, `books.test.mjs`). | Keep passing |
| `design/` | Untracked HTML design reference prototypes (`globe/`, `hero/`, `chat/`, `chat-connection/`). | Reference only |

> **Critical boundary:** Never edit files inside `runtime/` or `assets/vendor/`. Updates overwrite them. All customizations to the assistant live in `site.js`, `assets/ai-providers.js`, `assets/key-vault.js`, and `assets/redesign.css`.

## Dark-Only Styling & Hero Layering

1. **Theme lock**:
   - `index.html` sets `<html lang="en" class="dark" data-theme="dark">`.
   - `assets/app.js` forces `root.dataset.theme = "dark"` and `root.classList.add("dark")` (no `#theme` toggle exists).
   - `assets/style.css` sets `color-scheme: dark` and dark tokens (`#121318`, `#1A1B20`, `#1E1F25`, `#E3E1E9`, `#C7C5D2`, `#464651`, `#BEC2FF` / `#222770`). Print media (`@media print`) overrides to light colors for PDF résumé output.
   - `assets/redesign.css` loads after `assets/style.css`. Because legacy rules in `assets/style.css` use `:root .btn.primary` and `:root .role::before`, `assets/redesign.css` matches `:root` specificity for `#BEC2FF` accents.

2. **Stacking context & pointer pass-through**:
   - `#sphere-stage` (`position: fixed; inset: 0; z-index: 0;`) renders `<canvas id="sculptural-sphere">`.
   - `.hero-text-scrim` (`position: fixed; inset: 0; z-index: 1; pointer-events: none;`) softens the canvas behind the left hero text column.
   - `header.top` (`position: sticky; top: 0; z-index: 20;`) floats above with translucent backdrop blur.
   - `#main` (`position: relative; z-index: 10; pointer-events: none;`) and `.hero` (`pointer-events: none;`) let pointer hover/click/drag pass through empty hero space (including the entire right column `.hero-open`) directly to `#sphere-stage`.
   - Interactive hero elements (`.hero-text a, .hero-text button`) and all lower sections (`#work`, `#cv`, `#hackathons`, `#repos`, `#about`, `#beyond`, `#assistant`, `#contact`, `footer.foot`) restore `pointer-events: auto;`.
   - `#work` starts with a vertical gradient fade from transparent to `#121318` so the Earth peeks behind its top edge before solid dark sections begin.

## Particle Earth (`assets/globe.js`)

- Self-contained IIFE bound to `#sphere-stage` and `#sculptural-sphere`.
- Uses `syncCanvasSize()` with DPR capped at 2 (`CX = W * 0.66, CY = H * 0.46` on desktop; centered on `<768px`).
- Renders ~38,000 Fibonacci-distributed particles (surface, extra land/sea passes, drifting clouds, independently drifting atmosphere, dual-pole multi-ribbon auroras, dipole magnetic field lines, solar wind) plus 4 orbiting satellites with continuous dark-orange trail beams.
- Supports hover/click ocean ripples, land tectonic pulses, gentle spring parallax, and long-press (`220ms`) drag rotation with inertia. Respects `prefers-reduced-motion: reduce`.
- Always renders in dark palette (`isDarkTheme()` returns `true`).

## Assistant (`#assistant`, page-side-agent)

The section holds the intro, three `.prompt-starter` questions, an **Open the assistant** button (`#ask-open`), the `#assistant-status` line, and the element. The header's sparkle icon (`#ask-launch`) is the element's `opener`, so the assistant opens from any part of the page; site.js wires `#ask-open` to the same panel:

```html
<page-side-agent id="concierge" name="Alexandre's Concierge" agent-base="./" opener="#ask-launch" theme="dark" no-visitor-partners …></page-side-agent>
```

The element shows nothing where it stands. Its panel is fixed to the right of the window (`.psa-panel`), and on phones it is a bottom sheet.

Boot sequence in `site.js` (`AssistantMount.start()`):

1. `await EncryptedKeyVault.install(window)` — loads/creates the IndexedDB AES-256-GCM key, decrypts existing blobs into private memory maps, migrates/deletes legacy plaintext keys & loopback cookie, and wraps `Storage.prototype` (`getItem`/`setItem`/`removeItem`) for the 3 BYOK keys only. The package's runtime and connect-llm-provider read and write the same `nsweb-byok-*` keys, so this happens before the element is defined.
2. `FreeModelFallback.install(window)` — wraps fetch for free OpenRouter models.
3. `loadStyles()` — adds `page-side-agent/panel.css` (resolved through the import map) before the site's stylesheets, so `assets/redesign.css`'s `--psa-*` colours win.
4. `definePageSideAgent()` from `page-side-agent/element`, then `configure(element)` sets `greeting`, `starters`, `dialogs` (`draft_email`), `reviewDetails` (from `App.page.checkEmail`) and `wallet` (`PacketwraithProvider.wallet()`).
5. `bindPromptStarters(element)` — each `.prompt-starter` calls `element.open(prompt)`, which fills the chat box, and sends it when the visitor already has an AI chosen.

The runtime boots on the first open (or at once on a page that is the end of a provider sign-in). It loads `agent-manifest.json` and `site-actions.js` from `agent-base`, registers the seven site actions (including `get_github_activity` and `read_live_page` from `assets/live-sources.js`), adds the partners from `AssistantMount.partners()` (Altera News directly; DeepWiki, GitMCP and Cloudflare docs through the `/ext-mcp/<name>` relay in `functions/`, left out on `*.github.io`, where no functions run), and shows connect-llm-provider in its settings sheet with Otari, OpenRouter, Packetwraith Pay, and pasted Anthropic or OpenAI keys. A chosen setup applies at once, with no reload. `psa-ready` updates `#assistant-status`.

### Vendored packages and the import map

`.github/js-dependencies.json` is the one place the versions are written. `scripts/stamp-cache.py` reads it and each vendored `package.json` `"exports"`, and writes import map entries such as `"page-side-agent/element"` and `"connect-llm-provider"` next to the hashed `./assets/...` entries. `.github/scripts/update-js-deps.sh` (weekly workflow, manual run with optional `name@version`, or locally) copies a release in and re-stamps. `tests/vendor.test.mjs` checks the copies, the version ranges between them, the import map, and that no other file names a version.

### Encrypted Key Vault (`assets/key-vault.js`)

| Plaintext key (runtime contract) | Storage | Encrypted blob |
|---|---|---|
| `nsweb-byok-profiles-v1` | `localStorage` | `ak-byok-enc-v1` (`{ v: 1, iv, ct }`) |
| `nsweb-byok-tab-key`, `nsweb-byok-key` | `sessionStorage` | `ak-byok-tab-enc-v1` (JSON map encrypted as `{ v: 1, iv, ct }`) |
| `nsweb_byok_profiles_v1` (loopback cookie) | `document.cookie` | Expired immediately (`Max-Age=0`) |

The AES-256-GCM `CryptoKey` is generated with `extractable: false` and stored in IndexedDB (`db: "ak-key-vault"`, `store: "keys"`, `key: "byok-aes-gcm"`). Plaintext values live only in private in-memory `Map`s for synchronous reads required by `runtime/byok.js`.

## Panel styling (`--psa-*`)

The package's `panel.css` maps its runtime's `--ns-*` variables to `--psa-*` ones. Style the panel only through the `--psa-*` variables on `.psa-panel` and `.psa-review` in `assets/redesign.css`, not with `#agent-app` selectors: the panel has its own `#agent-app` inside it, and site rules on that id would change its layout.

## Internationalization (`assets/i18n.js`, `assets/app.js`)

- Supported locales: `en` (default), `fr`, `ja` (button labeled `JP`), `pt` (Brazilian Portuguese, `pt-BR`).
- Selected via `?lang=` query param or `localStorage["ak-lang"]`.
- `assets/app.js` updates elements with `data-i18n` and `data-i18n-aria`, and re-renders dynamic sections from `assets/data.js`.

## Cache Busting (`scripts/stamp-cache.py`, `_headers`)

- Local CSS and JS assets in `index.html` are stamped with 8-character SHA-256 content hashes (`?v=<hash>`) via `python3 scripts/stamp-cache.py [target_dir]`.
- ES modules use transitive hashing (e.g., `site.js` hashes `site.js` plus `app.js`, `ai-providers.js`, and `key-vault.js`; `app.js` hashes `app.js` plus `portfolio.js`).
- The vendored packages need no hash: their folder names carry the version.
- A `<script type="importmap">` in `index.html` maps `./assets/app.js`, `./assets/portfolio.js`, `./assets/ai-providers.js`, and `./assets/key-vault.js` to their `?v=<hash>` URLs so source files keep clean relative specifiers for `node --test` while browsers load a single shared module instance (preserving `App.page`).
- `_headers` sets `Cache-Control: no-cache` on `/` and `/index.html` so Cloudflare Pages always revalidates `index.html` and discovers new asset hashes immediately.
- Both `.github/workflows/cloudflare-pages.yml` and `.github/workflows/deploy-gh.yaml` run `python3 scripts/stamp-cache.py dist` during deployment. After local edits, run `python3 scripts/stamp-cache.py .` to refresh `index.html`.

## Local Development & Tests

- Static server (use `no-store` headers while iterating to avoid ES module caching of `site.js` in the browser):
  ```bash
  python3 -c "
  import http.server, socketserver
  class NoCache(http.server.SimpleHTTPRequestHandler):
      def end_headers(self):
          self.send_header('Cache-Control', 'no-store')
          super().end_headers()
  socketserver.TCPServer.allow_reuse_address = True
  with socketserver.TCPServer(('', 8765), NoCache) as httpd:
      httpd.serve_forever()
  "
  ```
- Open `http://127.0.0.1:8765/` (or `localhost:8765/`). Note that `/version.json` returns 404 locally; this is expected.
- Unit tests (requires Node.js):
  ```bash
  node --test tests/*.test.mjs
  ```
