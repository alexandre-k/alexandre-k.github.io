# Architecture

This is a static, zero-build portfolio site (`index.html` + plain ES modules + CSS) hosted on GitHub Pages / Cloudflare Pages, with an embedded browser-local multi-agent assistant (`runtime/`).

## Repository Map

| Path | Role | Edit? |
|---|---|---|
| `index.html` | Single-page markup, Google Fonts (`Afacad Flux`, `Instrument Sans`, `Noto Sans JP`), full-bleed `#sphere-stage` canvas, `#assistant` concierge layout, script loading. | Yes |
| `site.js` | Boots the assistant runtime (`AssistantMount`), installs `EncryptedKeyVault`, wires `ProviderConnect`, `PacketwraithProvider.register`, `ModelPicker`, `SettingsLayout`, `ConnectedLabel`, `bindPromptStarters()`, and custom confirmation dialogs. | Yes |
| `assets/globe.js` | Full-bleed interactive 2D-canvas Particle Earth engine (dark-only, responsive DPR, satellites, auroras, magnetic field, solar wind, ocean ripples, land pulses, long-press drag spin). See [GLOBE.md](GLOBE.md) for the full beginner-friendly math & animation guide. | Yes |
| `assets/app.js` | Renders sections from `assets/data.js` and `assets/i18n.js`, manages language switching (`en`, `fr`, `ja`, `pt`), enforces dark theme only (`data-theme="dark"`, `.dark`), exports `App.page`. | Yes |
| `assets/ai-providers.js` | Site-level extensions to the assistant settings panel (`PacketwraithProvider`, `ModelPicker`, `ModelSwitch`, `SettingsLayout.arrange` & `decorateOidc`, `ConnectedLabel`, `FreeModelFallback`). | Yes |
| `assets/llm-connect.js` | `ProviderConnect`: mounts the vendored `connect-llm-provider` panel (Otari US/EU, OpenRouter, Packetwraith wallet) in place of the runtime's Connect buttons, and finishes returning sign-ins before boot. | Yes |
| `assets/vendor/connect-llm-provider@<version>/` | Unchanged copy of the `connect-llm-provider` npm package (Apache 2.0). | **Do not edit**; the weekly `Update JavaScript dependencies` workflow replaces it (README) |
| `assets/key-vault.js` | `EncryptedKeyVault`: Web Crypto AES-256-GCM + IndexedDB non-extractable key wrapper for BYOK/OIDC storage keys. | Yes |
| `assets/style.css` | Base layout, dark-only CSS custom properties, typography, section grids, and `@media print` résumé styles. | Yes |
| `assets/redesign.css` | Loaded after `assets/style.css`. Owns the full-bleed hero layering, `#work` top fade & `.live` pill badges, mobile `.brand` overrides, and all dark-mode `#assistant` / `#agent-app` concierge styling. | Yes |
| `assets/data.js`, `assets/i18n.js` | Structured portfolio content and UI translations (`en`, `ja`, `fr`, `pt`). | Yes |
| `site-actions.js`, `action-definitions.js`, `portfolio.hocon`, `portfolio.network.json`, `agent-manifest.json` | Agent-callable read-only & `draft_email` action definitions and network manifest. | As needed |
| `runtime/` | Upstream copy of `agentic-web` runtime (UI, engine, BYOK storage, OIDC connect helpers, sandbox worker). | **Do not edit** |
| `tests/` | Node test runner suites (`agentified.test.mjs`, `ai-providers.test.mjs`, `llm-connect.test.mjs`, `version.test.mjs`). | Keep passing |
| `design/` | Untracked HTML design reference prototypes (`globe/`, `hero/`, `chat/`, `chat-connection/`). | Reference only |

> **Critical boundary:** Never edit files inside `runtime/`. Upstream pulls overwrite it. All customizations to the assistant's UI, providers, and credential storage live in `site.js`, `assets/ai-providers.js`, `assets/llm-connect.js`, `assets/key-vault.js`, and `assets/redesign.css`.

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

## Assistant Mount Pipeline (`#assistant`)

The runtime (`runtime/ui.js`) injects its own `<style>` tag and mounts inside the 4 declared slots in `index.html`:

```html
<div id="agent-app" class="agent-panel">
  <div data-ns-slot="header"></div>
  <div data-ns-slot="agents"></div>
  <div data-ns-slot="settings"></div>
  <div data-ns-slot="chat"></div>
</div>
```

Boot sequence in `site.js` (`AssistantMount.start()`):

1. `await EncryptedKeyVault.install(window)` — loads/creates the IndexedDB AES-256-GCM key, decrypts existing blobs into private memory maps, migrates/deletes legacy plaintext keys & loopback cookie, and wraps `Storage.prototype` (`getItem`/`setItem`/`removeItem`) for the 3 BYOK keys only.
2. `await ProviderConnect.finish()` — finishes a connect-llm-provider sign-in the page is coming back from (swaps the one-time code for a key, saves it in `nsweb-byok-profiles-v1` and this tab's setup through the vault). In the small sign-in window it hands the reply to the opening tab and closes, and the assistant doesn't boot there.
3. `PacketwraithProvider.register(API_KEY_PROVIDERS)`, `FreeModelFallback.install(window)`.
4. `await boot("#agent-app", { originUrl, sandboxWorkerUrl })` — mounts the runtime UI and engine.
5. `await EncryptedKeyVault.flush()` — waits for any queued migration writes.
6. `await ProviderConnect.mount(mount, …)` — puts the package's `<connect-llm-provider id="pw-llm-provider" theme="dark" hide-saved no-auto-finish>` panel before `.ns-start-actions` and hides the runtime's Connect buttons (`#ns-connect-otari`, `#ns-connect-otari-eu`, `#ns-connect-openrouter`) and `.pw-oidc-intro` (also in `assets/redesign.css`, which themes the panel with the site's `--llm-*` colours and fonts). Each provider tile has its own Connect button, with Otari's US/EU choice on its tile. `llm-apply` (a new key or model), `llm-disconnect` and `llm-remove` flush the vault and reload the page.
7. `EncryptedKeyVault.guardApply(mount, byok, models)` — capture-phase click listener on `#ns-apply` so async encryption completes before `location.reload()`.
8. `ModelPicker.mount(...)` and `SettingsLayout.arrange(mount)` — hides saved-setup list and places model picker under `#ns-in-use`.
9. `ConnectedLabel.mark(...)` — updates button text (`Connected with …` / `Connect with …`).
10. `AssistantMount.bindPromptStarters()` — wires `.prompt-starter` buttons to fill `#ns-input` (and auto-send only when connected).
11. `SettingsLayout.decorateOidc(mount, { connected, provider, onDisconnect })` (called **after** `greet()` so the welcome bubble isn't overwritten):
    - Rebuilds `.ns-header`: hides `.ns-title`/`.ns-breadcrumb`, prepends `.pw-header-id` (compass avatar + `"Alexandre's Concierge"` + `.pw-inspect-btn` that clicks `.ns-anode`), and groups `.ns-llmbadge` (`"Not connected"` / `"Connected · <provider>"`), `#pw-disconnect` (calls `EncryptedKeyVault.clear(window)` + `location.reload()`), moved `#ns-newchat` (`"New"`), and `#ns-devtoggle` (`"Dev"`) in `.pw-header-controls`.
    - Hides `[data-ns-slot="agents"]` unless `#agent-app[data-dev="true"]` is active, and hides `.ns-settings > summary`, `#ns-in-use`, `.ns-key-help`, `.ns-settings-advanced`, `.ns-action-status`, `#ns-apply`, and `#ns-key`'s label (mirrored in `assets/redesign.css`).
    - Adds `.pw-oidc-intro` and card styling to the runtime's Connect buttons; both are hidden now that the connect-llm-provider panel (step 6) replaces them. The settings slot still hides once connected unless the model picker shows.
    - Wraps the first `.ns-msg.bot` welcome bubble with `.pw-welcome-row` / `.pw-bot-avatar` (two-line greeting) and wraps `.ns-inputbar` inside `.pw-composer-wrap` with a leading chat icon and `Send ↑` button.
    - Scrubs any `"· key ending …XXXX"` fragment from `#ns-in-use` via immediate pass + `MutationObserver`.
12. Note on width specificity: `assets/style.css` sets `#assistant .wrap { max-width: 920px; }`, so `assets/redesign.css` explicitly overrides `#assistant .wrap.assistant-grid { max-width: 1200px; }` so the 3-column provider cards, header bar, and composer placeholder never wrap or truncate.

### Encrypted Key Vault (`assets/key-vault.js`)

| Plaintext key (runtime contract) | Storage | Encrypted blob |
|---|---|---|
| `nsweb-byok-profiles-v1` | `localStorage` | `ak-byok-enc-v1` (`{ v: 1, iv, ct }`) |
| `nsweb-byok-tab-key`, `nsweb-byok-key` | `sessionStorage` | `ak-byok-tab-enc-v1` (JSON map encrypted as `{ v: 1, iv, ct }`) |
| `nsweb_byok_profiles_v1` (loopback cookie) | `document.cookie` | Expired immediately (`Max-Age=0`) |

The AES-256-GCM `CryptoKey` is generated with `extractable: false` and stored in IndexedDB (`db: "ak-key-vault"`, `store: "keys"`, `key: "byok-aes-gcm"`). Plaintext values live only in private in-memory `Map`s for synchronous reads required by `runtime/byok.js`.

## CSS Specificity Notes (`#agent-app`)

`runtime/ui.js` injects a `<style>` tag at runtime containing hardcoded `#fff` backgrounds and light-theme defaults. Overrides in `assets/redesign.css` intentionally scope with `#agent-app ...` (ID specificity) and dark `--ns-*` custom properties (`--ns-bg`, `--ns-fg`, `--ns-panelbg`, `--ns-msgbg`, `--ns-border`, `--ns-muted`, `--ns-primary`, `--ns-accent`). When styling new runtime elements, always scope under `#agent-app` and verify in a real browser.

## Internationalization (`assets/i18n.js`, `assets/app.js`)

- Supported locales: `en` (default), `fr`, `ja` (button labeled `JP`), `pt` (Brazilian Portuguese, `pt-BR`).
- Selected via `?lang=` query param or `localStorage["ak-lang"]`.
- `assets/app.js` updates elements with `data-i18n` and `data-i18n-aria`, and re-renders dynamic sections from `assets/data.js`.

## Cache Busting (`scripts/stamp-cache.py`, `_headers`)

- Local CSS and JS assets in `index.html` are stamped with 8-character SHA-256 content hashes (`?v=<hash>`) via `python3 scripts/stamp-cache.py [target_dir]`.
- ES modules use transitive hashing (e.g., `site.js` hashes `site.js` plus `app.js`, `ai-providers.js`, and `key-vault.js`; `app.js` hashes `app.js` plus `portfolio.js`).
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
- Keep `SettingsLayout.arrange(root)` and `ConnectedLabel.mark(root, engine, providerName)` signatures and `textContent` contracts intact — `tests/ai-providers.test.mjs` asserts on them directly.
