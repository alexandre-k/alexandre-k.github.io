# Status

Last updated: 2026-12-19

## What Is Implemented

- **Dark-only theme**: Removed the light theme toggle (`#theme`) and inline theme-detection script. `<html>` is locked to `class="dark" data-theme="dark"` with the dark palette (`#121318` base, `#1A1B20` / `#1E1F25` surfaces, `#E3E1E9` primary text, `#C7C5D2` muted text, `#464651` borders, `#BEC2FF` / `#222770` primary accent). `@media print` still renders a light résumé layout.
- **Full-bleed interactive Particle Earth hero** (`assets/globe.js`, `assets/redesign.css`, `index.html`):
  - Replaced the earlier inline globe with the full-bleed Particle Earth from `design/hero/code.html` (responsive DPR scaling, dense continents/oceans, drifting atmosphere, polar auroras, dipole magnetic field lines, solar wind, 4 orbiting satellites with dark-orange trail beams, ocean ripples, land pulses, long-press drag rotation).
  - Left readability scrim behind hero copy; `pointer-events: none` on `#main` / `.hero` so pointer hover/click/drag passes unobstructed to `#sphere-stage`.
  - Switched typography to `Afacad Flux` (display) and `Instrument Sans` (body/UI) plus `Noto Sans JP`.
- **Languages (`EN` / `FR` / `JP` / `PT`)**: Restored the Brazilian Portuguese `PT` button in the header `.langs` pill, wired to existing `pt` translations in `assets/i18n.js` and `assets/data.js`.
- **Redesigned `#assistant` AI Concierge** (`index.html`, `site.js`, `assets/ai-providers.js`, `assets/key-vault.js`, `assets/redesign.css`):
  - Two-column layout following `design/chat/code.html` and `design/chat-connection/code.html`.
  - Left column: availability pill, heading/description, 3 icon-badged `.prompt-starter` buttons that populate `#ns-input` (and auto-send when connected), discreet `#assistant-status` line.
  - Right column (`#agent-app`, widened to `1200px` grid via `#assistant .wrap.assistant-grid`):
    - Single-row workspace header bar: `36×36` circular compass avatar + `"Alexandre's Concierge"` + `"Inspect instructions →"` button (opens the dark `#ns-modal-card` inspector modal) on the left; binary `"Not connected"` / `"Connected · <provider>"` pill, `#pw-disconnect` button (shown only when connected), moved `"New"` button, and subtle `"Dev"` toggle on the right.
    - Separate `"AGENTS WORKING FOR YOU"` panel is hidden by default and only revealed when `"Dev"` mode (`[data-dev="true"]`) is toggled on.
    - Provider connection card: `"Connect an LLM provider (OIDC)"` + `"Encrypted in browser"` lock row above 3 equal-height horizontal icon-box cards (**Otari**, **OpenRouter** with inline `Free` pill, **Packetwraith** with inline `Free` pill) and single-line subtitles (`OIDC · Spend limit`, `OIDC · 1-click`, `OIDC · Wallet`). Auto-hides once connected (unless the model picker is visible).
    - Welcome bubble with `28×28` sparkle avatar and two-line greeting; unified composer footer strip (`.pw-composer-wrap`) with leading chat icon, full untruncated placeholder, and `#BEC2FF` `Send ↑` pill button.
  - Hidden/removed: `"AI model settings"` summary, `#ns-in-use` line, API key help box (`.ns-key-help`), raw API key input (`#ns-key`), `"Save and start"` button (`#ns-apply`), advanced settings (`.ns-settings-advanced`), `"5 website actions connected"` bar (`.ns-action-status`), and any `"· key ending …XXXX"` key fragment.
  - Added `EncryptedKeyVault` (`assets/key-vault.js`): AES-256-GCM encryption via Web Crypto with a non-extractable `CryptoKey` stored in IndexedDB (`ak-key-vault`), wrapping `localStorage["nsweb-byok-profiles-v1"]` (`ak-byok-enc-v1`) and `sessionStorage["nsweb-byok-tab-key"]` / `["nsweb-byok-key"]` (`ak-byok-tab-enc-v1`), migrating/removing legacy plaintext entries and expiring the loopback cookie (`nsweb_byok_profiles_v1`).
- **UI Fixes**:
  - `.card.work h3` spacing before the green `• Live` pill badge.
  - Mobile (`390×844`) sticky header preserves `AK` brand mark alongside `EN FR JP PT`.
  - `:root` specificity applied so `#BEC2FF` accents override legacy `assets/style.css` rules on `.btn.primary`, `.contact .btn.primary`, and `.role::before`.
- **Content-hash cache busting** (`scripts/stamp-cache.py`, `index.html`, `_headers`, CI workflows):
  - Zero-dependency Python script stamps 8-char SHA-256 `?v=<hash>` query strings on local CSS/JS assets and maintains an ES module `<script type="importmap">` (preserving singletons like `App.page` and Node test compatibility).
  - `_headers` sets `Cache-Control: no-cache` for `/` and `/index.html`; both `cloudflare-pages.yml` and `deploy-gh.yaml` run `python3 scripts/stamp-cache.py dist` on deploy.
- **Untouched boundaries**: `runtime/` was **not** modified (it is synced upstream from `agentic-web`).

## Verified

- Zero JS console errors in browser verification on `http://127.0.0.1:8765/`.
- Full-bleed hero, Particle Earth rendering/drag rotation, `#work` top fade and `• Live` badge spacing, `#cv`, `#repos` filter pills, mobile `390×844` layout (`AK` visible, zero horizontal overflow).
- `PT` language switch translates nav, hero, `#work`, and `#assistant` heading/description to Brazilian Portuguese; `EN` restores English.
- Concierge inspector modal opens from `.ns-anode` with crisp dark contrast and closes with `×`.
- Hidden sections confirmed not visible: `.ns-key-help`, `.ns-settings-advanced`, `#ns-key`, `#ns-apply`, `.ns-action-status`.
- 3-column OIDC provider cards, binary `"Not connected"` pill, `"Encrypted in browser"` pill, OIDC-accurate welcome message, unified `.ns-inputbar`, and `.prompt-starter` populating `#ns-input`.

## Known Gaps & Caveats

1. **Untranslated concierge microcopy**: Newly added strings in `index.html` / `assets/ai-providers.js` / `site.js` (`"Available for select projects"`, `"Try asking"`, the 3 prompt starter labels, `"Connect an LLM provider (OIDC)"`, `"Encrypted in browser"`, `"Not connected"`, `"Inspect instructions →"`, and OIDC card descriptions) are currently hardcoded in English rather than driven by `data-i18n` in `assets/i18n.js` (so they stay English when switched to `FR`, `JP`, or `PT`).
2. **EncryptedKeyVault live round-trip not auto-tested**: The browser verification sandbox disables direct JS `evaluate` / `localStorage` inspection, and `node` is not installed in this environment. Verify once in real DevTools (`Application → Local Storage` / `IndexedDB → ak-key-vault`) after completing an OIDC sign-in that `ak-byok-enc-v1` contains `{ v: 1, iv, ct }` and no plaintext key appears in `localStorage`, `sessionStorage`, or cookies.
3. **`node --test` skipped locally**: `node` is not installed in this environment, so `tests/agentified.test.mjs` and `tests/ai-providers.test.mjs` were not executed.
4. **Local `GET /version.json` 404**: Expected during static local serving; `version.json` is generated in deployment.
5. **Untracked files**: `design/` (design reference HTML prototypes) and `resume/` PDFs/images are untracked in git; decide whether to commit or `.gitignore` them before pushing.
6. **Empty legacy files**: `assets/globe-body-1.js` and `assets/globe-body-2.js` are 0-byte unused files left over from earlier iterations and can be deleted if desired.
7. **OIDC connect flows untested end-to-end**: Live OAuth/OIDC popups for Otari, OpenRouter, and Packetwraith require real accounts and deployed/allowed origins; confirm `EncryptedKeyVault.guardApply` finishes flushing before `location.reload()` and that the connected state displays `"Connected · <provider>"`, reveals `#pw-disconnect`, and auto-collapses `.ns-settings`.

## Suggested Next Steps

1. Wire the remaining English concierge labels into `assets/i18n.js` (`en`, `fr`, `ja`, `pt`) and add `data-i18n` attributes where applicable.
2. Test `node --test tests/*.test.mjs` in an environment with Node.js installed.
3. Test an end-to-end OIDC sign-in (e.g. Packetwraith / OpenRouter / Otari) and Disconnect cycle, checking DevTools storage to verify `ak-byok-enc-v1` / `ak-byok-tab-enc-v1` and IndexedDB key persistence.
4. Decide whether to remove the unused 0-byte `assets/globe-body-1.js` / `assets/globe-body-2.js` files and whether to keep `design/` out of git.
