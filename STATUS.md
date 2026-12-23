# Status

Last updated: 2026-12-23

## What Is Implemented

- **Dark-only theme**: Removed the light theme toggle (`#theme`) and inline theme-detection script. `<html>` is locked to `class="dark" data-theme="dark"` with the dark palette (`#121318` base, `#1A1B20` / `#1E1F25` surfaces, `#E3E1E9` primary text, `#C7C5D2` muted text, `#464651` borders, `#BEC2FF` / `#222770` primary accent). `@media print` still renders a light résumé layout.
- **Full-bleed interactive Particle Earth hero** (`assets/globe.js`, `assets/redesign.css`, `index.html`):
  - Replaced the earlier inline globe with the full-bleed Particle Earth from `design/hero/code.html` (responsive DPR scaling, dense continents/oceans, drifting atmosphere, polar auroras, dipole magnetic field lines, solar wind, 4 orbiting satellites with dark-orange trail beams, ocean ripples, land pulses, long-press drag rotation).
  - Left readability scrim behind hero copy; `pointer-events: none` on `#main` / `.hero` so pointer hover/click/drag passes unobstructed to `#sphere-stage`.
  - Switched typography to `Afacad Flux` (display) and `Instrument Sans` (body/UI) plus `Noto Sans JP`.
- **Languages (`EN` / `FR` / `JP` / `PT`)**: Restored the Brazilian Portuguese `PT` button in the header `.langs` pill, wired to existing `pt` translations in `assets/i18n.js` and `assets/data.js`.
- **Ask assistant on page-side-agent** (`index.html`, `site.js`, `assets/ai-providers.js`, `assets/key-vault.js`, `assets/redesign.css`, `assets/vendor/`):
  - The `#assistant` section keeps its intro and three `.prompt-starter` questions, and adds **Open the assistant** (`#ask-open`). The header also has a sparkle icon at the top right (`#ask-launch`) that opens the same panel from anywhere on the page. The chat itself is the `<page-side-agent>` panel on the right of the window (a bottom sheet on phones), in the site's dark palette through `--psa-*` variables.
  - The panel's settings sheet uses connect-llm-provider: Otari, OpenRouter, Packetwraith Pay (`PacketwraithProvider.wallet()`), and pasted Anthropic or OpenAI keys. The email dialog keeps the site's words and details (`AssistantMount.DIALOGS`, `reviewDetails`).
  - `EncryptedKeyVault` still encrypts `nsweb-byok-profiles-v1` and the tab's key, which the package uses too. `FreeModelFallback` still adds `openrouter/free` to free OpenRouter requests.
  - Both packages are unchanged npm copies; `.github/js-dependencies.json` holds their versions, and `scripts/stamp-cache.py` writes the import map from it.
  - Removed: the inline `#agent-app` chat and its styles, `assets/llm-connect.js`, and the model picker, model switch, panel layout and connected label in `assets/ai-providers.js`.
  - `App.page` again offers `profile`, `listProjects`, `getProject`, `checkEmail` and a working `draftEmail`, which `site-actions.js` and the email dialog call. Since the redesign it held only `showProjects`, so four of the five assistant actions failed.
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
- 2026-12-23, page-side-agent panel in happy-dom (not a real browser): the element upgrades, **Open the assistant** opens the panel titled "Alexandre's Concierge", the runtime boots with the five site actions, the greeting and three one-tap questions show, the settings list Otari, OpenRouter, Packetwraith Pay, Anthropic and OpenAI, and a section question fills the chat box. `node --test` passes except `tests/agentified.test.mjs`, which stops at its import because `index.html` has no `#metro` since the redesign.

## Known Gaps & Caveats

1. **Untranslated concierge microcopy**: Strings in `index.html` / `site.js` (`"Available for select projects"`, `"Try asking"`, the 3 prompt starter labels, `"Open the assistant"`, the panel's name, subtitle and welcome, and the package's own labels) are currently hardcoded in English rather than driven by `data-i18n` in `assets/i18n.js` (so they stay English when switched to `FR`, `JP`, or `PT`).
2. **EncryptedKeyVault live round-trip not auto-tested**: The browser verification sandbox disables direct JS `evaluate` / `localStorage` inspection, and `node` is not installed in this environment. Verify once in real DevTools (`Application → Local Storage` / `IndexedDB → ak-key-vault`) after completing an OIDC sign-in that `ak-byok-enc-v1` contains `{ v: 1, iv, ct }` and no plaintext key appears in `localStorage`, `sessionStorage`, or cookies.
3. **`node --test` skipped locally**: `node` is not installed in this environment, so `tests/agentified.test.mjs` and `tests/ai-providers.test.mjs` were not executed.
4. **Local `GET /version.json` 404**: Expected during static local serving; `version.json` is generated in deployment.
5. **Untracked files**: `design/` (design reference HTML prototypes) and `resume/` PDFs/images are untracked in git; decide whether to commit or `.gitignore` them before pushing.
6. **Empty legacy files**: `assets/globe-body-1.js` and `assets/globe-body-2.js` are 0-byte unused files left over from earlier iterations and can be deleted if desired.
7. **OIDC connect flows untested end-to-end**: Live OAuth/OIDC popups for Otari, OpenRouter, and Packetwraith require real accounts and deployed/allowed origins; confirm the panel's sign-in comes back connected and that the saved key is stored encrypted.
8. **`tests/agentified.test.mjs` does not run**: its stub page throws on the missing `#metro` (removed in the redesign) before any test starts. Its dialog and consent tests also describe the old inline chat (`AssistantMount.review`, `consent`), which page-side-agent now handles, so they need rewriting when the stub is fixed.

## Suggested Next Steps

1. Wire the remaining English concierge labels into `assets/i18n.js` (`en`, `fr`, `ja`, `pt`) and add `data-i18n` attributes where applicable.
2. Test `node --test tests/*.test.mjs` in an environment with Node.js installed.
3. Test an end-to-end OIDC sign-in (e.g. Packetwraith / OpenRouter / Otari) and Disconnect cycle, checking DevTools storage to verify `ak-byok-enc-v1` / `ak-byok-tab-enc-v1` and IndexedDB key persistence.
4. Decide whether to remove the unused 0-byte `assets/globe-body-1.js` / `assets/globe-body-2.js` files and whether to keep `design/` out of git.
