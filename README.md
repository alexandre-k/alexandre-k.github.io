# alexandre-k.github.io

Source of **[alexandre-k.github.io](https://alexandre-k.github.io)**, the portfolio of Alexandre Krispin. He started out as a Python developer and now builds in Rust: secure self-hosted systems, Bitcoin tools and AI apps.

The site uses the "Skytower" theme: clean, bright and futuristic, with white glass panels, thin type and hairline lines. The hero is a metro map where each specialty is a line and each project is a station.

## What's on the site

| Section | Content |
|---|---|
| Hero | Availability, name, intro, contact and résumé buttons, key figures and the project map (on phones, a list of the four lines) |
| Selected work | The projects online now (on packetwraith.site), one numbered card each: a picture, a one-line summary, what was built, tags, and links to the site and the code |
| Experience | Jobs from 2015 to 2026, education (including the Open University BSc Mathematics modules) and spoken languages |
| Hackathons | All Devpost hackathons, grouped under "Now" and by year, with the projects and awards |
| Repositories | Every original public repository, newest eight first with "Show all", filterable by line and searchable |
| About | Portrait, background and toolbox |
| Beyond the keyboard | FPV drones, OpenStreetMap mapping, ham radio, mathematics and running |
| Ask | An assistant that answers from the site's data and can open a message to Alexandre in the visitor's email app |
| Contact | Email, LinkedIn, GitHub, Devpost and OpenStreetMap |

It also includes:

- **Four languages:** English (the default), Japanese, French and Brazilian Portuguese. Link to one directly with `?lang=ja`, `?lang=fr` or `?lang=pt`.
- **Light and dark themes:** light by default. The toggle switches to dark and remembers the choice.
- **A printable resume:** the "Print or save as PDF" button prints a clean, single-column version.
- **No build step and no trackers:** plain HTML, CSS and JavaScript, served as is by GitHub Pages.
- **An open agentic website:** see "The assistant and agent network" below.

## Files

| Path | What it holds |
|---|---|
| `index.html` | Page structure and metadata |
| `assets/style.css` | Styles, the Skytower theme in light and dark, print layout |
| `assets/app.js` | Rendering, language and theme switches, repository filters. A module that exports `App.page`, the operations the page's controls and the assistant share |
| `assets/portfolio.js` | The site's data as plain JSON (profile, project lists and filters, the email draft check), shared by the page, the assistant and the action bridge |
| `assets/data.js` | All content: projects, hackathons, experience, education, languages, hobbies |
| `assets/i18n.js` | Interface text in the four languages |
| `assets/portrait.jpg` | Web-sized portrait, cropped from `resume/face.jpg` |
| `assets/favicon.svg` | Site icon |
| `resume/` | LaTeX resume sources (AltaCV), in English and Japanese |
| `llms.txt` | A summary of the site for AI tools, with links to its agent files |
| `site.js` | Boots the assistant in the "Ask" section and shows the confirmation dialog before an email draft opens |
| `assets/ai-providers.js` | This site's additions to **⚙ AI model settings**, kept out of the copied `runtime/`: the Packetwraith gateway, the model picker and the panel layout |
| `assets/llm-connect.js` | Shows the [connect-llm-provider](https://www.npmjs.com/package/connect-llm-provider) panel, where visitors connect Otari, OpenRouter or the Packetwraith wallet, in place of the runtime's Connect buttons |
| `assets/vendor/connect-llm-provider@<version>/` | The connect-llm-provider package, copied unchanged from npm (Apache 2.0). Kept up to date by the weekly workflow in "JavaScript dependency updates" |
| `site-actions.js`, `action-definitions.js` | The assistant's actions on the page, each wrapping an `App.page` operation |
| `portfolio.hocon` | Source of the agent network. Not deployed |
| `portfolio.network.json`, `agent-mcp.json`, `.well-known/`, `bridge/action-bridge.html`, `bridge/agent-manifest.json` | Generated from `portfolio.hocon` and the manifest. Don't edit them by hand |
| `agent-manifest.json`, `links.json` | The network's public manifest and partner links (none yet) |
| `bridge/bridge-actions.js` | The reads other agent sites may call |
| `runtime/` | The browser runtime, copied unchanged from [agentic-web](https://github.com/cognizant-ai-labs/agentic-web) `skills/agentify-website/runtime` (Apache 2.0) |
| `tests/` | Node tests for the network, the actions and the dialog. Not deployed |
| `.github/workflows/update-agent-runtime.yml`, `.github/scripts/update-agent-runtime.sh`, `.github/agent-runtime-version` | The weekly runtime update check (see "Runtime updates") |
| `.github/workflows/update-js-deps.yml`, `.github/scripts/update-js-deps.sh`, `.github/js-dependencies.json` | The weekly JavaScript package update check (see "JavaScript dependency updates") |
| `content/devpost.json`, `scripts/sync-portfolio.mjs`, `.github/workflows/sync-portfolio.yml` | Hackathons and Android apps (see "Hackathons and Android apps") |
| `assets/version.js` | Shows the deployed commit and date at the top of the page, from the `version.json` the Cloudflare deploy writes. Select it to check GitHub for a newer commit |
| `_headers` | Cloudflare Pages headers for the agent files |

## Editing content

Text in `assets/data.js` is written as `{ en, ja, fr, pt }`. If a language is missing, the site shows the English text.

| To change | Edit in `assets/data.js` |
|---|---|
| A project online now | `live`, in the order "Selected work" shows them: `name`, `url`, `code`, `img` (a picture under `assets/shots/`, 1200×750; for an Android app the sync uses its phone screenshot instead), `kind` (the line above the title), `d` (summary), `built` (what was built, one line each), `tags`, and `credit` for software made by others. Set `repo` to a `repos` id to tie the card to that repository, and mark that repository `featured: true`, so the map and the assistant link to the card. Only list sites that are online. For an Android app with no website, leave out `url` and set `repo`: the card then links to the app's newest release. |
| A repository | `repos`. `name` is a display name and `why` one line on why it matters. `line` sets its colour: `infra`, `ai`, `btc` or `apps`. |
| A hackathon | Not here: edit `content/devpost.json` (see "Hackathons and Android apps"). |
| A job | `experience`, newest first |
| A degree or module | `education`. The Open University entry lists `done` and `enrolled` modules and `credits`. |
| A spoken language | `spoken`. `lvl` goes from 1 to 5. |
| A hobby | `beyond`. `icon` is `drone`, `map`, `radio`, `math` or `run`. Add `url` and `link` for a link. |
| Interface text | `assets/i18n.js` |
| A station on the hero map | `MAP` in `assets/app.js` |

## Hackathons and Android apps

`scripts/sync-portfolio.mjs` keeps the hackathons and the Android apps up to date, and `.github/workflows/sync-portfolio.yml` runs it and opens a pull request when anything changed. Nothing merges by itself.

- **Hackathons** come from `content/devpost.json`: every Devpost hackathon joined, newest first, with `name`, `url`, `year`, `status` (`open`, `judging` or `ended`), and for a submitted project `project`, `projectUrl`, `repo` and `prize`. Only hackathons with a `project` appear on the site; the others stay in the file as a record. Devpost's terms of use forbid scripts from reading devpost.com, so the script never fetches it: when a result changes on Devpost, edit this file (the GitHub web editor is enough) and the workflow runs on the push to `master`.
- **Android apps** come from GitHub. For each original repository on the site, the script looks for the newest published release with an `.apk` file, and links it from the repository list. When a card in `live` belongs to that repository, the card also shows the app's phone screenshot: the first image in `fastlane/metadata/android/en-US/images/phoneScreenshots/` of the app's repository, saved as `assets/shots/<repo>-android.<ext>`. To pick another file, add `"screenshots": { "<repo>": "<path in that repository>" }` to `content/devpost.json`, or `"none"` to keep the card's own picture.
- The results go between the `sync:start` and `sync:end` marks in `assets/data.js` (`hackathons` and `synced`) and to the Hackathons line of `llms.txt`. Don't edit that block by hand.

The workflow also runs every Monday at 01:00 UTC and from the Actions tab. To run the script yourself: `node scripts/sync-portfolio.mjs` (add `--offline` to skip GitHub), then `python3 scripts/stamp-cache.py .`.

## The assistant and agent network

The site follows the [Open Agentic Web](https://github.com/cognizant-ai-labs/agentic-web) MVP spec. The "Ask" section runs an agent network in the visitor's browser, with the AI provider, model and key the visitor chooses in **⚙ AI model settings**. The site pays for no model calls and keeps no keys. The assistant sends the visitor's messages, and the page data it reads, to that provider.

`assets/ai-providers.js` adds these to the panel without editing `runtime/`, which the weekly runtime update replaces:

- **Packetwraith:** Alexandre's own gateway at `https://llm.packetwraith.site/v1`. **Connect with Packetwraith** opens the wallet at `pay.packetwraith.site`, where the visitor approves a key for this site (the `portfolio` app in homelab-gitops' `apps/billing/configmap.yaml`). A pasted key that starts with `bk_` works too. New setups use `openrouter/free`.
- **Model picker:** lists every model the gateway offers the visitor's key, and every free OpenRouter model (from OpenRouter's public list, so no key is needed). Picking one fills in the Model field.
- **Model switch:** picking a model from the list uses it from the next message, with no Save and start and no reload, when the key and provider are the ones already in use. The "In use" line and the saved setup follow. With a new key or provider, picking a model presses Save and start.
- **Simpler panel:** the model picker sits right under the "In use" line, and the "Saved setup" list is hidden. The panel still saves the one setup a visitor uses The Connect button of the provider in use reads "✓ Connected with …" and still works, to get a new key.
- **Free-model fallback:** free OpenRouter models are often busy and answer HTTP 429. For a chat request to OpenRouter with a free model, the site adds `openrouter/free` as a fallback in the request's `models` list, so OpenRouter answers with another free model that supports tool calls. Paid models and other providers are sent unchanged.
- **Otari sign-in:** Otari's reply now names `https://api.otari.ai` as its sender, and the copied runtime expects `https://otari.ai`. The site accepts both before the runtime checks it. Remove this once agentic-web accepts the new address.

| Agent | What it does | Site actions |
|---|---|---|
| `portfolio_guide` (front) | Answers about projects, experience, hackathons, skills and availability, and shows matching projects on the page | `get_profile`, `list_projects`, `get_project` (read), `show_projects` (sets the repository list's line and search) |
| `contact_helper` | Opens a message to Alexandre in the visitor's own email app. The visitor confirms in a dialog first, and sends it from their email app: the site sends nothing | `draft_email` |

The network URL is `https://me.packetwraith.site/portfolio`. Other agent sites can run the network in their visitor's browser. They get only the three reads in `bridge/bridge-actions.js`, shared with every site because they return only what the public page shows, without the email address. Their assistant points to this site's page for the rest.

After editing `portfolio.hocon` or `agent-manifest.json`, rebuild and test, from a checkout of agentic-web next to this repository:

```sh
node ../agentic-web/skills/agentify-website/scripts/build_network.mjs portfolio.hocon --manifest agent-manifest.json
node --test "tests/*.test.mjs"
```

### Runtime updates

The runtime isn't published as a package, so the site keeps its own copy. `.github/agent-runtime-version` records the agentic-web commit it came from. Every Monday, the `Update the agent runtime` workflow (`.github/workflows/update-agent-runtime.yml`) copies the newest runtime from agentic-web, rebuilds the network files with that version's build script and runs the tests. When the runtime changed, it opens or updates a pull request from the `agent-runtime-update` branch that says whether the build and the tests passed. Nothing goes live until you merge it. You can also run it by hand from the Actions tab.

The workflow needs **Settings → Actions → General → Allow GitHub Actions to create and approve pull requests** turned on. Without it, the run fails at its last step and opens no pull request.

### JavaScript dependency updates

The site has no build step, so the npm packages it uses are copied unchanged into `assets/vendor/<name>@<version>/`, and the version in the folder name keeps browsers from using an old copy. `.github/js-dependencies.json` lists each package and the version the site uses. Today that is only [connect-llm-provider](https://www.npmjs.com/package/connect-llm-provider), which runs the "Choose your AI" panel where visitors connect an AI provider.

Every Monday, the `Update JavaScript dependencies` workflow (`.github/workflows/update-js-deps.yml`) checks npm for newer releases. For each one, `.github/scripts/update-js-deps.sh` copies the new release in (checked against the registry's integrity hash), removes the old copy, points the imports at the new folder, re-stamps `index.html` and runs the tests. When anything changed, it opens or updates a pull request from the `js-dependencies-update` branch that lists the new versions and says whether the tests passed. Nothing merges by itself, and nothing goes live until you merge it. You can also run it by hand from the Actions tab, or run the script locally.

Like the runtime update, it needs **Allow GitHub Actions to create and approve pull requests** turned on.

To add a package, copy its release into `assets/vendor/<name>@<version>/` once, import it from there, and add it to `.github/js-dependencies.json`.

To try the assistant, serve the site with `node ../agentic-web/skills/agentify-website/scripts/serve_site.mjs . --port 8080` (it sends the CORS headers that `_headers` sets on Cloudflare), open http://127.0.0.1:8080/#assistant and add a key in **⚙ AI model settings**. On `127.0.0.1` the runtime also keeps the key in a cookie that any local site can read, so use a key with a low spending limit. Afterwards, select **Delete setup** under **Advanced settings (optional)** and close the tab.

## Preview locally

```sh
python3 -m http.server 8000
# then open http://localhost:8000
```

## Deploying

Every merge to `master` deploys in two places:

- **GitHub Pages** serves the `master` branch at <https://alexandre-k.github.io>.
- **Cloudflare Pages:** the `Deploy to Cloudflare Pages` workflow in `.github/workflows/cloudflare-pages.yml` publishes `index.html`, `assets/`, `llms.txt`, `_headers` and the assistant's files (never `resume/`, `tests/` or `portfolio.hocon`) to the `alexandre-k` Pages project at <https://alexandre-k.pages.dev>. You can also run it by hand from the Actions tab.

The Cloudflare workflow needs two repository secrets:

| Secret | Value |
|---|---|
| `CLOUDFLARE_API_TOKEN` | A Cloudflare API token with the **Account → Cloudflare Pages → Edit** permission |
| `CLOUDFLARE_ACCOUNT_ID` | Your Cloudflare account ID |
