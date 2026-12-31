# alexandre-k.github.io

Source of **[alexandre-k.github.io](https://alexandre-k.github.io)**, the portfolio of Alexandre Krispin. He started out as a Python developer and now builds in Rust: secure self-hosted systems, Bitcoin tools and AI apps.

The site uses the "Skytower" theme: clean, bright and futuristic, with white glass panels, thin type and hairline lines. The hero is a metro map where each specialty is a line and each project is a station.

## What's on the site

| Section | Content |
|---|---|
| Hero | Availability, name, intro, contact and résumé buttons, key figures and the project map (on phones, a list of the four lines) |
| Selected work | The projects online now (on packetwraith.site), one numbered card each: a picture, a one-line summary, what was built, tags, and links to the site and the code |
| Books | The books published about his own projects, each with its cover, a short text and links to the web pages at `/docs/<book>/` and to the PDF |
| Experience | Jobs from 2015 to 2026, education (including the Open University BSc Mathematics modules) and spoken languages |
| Hackathons | All Devpost hackathons, grouped under "Now" and by year, with the projects and awards |
| Repositories | Every original public repository, newest eight first with "Show all", filterable by line and searchable |
| About | Portrait, background and toolbox |
| Beyond the keyboard | FPV drones, OpenStreetMap mapping, ham radio, mathematics and running |
| Ask | An assistant in a panel that slides in on the right ([page-side-agent](https://www.npmjs.com/package/page-side-agent)). It answers from the site's data, shows matching projects on the page and can open a message to Alexandre in the visitor's email app |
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
| `site.js` | Sets up the `<page-side-agent>` panel of the "Ask" section: the confirmation dialog's words and details before an email draft opens, the one-tap questions and the Packetwraith wallet |
| `assets/ai-providers.js` | This site's additions to the assistant's AI choice: the Packetwraith wallet and gateway, and the free-model fallback |
| `assets/key-vault.js` | Keeps the visitor's saved key encrypted in the browser |
| `assets/live-sources.js` | The assistant's live reads: his GitHub activity, and a live project's page through Jina Reader |
| `functions/`, `relay-lib/relay.js` | The relays to DeepWiki, GitMCP, Cloudflare's docs server and Jina Reader, as Cloudflare Pages Functions |
| `assets/vendor/page-side-agent@<version>/`, `assets/vendor/connect-llm-provider@<version>/` | The assistant ([page-side-agent](https://www.npmjs.com/package/page-side-agent)) and its AI sign-in ([connect-llm-provider](https://www.npmjs.com/package/connect-llm-provider)), copied unchanged from npm (Apache 2.0). Kept up to date by the weekly workflow in "JavaScript dependency updates" |
| `site-actions.js`, `action-definitions.js` | The assistant's actions on the page, each wrapping an `App.page` operation |
| `portfolio.hocon` | Source of the agent network. Not deployed |
| `portfolio.network.json`, `agent-mcp.json`, `.well-known/`, `bridge/action-bridge.html`, `bridge/agent-manifest.json` | Generated from `portfolio.hocon` and the manifest. Don't edit them by hand |
| `agent-manifest.json`, `links.json` | The network's public manifest and partner links (none yet) |
| `bridge/bridge-actions.js` | The reads other agent sites may call |
| `runtime/` | The browser runtime, copied unchanged from [agentic-web](https://github.com/cognizant-ai-labs/agentic-web) `skills/agentify-website/runtime` (Apache 2.0). The action bridge and the tests use it; the assistant uses page-side-agent's own copy |
| `tests/` | Node tests for the network, the actions and the dialog. Not deployed |
| `.github/workflows/update-agent-runtime.yml`, `.github/scripts/update-agent-runtime.sh`, `.github/agent-runtime-version` | The weekly runtime update check (see "Runtime updates") |
| `.github/workflows/update-js-deps.yml`, `.github/scripts/update-js-deps.sh`, `.github/js-dependencies.json` | The weekly JavaScript package update check (see "JavaScript dependency updates") |
| `content/devpost.json`, `scripts/sync-portfolio.mjs`, `.github/workflows/sync-portfolio.yml` | Hackathons and Android apps (see "Hackathons and Android apps") |
| `.github/books.json`, `.github/workflows/update-books.yml`, `.github/scripts/check-books.sh`, `.github/scripts/publish-books.sh` | The books at `/docs` and their daily update check (see "Books") |
| `docs/index.html` | Sends `/docs/` to the "Books" section |
| `assets/version.js` | Shows the deployed commit and date at the top of the page, from the `version.json` the Cloudflare deploy writes. Select it to check GitHub for a newer commit |
| `_headers` | Cloudflare Pages headers for the agent files |

## Editing content

Text in `assets/data.js` is written as `{ en, ja, fr, pt }`. If a language is missing, the site shows the English text.

| To change | Edit in `assets/data.js` |
|---|---|
| A project online now | `live`, in the order "Selected work" shows them: `name`, `url`, `code`, `img` (a picture under `assets/shots/`, 1200×750; for an Android app the sync uses its phone screenshot instead), `kind` (the line above the title), `d` (summary), `built` (what was built, one line each), `tags`, and `credit` for software made by others. Set `repo` to a `repos` id to tie the card to that repository, and mark that repository `featured: true`, so the map and the assistant link to the card. Only list sites that are online. For an Android app with no website, leave out `url` and set `repo`: the card then links to the app's newest release. |
| A book | `books`: see "Books". |
| A repository | `repos`. `name` is a display name and `why` one line on why it matters. `line` sets its colour: `infra`, `ai`, `btc` or `apps`. |
| A hackathon | Not here: edit `content/devpost.json` (see "Hackathons and Android apps"). |
| A job | `experience`, newest first |
| A degree or module | `education`. The Open University entry lists `done` and `enrolled` modules and `credits`. |
| A spoken language | `spoken`. `lvl` goes from 1 to 5. |
| A hobby | `beyond`. `icon` is `drone`, `map`, `radio`, `math` or `run`. Add `url` and `link` for a link. |
| Interface text | `assets/i18n.js` |
| A station on the hero map | `MAP` in `assets/app.js` |

## Books

[`/docs/trailgraph/`](https://me.packetwraith.site/docs/trailgraph/) and [`/docs/agent-news/`](https://me.packetwraith.site/docs/agent-news/) are whole books, each a set of web pages with a search and a PDF. They are written and typeset in their own repositories, [trailgraph](https://github.com/alexandre-k/trailgraph) and [agent-news](https://github.com/alexandre-k/agent-news). This repository keeps only the built copies, on the `books` branch, and both deploys (Cloudflare Pages and GitHub Pages) copy that branch into `/docs`.

To change a book, change it in its own repository. After the merge there, the `Update the books` workflow (`.github/workflows/update-books.yml`) does the rest:

- **Every day** at 06:15 in Tokyo, it compares the newest commit of each book's source folders with the one the site has. When a book changed, it builds that book from its `master` branch, replaces its folder on the `books` branch and starts both deploys. Nothing needs merging here.
- **Now:** in the Actions tab, open `Update the books` and select **Run workflow**.

It needs no secret. The `books` branch has a single commit that each update replaces, so old PDFs don't pile up in the history: don't edit it by hand. `books.json` on that branch says which commit each book was built from. If a build fails, the site keeps the books it has.

To add a book, give it an entry in `.github/books.json` (its repository, the folders its text lives in, the build script and the folder it writes) and in `books` in `assets/data.js` (with the PDF's file name), and add its `test -s` line to both deploy workflows. The build has to write `index.html`, `search.json`, `book.css`, `cover.jpg` and a PDF, with relative links only. If a book starts to need another font or package, add it to `update-books.yml` too.

To see the books in a local copy of the site: `git fetch origin books && git archive FETCH_HEAD docs | tar -x`. Leave those folders out of your commits.

## Hackathons and Android apps

`scripts/sync-portfolio.mjs` keeps the hackathons and the Android apps up to date, and `.github/workflows/sync-portfolio.yml` runs it and opens a pull request when anything changed. Nothing merges by itself.

- **Hackathons** come from `content/devpost.json`: every Devpost hackathon joined, newest first, with `name`, `url`, `year`, `status` (`open`, `judging` or `ended`), and for a submitted project `project`, `projectUrl`, `repo` and `prize`. Only hackathons with a `project` appear on the site; the others stay in the file as a record. Devpost's terms of use forbid scripts from reading devpost.com, so the script never fetches it: when a result changes on Devpost, edit this file (the GitHub web editor is enough) and the workflow runs on the push to `master`.
- **Android apps** come from GitHub. For each original repository on the site, the script looks for the newest published release with an `.apk` file, and links it from the repository list. When a card in `live` belongs to that repository, the card also shows the app's phone screenshot: the first image in `fastlane/metadata/android/en-US/images/phoneScreenshots/` of the app's repository, saved as `assets/shots/<repo>-android.<ext>`. To pick another file, add `"screenshots": { "<repo>": "<path in that repository>" }` to `content/devpost.json`, or `"none"` to keep the card's own picture.
- The results go between the `sync:start` and `sync:end` marks in `assets/data.js` (`hackathons` and `synced`) and to the Hackathons line of `llms.txt`. Don't edit that block by hand.

The workflow also runs every Monday at 01:00 UTC and from the Actions tab. To run the script yourself: `node scripts/sync-portfolio.mjs` (add `--offline` to skip GitHub), then `python3 scripts/stamp-cache.py .`.

## The assistant and agent network

The site follows the [Open Agentic Web](https://github.com/cognizant-ai-labs/agentic-web) MVP spec. The "Ask" section's **Open the assistant** button, and each "Try asking" question, open [page-side-agent](https://www.npmjs.com/package/page-side-agent)'s panel on the right of the page. It runs the agent network in the visitor's browser, with the AI the visitor chooses in its settings through [connect-llm-provider](https://www.npmjs.com/package/connect-llm-provider): Otari, OpenRouter, the Packetwraith wallet, or a pasted Anthropic or OpenAI key. The site pays for no model calls and keeps no keys. The assistant sends the visitor's messages, and the page data it reads, to that provider.

The panel is one element in `index.html`:

```html
<page-side-agent id="concierge" name="Alexandre's Concierge" agent-base="./" opener="#ask-launch" theme="dark" no-visitor-partners …></page-side-agent>
```

`site.js` gives it what an attribute cannot hold (the email dialog's words and details, the one-tap questions, the wallet), and `assets/redesign.css` gives it the site's colours through the package's `--psa-*` variables. `no-visitor-partners` keeps visitors from adding other sites as partners, as the manifest's closed peer policy says. The site also adds:

- **Packetwraith:** Alexandre's own gateway at `https://llm.packetwraith.site/v1`. Its sign-in opens the wallet at `pay.packetwraith.site`, where the visitor approves a key for this site (the `portfolio` app in homelab-gitops' `apps/billing/configmap.yaml`). New setups use `openrouter/free`.
- **Free-model fallback:** free OpenRouter models are often busy and answer HTTP 429. For a chat request to OpenRouter with a free model, the site adds `openrouter/free` as a fallback in the request's `models` list, so OpenRouter answers with another free model that supports tool calls. Paid models and other providers are sent unchanged.
- **Encrypted key:** `assets/key-vault.js` keeps the saved key encrypted with a browser-held key that can't be exported.
- **Live reads** (`assets/live-sources.js`): `get_github_activity` reads his public GitHub numbers and a repository's latest commits from GitHub's API (60 requests an hour per visitor, no key). `read_live_page` reads what one of the live projects shows now through [Jina Reader](https://jina.ai/reader) (20 requests a minute without a key), straight from the browser, or through the site's relay when the browser can't read Jina's answer.
- **Partners** (`AssistantMount.PARTNERS` in `site.js`), each asked only after the visitor agrees on a card: Altera News (its own MCP server, which allows browsers), and [DeepWiki](https://deepwiki.com), [GitMCP](https://gitmcp.io) and Cloudflare's docs server, free with no sign-in. Those three may not let a browser on this site read their answers, so the panel reaches them through `/ext-mcp/<name>` on this site.
- **Relays** (`functions/`, Cloudflare Pages Functions, deployed with the site by the Cloudflare workflow; shared checks in `relay-lib/relay.js`): `/ext-mcp/deepwiki`, `/ext-mcp/gitmcp` and `/ext-mcp/cloudflare-docs` pass MCP requests to those three servers only, and `/api/read-page` reads only pages on `packetwraith.site` through Jina Reader. Both answer only this site's own pages and pass on no cookies. GitHub Pages runs no functions, so on `alexandre-k.github.io` the panel offers only Altera News as a partner, and `read_live_page` works only where Jina answers the browser directly.

| Agent | What it does | Site actions |
|---|---|---|
| `portfolio_guide` (front) | Answers about projects, experience, hackathons, skills and availability, and shows matching projects on the page | `get_profile`, `list_projects`, `get_project`, `get_github_activity`, `read_live_page` (read), `show_projects` (sets the repository list's line and search) |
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

The site has no build step, so the npm packages it uses are copied unchanged into `assets/vendor/<name>@<version>/`, and the version in the folder name keeps browsers from using an old copy. `.github/js-dependencies.json` lists each package and the version the site uses: [page-side-agent](https://www.npmjs.com/package/page-side-agent), the assistant, and [connect-llm-provider](https://www.npmjs.com/package/connect-llm-provider), its AI sign-in.

That file is the only place a version is written. `scripts/stamp-cache.py` turns it into the import map in `index.html` (for example `"page-side-agent/element"` → `./assets/vendor/page-side-agent@<version>/src/element.js`), and the site's code imports the packages by name. A test (`tests/vendor.test.mjs`) fails if any other file names a version.

To use a new release:

- **Wait:** every Monday, the `Update JavaScript dependencies` workflow (`.github/workflows/update-js-deps.yml`) checks npm.
- **Now:** in the Actions tab, open `Update JavaScript dependencies` and select **Run workflow**. Leave **versions** empty for the newest of each, or name one, like `page-side-agent@0.2.7`.
- **Locally:** run `.github/scripts/update-js-deps.sh`, or `.github/scripts/update-js-deps.sh page-side-agent@0.2.7`.

Each way, `.github/scripts/update-js-deps.sh` picks the newest release that the other listed packages accept (page-side-agent asks for a range of connect-llm-provider), copies it in (checked against the registry's integrity hash), removes the old copy, updates `.github/js-dependencies.json`, re-stamps `index.html` and runs the tests. A release npm lists but can't serve yet, as for a few minutes after publishing, is skipped until the next run. The workflow then opens or updates a pull request from the `js-dependencies-update` branch that lists the new versions and says whether the tests passed. Nothing merges by itself, and nothing goes live until you merge it.

Like the runtime update, it needs **Allow GitHub Actions to create and approve pull requests** turned on.

To add a package, add it to `.github/js-dependencies.json` and run the script.

To try the assistant, serve the site with `node ../agentic-web/skills/agentify-website/scripts/serve_site.mjs . --port 8080` (it sends the CORS headers that `_headers` sets on Cloudflare), open http://127.0.0.1:8080/#assistant, select **Open the assistant** and choose an AI in its settings. On `127.0.0.1` the runtime also keeps the key in a cookie that any local site can read, so use a key with a low spending limit. Afterwards, remove the setup in the assistant's settings and close the tab.

## Preview locally

```sh
python3 -m http.server 8000
# then open http://localhost:8000
```

## Deploying

Every merge to `master` deploys in two places:

- **GitHub Pages:** the `Deploy to GitHub Pages` workflow in `.github/workflows/deploy-gh.yaml` publishes the same files at <https://alexandre-k.github.io>.
- **Cloudflare Pages:** the `Deploy to Cloudflare Pages` workflow in `.github/workflows/cloudflare-pages.yml` publishes `index.html`, `assets/`, `llms.txt`, `_headers` and the assistant's files (never `resume/`, `tests/` or `portfolio.hocon`) to the `alexandre-k` Pages project at <https://alexandre-k.pages.dev>. You can also run it by hand from the Actions tab.

The Cloudflare workflow needs two repository secrets:

| Secret | Value |
|---|---|
| `CLOUDFLARE_API_TOKEN` | A Cloudflare API token with the **Account → Cloudflare Pages → Edit** permission |
| `CLOUDFLARE_ACCOUNT_ID` | Your Cloudflare account ID |
