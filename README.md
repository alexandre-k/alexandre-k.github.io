# alexandre-k.github.io

Source of **[alexandre-k.github.io](https://alexandre-k.github.io)**, the portfolio of Alexandre Krispin. He started out as a Python developer and now builds in Rust: secure self-hosted systems, Bitcoin tools and AI apps.

The site uses the "Skytower" theme: clean, bright and futuristic, with white glass panels, thin type and hairline lines. The hero is a metro map where each specialty is a line and each project is a station.

## What's on the site

| Section | Content |
|---|---|
| Hero | Name, intro, key figures and the project map |
| Selected work | Six featured open-source projects |
| Experience | Jobs from 2015 to 2026, education (including the Open University BSc Mathematics modules) and spoken languages |
| Hackathons | All Devpost hackathons, with the projects and awards |
| Repositories | Every original public repository, filterable by line and searchable |
| About | Portrait, background and toolbox |
| Beyond the keyboard | FPV drones, OpenStreetMap mapping, ham radio, mathematics and running |
| Contact | Email, LinkedIn, GitHub, Devpost and OpenStreetMap |

It also includes:

- **Four languages:** English (the default), Japanese, French and Brazilian Portuguese. Link to one directly with `?lang=ja`, `?lang=fr` or `?lang=pt`.
- **Light and dark themes:** light by default. The toggle switches to dark and remembers the choice.
- **A printable resume:** the "Print or save as PDF" button prints a clean, single-column version.
- **No build step and no trackers:** plain HTML, CSS and JavaScript, served as is by GitHub Pages.

## Files

| Path | What it holds |
|---|---|
| `index.html` | Page structure and metadata |
| `assets/style.css` | Styles, the Skytower theme in light and dark, print layout |
| `assets/app.js` | Rendering, language and theme switches, repository filters |
| `assets/data.js` | All content: projects, hackathons, experience, education, languages, hobbies |
| `assets/i18n.js` | Interface text in the four languages |
| `assets/portrait.jpg` | Web-sized portrait, cropped from `resume/face.jpg` |
| `assets/favicon.svg` | Site icon |
| `resume/` | LaTeX resume sources (AltaCV), in English and Japanese |

## Editing content

Text in `assets/data.js` is written as `{ en, ja, fr, pt }`. If a language is missing, the site shows the English text.

| To change | Edit in `assets/data.js` |
|---|---|
| A repository | `repos`. Set `featured: true` to show it in "Selected work". `line` sets its colour: `infra`, `ai`, `btc` or `apps`. |
| A hackathon | `hackathons`, newest first. Use `prize` for an award and `status: "open"` for one in progress. |
| A job | `experience`, newest first |
| A degree or module | `education`. The Open University entry lists `done` and `enrolled` modules and `credits`. |
| A spoken language | `spoken`. `lvl` goes from 1 to 5. |
| A hobby | `beyond`. `icon` is `drone`, `map`, `radio`, `math` or `run`. Add `url` and `link` for a link. |
| Interface text | `assets/i18n.js` |
| A station on the hero map | `MAP` in `assets/app.js` |

## Preview locally

```sh
python3 -m http.server 8000
# then open http://localhost:8000
```

## Deploying

Every merge to `master` deploys in two places:

- **GitHub Pages** serves the `master` branch at <https://alexandre-k.github.io>.
- **Cloudflare Pages:** the `Deploy to Cloudflare Pages` workflow in `.github/workflows/cloudflare-pages.yml` publishes `index.html` and `assets/` (never `resume/`) to the `alexandre-k` Pages project at <https://alexandre-k.pages.dev>. You can also run it by hand from the Actions tab.

The Cloudflare workflow needs two repository secrets:

| Secret | Value |
|---|---|
| `CLOUDFLARE_API_TOKEN` | A Cloudflare API token with the **Account → Cloudflare Pages → Edit** permission |
| `CLOUDFLARE_ACCOUNT_ID` | Your Cloudflare account ID |
