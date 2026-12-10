# alexandre-k.github.io

Personal portfolio of Alexandre Krispin, served by GitHub Pages at <https://alexandre-k.github.io>.

A static site with no build step: plain HTML, CSS and JavaScript.

| File | What it holds |
|---|---|
| `index.html` | Page structure |
| `assets/style.css` | Styles, light and dark themes |
| `assets/data.js` | Projects, repositories, hackathons, experience, education and hobbies (text in every language) |
| `assets/portrait.jpg` | Web-sized portrait, cropped from `resume/face.jpg` |
| `assets/i18n.js` | Interface text in English, Japanese, French and Brazilian Portuguese |
| `assets/app.js` | Rendering, language switch, theme switch, repository filters |

## Editing content

- Add a repository: append an entry to `repos` in `assets/data.js`. Set `featured: true` to show it in "Selected work".
- Add a hackathon: add an entry at the top of `hackathons` in `assets/data.js`.
- Change interface text: edit `assets/i18n.js`. Missing keys fall back to English.

The language can be linked directly with `?lang=ja`, `?lang=fr` or `?lang=pt`. Theme and language choices are remembered in the browser.

## Preview locally

```sh
python3 -m http.server 8000
# open http://localhost:8000
```
