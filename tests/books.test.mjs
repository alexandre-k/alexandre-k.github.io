/* The books at /docs/<id>/: the section's data, the build list and both deploys agree. */
import assert from "node:assert/strict";
import { accessSync, constants, readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import vm from "node:vm";

const ROOT = join(dirname(fileURLToPath(import.meta.url)), "..");
const read = path => readFileSync(join(ROOT, path), "utf8");

globalThis.window = {};
vm.runInThisContext(read("assets/data.js"));
vm.runInThisContext(read("assets/i18n.js"));
const { SITE, I18N } = globalThis.window;
const { Portfolio } = await import("../assets/portfolio.js");
const builds = JSON.parse(read(".github/books.json"));

test("every book on the page is one the update workflow builds, and the other way round", () => {
  assert.deepEqual(SITE.books.map(b => b.id).sort(), Object.keys(builds).sort());
});

test("both deploys copy every book into /docs and stop when one is missing", () => {
  for (const workflow of ["cloudflare-pages.yml", "deploy-gh.yaml"]) {
    const text = read(`.github/workflows/${workflow}`);
    assert.match(text, /branches: \["?master"?\]/, `${workflow} runs when master changes`);
    assert.match(text, /cp -r docs dist\//);
    assert.match(text, /git archive FETCH_HEAD docs \| tar -x -C dist/);
    for (const book of SITE.books) assert.ok(text.includes(`test -s dist/docs/${book.id}/index.html`), `${workflow} checks ${book.id}`);
  }
});

test("the section's text exists in the four languages", () => {
  const keys = ["nav.books", "books.title", "books.lede", "books.kind", "books.read", "books.pdf", "books.cover"];
  for (const lang of ["en", "ja", "fr", "pt"]) {
    for (const key of keys) assert.ok(I18N[lang][key], `${key} in ${lang}`);
    for (const book of SITE.books) assert.ok(book.d[lang], `${book.id} in ${lang}`);
  }
});

test("the assistant's profile links to the books", () => {
  assert.deepEqual(Portfolio.profile().books.map(b => [b.title, b.read, b.pdf]), [
    ["TrailGraph: From Signboard Maps to Turn-by-Turn Navigation", "https://me.packetwraith.site/docs/trailgraph/", "https://me.packetwraith.site/docs/trailgraph/trailgraph-guide.pdf"],
    ["Agent News: The Guide", "https://me.packetwraith.site/docs/agent-news/", "https://me.packetwraith.site/docs/agent-news/agent-news-guide.pdf"],
  ]);
});

test("the scripts of the update workflow can run", () => {
  for (const script of ["check-books.sh", "publish-books.sh"]) accessSync(join(ROOT, ".github/scripts", script), constants.X_OK);
});
