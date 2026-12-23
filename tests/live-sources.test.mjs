// Checks the assistant's GitHub and live-page reads (assets/live-sources.js) and the site's
// relays on Cloudflare Pages (functions/), with stand-ins for the network.
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import test from "node:test";
import { GitHubActivity, LivePageReader } from "../assets/live-sources.js";
import { SERVERS, onRequest as mcpRelay } from "../functions/ext-mcp/[server].js";
import { allowed, onRequestGet as readPage } from "../functions/api/read-page.js";
import { fromThisSite } from "../relay-lib/relay.js";

/** A fetch that answers from a table of URL to [status, body, headers], and records calls. */
function fakeFetch(table) {
  const calls = [];
  const fn = async (url, init = {}) => {
    calls.push([String(url), init]);
    const hit = table[String(url)];
    if (hit instanceof Error) throw hit;
    const [status, body, headers = {}] = hit || [404, {}];
    return new Response(typeof body === "string" ? body : JSON.stringify(body), { status, headers });
  };
  fn.calls = calls;
  return fn;
}

const API = "https://api.github.com";
const repo = (name, stars, pushed, extra = {}) => ({ name, html_url: `https://github.com/alexandre-k/${name}`, stargazers_count: stars, forks_count: 1, pushed_at: pushed, language: "Rust", fork: false, private: false, ...extra });

test("the GitHub read gives the account's numbers, top repositories and latest pushes", async () => {
  const fetchFn = fakeFetch({
    [`${API}/users/alexandre-k`]: [200, { login: "alexandre-k", html_url: "https://github.com/alexandre-k", public_repos: 40, followers: 12, created_at: "2014-01-01T00:00:00Z" }],
    [`${API}/users/alexandre-k/repos?sort=pushed&per_page=100&type=owner`]: [200, [repo("trailgraph", 3, "2026-12-22"), repo("fork", 99, "2026-12-21", { fork: true }), repo("altera-news", 7, "2026-12-20")]],
  });
  const out = await GitHubActivity.read({}, fetchFn);
  assert.equal(out.ok, true);
  assert.equal(out.account.publicRepositories, 40);
  assert.equal(out.totalStars, 10, "Forks don't count.");
  assert.deepEqual(out.mostStarred.map((r) => r.name), ["altera-news", "trailgraph"]);
  assert.deepEqual(out.recentlyPushed.map((r) => r.name), ["trailgraph", "altera-news"]);
  assert.equal(fetchFn.calls[0][1].credentials, "omit");
});

test("the GitHub read of one repository gives its latest commits, and refuses bad names", async () => {
  const fetchFn = fakeFetch({
    [`${API}/repos/alexandre-k/trailgraph`]: [200, repo("trailgraph", 3, "2026-12-22")],
    [`${API}/repos/alexandre-k/trailgraph/commits?per_page=8`]: [200, [{ html_url: "https://github.com/c/1", commit: { message: "Add routing\n\nDetails", committer: { date: "2026-12-22T01:00:00Z" } } }]],
  });
  const out = await GitHubActivity.read({ repo: "trailgraph" }, fetchFn);
  assert.equal(out.repository.stars, 3);
  assert.deepEqual(out.latestCommits, [{ date: "2026-12-22T01:00:00Z", message: "Add routing", url: "https://github.com/c/1" }]);
  assert.equal((await GitHubActivity.read({ repo: "nope" }, fakeFetch({}))).ok, false);
  const bad = await GitHubActivity.read({ repo: "../users/x" }, fetchFn);
  assert.equal(bad.ok, false);
  assert.equal(fetchFn.calls.length, 2, "A bad name is never sent to GitHub.");
});

test("GitHub's hourly limit is reported with the time it resets", async () => {
  const fetchFn = fakeFetch({ [`${API}/users/alexandre-k`]: [403, { message: "rate limit" }, { "x-ratelimit-remaining": "0", "x-ratelimit-reset": "1798000000" }] });
  const out = await GitHubActivity.read({}, fetchFn);
  assert.equal(out.ok, false);
  assert.match(out.reason, /hourly limit .* after \d\d:\d\d UTC/);
});

const SITE = { live: [{ id: "altera-news", name: "Altera News", url: "https://news.packetwraith.site/" }, { id: "trailgraph", name: "TrailGraph" }] };

test("a live page is read through Jina Reader, and only the live projects with a site", async () => {
  assert.deepEqual(LivePageReader.pages(SITE).map((p) => p.id), ["altera-news"]);
  const fetchFn = fakeFetch({ "https://r.jina.ai/https://news.packetwraith.site/": [200, "Title: Altera News\n\nToday's stories"] });
  const out = await LivePageReader.read({ project: "altera-news" }, fetchFn, "https://me.packetwraith.site/", SITE);
  assert.equal(out.ok, true);
  assert.match(out.text, /Today's stories/);
  assert.equal(fetchFn.calls.length, 1);
  assert.equal(fetchFn.calls[0][1].headers, undefined, "Custom headers would make the browser send a preflight.");
  const unknown = await LivePageReader.read({ project: "trailgraph" }, fetchFn, "https://me.packetwraith.site/", SITE);
  assert.equal(unknown.ok, false);
});

test("when Jina's answer can't be read from the page, the site's relay is asked", async () => {
  const relay = "https://me.packetwraith.site/api/read-page?url=https%3A%2F%2Fnews.packetwraith.site%2F";
  const fetchFn = fakeFetch({ "https://r.jina.ai/https://news.packetwraith.site/": new TypeError("Failed to fetch"), [relay]: [200, "x".repeat(9000)] });
  const out = await LivePageReader.read({ project: "altera-news" }, fetchFn, "https://me.packetwraith.site/#assistant", SITE);
  assert.equal(out.ok, true);
  assert.equal(out.text.length, LivePageReader.MAX_CHARS);
  assert.equal(out.truncated, true);
  assert.equal(fetchFn.calls[1][0], relay);
});

const SITE_ORIGIN = "https://me.packetwraith.site";
const req = (path, init = {}, fetchSite = "same-origin") => new Request(SITE_ORIGIN + path, { ...init, headers: { ...(fetchSite ? { "Sec-Fetch-Site": fetchSite } : {}), ...(init.headers || {}) } });

test("the relays serve only this site's own pages", () => {
  assert.equal(fromThisSite(req("/x")), true);
  assert.equal(fromThisSite(req("/x", {}, "cross-site")), false);
  assert.equal(fromThisSite(req("/x", { headers: { Origin: SITE_ORIGIN } }, null)), true);
  assert.equal(fromThisSite(req("/x", { headers: { Origin: "https://evil.example" } }, null)), false);
  assert.equal(fromThisSite(req("/x", {}, null)), false);
});

test("the MCP relay reaches only its listed servers and passes only MCP's headers", async (t) => {
  assert.deepEqual(Object.keys(SERVERS), ["deepwiki", "gitmcp", "cloudflare-docs"]);
  const sent = [];
  t.mock.method(globalThis, "fetch", async (url, init) => {
    sent.push([url, init]);
    return new Response('{"jsonrpc":"2.0","id":1,"result":{}}', { status: 200, headers: { "Content-Type": "application/json", "Mcp-Session-Id": "s1", "Set-Cookie": "a=b" } });
  });
  const init = { method: "POST", body: '{"jsonrpc":"2.0","id":1,"method":"initialize"}', headers: { "Content-Type": "application/json", Accept: "application/json, text/event-stream", "Mcp-Session-Id": "s0", Cookie: "secret=1", Authorization: "Bearer x" } };
  const resp = await mcpRelay({ request: req("/ext-mcp/deepwiki", init), params: { server: "deepwiki" } });
  assert.equal(resp.status, 200);
  assert.equal(resp.headers.get("Mcp-Session-Id"), "s1");
  assert.equal(resp.headers.get("Set-Cookie"), null);
  assert.equal(sent[0][0], "https://mcp.deepwiki.com/mcp");
  assert.equal(sent[0][1].headers.get("mcp-session-id"), "s0");
  assert.equal(sent[0][1].headers.get("cookie"), null);
  assert.equal(sent[0][1].headers.get("authorization"), null);
  assert.equal((await mcpRelay({ request: req("/ext-mcp/other", init), params: { server: "other" } })).status, 404);
  assert.equal((await mcpRelay({ request: req("/ext-mcp/deepwiki", init, "cross-site"), params: { server: "deepwiki" } })).status, 403);
  assert.equal((await mcpRelay({ request: req("/ext-mcp/deepwiki", { method: "PUT", body: "x" }), params: { server: "deepwiki" } })).status, 405);
  assert.equal(sent.length, 1);
});

test("the page relay reads only https pages on packetwraith.site through Jina", async (t) => {
  for (const ok of ["https://news.packetwraith.site/", "https://packetwraith.site/a"]) assert.ok(allowed(ok), ok);
  for (const bad of ["http://news.packetwraith.site/", "https://evilpacketwraith.site/", "https://packetwraith.site.evil.example/", "https://user@pay.packetwraith.site/", "https://pay.packetwraith.site:8443/", "nonsense"]) assert.equal(allowed(bad), null, bad);
  const sent = [];
  t.mock.method(globalThis, "fetch", async (url) => { sent.push(url); return new Response("Page text", { status: 200 }); });
  const resp = await readPage({ request: req("/api/read-page?url=" + encodeURIComponent("https://news.packetwraith.site/")) });
  assert.equal(await resp.text(), "Page text");
  assert.equal(sent[0], "https://r.jina.ai/https://news.packetwraith.site/");
  assert.equal((await readPage({ request: req("/api/read-page?url=" + encodeURIComponent("https://example.com/")) })).status, 400);
  assert.equal(sent.length, 1);
});
