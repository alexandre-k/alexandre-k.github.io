// Checks the version string in the header (assets/version.js).
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import test from "node:test";
import { SiteVersion } from "../assets/version.js";

const SHA = "5d71c81422e800aaa32edc7c02cbfe3d2d3c6271";
const NEWER = "dc44116aaaabbbbccccddddeeeeffff000011112";

/** A fetch stand-in that answers each address from a table and records the calls. */
function fakeFetch(table) {
  const calls = [];
  const fn = async (url) => {
    calls.push(String(url));
    const body = table[String(url)];
    if (body === undefined) return { ok: false, json: async () => ({}) };
    return { ok: true, json: async () => body };
  };
  fn.calls = calls;
  return fn;
}

/** Just enough of a button for show(). */
function fakeButton() {
  const listeners = [];
  return {
    hidden: true, textContent: "", title: "", dataset: {},
    addEventListener: (name, fn) => listeners.push(fn),
    click: async () => { for (const fn of listeners) await fn(); },
  };
}

globalThis.document = { baseURI: "https://me.packetwraith.site/" };
const VERSION_URL = "https://me.packetwraith.site/version.json";
const GITHUB_URL = "https://api.github.com/repos/alexandre-k/alexandre-k.github.io/commits/master";

test("the label is the short commit and the day", () => {
  assert.equal(SiteVersion.label({ commit: SHA, date: "2026-12-18T12:40:31+09:00" }), "5d71c81 · 2026-12-18");
  assert.equal(SiteVersion.label({ commit: SHA }), "5d71c81");
  assert.equal(SiteVersion.label({ commit: "not-a-sha" }), "");
  assert.equal(SiteVersion.label(null), "");
});

test("the comparison says latest, behind or unknown", () => {
  assert.deepEqual(SiteVersion.compare(SHA, SHA), { state: "latest", text: "latest" });
  assert.deepEqual(SiteVersion.compare(SHA, NEWER), { state: "behind", text: "GitHub has dc44116" });
  assert.equal(SiteVersion.compare(SHA, "").state, "unknown");
});

test("the header shows the deployed version and asks GitHub only when selected", async () => {
  const fetchFn = fakeFetch({ [VERSION_URL]: { commit: SHA, date: "2026-12-18T12:40:31+09:00" }, [GITHUB_URL]: { sha: NEWER } });
  const el = fakeButton();
  await SiteVersion.show(el, fetchFn);
  assert.equal(el.hidden, false);
  assert.equal(el.textContent, "5d71c81 · 2026-12-18");
  assert.deepEqual(fetchFn.calls, [VERSION_URL], "GitHub was asked before the version was selected.");
  await el.click();
  assert.equal(el.textContent, "5d71c81 · 2026-12-18 · GitHub has dc44116");
  assert.equal(el.dataset.state, "behind");
  assert.deepEqual(fetchFn.calls, [VERSION_URL, GITHUB_URL]);
});

test("the header says latest when GitHub has the same commit", async () => {
  const el = fakeButton();
  await SiteVersion.show(el, fakeFetch({ [VERSION_URL]: { commit: SHA, date: "2026-12-18T12:40:31+09:00" }, [GITHUB_URL]: { sha: SHA } }));
  await el.click();
  assert.equal(el.textContent, "5d71c81 · 2026-12-18 · latest");
  assert.equal(el.dataset.state, "latest");
});

test("without version.json, as on GitHub Pages, nothing shows", async () => {
  const el = fakeButton();
  assert.equal(await SiteVersion.show(el, fakeFetch({})), null);
  assert.equal(el.hidden, true);
  assert.equal(el.textContent, "");
});
