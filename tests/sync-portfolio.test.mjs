// Checks scripts/sync-portfolio.mjs on a copy of the site, with GitHub answered from a table.
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import test from "node:test";
import { cpSync, mkdtempSync, mkdirSync, readFileSync, writeFileSync, existsSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { apkRelease, imageSize, readSite, submitted, sync } from "../scripts/sync-portfolio.mjs";

const ROOT = new URL("..", import.meta.url).pathname;

/** A copy of the files the sync reads and writes. */
function copySite(devpost) {
  const dir = mkdtempSync(join(tmpdir(), "sync-"));
  mkdirSync(join(dir, "assets/shots"), { recursive: true });
  mkdirSync(join(dir, "content"));
  cpSync(join(ROOT, "assets/data.js"), join(dir, "assets/data.js"));
  cpSync(join(ROOT, "llms.txt"), join(dir, "llms.txt"));
  writeFileSync(join(dir, "content/devpost.json"), JSON.stringify(devpost));
  return dir;
}

/** A 2x3 PNG: just the signature and the header the size is read from. */
function png(w, h) {
  const b = Buffer.alloc(33);
  b.writeUInt32BE(0x89504e47, 0); b.writeUInt32BE(0x0d0a1a0a, 4);
  b.writeUInt32BE(13, 8); b.write("IHDR", 12); b.writeUInt32BE(w, 16); b.writeUInt32BE(h, 20);
  return b;
}

/** GitHub stand-in: TrailGraph has an APK and a phone screenshot, every other repo has nothing. */
function fakeGithub(shot = png(780, 1688)) {
  const calls = [];
  return {
    calls,
    releases: async repo => {
      calls.push("releases " + repo);
      if (repo !== "trailgraph") return [];
      return [
        { tag_name: "v0.4.0-beta", prerelease: true, assets: [{ name: "beta.apk" }] },
        { tag_name: "v0.3.2", html_url: "https://github.com/alexandre-k/trailgraph/releases/tag/v0.3.2", published_at: "2026-12-22T07:40:13Z", assets: [{ name: "guide.pdf" }, { name: "trailgraph.apk" }] },
      ];
    },
    contents: async (repo, path) => {
      calls.push("contents " + repo + " " + path);
      if (repo !== "trailgraph") return null;
      return [
        { type: "file", name: "2.jpg", download_url: "https://example.test/2.jpg", html_url: "https://github.com/x/2" },
        { type: "file", name: "1.png", download_url: "https://example.test/1.png", html_url: "https://github.com/alexandre-k/trailgraph/blob/master/1.png" },
      ];
    },
    download: async url => { calls.push("download " + url); return shot; },
  };
}

const DEVPOST = {
  hackathons: [
    { name: "Open One", url: "https://open.devpost.com/", status: "open" },
    { name: "Relate by Neo4j Hackathon", url: "https://relate.devpost.com/", year: 2026, status: "ended", project: "TrailGraph", projectUrl: "https://devpost.com/software/trailgraph", repo: "trailgraph" },
    { name: "Won One", url: "https://won.devpost.com/", year: 2022, status: "ended", project: "Signer", projectUrl: "https://devpost.com/software/signer", prize: { en: "Winner" } },
  ],
};

test("only hackathons with a submitted project are shown, and ended needs no label", () => {
  const out = submitted(DEVPOST);
  assert.deepEqual(out.map(h => h.name), ["Relate by Neo4j Hackathon", "Won One"]);
  assert.equal(out[0].status, undefined);
});

test("the newest published release with an .apk is picked", () => {
  const r = apkRelease([{ draft: true, assets: [{ name: "a.apk" }] }, { tag_name: "v2", assets: [{ name: "x.zip" }] }, { tag_name: "v1", html_url: "u", published_at: "2026-01-02T00:00:00Z", assets: [{ name: "app.apk" }] }]);
  assert.deepEqual(r, { url: "u", version: "v1", date: "2026-01-02", file: "app.apk" });
  assert.equal(apkRelease([]), null);
});

test("image sizes are read from PNG and JPEG headers", () => {
  assert.deepEqual(imageSize(png(2, 3)), { w: 2, h: 3 });
  const jpg = readFileSync(join(ROOT, "assets/shots/trailgraph-android.jpg"));
  assert.deepEqual(imageSize(jpg), { w: 780, h: 1688 });
});

test("the sync writes the hackathons, the Android release and the phone screenshot", async () => {
  const dir = copySite(DEVPOST);
  const github = fakeGithub();
  const { changed, summary } = await sync({ root: dir, github, log: () => {} });
  assert.equal(changed, true);
  const site = readSite(readFileSync(join(dir, "assets/data.js"), "utf8"));
  assert.deepEqual(site.hackathons.map(h => h.name), ["Relate by Neo4j Hackathon", "Won One"]);
  const tg = site.synced.trailgraph;
  assert.equal(tg.devpost, "https://devpost.com/software/trailgraph");
  assert.equal(tg.apk, "https://github.com/alexandre-k/trailgraph/releases/tag/v0.3.2");
  assert.equal(tg.apkVersion, "v0.3.2");
  assert.deepEqual(tg.shot, { src: "assets/shots/trailgraph-android.png", w: 780, h: 1688, from: "https://github.com/alexandre-k/trailgraph/blob/master/1.png" });
  assert.ok(existsSync(join(dir, "assets/shots/trailgraph-android.png")));
  // The rest of data.js is untouched.
  assert.ok(site.repos.length > 10 && site.live.length === 4 && site.experience.length > 0);
  assert.match(readFileSync(join(dir, "llms.txt"), "utf8"), /#hackathons\): 2 Devpost hackathon projects, 1 award \(Won One, Winner\)/);
  assert.match(summary, /Left off \(no project submitted\):\*\* Open One/);
  // Only the card's repository is asked for screenshots.
  assert.deepEqual(github.calls.filter(c => c.startsWith("contents")), ["contents trailgraph fastlane/metadata/android/en-US/images/phoneScreenshots"]);

  const again = await sync({ root: dir, github: fakeGithub(), log: () => {} });
  assert.equal(again.changed, false);
});

test("offline, the Android details already on the site are kept", async () => {
  const dir = copySite(DEVPOST);
  await sync({ root: dir, github: null, log: () => {} });
  const site = readSite(readFileSync(join(dir, "assets/data.js"), "utf8"));
  assert.equal(site.synced.trailgraph.apk, readSite(readFileSync(join(ROOT, "assets/data.js"), "utf8")).synced.trailgraph.apk);
});
