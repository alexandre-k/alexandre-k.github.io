#!/usr/bin/env node
// Brings the portfolio's hackathons and Android apps up to date.
//
// Hackathons come from content/devpost.json, a list of every Devpost hackathon Alexandre
// joined. Devpost's terms of use forbid scripts from reading devpost.com, so this script
// never fetches it: after a hackathon changes on Devpost, edit content/devpost.json (by
// hand, or with the GitHub web editor) and this script does the rest. Only hackathons with
// a submitted project are shown on the site; the others stay in the file as a record.
//
// Android apps come from GitHub. For each of Alexandre's own repositories on the site,
// the script looks for the newest release with an .apk file. When a project card on the
// site belongs to such a repository, the card links to that release and shows the app's
// phone screenshot (fastlane/metadata/android/en-US/images/phoneScreenshots/ in the app's
// repository, or the file named for it under "screenshots" in content/devpost.json)
// instead of a picture of a website.
//
// The result is written between the sync:start and sync:end marks in assets/data.js
// (window.SITE.hackathons and window.SITE.synced), to assets/shots/<repo>-android.* and to the
// Hackathons line of llms.txt.
//
// Usage: node scripts/sync-portfolio.mjs [--offline]
//   --offline  Skip GitHub and keep the Android app details already in assets/data.js.
// Run it from the repository root. GH_TOKEN or GITHUB_TOKEN, when set, is sent to the
// GitHub API to raise its rate limit. It writes a summary to sync-summary.md and
// "changed" or "none" to sync-result. Exit code 0 means it finished.

import { existsSync, readFileSync, writeFileSync, readdirSync, unlinkSync } from "node:fs";
import { join } from "node:path";
import { pathToFileURL } from "node:url";
import vm from "node:vm";

export const OWNER = "alexandre-k";
export const SCREENSHOT_DIR = "fastlane/metadata/android/en-US/images/phoneScreenshots";
const START = "/* sync:start";
const END = "/* sync:end */";
const IMAGE = /\.(png|jpe?g|webp)$/i;

/** Reads window.SITE from the text of assets/data.js without a browser. */
export function readSite(code) {
  const window = {};
  vm.runInNewContext(code, { window });
  // Plain copies, so the arrays and objects belong to this realm, not the sandbox.
  return JSON.parse(JSON.stringify(window.SITE));
}

/** The hackathons the site shows: those with a submitted project, in the file's order. */
export function submitted(devpost) {
  return devpost.hackathons.filter(h => h.project).map(h => {
    const out = { name: h.name, url: h.url };
    for (const k of ["year", "status", "project", "projectUrl", "repo", "prize"]) if (h[k] !== undefined) out[k] = h[k];
    // "ended" is the default on the site; only open and judging show a label.
    if (out.status === "ended") delete out.status;
    return out;
  });
}

/** Width and height of a PNG, JPEG or WebP image, or null. */
export function imageSize(buf) {
  if (buf.length > 24 && buf.readUInt32BE(0) === 0x89504e47) return { w: buf.readUInt32BE(16), h: buf.readUInt32BE(20) };
  if (buf.length > 4 && buf[0] === 0xff && buf[1] === 0xd8) {
    let i = 2;
    while (i + 9 < buf.length) {
      if (buf[i] !== 0xff) { i++; continue; }
      const m = buf[i + 1];
      if (m >= 0xc0 && m <= 0xcf && m !== 0xc4 && m !== 0xc8 && m !== 0xcc) return { w: buf.readUInt16BE(i + 7), h: buf.readUInt16BE(i + 5) };
      i += 2 + buf.readUInt16BE(i + 2);
    }
    return null;
  }
  if (buf.length > 30 && buf.toString("ascii", 0, 4) === "RIFF" && buf.toString("ascii", 8, 12) === "WEBP") {
    const kind = buf.toString("ascii", 12, 16);
    if (kind === "VP8X") return { w: 1 + buf.readUIntLE(24, 3), h: 1 + buf.readUIntLE(27, 3) };
    if (kind === "VP8 ") return { w: buf.readUInt16LE(26) & 0x3fff, h: buf.readUInt16LE(28) & 0x3fff };
    if (kind === "VP8L") { const b = buf.readUInt32LE(21); return { w: 1 + (b & 0x3fff), h: 1 + ((b >> 14) & 0x3fff) }; }
  }
  return null;
}

/** The newest published release of a repository that carries an .apk file, or null. */
export function apkRelease(releases) {
  for (const r of releases || []) {
    if (r.draft || r.prerelease) continue;
    const apk = (r.assets || []).find(a => /\.apk$/i.test(a.name));
    if (apk) return { url: r.html_url, version: r.tag_name, date: String(r.published_at || "").slice(0, 10), file: apk.name };
  }
  return null;
}

/** The text of the block between the sync marks. */
export function renderBlock(hackathons, synced) {
  const row = o => "    " + JSON.stringify(o);
  const ids = Object.keys(synced).sort();
  return [
    `${START}: written by scripts/sync-portfolio.mjs from content/devpost.json and GitHub releases. Edit content/devpost.json, not this block. */`,
    "  /* Devpost hackathons with a submitted project, newest first. */",
    "  hackathons: [",
    hackathons.map(row).join(",\n"),
    "  ],",
    "  /* Per repository: its Devpost page, its newest Android release and the app's phone screenshot. */",
    "  synced: {",
    ids.map(id => `    ${JSON.stringify(id)}: ${JSON.stringify(synced[id])}`).join(",\n"),
    "  }",
    `  ${END}`,
  ].join("\n");
}

/** data.js with the block between the sync marks replaced. */
export function replaceBlock(code, block) {
  const a = code.indexOf(START), b = code.indexOf(END);
  if (a < 0 || b < a) throw new Error("assets/data.js has no sync:start ... sync:end block");
  return code.slice(0, a) + block + code.slice(b + END.length);
}

/** llms.txt with its Hackathons line matching the list. */
export function llmsLine(text, hackathons) {
  const wins = hackathons.filter(h => h.prize);
  const award = wins.length ? `${wins.length} award${wins.length > 1 ? "s" : ""} (${wins.map(h => `${h.name}, ${h.prize.en}`).join("; ")})` : "no award yet";
  const line = `- [Hackathons](https://me.packetwraith.site/#hackathons): ${hackathons.length} Devpost hackathon projects, ${award}`;
  return text.replace(/^- \[Hackathons\]\(.*$/m, line);
}

/** What changed in the hackathon list, as lines for the summary. */
export function describe(before, after, devpost) {
  const lines = [];
  const key = h => h.url;
  const old = new Map((before || []).map(h => [key(h), h]));
  const now = new Map(after.map(h => [key(h), h]));
  for (const h of before || []) if (!now.has(key(h))) {
    const why = devpost.hackathons.some(x => x.url === h.url && !x.project) ? "no project submitted" : "not in content/devpost.json";
    lines.push(`- Removed **${h.name}** (${why})`);
  }
  for (const h of after) {
    const o = old.get(key(h));
    if (!o) { lines.push(`- Added **${h.name}**${h.project ? `: ${h.project}` : ""}`); continue; }
    const diffs = [];
    for (const k of ["status", "year", "project", "projectUrl", "prize"]) {
      const a = JSON.stringify(o[k]), b = JSON.stringify(h[k]);
      if (a !== b) diffs.push(`${k} ${a === undefined ? "(none)" : a} → ${b === undefined ? "(none)" : b}`);
    }
    if (diffs.length) lines.push(`- Updated **${h.name}**: ${diffs.join("; ")}`);
  }
  return lines;
}

/** The GitHub calls the sync needs, through fetch. */
export function githubClient(fetchFn = fetch, token = process.env.GH_TOKEN || process.env.GITHUB_TOKEN) {
  const headers = { Accept: "application/vnd.github+json", "User-Agent": "portfolio-sync" };
  if (token) headers.Authorization = `Bearer ${token}`;
  const json = async url => {
    const res = await fetchFn(url, { headers });
    if (res.status === 404) return null;
    if (!res.ok) throw new Error(`GitHub answered ${res.status} for ${url}`);
    return res.json();
  };
  return {
    releases: repo => json(`https://api.github.com/repos/${OWNER}/${repo}/releases?per_page=10`),
    contents: (repo, path) => json(`https://api.github.com/repos/${OWNER}/${repo}/contents/${path}`),
    download: async url => {
      const res = await fetchFn(url, { headers: { "User-Agent": "portfolio-sync" } });
      if (!res.ok) throw new Error(`Could not download ${url} (${res.status})`);
      return Buffer.from(await res.arrayBuffer());
    },
  };
}

/** The first phone screenshot of an app's repository: {name, url} or null. */
async function findScreenshot(github, repo, override) {
  if (override === "none") return null;
  if (override) {
    const file = await github.contents(repo, override);
    return file && file.download_url ? { name: file.name, url: file.download_url, page: file.html_url } : null;
  }
  const list = await github.contents(repo, SCREENSHOT_DIR);
  if (!Array.isArray(list)) return null;
  const first = list.filter(f => f.type === "file" && IMAGE.test(f.name)).sort((a, b) => a.name.localeCompare(b.name, "en", { numeric: true }))[0];
  return first ? { name: first.name, url: first.download_url, page: first.html_url } : null;
}

/**
 * Runs the sync in a checkout of the site.
 *
 * :param root: The repository root.
 * :param github: The GitHub client, or null to keep the Android details already on the site.
 * :return: {changed, summary}
 */
export async function sync({ root = ".", github = null, log = console.log } = {}) {
  const dataPath = join(root, "assets/data.js");
  const code = readFileSync(dataPath, "utf8");
  const site = readSite(code);
  const devpost = JSON.parse(readFileSync(join(root, "content/devpost.json"), "utf8"));
  const hackathons = submitted(devpost);
  const left = devpost.hackathons.filter(h => !h.project).map(h => h.name);
  const notes = [];
  const written = [];

  // Devpost project pages, by repository.
  const synced = {};
  for (const h of hackathons) if (h.repo && h.projectUrl) synced[h.repo] = { devpost: h.projectUrl };

  const cards = new Set((site.live || []).map(p => p.repo).filter(Boolean));
  if (!github) {
    for (const [id, s] of Object.entries(site.synced || {})) {
      const keep = {};
      for (const k of ["apk", "apkVersion", "apkDate", "shot"]) if (s[k] !== undefined) keep[k] = s[k];
      if (Object.keys(keep).length) synced[id] = { ...(synced[id] || {}), ...keep };
    }
    notes.push("- GitHub was skipped (--offline), so the Android app details were kept as they were.");
  } else {
    const repos = [...new Set([...site.repos.filter(r => !r.owner).map(r => r.id), ...cards])].sort();
    for (const repo of repos) {
      const rel = apkRelease(await github.releases(repo));
      if (!rel) continue;
      const entry = (synced[repo] = { ...(synced[repo] || {}), apk: rel.url, apkVersion: rel.version, apkDate: rel.date });
      log(`${repo}: Android release ${rel.version} (${rel.file})`);
      if (!cards.has(repo)) continue;
      const shot = await findScreenshot(github, repo, (devpost.screenshots || {})[repo]);
      if (!shot) {
        notes.push(`- ${repo}: no phone screenshot found in its repository, so its card keeps its current picture.`);
        continue;
      }
      const ext = shot.name.match(IMAGE)[1].toLowerCase().replace("jpeg", "jpg");
      const rel_path = `assets/shots/${repo}-android.${ext}`;
      const buf = await github.download(shot.url);
      const size = imageSize(buf);
      if (!size) throw new Error(`${shot.url} is not a PNG, JPEG or WebP image`);
      const abs = join(root, rel_path);
      if (!existsSync(abs) || !readFileSync(abs).equals(buf)) { writeFileSync(abs, buf); written.push(rel_path); }
      for (const f of readdirSync(join(root, "assets/shots"))) {
        if (f.startsWith(`${repo}-android.`) && `assets/shots/${f}` !== rel_path) unlinkSync(join(root, "assets/shots", f));
      }
      entry.shot = { src: rel_path, w: size.w, h: size.h, from: shot.page };
    }
  }

  const next = replaceBlock(code, renderBlock(hackathons, synced));
  const changes = describe(site.hackathons, hackathons, devpost);
  const before = JSON.stringify(site.synced || {});
  const after = JSON.stringify(readSite(next).synced);
  const llmsPath = join(root, "llms.txt");
  const llms = existsSync(llmsPath) ? readFileSync(llmsPath, "utf8") : null;
  const llmsNext = llms === null ? null : llmsLine(llms, hackathons);
  const changed = next !== code || written.length > 0 || llmsNext !== llms;
  if (next !== code) writeFileSync(dataPath, next);
  if (llmsNext !== llms) writeFileSync(llmsPath, llmsNext);

  const apps = Object.entries(synced).filter(([, s]) => s.apk);
  const parts = [
    "Brings the portfolio's hackathons and Android apps up to date, from `content/devpost.json` and the GitHub releases of the projects on the site.",
    `**Hackathons shown:** ${hackathons.length} with a submitted project.` +
      (left.length ? `\n**Left off (no project submitted):** ${left.join(", ")}.` : ""),
    changes.length ? "### Hackathon changes\n\n" + changes.join("\n") : "No change to the hackathons.",
    apps.length ? "### Android apps\n\n" + apps.map(([id, s]) => `- ${id}: [${s.apkVersion}](${s.apk})${s.shot ? `, card picture \`${s.shot.src}\`` : ""}`).join("\n") : "No Android releases found.",
    before !== after ? "The Android app details changed since the last sync." : null,
    written.length ? `New or changed screenshots: ${written.map(f => "`" + f + "`").join(", ")}.` : null,
    notes.length ? notes.join("\n") : null,
  ];
  const summary = parts.filter(Boolean).join("\n\n");
  return { changed, summary };
}

if (import.meta.url === pathToFileURL(process.argv[1] || "").href) {
  const offline = process.argv.includes("--offline");
  const { changed, summary } = await sync({ github: offline ? null : githubClient() });
  writeFileSync("sync-summary.md", summary + "\n");
  writeFileSync("sync-result", changed ? "changed\n" : "none\n");
  console.log(changed ? "The site changed. Summary in sync-summary.md." : "The site is up to date.");
}
