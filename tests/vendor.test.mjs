// Checks that the npm packages copied into assets/vendor/ (page-side-agent and
// connect-llm-provider) match .github/js-dependencies.json, that the import map in
// index.html finds them, and that a new version needs no change outside those files.
// Run: node --test "tests/*.test.mjs"
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { cpSync, existsSync, mkdtempSync, readdirSync, readFileSync, rmSync, statSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import test from "node:test";

const ROOT = new URL("../", import.meta.url);
const read = (path) => readFileSync(new URL(path, ROOT), "utf8");
const DEPS = JSON.parse(read(".github/js-dependencies.json"));
const PAGE = read("index.html");

/**
 * The import map in index.html.
 *
 * :return: Its "imports", by specifier.
 */
function importMap() {
  const match = PAGE.match(/<script type="importmap">([\s\S]*?)<\/script>/);
  assert.ok(match, "index.html has no import map.");
  return JSON.parse(match[1]).imports;
}

/**
 * Tell whether a version is in a caret or exact range, the only kinds the packages use.
 *
 * :param version: Like "0.5.0".
 * :param range: Like "^0.5.0" or "0.5.0".
 * :return: True when the version satisfies the range.
 */
function satisfies(version, range) {
  const parts = (v) => v.split("-")[0].split(".").map(Number);
  if (!range.startsWith("^")) return version === range;
  const [v, r] = [parts(version), parts(range.slice(1))];
  // ^0.5.0 allows 0.5.x, ^1.2.0 allows 1.x; never below the range's own version.
  const fixed = r[0] > 0 ? 1 : r[1] > 0 ? 2 : 3;
  for (let i = 0; i < fixed; i++) if (v[i] !== r[i]) return false;
  for (let i = 0; i < 3; i++) if (v[i] !== r[i]) return v[i] > r[i];
  return true;
}

/** Every file under a folder, as paths relative to the repository. */
function filesUnder(dir) {
  const out = [];
  for (const name of readdirSync(new URL(dir, ROOT))) {
    const rel = `${dir}${name}`;
    if (statSync(new URL(rel, ROOT)).isDirectory()) out.push(...filesUnder(`${rel}/`));
    else out.push(rel);
  }
  return out;
}

test("each listed package is copied once, at the listed version", () => {
  const folders = readdirSync(new URL("assets/vendor/", ROOT));
  for (const [name, version] of Object.entries(DEPS)) {
    const pkg = JSON.parse(read(`assets/vendor/${name}@${version}/package.json`));
    assert.equal(pkg.name, name);
    assert.equal(pkg.version, version, `assets/vendor/${name}@${version} holds ${pkg.version}.`);
    assert.deepEqual(folders.filter((f) => f.startsWith(`${name}@`)), [`${name}@${version}`], `Old copies of ${name} are left in assets/vendor/.`);
  }
});

test("the listed versions accept each other", () => {
  for (const [name, version] of Object.entries(DEPS)) {
    const pkg = JSON.parse(read(`assets/vendor/${name}@${version}/package.json`));
    for (const [dep, range] of Object.entries(pkg.dependencies || {})) {
      assert.ok(Object.hasOwn(DEPS, dep), `${name} needs ${dep}, which is not in .github/js-dependencies.json.`);
      assert.ok(satisfies(DEPS[dep], range), `${name} ${version} asks for ${dep} ${range}, but ${DEPS[dep]} is listed.`);
    }
  }
  assert.equal(satisfies("0.5.3", "^0.5.0"), true);
  assert.equal(satisfies("0.6.0", "^0.5.0"), false);
  assert.equal(satisfies("0.4.9", "^0.5.0"), false);
});

test("the import map is up to date and every entry exists", () => {
  // stamp-cache.py writes the map from the listed versions: run it on a copy and compare.
  const fresh = execFileSync("python3", ["-B", "-c", `
import importlib.util, json, pathlib, sys
spec = importlib.util.spec_from_file_location("stamp", "scripts/stamp-cache.py")
mod = importlib.util.module_from_spec(spec); spec.loader.exec_module(mod)
print(json.dumps(mod.vendor_imports(pathlib.Path("."))))
`], { cwd: ROOT, encoding: "utf8" });
  const map = importMap();
  for (const [spec, target] of Object.entries(JSON.parse(fresh))) {
    assert.equal(map[spec], target, `index.html maps ${spec} to ${map[spec]}: run python3 scripts/stamp-cache.py .`);
  }
  for (const [spec, target] of Object.entries(map)) {
    const path = target.replace(/^\.\//, "").replace(/\?v=[0-9a-f]+$/, "");
    assert.ok(existsSync(new URL(path, ROOT)), `The import map points ${spec} at ${path}, which is missing.`);
  }
  assert.ok(map["connect-llm-provider"], "page-side-agent imports connect-llm-provider by name, so the map needs it.");
  assert.ok(map["page-side-agent/element"]);
});

test("every bare import in the copied packages is in the import map", () => {
  const map = importMap();
  const known = (spec) => Object.hasOwn(map, spec) || Object.keys(map).some((k) => k.endsWith("/") && spec.startsWith(k));
  for (const [name, version] of Object.entries(DEPS)) {
    for (const file of filesUnder(`assets/vendor/${name}@${version}/src/`)) {
      // Not loaded by this page: the React and Vue adapters (they import their framework),
      // and the LangChain runner's source (langchain-runner.mjs). The browser loads its
      // prebuilt bundle instead, which imports nothing by name but quotes "from 'undici'"
      // in its error messages.
      if (!/\.m?js$/.test(file) || /\/(react|vue)\.js$|\/langchain-runner\.mjs$|\/generated\/agent-runner\.bundle\.js$/.test(file)) continue;
      const text = read(file);
      for (const [, spec] of text.matchAll(/(?:^|[\s;])(?:import|export)\s[^'"`;]*?from\s*["']([^"'./][^"']*)["']|import\(\s*["']([^"'./][^"']*)["']\s*\)/gm)) {
        if (!spec || spec.startsWith("node:")) continue;
        assert.ok(known(spec), `${file} imports "${spec}", which the import map does not map.`);
      }
    }
  }
});

test("no file outside the copies names a package version, so a new one changes one line", () => {
  const skip = (file) => file.startsWith("assets/vendor/") || file === "index.html";
  const files = ["site.js", "_headers", "README.md", "ARCHITECTURE.md", ...filesUnder("assets/"), ...filesUnder("tests/")].filter((f) => !skip(f));
  for (const file of files) {
    const text = read(file);
    for (const name of Object.keys(DEPS)) {
      // A versioned folder, like page-side-agent@<version>/. A bare example such as
      // "page-side-agent@0.2.7" in the README is fine.
      assert.ok(!new RegExp(`${name}@\\d[^\\s/\`'"]*/`).test(text), `${file} names the folder of a version of ${name}: import it by name instead.`);
    }
  }
  // index.html names the versions only in the import map, which stamp-cache.py writes.
  const outsideMap = PAGE.replace(/<script type="importmap">[\s\S]*?<\/script>/, "");
  for (const name of Object.keys(DEPS)) assert.ok(!outsideMap.includes(`${name}@`), `index.html names a version of ${name} outside the import map.`);
  // The check itself finds a versioned folder.
  assert.ok(new RegExp(`page-side-agent@\\d[^\\s/\`'"]*/`).test(["./assets/vendor/page-side-agent", "0.2.6/src/element.js"].join("@")));
});

test("the Ask section holds the panel, and its button opens it", () => {
  const element = PAGE.match(/<page-side-agent\b[^>]*>/);
  assert.ok(element, "index.html has no <page-side-agent> element.");
  const attr = (name) => element[0].match(new RegExp(`\\s${name}="([^"]*)"`))?.[1];
  assert.equal(attr("id"), "concierge");
  assert.equal(attr("agent-base"), "./");
  assert.ok(PAGE.includes(`id="${attr("opener").slice(1)}"`), "The panel's opener is not on the page.");
  assert.ok(existsSync(new URL("agent-manifest.json", ROOT)), "agent-base has no agent-manifest.json.");
  const section = PAGE.slice(PAGE.indexOf('id="assistant"'), PAGE.indexOf('id="contact"'));
  assert.ok(section.includes("<page-side-agent"), "The panel is not in the Ask section.");
  assert.ok(!PAGE.includes('id="agent-app"'), "The old inline chat is still on the page.");
});

test("the header's icon opens the panel, and the section's button does too", () => {
  const element = PAGE.match(/<page-side-agent\b[^>]*>/)[0];
  const opener = element.match(/\sopener="#([^"]*)"/)[1];
  const header = PAGE.slice(PAGE.indexOf("<header"), PAGE.indexOf("</header>"));
  assert.ok(header.includes(`id="${opener}"`), "The panel's opener is not in the header.");
  assert.match(header, new RegExp(`id="${opener}"[^>]*data-i18n-aria="ask.launch"[^>]*aria-label="[^"]+"`), "The header icon has no label.");
  const i18n = readFileSync(new URL("assets/i18n.js", ROOT), "utf8");
  assert.equal(i18n.match(/"ask\.launch":/g)?.length, 4, "ask.launch is not in all four languages.");
  // The section's button is not the element's opener, so site.js wires it to the same panel.
  const site = readFileSync(new URL("site.js", ROOT), "utf8");
  assert.ok(PAGE.includes('id="ask-open"'));
  assert.match(site, /OPEN_BUTTONS = "#ask-open"/);
  assert.match(site, /bindOpenButtons\(element\)/);
  assert.match(site, /element\.toggle\(\)/);
});

test("stamping a deploy folder with no .github/ still maps the packages", () => {
  // Both deploy workflows copy the site into dist/ (without .github/) and stamp it there.
  const dist = mkdtempSync(join(tmpdir(), "dist-"));
  try {
    cpSync(fileURLToPath(new URL("index.html", ROOT)), join(dist, "index.html"));
    cpSync(fileURLToPath(new URL("assets/", ROOT)), join(dist, "assets"), { recursive: true });
    execFileSync("python3", ["-B", fileURLToPath(new URL("scripts/stamp-cache.py", ROOT)), dist], { encoding: "utf8" });
    const map = JSON.parse(readFileSync(join(dist, "index.html"), "utf8").match(/<script type="importmap">([\s\S]*?)<\/script>/)[1]).imports;
    for (const name of Object.keys(DEPS)) assert.ok(map[name] || map[`${name}/element`], `The deployed import map has no ${name}.`);
    assert.ok(map["page-side-agent/element"]);
  } finally {
    rmSync(dist, { recursive: true, force: true });
  }
});
