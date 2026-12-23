// partners.js - partners a page adds to its assistant with one option, instead of editing
// the network file and the manifest.
//
//   partners: [{ name: "DeepWiki", mcp: "https://mcp.deepwiki.com/mcp",
//                use: "questions about this project's code" }]
//
// Each partner is an MCP server (`mcp`) or another site's agent network (`network`). The
// front agent gets it as a tool and a line on when to use it, the manifest allows its
// origin, and the consent card and "Agents working for you" show its name. A partner is
// still contacted only after the visitor says yes on the consent card.

const LOOPBACK = new Set(["localhost", "127.0.0.1", "[::1]", "::1"]);

/**
 * Check the partners a page gave, and keep those that can be used.
 *
 * :param list: [{name, mcp | network, use}], or a JSON string of it (the element's attribute).
 * :return: {partners: [{name, kind, url, use, origin}], problems: [text]}.
 */
export function normalizePartners(list) {
  const problems = [];
  let raw = list;
  if (typeof raw === "string") {
    try { raw = JSON.parse(raw); } catch { return { partners: [], problems: ["partners is not valid JSON."] }; }
  }
  if (!raw) return { partners: [], problems };
  if (!Array.isArray(raw)) return { partners: [], problems: ["partners must be a list."] };
  const partners = [];
  const seen = new Set();
  for (const p of raw) {
    const name = String(p?.name || "").trim().slice(0, 60);
    const kind = p?.mcp ? "mcp" : p?.network ? "network" : "";
    const address = String(p?.mcp || p?.network || "").trim();
    if (!name || !kind) { problems.push(`A partner needs a name and an mcp or network address: ${JSON.stringify(p)}`); continue; }
    let url;
    try { url = new URL(address); } catch { problems.push(`${name}: "${address}" is not an address.`); continue; }
    if (url.protocol !== "https:" && !(url.protocol === "http:" && LOOPBACK.has(url.hostname))) {
      problems.push(`${name}: a partner's address must use https (or http on localhost).`);
      continue;
    }
    if (url.username || url.password || /[?&](api[_-]?key|key|token|access_token)=/i.test(url.search)) {
      problems.push(`${name}: put no key in a partner's address; anyone can read the page.`);
      continue;
    }
    const href = url.href.replace(/\/+$/, "");
    if (seen.has(href)) continue;
    seen.add(href);
    partners.push({ name, kind, url: href, use: String(p?.use || "").trim().slice(0, 200), origin: url.origin });
  }
  return { partners, problems };
}

/**
 * Add partners to the top network's config and manifest, before the network is compiled.
 * The config and manifest are changed in place.
 *
 * :param config: The parsed network file, with `tools`.
 * :param manifest: The site's agent-manifest.json.
 * :param partners: normalizePartners(...).partners.
 * :param frontName: The front agent's name.
 */
export function applyPartners(config, manifest, partners, frontName) {
  const added = [];
  if (!partners?.length) return added;
  const front = (config.tools || []).find((t) => t?.name === frontName);
  if (!front) return added;
  front.tools = Array.isArray(front.tools) ? front.tools : [];
  config.link_labels = { ...(config.link_labels || {}) };
  config.link_roles = { ...(config.link_roles || {}) };
  const allowed = new Set(manifest.allowed_peers || []);
  for (const p of partners) {
    const already = front.tools.some((t) => refUrl(t) === p.url);
    if (!already) { front.tools.push(partnerRef(p)); added.push(p.url); }
    config.link_labels[p.url] = p.name;
    if (p.use) config.link_roles[p.url] = p.use;
    allowed.add(p.origin);
  }
  manifest.allowed_peers = [...allowed];
  return added;
}

/** The tool reference for a partner: an object is an MCP server, a URL another site's network. */
export function partnerRef(p) {
  return p.kind === "mcp" ? { url: p.url } : p.url;
}

/** A tool reference's address, without a trailing slash, or "" for a local tool. */
export function refUrl(ref) {
  const raw = typeof ref === "string" ? ref : ref?.url;
  return /^https?:/i.test(raw || "") ? String(raw).replace(/\/+$/, "") : "";
}

/**
 * The line the front agent reads each turn on the partners it may ask now.
 *
 * :param partners: normalizePartners(...).partners, the ones that are on.
 * :return: Text for the front agent's instructions, or "".
 */
export function partnerNote(partners) {
  if (!partners?.length) return "";
  const lines = partners.map((p) => `- ${p.name}${p.use ? `: ${p.use}` : ""}.`);
  return `Partners you may ask (the visitor approves each contact first):\n${lines.join("\n")}`;
}

/**
 * The visitor's own preferences, as lines for the front agent.
 *
 * :param prefs: {length: "concise" | "detailed" | "", links: true | false | undefined}.
 * :return: Text, or "" when the visitor chose nothing.
 */
export function preferenceNote(prefs = {}) {
  const lines = [];
  if (prefs.length === "concise") lines.push("Keep answers short: a few sentences, the answer first.");
  else if (prefs.length === "detailed") lines.push("Give detailed answers, with the steps and the reasons.");
  if (prefs.links === true) lines.push("Under each answer, list links to the pages of this site that it rests on.");
  else if (prefs.links === false) lines.push("Do not list links to pages under your answers.");
  return lines.length ? `The visitor's preferences:\n${lines.map((l) => `- ${l}`).join("\n")}` : "";
}

/** The name a page gave a partner at this address, else "". */
export function partnerLabel(network, url) {
  const href = String(url || "").replace(/\/+$/, "");
  return network?.linkLabels?.[href] || "";
}
