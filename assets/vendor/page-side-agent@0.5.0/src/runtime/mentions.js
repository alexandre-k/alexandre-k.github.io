// mentions.js — @agent handle generation, autocomplete matching, and prompt parsing.
//
// Lets visitors explicitly pick which agent handles a message by typing "@handle"
// (e.g. "@deepwiki" or "@demo-page"). When no agent is mentioned, the runtime answers
// directly with the connected LLM instead of invoking an agent or its tools.

/**
 * Normalize a display name into a lowercase @handle slug.
 *
 * :param label: Display name such as "DeepWiki" or "Demo page".
 * :return: Slug such as "deepwiki" or "demo-page".
 */
export function agentHandle(label) {
  return String(label || "")
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, "-")
    .replace(/^-+|-+$/g, "");
}

/**
 * Build mentionable agent entries with unique handles.
 *
 * :param entries: [{ host, label, role, kind }].
 * :return: [{ host, label, role, kind, handle }].
 */
export function buildMentionAgents(entries = []) {
  const seen = new Map();
  const out = [];
  for (const entry of entries) {
    const base = agentHandle(entry?.label || entry?.host) || "agent";
    const count = (seen.get(base) || 0) + 1;
    seen.set(base, count);
    const handle = count === 1 ? base : `${base}-${count}`;
    out.push({
      host: entry?.host || "",
      label: entry?.label || handle,
      role: entry?.role || "",
      kind: entry?.kind || "remote",
      handle,
    });
  }
  return out;
}

/**
 * Find an active @query immediately before the cursor in an input value.
 *
 * :param value: Full input string.
 * :param cursorPos: Caret offset (defaults to value.length).
 * :return: { start, end, query } where start is the index of "@", or null.
 */
export function findActiveMentionQuery(value, cursorPos = String(value || "").length) {
  const text = String(value || "");
  const end = Math.max(0, Math.min(text.length, Number.isFinite(cursorPos) ? cursorPos : text.length));
  const before = text.slice(0, end);
  const match = /(^|[\s([{"'])@([a-z0-9_-]*)$/i.exec(before);
  if (!match) return null;
  const query = match[2] || "";
  const start = end - query.length - 1;
  return { start, end, query };
}

/**
 * Filter agents for the @ autocomplete menu: prefix matches first, then substring matches.
 *
 * :param agents: Output of buildMentionAgents().
 * :param query: Characters typed after "@".
 * :return: Ordered matching agents.
 */
export function filterMentionCandidates(agents = [], query = "") {
  const q = String(query || "").toLowerCase();
  if (!q) return [...agents];
  const prefix = [];
  const contains = [];
  for (const agent of agents) {
    const handle = String(agent.handle || "").toLowerCase();
    const label = String(agent.label || "").toLowerCase();
    if (handle.startsWith(q) || label.startsWith(q)) prefix.push(agent);
    else if (handle.includes(q) || label.includes(q)) contains.push(agent);
  }
  return [...prefix, ...contains];
}

/**
 * Match explicit @handle mentions inside a chat message.
 * Emails such as me@example.org are ignored because "@" must be at the start or
 * preceded by a non-word character.
 *
 * :param text: Raw chat message text.
 * :param agents: Output of buildMentionAgents().
 * :return: { matched: [...agents], strippedText: string }.
 */
export function parseAgentMentions(text, agents = []) {
  const raw = String(text || "");
  const byHandle = new Map(agents.map((a) => [String(a.handle || "").toLowerCase(), a]));
  const matched = [];
  const seen = new Set();
  const stripped = raw.replace(/(^|[^\w])@([a-z0-9][a-z0-9_-]*)/gi, (full, pre, handle) => {
    const hit = byHandle.get(String(handle).toLowerCase());
    if (!hit) return full;
    if (!seen.has(hit.handle)) {
      seen.add(hit.handle);
      matched.push(hit);
    }
    return pre;
  });
  const strippedText = stripped.replace(/[ \t]{2,}/g, " ").trim();
  return {
    matched,
    strippedText: strippedText || raw.trim(),
  };
}
