// history.js — multi-conversation history store, date grouping, search, and Markdown export
// for page-side-agent's split history sidebar and Export & Share dialog.

const DAY_MS = 24 * 60 * 60 * 1000;

function startOfDay(ts) {
  const d = new Date(ts);
  d.setHours(0, 0, 0, 0);
  return d.getTime();
}

/** Format a chat timestamp compactly (e.g. "2:14 PM", "Yesterday", "Dec 18"). */
export function formatChatTime(ts, now = Date.now()) {
  const d = new Date(ts || now);
  const today = startOfDay(now);
  const day = startOfDay(d.getTime());
  if (day >= today) {
    return d.toLocaleTimeString([], { hour: "numeric", minute: "2-digit" });
  }
  if (day >= today - DAY_MS) return "Yesterday";
  return d.toLocaleDateString([], { month: "short", day: "numeric" });
}

/**
 * Bucket chats into "Today", "Yesterday", "Previous 7 days", and "Older".
 *
 * :param chats: Array of chat records with `updatedAt`.
 * :param now: Reference epoch ms (defaults to Date.now()).
 * :return: Non-empty [{ label, items }] groups sorted newest-first.
 */
export function groupChats(chats = [], now = Date.now()) {
  const today = startOfDay(now);
  const yesterday = today - DAY_MS;
  const week = today - 7 * DAY_MS;
  const buckets = {
    Today: [],
    Yesterday: [],
    "Previous 7 days": [],
    Older: [],
  };
  const sorted = [...chats].sort((a, b) => (b.updatedAt || 0) - (a.updatedAt || 0));
  for (const chat of sorted) {
    const t = chat.updatedAt || 0;
    const item = { ...chat, timeLabel: formatChatTime(t, now) };
    if (t >= today) buckets.Today.push(item);
    else if (t >= yesterday) buckets.Yesterday.push(item);
    else if (t >= week) buckets["Previous 7 days"].push(item);
    else buckets.Older.push(item);
  }
  return Object.entries(buckets)
    .filter(([, items]) => items.length > 0)
    .map(([label, items]) => ({ label, items }));
}

/**
 * Format one or more chats into clean Markdown for copying or downloading.
 *
 * :param chats: Array of { title, updatedAt, messages: [{ role, text, at }] }.
 * :return: Markdown string.
 */
export function formatChatMarkdown(chats = []) {
  return chats.map((chat) => {
    const lines = [`# ${chat.title || "Untitled chat"}`];
    if (chat.updatedAt) {
      lines.push("", `*Updated ${new Date(chat.updatedAt).toLocaleString()}*`);
    }
    for (const msg of chat.messages || []) {
      const who = msg.role === "user" ? "You" : "Assistant";
      lines.push("", `## ${who}`, "", String(msg.text || ""));
    }
    return lines.join("\n");
  }).join("\n\n---\n\n");
}

function makeId() {
  return `c_${Date.now().toString(36)}_${Math.random().toString(36).slice(2, 7)}`;
}

/** Truncate a question into a short readable chat title. */
function titleFromQuestion(text) {
  const clean = String(text || "").replace(/\s+/g, " ").trim();
  if (!clean) return "New chat";
  return clean.length > 48 ? `${clean.slice(0, 47).trimEnd()}…` : clean;
}

/**
 * Browser-local store for multiple conversations.
 * Gracefully degrades to in-memory storage when localStorage is unavailable.
 */
export class ChatHistoryStore {
  constructor(storageKey = "psa", storage = null) {
    this.key = `${storageKey}:chats`;
    this.storage = storage;
    this._memory = { activeId: null, chats: [] };
  }

  _store() {
    if (this.storage) return this.storage;
    try { return typeof localStorage !== "undefined" ? localStorage : null; } catch { return null; }
  }

  _read() {
    const store = this._store();
    if (!store) return this._memory;
    try {
      const raw = store.getItem(this.key);
      if (!raw) return { activeId: null, chats: [] };
      const parsed = JSON.parse(raw);
      if (!parsed || !Array.isArray(parsed.chats)) return { activeId: null, chats: [] };
      return { activeId: parsed.activeId || null, chats: parsed.chats };
    } catch {
      return { activeId: null, chats: [] };
    }
  }

  _write(data) {
    this._memory = data;
    const store = this._store();
    if (!store) return;
    try { store.setItem(this.key, JSON.stringify(data)); } catch { /* quota / private mode */ }
  }

  /** Return all chats matching an optional search query, newest first. */
  list(query = "") {
    const data = this._read();
    const q = String(query || "").trim().toLowerCase();
    const sorted = [...data.chats].sort((a, b) => (b.updatedAt || 0) - (a.updatedAt || 0));
    if (!q) return sorted;
    return sorted.filter((c) => {
      if (String(c.title || "").toLowerCase().includes(q)) return true;
      if (String(c.preview || "").toLowerCase().includes(q)) return true;
      return (c.messages || []).some((m) => String(m.text || "").toLowerCase().includes(q));
    });
  }

  /** Return one chat by id, or null. */
  get(id) {
    return this._read().chats.find((c) => c.id === id) || null;
  }

  /** Return the active chat id, or null. */
  activeId() {
    const data = this._read();
    if (data.activeId && data.chats.some((c) => c.id === data.activeId)) return data.activeId;
    return data.chats[0]?.id || null;
  }

  /** Set the active chat id. */
  setActive(id) {
    const data = this._read();
    data.activeId = id || null;
    this._write(data);
    return data.activeId;
  }

  /** Create a new chat record and make it active. */
  create(title = "New chat", now = Date.now()) {
    const data = this._read();
    const chat = {
      id: makeId(),
      title,
      preview: "",
      createdAt: now,
      updatedAt: now,
      messages: [],
    };
    data.chats.unshift(chat);
    data.activeId = chat.id;
    this._write(data);
    return chat;
  }

  /** Append a completed turn (question + reply) to the active chat, creating one if needed. */
  recordTurn({ question = "", reply = "", error = "", at = Date.now() } = {}) {
    const data = this._read();
    let chat = data.chats.find((c) => c.id === data.activeId) || null;
    if (!chat) {
      chat = {
        id: makeId(),
        title: titleFromQuestion(question),
        preview: "",
        createdAt: at,
        updatedAt: at,
        messages: [],
      };
      data.chats.unshift(chat);
      data.activeId = chat.id;
    } else if (!chat.messages.length && (!chat.title || chat.title === "New chat")) {
      chat.title = titleFromQuestion(question);
    }
    const q = String(question || "").trim();
    const r = String(reply || error || "").trim();
    if (q) chat.messages.push({ role: "user", text: q, at });
    if (r) chat.messages.push({ role: "assistant", text: r, at });
    chat.preview = (r || q).replace(/\s+/g, " ").slice(0, 96);
    chat.updatedAt = at;
    this._write(data);
    return chat;
  }

  /** Rename one chat by id. */
  rename(id, title) {
    const clean = String(title || "").trim();
    if (!clean) return null;
    const data = this._read();
    const chat = data.chats.find((c) => c.id === id);
    if (!chat) return null;
    chat.title = clean.slice(0, 80);
    this._write(data);
    return chat;
  }

  /** Remove one or more chats by id. Returns the number removed. */
  remove(ids = []) {
    const drop = new Set(ids);
    const data = this._read();
    const before = data.chats.length;
    data.chats = data.chats.filter((c) => !drop.has(c.id));
    if (drop.has(data.activeId)) data.activeId = data.chats[0]?.id || null;
    this._write(data);
    return before - data.chats.length;
  }

  /** Remove every chat. Returns the number removed. */
  clear() {
    const data = this._read();
    const count = data.chats.length;
    this._write({ activeId: null, chats: [] });
    return count;
  }
}
