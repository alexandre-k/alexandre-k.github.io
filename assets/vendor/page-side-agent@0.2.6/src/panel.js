// panel.js: the side panel's shell, without the assistant inside it.
//
// Matches the design/stitch_ai_side_panel_history/ layout: a calm, cobalt-accented
// resizable panel on the right (320px up to the whole window) with a 280px conversation
// history column when >= 720px wide (and a toggleable drawer below 720px), search,
// multi-select mode, Export & Share dialog, Delete confirmation dialog, and the
// "Assistant settings" + "How your assistant works" sheet.

import { ChatHistoryStore, formatChatMarkdown, groupChats } from "./history.js";

export const DRAWER_MIN = 320;
// No upper limit of its own: the visitor may make the panel as wide as the window.
export const DRAWER_MAX = Infinity;
export const SHEET_MIN = 35;
export const SHEET_MAX = 92;

/** The panel's words, in plain English. Pass `labels` to change or translate any of them. */
export const LABELS = {
  title: "Ask this page",
  subtitle: "Ask a question about this page in plain words.",
  close: "Close",
  beside: "Beside page",
  settings: "Assistant settings",
  settingsNote: "Choose your AI helper.",
  done: "Done",
  resize: "Resize the panel",
  resizeV: "Resize the panel",
  dragV: "Drag up or down",
  dragH: "Drag the left edge to resize.",
  advanced: "Advanced & developer tools",
  howItWorks: "How your assistant works",
  answersWith: "Answers with",
  change: "Change",
  modelUnset: "No AI chosen yet",
  instructions: "View instructions",
  clearAll: "Clear all chats",
  clearAllConfirm: "Forget every chat kept in this browser?",
  cleared: "Cleared {n} chats.",
  devWhy: "Developer view shows the technical steps: the model, partner sites contacted, each action, and confirmations.",
  privacy: "With your own AI provider, your messages and this page's data go to that provider. Your key stays in this browser.",
  connecting: "Connecting the assistant…",
  failed: "Connect an LLM provider in Assistant settings to get started.",
  working: "Working…",
  needModel: "Choose an AI in settings to start.",
  modelErr: "The AI did not answer. Check its settings.",
  ready: "Ready.",
  placeholder: "Ask anything, or type @ for an agent",
  // History, Select mode & Export & Share
  chats: "Chats",
  newChat: "New chat",
  searchChats: "Search chats",
  select: "Select",
  selectAll: "Select all",
  selectedCount: "{n} selected",
  exportBtn: "Export",
  deleteBtn: "Delete",
  cancel: "Cancel",
  emptyHistory: "No chats yet. Start a conversation about this page.",
  emptySearch: "No chats match your search.",
  clearSearch: "Clear search",
  exportTitle: "Export & share",
  exportSub: "Save to any wiki or note-taking app, or copy as Markdown.",
  exportTabWiki: "Export to wiki / notes",
  exportTabMd: "Share & Markdown",
  exportAppLabel: "Wiki or notes app",
  exportDestLabel: "Destination",
  exportOnePage: "One page per chat",
  copyMarkdown: "Copy Markdown",
  downloadMarkdown: "Download .md",
  downloadAllMarkdown: "Export all (.md)",
  copiedMarkdown: "Copied Markdown to clipboard.",
  exportedToast: "Exported {n} {chats} to {app}.",
  deletedToast: "Deleted {n} {chats}.",
  deleteConfirmTitle: "Delete {n} {chats}?",
  deleteConfirmBody: "They are removed from this browser and can't be recovered.",
  openHistory: "Open conversation history",
  backToChat: "Back to conversation",
  exportActive: "Export this chat",
  // Preferences and partner sites
  preferences: "Preferences",
  answerLength: "Answer length",
  answerLengthNote: "How detailed replies should be",
  concise: "Concise",
  detailed: "Detailed",
  pageLinks: "Show page links in answers",
  pageLinksNote: "Adds links to this site's pages under each reply",
  partners: "Partner sites",
  partnersNote: "Sites this assistant may ask when a question needs them. It asks you before each contact.",
  partnersNone: "No partner sites on",
  partnersOne: "1 partner site on",
  partnersMany: "{n} partner sites on",
  partnersEmpty: "No partner sites yet.",
  addTitle: "Connect another partner site",
  partnerName: "Site name",
  partnerNamePh: "Status Page",
  partnerUse: "One-line role",
  partnerUsePh: "Checks whether the service is up",
  partnerUrl: "Its tool server's address (MCP)",
  partnerUrlPh: "https://example.com/mcp",
  addPartner: "Add partner",
  removePartner: "Remove",
  partnerAdded: "{name} is added and on.",
  partnerRemoved: "{name} is removed.",
  fromSite: "Added by this site",
  fromYou: "Added by you",
};

const ICONS = {
  sliders: '<svg viewBox="0 0 24 24" width="20" height="20" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><line x1="4" y1="6" x2="20" y2="6"/><line x1="4" y1="12" x2="20" y2="12"/><line x1="4" y1="18" x2="20" y2="18"/><circle cx="9" cy="6" r="2" fill="var(--psa-s2, #fff)"/><circle cx="15" cy="12" r="2" fill="var(--psa-s2, #fff)"/><circle cx="8" cy="18" r="2" fill="var(--psa-s2, #fff)"/></svg>',
  menu: '<svg viewBox="0 0 24 24" width="20" height="20" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><line x1="4" y1="7" x2="20" y2="7"/><line x1="4" y1="12" x2="20" y2="12"/><line x1="4" y1="17" x2="20" y2="17"/></svg>',
  back: '<svg viewBox="0 0 24 24" width="20" height="20" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M19 12H5"/><path d="M12 19l-7-7 7-7"/></svg>',
  plus: '<svg viewBox="0 0 24 24" width="18" height="18" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><line x1="12" y1="5" x2="12" y2="19"/><line x1="5" y1="12" x2="19" y2="12"/></svg>',
  search: '<svg viewBox="0 0 24 24" width="17" height="17" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><circle cx="11" cy="11" r="7"/><line x1="20" y1="20" x2="16.2" y2="16.2"/></svg>',
  share: '<svg viewBox="0 0 24 24" width="19" height="19" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M12 3v12"/><path d="M7 8l5-5 5 5"/><path d="M5 14v5a2 2 0 0 0 2 2h10a2 2 0 0 0 2-2v-5"/></svg>',
  close: '<svg viewBox="0 0 24 24" width="19" height="19" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><line x1="6" y1="6" x2="18" y2="18"/><line x1="18" y1="6" x2="6" y2="18"/></svg>',
  dock: '<svg viewBox="0 0 24 24" width="19" height="19" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><rect x="3" y="4" width="18" height="16" rx="2"/><line x1="15" y1="4" x2="15" y2="20"/><rect class="psa-dock-fill" x="15" y="4" width="6" height="16" rx="1" fill="currentColor" fill-opacity="0.18" stroke="none"/></svg>',
  doc: '<svg viewBox="0 0 20 20" width="16" height="16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"><path d="M5 2.5h6.5L15 6v11.5a1 1 0 0 1-1 1H5a1 1 0 0 1-1-1v-14a1 1 0 0 1 1-1z"/><line x1="7" y1="9.5" x2="12.5" y2="9.5"/><line x1="7" y1="12.5" x2="12.5" y2="12.5"/><line x1="7" y1="15.5" x2="10.5" y2="15.5"/></svg>',
  copy: '<svg viewBox="0 0 24 24" width="16" height="16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><rect x="9" y="9" width="11" height="11" rx="2"/><path d="M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1"/></svg>',
  download: '<svg viewBox="0 0 24 24" width="16" height="16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M12 3v12"/><path d="M7 10l5 5 5-5"/><path d="M5 20h14"/></svg>',
  select: '<svg viewBox="0 0 24 24" width="19" height="19" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><rect x="3" y="4" width="18" height="16" rx="3"/><path d="M8.5 12.2l2.3 2.3 4.7-5"/></svg>',
};

/**
 * Keep a number between two bounds.
 *
 * :return: n, or the nearer bound.
 */
export function clamp(n, lo, hi) {
  return Math.min(Math.max(n, lo), hi);
}

/**
 * The widest the panel may be: the whole window, as the visitor chooses.
 *
 * :param viewport: The window's inner width.
 */
export function drawerMax(viewport) {
  return Math.max(DRAWER_MIN, Math.min(DRAWER_MAX, viewport));
}

/** Fill {name} placeholders. */
export function fill(text, values = {}) {
  return String(text).replace(/\{(\w+)\}/g, (m, k) => (k in values ? String(values[k]) : m));
}

/** One element, with attributes, text and children. Never parses data as HTML. */
function el(doc, tag, attrs = {}, ...kids) {
  const node = doc.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) {
    if (v === null || v === undefined || v === false) continue;
    if (k === "text") node.textContent = v;
    else if (k === "hidden") node.hidden = true;
    else node.setAttribute(k, v === true ? "" : String(v));
  }
  for (const kid of kids.flat()) if (kid) node.append(kid);
  return node;
}

function iconBtn(doc, svg, attrs = {}) {
  const b = el(doc, "button", { type: "button", ...attrs });
  b.innerHTML = svg; // Fixed inline icon constants from this file, never user data.
  return b;
}

function iconSpan(doc, svg, cls = "psa-ic") {
  const s = el(doc, "span", { class: cls, "aria-hidden": "true" });
  s.innerHTML = svg;
  return s;
}

/** The settings gear/sliders button. */
function gear(doc, labels, where) {
  return iconBtn(doc, ICONS.sliders, {
    class: `psa-gear only-${where}`,
    "data-psa-gear": true,
    "aria-controls": "psa-sheet",
    "aria-expanded": "false",
    "aria-label": labels.settings,
    title: labels.settings,
  });
}

async function copyText(doc, win, text) {
  try {
    if (win.navigator?.clipboard && win.isSecureContext) {
      await win.navigator.clipboard.writeText(text);
      return true;
    }
  } catch {}
  try {
    const ta = doc.createElement("textarea");
    ta.value = text;
    ta.setAttribute("readonly", "");
    ta.style.cssText = "position:fixed;top:0;left:0;opacity:0";
    doc.body.append(ta);
    ta.select();
    const ok = doc.execCommand?.("copy") ?? false;
    ta.remove();
    return ok;
  } catch {
    return false;
  }
}

/**
 * Build the panel's markup. The runtime fills [data-ns-slot] elements inside #agent-app.
 *
 * :param doc: The document.
 * :param labels: The panel's words (LABELS with the site's own on top).
 * :param extra: Optional nodes the site adds to the settings sheet, after the AI choice.
 * :return: The <aside>, hidden.
 */
export function buildPanel(doc, labels, extra = []) {
  const L = labels;
  const statusLine = el(doc, "p", { class: "psa-state", "data-state": "busy" },
    el(doc, "span", { class: "psa-dot", "aria-hidden": "true" }),
    el(doc, "span", { id: "assistant-status", role: "status" }));
  const chips = el(doc, "div", { class: "psa-chips" },
    el(doc, "button", { type: "button", class: "psa-chip", "data-psa": "instructions", text: L.instructions }),
    el(doc, "button", { type: "button", class: "psa-chip danger", "data-psa": "clear", text: L.clearAll }));
  const modelBar = el(doc, "div", { class: "psa-model-bar" },
    el(doc, "div", { class: "psa-model-summary" },
      el(doc, "span", { class: "psa-model-dot", "aria-hidden": "true" }),
      el(doc, "span", {}, `${L.answersWith} `,
        el(doc, "strong", { "data-psa": "model-summary", text: L.modelUnset }))),
    el(doc, "button", { type: "button", class: "psa-link-btn", "data-psa": "change-model", text: L.change }));
  const works = el(doc, "section", { class: "psa-works", "aria-labelledby": "psa-works-h" },
    el(doc, "h4", { id: "psa-works-h", class: "psa-works-title", text: L.howItWorks }),
    modelBar,
    el(doc, "div", { "data-ns-slot": "agents" }),
    el(doc, "div", { class: "psa-dev-footer" },
      el(doc, "div", { "data-ns-slot": "header" }),
      el(doc, "p", { class: "psa-note psa-dev-why", text: L.devWhy }),
      chips,
      el(doc, "p", { class: "psa-note", "data-psa": "cleared", "aria-live": "polite" })));
  const field = (name, label, ph, type = "text") => el(doc, "label", { class: "psa-field" },
    el(doc, "span", { class: "psa-field-label", text: label }),
    el(doc, "input", { name, type, class: "psa-select psa-input", placeholder: ph, autocomplete: "off", spellcheck: "false" }));
  const prefs = el(doc, "section", { class: "psa-card psa-prefs", "aria-labelledby": "psa-prefs-h" },
    el(doc, "h4", { id: "psa-prefs-h", class: "psa-works-title", text: L.preferences }),
    el(doc, "div", { class: "psa-pref-row" },
      el(doc, "div", { class: "psa-pref-text" },
        el(doc, "span", { id: "psa-len-l", class: "psa-pref-label", text: L.answerLength }),
        el(doc, "span", { class: "psa-note", text: L.answerLengthNote })),
      el(doc, "div", { class: "psa-seg", role: "group", "aria-labelledby": "psa-len-l" },
        el(doc, "button", { type: "button", class: "psa-btn", "data-psa-length": "concise", "aria-pressed": "false", text: L.concise }),
        el(doc, "button", { type: "button", class: "psa-btn", "data-psa-length": "detailed", "aria-pressed": "false", text: L.detailed }))),
    el(doc, "div", { class: "psa-pref-row" },
      el(doc, "div", { class: "psa-pref-text" },
        el(doc, "span", { id: "psa-links-l", class: "psa-pref-label", text: L.pageLinks }),
        el(doc, "span", { class: "psa-note", text: L.pageLinksNote })),
      el(doc, "button", { type: "button", role: "switch", "aria-checked": "false", class: "psa-switch", "data-psa": "links", "aria-labelledby": "psa-links-l" },
        el(doc, "span", { class: "psa-switch-knob", "aria-hidden": "true" }))));
  const partners = el(doc, "section", { class: "psa-card psa-partners", "aria-labelledby": "psa-partners-h" },
    el(doc, "div", { class: "psa-pref-text" },
      el(doc, "h4", { id: "psa-partners-h", class: "psa-works-title", text: L.partners }),
      el(doc, "span", { class: "psa-note", "data-psa": "partner-count", text: L.partnersNone })),
    el(doc, "p", { class: "psa-note", text: L.partnersNote }),
    el(doc, "div", { class: "psa-plist", role: "list", "aria-labelledby": "psa-partners-h", "data-psa": "partner-list" }),
    el(doc, "p", { class: "psa-note", "data-psa": "partner-empty", text: L.partnersEmpty }),
    el(doc, "details", { class: "psa-addpartner", "data-psa": "partner-add" },
      el(doc, "summary", { text: L.addTitle }),
      el(doc, "form", { class: "psa-addform", "data-psa": "partner-form", novalidate: true },
        el(doc, "div", { class: "psa-fields" },
          field("name", L.partnerName, L.partnerNamePh),
          field("use", L.partnerUse, L.partnerUsePh),
          field("url", L.partnerUrl, L.partnerUrlPh, "url")),
        el(doc, "p", { class: "psa-note psa-formmsg", "data-psa": "partner-msg", role: "status" }),
        el(doc, "button", { type: "submit", class: "psa-btn psa-primary-btn", text: L.addPartner }))));
  const sheet = el(doc, "div", { id: "psa-sheet", class: "psa-sheet", hidden: true, role: "region", "aria-labelledby": "psa-sheet-h" },
    el(doc, "div", { class: "psa-sheet-head" },
      el(doc, "div", { class: "psa-sheet-titles" },
        el(doc, "h3", { id: "psa-sheet-h", text: L.settings }),
        el(doc, "p", { class: "psa-note", text: L.settingsNote })),
      el(doc, "button", { type: "button", class: "psa-done", "data-psa": "done", text: L.done })),
    el(doc, "div", { class: "psa-sheet-body" },
      el(doc, "div", { "data-ns-slot": "settings", "data-ns-bare": true }),
      ...extra,
      el(doc, "p", { class: "psa-note psa-privacy", text: L.privacy }),
      prefs,
      partners,
      works));

  // Left column: conversation history sidebar (280px at >= 720px, drawer below).
  const historyPane = el(doc, "section", { class: "psa-history", "aria-label": L.chats },
    el(doc, "div", { class: "psa-hist-head" },
      el(doc, "div", { class: "psa-hist-head-left" },
        iconBtn(doc, ICONS.back, { class: "psa-icon-btn psa-hist-back", "data-psa": "history-back", "aria-label": L.backToChat }),
        el(doc, "h2", { class: "psa-hist-title", text: L.chats })),
      el(doc, "div", { class: "psa-hist-head-right" },
        gear(doc, L, "wide"),
        iconBtn(doc, ICONS.select, { class: "psa-icon-btn", "data-psa": "select-mode", "aria-label": L.select, title: L.select }))),
    el(doc, "div", { class: "psa-hist-select-head", hidden: true },
      el(doc, "label", { class: "psa-check-label" },
        el(doc, "input", { type: "checkbox", class: "psa-check", "data-psa": "select-all" }),
        el(doc, "span", { text: L.selectAll })),
      el(doc, "span", { class: "psa-selected-count", "data-psa": "selected-count", text: fill(L.selectedCount, { n: 0 }) })),
    el(doc, "div", { class: "psa-hist-controls" },
      el(doc, "button", { type: "button", class: "psa-new-chat-btn", "data-psa": "new-chat" },
        iconSpan(doc, ICONS.plus),
        el(doc, "span", { text: L.newChat })),
      el(doc, "div", { class: "psa-search-wrap" },
        iconSpan(doc, ICONS.search, "psa-search-ic"),
        el(doc, "input", { type: "search", class: "psa-search-input", "data-psa": "search-chats", "aria-label": L.searchChats, placeholder: L.searchChats }))),
    el(doc, "div", { class: "psa-hist-list", "data-psa": "history-list" }),
    el(doc, "div", { class: "psa-hist-empty", "data-psa": "history-empty", hidden: true },
      el(doc, "p", { class: "psa-empty-text", "data-psa": "empty-text", text: L.emptyHistory }),
      el(doc, "div", { class: "psa-empty-actions" },
        el(doc, "button", { type: "button", class: "psa-btn", "data-psa": "clear-search", hidden: true, text: L.clearSearch }))),
    el(doc, "div", { class: "psa-select-bar", hidden: true },
      el(doc, "div", { class: "psa-select-actions" },
        el(doc, "button", { type: "button", class: "psa-btn psa-export-sel-btn", "data-psa": "export-selected" },
          iconSpan(doc, ICONS.doc),
          el(doc, "span", { text: L.exportBtn })),
        el(doc, "button", { type: "button", class: "psa-btn psa-delete-sel-btn", "data-psa": "delete-selected", text: L.deleteBtn })),
      el(doc, "button", { type: "button", class: "psa-text-btn muted", "data-psa": "cancel-select", text: L.cancel })));

  // Right column: active conversation pane.
  const titles = el(doc, "div", { class: "psa-titles" },
    el(doc, "h2", { id: "psa-heading", text: L.title }),
    L.subtitle ? el(doc, "p", { class: "psa-sub", text: L.subtitle }) : null);
  const chatPane = el(doc, "section", { class: "psa-chat-pane", "aria-label": L.title },
    el(doc, "header", { class: "psa-head" },
      el(doc, "div", { class: "psa-top" },
        el(doc, "div", { class: "psa-head-left" },
          iconBtn(doc, ICONS.menu, { class: "psa-icon-btn psa-hist-toggle", "data-psa": "history-toggle", "aria-label": L.openHistory, title: L.openHistory }),
          titles),
        el(doc, "div", { class: "psa-actions" },
          iconBtn(doc, ICONS.share, { class: "psa-icon-btn", "data-psa": "export-active", "aria-label": L.exportActive, title: L.exportActive }),
          el(doc, "button", { type: "button", class: "psa-icon-btn only-wide psa-dock-btn", "data-psa": "dock", "aria-pressed": "false", "aria-label": L.beside, title: L.beside },
            iconSpan(doc, ICONS.dock)),
          gear(doc, L, "narrow"),
          el(doc, "button", { type: "button", class: "psa-icon-btn psa-close-btn", "data-psa": "close", "aria-label": L.close, title: L.close },
            iconSpan(doc, ICONS.close)))),
      el(doc, "div", { class: "psa-statusrow" }, statusLine)),
    el(doc, "div", { class: "psa-body" }, el(doc, "div", { "data-ns-slot": "chat" })));

  // Export & Share dialog.
  const exportDialog = el(doc, "dialog", { class: "psa-modal", "data-psa": "export-dialog", "aria-labelledby": "psa-export-h" },
    el(doc, "div", { class: "psa-modal-inner" },
      el(doc, "header", { class: "psa-modal-head" },
        el(doc, "div", { class: "psa-modal-head-left" },
          iconSpan(doc, ICONS.doc, "psa-modal-badge"),
          el(doc, "div", {},
            el(doc, "h3", { id: "psa-export-h", "data-psa": "export-title", text: L.exportTitle }),
            el(doc, "p", { class: "psa-note", text: L.exportSub }))),
        iconBtn(doc, ICONS.close, { class: "psa-icon-btn", "data-psa": "export-close", "aria-label": L.close })),
      el(doc, "div", { class: "psa-seg", role: "tablist" },
        el(doc, "button", { type: "button", role: "tab", "aria-selected": "true", "data-psa": "export-tab-wiki", text: L.exportTabWiki }),
        el(doc, "button", { type: "button", role: "tab", "aria-selected": "false", "data-psa": "export-tab-md", text: L.exportTabMd })),
      el(doc, "div", { class: "psa-modal-panel", "data-psa": "export-panel-wiki" },
        el(doc, "label", { class: "psa-field" },
          el(doc, "span", { class: "psa-field-label", text: L.exportAppLabel }),
          el(doc, "select", { class: "psa-select", "data-psa": "export-app" },
            el(doc, "option", { value: "Notion", text: "Notion" }),
            el(doc, "option", { value: "Confluence", text: "Confluence" }),
            el(doc, "option", { value: "Obsidian", text: "Obsidian" }),
            el(doc, "option", { value: "Apple Notes", text: "Apple Notes" }),
            el(doc, "option", { value: "Markdown", text: "Markdown (.md)" }))),
        el(doc, "label", { class: "psa-field" },
          el(doc, "span", { class: "psa-field-label", text: L.exportDestLabel }),
          el(doc, "select", { class: "psa-select", "data-psa": "export-dest" },
            el(doc, "option", { value: "Research Notes", text: "Research Notes" }),
            el(doc, "option", { value: "Product Specs", text: "Product Specs" }),
            el(doc, "option", { value: "Engineering Wiki", text: "Engineering Wiki" }),
            el(doc, "option", { value: "Reading List", text: "Reading List" }))),
        el(doc, "label", { class: "psa-switch-row" },
          el(doc, "span", { text: L.exportOnePage }),
          el(doc, "button", { type: "button", role: "switch", "aria-checked": "true", class: "psa-switch", "data-psa": "export-one-page" },
            el(doc, "span", { class: "psa-switch-knob", "aria-hidden": "true" })))),
      el(doc, "div", { class: "psa-modal-panel", "data-psa": "export-panel-md", hidden: true },
        el(doc, "pre", { class: "psa-md-preview", "data-psa": "export-md-preview" }),
        el(doc, "div", { class: "psa-md-actions" },
          el(doc, "button", { type: "button", class: "psa-btn", "data-psa": "export-copy-md" },
            iconSpan(doc, ICONS.copy),
            el(doc, "span", { text: L.copyMarkdown })),
          el(doc, "button", { type: "button", class: "psa-btn", "data-psa": "export-download-md" },
            iconSpan(doc, ICONS.download),
            el(doc, "span", { text: L.downloadMarkdown })),
          el(doc, "button", { type: "button", class: "psa-btn", "data-psa": "export-all-md" },
            iconSpan(doc, ICONS.download),
            el(doc, "span", { text: L.downloadAllMarkdown })))),
      el(doc, "footer", { class: "psa-modal-foot" },
        el(doc, "button", { type: "button", class: "psa-btn", "data-psa": "export-cancel", text: L.cancel }),
        el(doc, "button", { type: "button", class: "psa-btn psa-primary-btn", "data-psa": "export-submit", text: L.exportBtn }))));

  // Delete confirmation dialog.
  const deleteDialog = el(doc, "dialog", { class: "psa-modal psa-modal-sm", "data-psa": "delete-dialog", role: "alertdialog", "aria-labelledby": "psa-delete-h" },
    el(doc, "div", { class: "psa-modal-inner" },
      el(doc, "h3", { id: "psa-delete-h", "data-psa": "delete-title", text: fill(L.deleteConfirmTitle, { n: 1, chats: "chat" }) }),
      el(doc, "p", { class: "psa-note", text: L.deleteConfirmBody }),
      el(doc, "footer", { class: "psa-modal-foot" },
        el(doc, "button", { type: "button", class: "psa-btn", "data-psa": "delete-cancel", text: L.cancel }),
        el(doc, "button", { type: "button", class: "psa-btn psa-delete-sel-btn", "data-psa": "delete-confirm", text: L.deleteBtn }))));

  const toast = el(doc, "div", { class: "psa-toast", "data-psa": "toast", role: "status", "aria-live": "polite", hidden: true });

  return el(doc, "aside", { id: "psa-panel", class: "psa-panel", hidden: true, "aria-labelledby": "psa-heading", "data-history-open": "false" },
    el(doc, "div", { class: "psa-grip", role: "separator", "aria-orientation": "vertical", tabindex: "0" },
      el(doc, "span", { class: "psa-grip-pill", "aria-hidden": "true", text: "⋮" })),
    el(doc, "div", { class: "psa-sheet-grip", role: "separator", "aria-orientation": "horizontal", tabindex: "0" },
      el(doc, "span", { class: "psa-sheet-pill", "aria-hidden": "true" }),
      el(doc, "span", { class: "psa-sheet-hint", text: `⇕ ${L.dragV}` })),
    el(doc, "div", { id: "agent-app" },
      el(doc, "div", { class: "psa-workspace" }, historyPane, chatPane),
      sheet),
    exportDialog,
    deleteDialog,
    toast);
}

/**
 * The panel's shell: open and close, width, sheet height, beside the page, history
 * sidebar, multi-select, Export & Share dialog, settings sheet, Escape.
 */
export class SidePanel {
  constructor(options = {}) {
    this.doc = options.document || document;
    this.win = this.doc.defaultView || window;
    this.labels = { ...LABELS, ...(options.name ? { title: options.name } : {}), ...(options.labels || {}) };
    this.key = options.storageKey || "psa";
    this.onOpen = options.onOpen || null;
    this.onExport = options.onExport || null;
    this.defaultWidth = options.defaultWidth || null;
    this.abort = new AbortController();
    this.history = new ChatHistoryStore(this.key, this._safeLocalStorage());
    this.selectMode = false;
    this.selectedIds = new Set();
    this.searchQuery = "";
    this._exportTargets = [];
    this._toastTimer = null;

    this.root = buildPanel(this.doc, this.labels, options.settingsExtra || []);
    (options.container || this.doc.body).append(this.root);

    if (options.accent) this.setAccent(options.accent);
    if (options.theme) this.setTheme(options.theme);
    if (options.mobileMargin !== undefined) this.setMobileMargin(options.mobileMargin);
    if (options.showCopy === false) this.setShowCopy(false);
    if (options.showHistory === false) this.setShowHistory(false);

    const opener = options.opener;
    this.opener = typeof opener === "string" ? this.doc.querySelector(opener) : opener || null;
    if (this.opener) {
      this.opener.setAttribute("aria-controls", "psa-panel");
      this.opener.setAttribute("aria-expanded", "false");
      this.opener.addEventListener("click", () => this.toggle(), { signal: this.abort.signal });
    }
    this.sheet = this.root.querySelector(".psa-sheet");
    this.exportDialog = this.root.querySelector('[data-psa="export-dialog"]');
    this.deleteDialog = this.root.querySelector('[data-psa="delete-dialog"]');
    this.wire();
    this.renderHistory();
  }

  _safeLocalStorage() {
    try { return this.win.localStorage; } catch { return null; }
  }

  setAccent(color) {
    if (color) this.root.style.setProperty("--psa-accent", color);
    else this.root.style.removeProperty("--psa-accent");
  }

  setTheme(mode) {
    if (mode === "light" || mode === "dark") this.root.dataset.psaTheme = mode;
    else delete this.root.dataset.psaTheme;
  }

  setShowHistory(show) {
    if (show === false) this.root.dataset.psaHistory = "off";
    else delete this.root.dataset.psaHistory;
    this.layout();
  }

  setShowCopy(show) {
    if (show === false) this.root.dataset.psaCopy = "off";
    else delete this.root.dataset.psaCopy;
  }

  setMobileMargin(value) {
    if (value === null || value === undefined || value === "") {
      this.root.style.removeProperty("--psa-mobile-margin");
      return;
    }
    const raw = typeof value === "number" ? `${value}px` : String(value).trim();
    this.root.style.setProperty("--psa-mobile-margin", /^\d+(\.\d+)?$/.test(raw) ? `${raw}px` : raw);
  }

  setDefaultWidth(px) {
    const n = parseInt(String(px || ""), 10);
    this.defaultWidth = Number.isFinite(n) && n > 0 ? n : null;
    this.layout();
  }

  /** Take the panel off the page and stop listening to the window. */
  destroy() {
    this.abort.abort();
    this.observer?.disconnect();
    clearTimeout(this._toastTimer);
    if (this.isOpen) this.setOpen(false);
    this.doc.body.classList.remove("psa-open", "psa-docked");
    this.doc.documentElement.style.removeProperty("--psa-room");
    this.root.remove();
  }

  q(sel) { return this.root.querySelector(sel); }

  get isOpen() { return !this.root.hidden; }

  /** Read one saved value (null when none, or when storage is off). */
  saved(name) {
    try { return this.win.localStorage.getItem(`${this.key}:${name}`); } catch { return null; }
  }

  save(name, value) {
    try {
      if (value === null) this.win.localStorage.removeItem(`${this.key}:${name}`);
      else this.win.localStorage.setItem(`${this.key}:${name}`, String(value));
    } catch { /* Private mode: the panel still works, it only forgets. */ }
  }

  width() { const w = parseInt(this.saved("w") || "", 10); return Number.isFinite(w) ? w : null; }
  height() { const h = parseFloat(this.saved("h") || ""); return Number.isFinite(h) ? h : null; }
  docked() { return this.saved("dock") === "1"; }
  narrow() { return this.win.matchMedia ? this.win.matchMedia("(max-width:720px)").matches : false; }

  open() {
    this.setOpen(true);
    this.q('[data-psa="close"]').focus();
    if (this.onOpen) this.onOpen();
  }

  close() { this.setOpen(false); }

  toggle() { if (this.isOpen) this.close(); else this.open(); }

  setOpen(open) {
    const body = this.doc.body;
    this.root.hidden = !open;
    if (this.opener) this.opener.setAttribute("aria-expanded", String(open));
    body.classList.toggle("psa-open", open);
    this.layout();
    if (!open) {
      this.settings(false, null, false);
      this.setSelectMode(false);
      this.root.dataset.historyOpen = "false";
      if (this.opener) this.opener.focus();
    }
  }

  /** Apply the saved width, height and docking, and keep the grips' values current. */
  layout() {
    const d = this.root, vw = this.win.innerWidth, vh = this.win.innerHeight;
    const w = this.width() ?? this.defaultWidth;
    if (w) d.style.setProperty("--psa-w", clamp(w, DRAWER_MIN, drawerMax(vw)) + "px");
    else d.style.removeProperty("--psa-w");
    const h = this.height();
    if (h) d.style.setProperty("--psa-h", h + "vh");
    else d.style.removeProperty("--psa-h");
    const docked = this.docked() && !this.narrow() && !d.hidden;
    this.doc.body.classList.toggle("psa-docked", docked);
    this.doc.documentElement.style.setProperty("--psa-room", docked ? d.getBoundingClientRect().width + "px" : "0px");
    this.q('[data-psa="dock"]').setAttribute("aria-pressed", String(this.docked() && !this.narrow()));
    const rect = d.getBoundingClientRect();
    const grip = this.q(".psa-grip");
    grip.setAttribute("aria-label", this.labels.resize);
    grip.setAttribute("aria-valuenow", String(Math.round(rect.width)));
    grip.setAttribute("aria-valuemin", String(DRAWER_MIN));
    grip.setAttribute("aria-valuemax", String(drawerMax(vw)));
    const sg = this.q(".psa-sheet-grip");
    sg.setAttribute("aria-label", this.labels.resizeV);
    sg.setAttribute("aria-valuenow", String(Math.round(vh ? rect.height / vh * 100 : 0)));
    sg.setAttribute("aria-valuemin", String(SHEET_MIN));
    sg.setAttribute("aria-valuemax", String(SHEET_MAX));
  }

  setWidth(px) {
    this.save("w", Math.round(clamp(px, DRAWER_MIN, drawerMax(this.win.innerWidth))));
    this.layout();
  }

  setHeight(vh) {
    this.save("h", Math.round(clamp(vh, SHEET_MIN, SHEET_MAX)));
    this.layout();
  }

  /**
   * Open or close the settings sheet.
   */
  settings(open, focusIn = null, refocus = true) {
    this.sheet.hidden = !open;
    const gears = [...this.root.querySelectorAll("[data-psa-gear]")];
    for (const g of gears) g.setAttribute("aria-expanded", String(open));
    if (open) (focusIn || this.q('[data-psa="done"]')).focus();
    else if (refocus) {
      const g = gears.find((x) => x.offsetParent);
      if (g) g.focus();
    }
  }

  /** The visitor's answer preferences: {length: "concise" | "detailed" | "", links: true | false | undefined}. */
  prefs() {
    let saved = {};
    try { saved = JSON.parse(this.saved("prefs") || "{}") || {}; } catch { saved = {}; }
    return {
      length: ["concise", "detailed"].includes(saved.length) ? saved.length : "",
      links: typeof saved.links === "boolean" ? saved.links : undefined,
    };
  }

  /** Change one preference, keep it, show it, and tell the assistant (a "psa-prefs" event). */
  setPref(name, value) {
    this.save("prefs", JSON.stringify({ ...this.prefs(), [name]: value }));
    this.showPrefs();
    this.root.dispatchEvent(new CustomEvent("psa-prefs", { detail: this.prefs() }));
  }

  showPrefs() {
    const prefs = this.prefs();
    for (const b of this.root.querySelectorAll("[data-psa-length]")) b.setAttribute("aria-pressed", String(b.dataset.psaLength === prefs.length));
    this.q('[data-psa="links"]')?.setAttribute("aria-checked", String(prefs.links === true));
  }

  showToast(message) {
    const toast = this.q('[data-psa="toast"]');
    if (!toast) return;
    toast.textContent = message;
    toast.hidden = false;
    clearTimeout(this._toastTimer);
    this._toastTimer = setTimeout(() => { toast.hidden = true; }, 2800);
  }

  setSelectMode(on) {
    this.selectMode = !!on;
    if (!this.selectMode) this.selectedIds.clear();
    this.q(".psa-hist-head").hidden = this.selectMode;
    this.q(".psa-hist-select-head").hidden = !this.selectMode;
    this.q(".psa-hist-controls").hidden = this.selectMode;
    this.q(".psa-select-bar").hidden = !this.selectMode;
    this.renderHistory();
  }

  _syncSelectBar(visibleChats) {
    const count = this.selectedIds.size;
    this.q('[data-psa="selected-count"]').textContent = fill(this.labels.selectedCount, { n: count });
    const allBox = this.q('[data-psa="select-all"]');
    allBox.checked = visibleChats.length > 0 && visibleChats.every((c) => this.selectedIds.has(c.id));
    allBox.indeterminate = count > 0 && !allBox.checked;
    this.q('[data-psa="export-selected"]').disabled = count === 0;
    this.q('[data-psa="delete-selected"]').disabled = count === 0;
  }

  /** Render the grouped conversation history list. */
  renderHistory() {
    const listEl = this.q('[data-psa="history-list"]');
    const emptyEl = this.q('[data-psa="history-empty"]');
    if (!listEl || !emptyEl) return;
    const allCount = this.history.list("").length;
    const newChatBtn = this.q('[data-psa="new-chat"]');
    if (newChatBtn) newChatBtn.hidden = allCount === 0;
    const chats = this.history.list(this.searchQuery);
    const activeId = this.history.activeId();
    listEl.replaceChildren();
    if (!chats.length) {
      listEl.hidden = true;
      emptyEl.hidden = false;
      this.q('[data-psa="empty-text"]').textContent = this.searchQuery ? this.labels.emptySearch : this.labels.emptyHistory;
      this.q('[data-psa="clear-search"]').hidden = !this.searchQuery;
      this._syncSelectBar(chats);
      return;
    }
    listEl.hidden = false;
    emptyEl.hidden = true;
    const groups = groupChats(chats);
    for (const group of groups) {
      const heading = el(this.doc, "div", { class: "psa-hist-group", text: group.label });
      listEl.append(heading);
      for (const chat of group.items) {
        const isSelected = this.selectedIds.has(chat.id);
        const isActive = !this.selectMode && chat.id === activeId;
        const row = el(this.doc, "button", {
          type: "button",
          class: `psa-hist-row${isActive ? " is-active" : ""}${isSelected ? " is-selected" : ""}`,
          "data-chat-id": chat.id,
          "aria-current": isActive ? "true" : false,
        });
        if (this.selectMode) {
          const cb = el(this.doc, "input", { type: "checkbox", class: "psa-check", tabindex: "-1", "aria-hidden": "true" });
          cb.checked = isSelected;
          row.append(cb);
        }
        const meta = el(this.doc, "span", { class: "psa-hist-meta" },
          el(this.doc, "span", { class: "psa-hist-top" },
            el(this.doc, "span", { class: "psa-hist-row-title", text: chat.title || this.labels.newChat }),
            el(this.doc, "span", { class: "psa-hist-time", text: chat.timeLabel })),
          el(this.doc, "span", { class: "psa-hist-preview", text: chat.preview || "No messages yet" }));
        row.append(meta);
        row.addEventListener("click", () => {
          if (this.selectMode) {
            if (this.selectedIds.has(chat.id)) this.selectedIds.delete(chat.id);
            else this.selectedIds.add(chat.id);
            this.renderHistory();
            return;
          }
          this.history.setActive(chat.id);
          if (this.sheet && !this.sheet.hidden) this.settings(false);
          this.root.dataset.historyOpen = "false";
          this.q("#agent-app")?.dispatchEvent(new CustomEvent("psa-load-chat", { detail: { chat } }));
          this.renderHistory();
        });
        listEl.append(row);
      }
    }
    this._syncSelectBar(chats);
  }

  _downloadMarkdown(chats, filename) {
    const md = formatChatMarkdown(chats);
    try {
      const blob = new Blob([md], { type: "text/markdown;charset=utf-8" });
      const url = URL.createObjectURL(blob);
      const a = this.doc.createElement("a");
      a.href = url;
      a.download = filename || (chats.length === 1 ? "chat.md" : "chats.md");
      a.style.display = "none";
      this.doc.body.append(a);
      a.click();
      a.remove();
      setTimeout(() => { try { URL.revokeObjectURL(url); } catch {} }, 1000);
      return true;
    } catch {
      return false;
    }
  }

  _openExportDialog(chats) {
    const all = this.history.list();
    this._exportTargets = chats.length ? chats : (all.length ? all : [{ title: this.labels.title, updatedAt: Date.now(), messages: [] }]);
    const n = this._exportTargets.length;
    this.q('[data-psa="export-title"]').textContent = n === 1 ? this.labels.exportTitle : `${this.labels.exportTitle} (${n})`;
    this.q('[data-psa="export-md-preview"]').textContent = formatChatMarkdown(this._exportTargets);
    this._setExportTab("wiki");
    if (typeof this.exportDialog.showModal === "function") this.exportDialog.showModal();
    else this.exportDialog.setAttribute("open", "");
  }

  _closeDialog(dlg) {
    if (!dlg) return;
    if (typeof dlg.close === "function" && dlg.open) dlg.close();
    else dlg.removeAttribute("open");
  }

  _setExportTab(tab) {
    const isWiki = tab === "wiki";
    this.q('[data-psa="export-tab-wiki"]').setAttribute("aria-selected", String(isWiki));
    this.q('[data-psa="export-tab-md"]').setAttribute("aria-selected", String(!isWiki));
    this.q('[data-psa="export-panel-wiki"]').hidden = !isWiki;
    this.q('[data-psa="export-panel-md"]').hidden = isWiki;
  }

  _openDeleteDialog() {
    const n = this.selectedIds.size;
    if (!n) return;
    this.q('[data-psa="delete-title"]').textContent = fill(this.labels.deleteConfirmTitle, {
      n,
      chats: n === 1 ? "chat" : "chats",
    });
    if (typeof this.deleteDialog.showModal === "function") this.deleteDialog.showModal();
    else this.deleteDialog.setAttribute("open", "");
  }

  wire() {
    const d = this.root, body = this.doc.body;
    const signal = this.abort.signal;
    const grip = this.q(".psa-grip");
    let drag = false;
    grip.addEventListener("pointerdown", (e) => { drag = true; grip.setPointerCapture?.(e.pointerId); body.classList.add("psa-resizing"); e.preventDefault(); });
    grip.addEventListener("pointermove", (e) => { if (drag) this.setWidth(this.win.innerWidth - e.clientX); });
    const end = () => { drag = false; body.classList.remove("psa-resizing"); };
    grip.addEventListener("pointerup", end);
    grip.addEventListener("pointercancel", end);
    grip.addEventListener("dblclick", () => { this.save("w", null); this.layout(); });
    grip.addEventListener("keydown", (e) => {
      const w = d.getBoundingClientRect().width;
      if (e.key === "ArrowLeft") this.setWidth(w + 40);
      else if (e.key === "ArrowRight") this.setWidth(w - 40);
      else if (e.key === "Home") this.setWidth(drawerMax(this.win.innerWidth));
      else if (e.key === "End") this.setWidth(DRAWER_MIN);
      else return;
      e.preventDefault();
    });
    const sg = this.q(".psa-sheet-grip");
    let vdrag = false;
    sg.addEventListener("pointerdown", (e) => { vdrag = true; sg.setPointerCapture?.(e.pointerId); body.classList.add("psa-resizing", "psa-sheet-resizing"); e.preventDefault(); });
    sg.addEventListener("pointermove", (e) => { if (vdrag) this.setHeight((this.win.innerHeight - e.clientY) / this.win.innerHeight * 100); });
    const vend = () => { vdrag = false; body.classList.remove("psa-resizing", "psa-sheet-resizing"); };
    sg.addEventListener("pointerup", vend);
    sg.addEventListener("pointercancel", vend);
    sg.addEventListener("dblclick", () => { this.save("h", null); this.layout(); });
    sg.addEventListener("keydown", (e) => {
      const vh = d.getBoundingClientRect().height / this.win.innerHeight * 100;
      if (e.key === "ArrowUp") this.setHeight(vh + 5);
      else if (e.key === "ArrowDown") this.setHeight(vh - 5);
      else if (e.key === "Home") this.setHeight(SHEET_MAX);
      else if (e.key === "End") this.setHeight(SHEET_MIN);
      else return;
      e.preventDefault();
    });
    for (const g of this.root.querySelectorAll("[data-psa-gear]")) {
      g.addEventListener("click", () => this.settings(this.sheet.hidden));
    }
    this.q('[data-psa="done"]').addEventListener("click", () => this.settings(false));
    this.q('[data-psa="close"]').addEventListener("click", () => this.close());
    this.q('[data-psa="dock"]').addEventListener("click", () => { this.save("dock", this.docked() ? "0" : "1"); this.layout(); });
    this.q('[data-psa="instructions"]').addEventListener("click", () => {
      this.q("#agent-app").dispatchEvent(new CustomEvent("ns-show-instructions"));
    });
    this.q('[data-psa="clear"]').addEventListener("click", () => this.clearChats());
    // Preferences: a second press on the chosen length clears it.
    for (const b of this.root.querySelectorAll("[data-psa-length]")) {
      b.addEventListener("click", () => this.setPref("length", this.prefs().length === b.dataset.psaLength ? "" : b.dataset.psaLength));
    }
    this.q('[data-psa="links"]').addEventListener("click", () => this.setPref("links", this.prefs().links !== true));
    this.showPrefs();
    this.q('[data-psa="change-model"]').addEventListener("click", () => {
      const slot = this.q('[data-ns-slot="settings"]');
      const target = this.q("#ns-byok") || this.q("#ns-provider-mount") || slot;
      slot?.scrollIntoView?.({ behavior: "smooth", block: "start" });
      target?.focus?.();
    });
    this.root.addEventListener("ns-model-change", (ev) => {
      const node = this.q('[data-psa="model-summary"]');
      if (node) node.textContent = ev.detail?.summary || this.labels.modelUnset;
    }, { signal });
    // Track completed turns inside the conversation history store.
    this.root.addEventListener("ns-turn-log", (ev) => {
      const detail = ev.detail || {};
      if (detail.question || detail.reply || detail.error) {
        this.history.recordTurn(detail);
        this.renderHistory();
      }
    }, { signal });

    // History sidebar controls.
    this.q('[data-psa="history-toggle"]').addEventListener("click", () => {
      const open = this.root.dataset.historyOpen !== "true";
      this.root.dataset.historyOpen = String(open);
    });
    this.q('[data-psa="history-back"]').addEventListener("click", () => {
      this.root.dataset.historyOpen = "false";
    });
    const startNewChat = () => {
      this.history.create(this.labels.newChat);
      this.q("#ns-newchat")?.click();
      this.root.dataset.historyOpen = "false";
      this.renderHistory();
      this.q("#ns-input")?.focus();
    };
    this.q('[data-psa="new-chat"]').addEventListener("click", startNewChat);
    const searchInput = this.q('[data-psa="search-chats"]');
    searchInput.addEventListener("input", () => {
      this.searchQuery = searchInput.value;
      this.renderHistory();
    });
    this.q('[data-psa="clear-search"]').addEventListener("click", () => {
      this.searchQuery = "";
      searchInput.value = "";
      this.renderHistory();
      searchInput.focus();
    });

    // Select mode controls.
    this.q('[data-psa="select-mode"]').addEventListener("click", () => this.setSelectMode(true));
    this.q('[data-psa="cancel-select"]').addEventListener("click", () => this.setSelectMode(false));
    this.q('[data-psa="select-all"]').addEventListener("change", (e) => {
      const visible = this.history.list(this.searchQuery);
      if (e.target.checked) visible.forEach((c) => this.selectedIds.add(c.id));
      else this.selectedIds.clear();
      this.renderHistory();
    });
    this.q('[data-psa="export-selected"]').addEventListener("click", () => {
      const selected = [...this.selectedIds].map((id) => this.history.get(id)).filter(Boolean);
      if (selected.length) this._openExportDialog(selected);
    });
    this.q('[data-psa="delete-selected"]').addEventListener("click", () => this._openDeleteDialog());
    this.q('[data-psa="export-active"]').addEventListener("click", () => {
      const id = this.history.activeId();
      const active = id ? this.history.get(id) : null;
      const targets = active && active.messages?.length ? [active] : this.history.list();
      this._openExportDialog(targets);
    });

    // Export dialog controls.
    this.q('[data-psa="export-close"]').addEventListener("click", () => this._closeDialog(this.exportDialog));
    this.q('[data-psa="export-cancel"]').addEventListener("click", () => this._closeDialog(this.exportDialog));
    this.q('[data-psa="export-tab-wiki"]').addEventListener("click", () => this._setExportTab("wiki"));
    this.q('[data-psa="export-tab-md"]').addEventListener("click", () => this._setExportTab("md"));
    const onePage = this.q('[data-psa="export-one-page"]');
    onePage.addEventListener("click", () => {
      onePage.setAttribute("aria-checked", onePage.getAttribute("aria-checked") === "true" ? "false" : "true");
    });
    this.q('[data-psa="export-copy-md"]').addEventListener("click", async () => {
      await copyText(this.doc, this.win, formatChatMarkdown(this._exportTargets));
      this.showToast(this.labels.copiedMarkdown);
    });
    this.q('[data-psa="export-download-md"]').addEventListener("click", () => {
      this._downloadMarkdown(this._exportTargets);
      this.showToast(fill(this.labels.exportedToast, {
        n: this._exportTargets.length,
        chats: this._exportTargets.length === 1 ? "chat" : "chats",
        app: "Markdown",
      }));
    });
    this.q('[data-psa="export-all-md"]').addEventListener("click", () => {
      const all = this.history.list();
      const targets = all.length ? all : this._exportTargets;
      this._downloadMarkdown(targets, "all-chats.md");
      this.showToast(fill(this.labels.exportedToast, {
        n: targets.length,
        chats: targets.length === 1 ? "chat" : "chats",
        app: "Markdown",
      }));
    });
    this.q('[data-psa="export-submit"]').addEventListener("click", async () => {
      const mdTabActive = this.q('[data-psa="export-tab-md"]').getAttribute("aria-selected") === "true";
      const app = mdTabActive ? "Markdown" : this.q('[data-psa="export-app"]').value;
      const targets = this._exportTargets;
      const payload = {
        app,
        destination: this.q('[data-psa="export-dest"]').value,
        onePagePerChat: onePage.getAttribute("aria-checked") === "true",
        chats: targets,
        markdown: formatChatMarkdown(targets),
      };
      this.root.dispatchEvent(new CustomEvent("psa-export", { detail: payload, bubbles: true }));
      const handled = this.onExport ? await this.onExport(payload) : undefined;
      if (handled !== false && (payload.app === "Markdown" || mdTabActive)) {
        this._downloadMarkdown(targets);
        await copyText(this.doc, this.win, payload.markdown);
      }
      this._closeDialog(this.exportDialog);
      this.setSelectMode(false);
      this.showToast(fill(this.labels.exportedToast, {
        n: payload.chats.length,
        chats: payload.chats.length === 1 ? "chat" : "chats",
        app: payload.app,
      }));
    });

    // Delete confirmation dialog controls.
    this.q('[data-psa="delete-cancel"]').addEventListener("click", () => this._closeDialog(this.deleteDialog));
    this.q('[data-psa="delete-confirm"]').addEventListener("click", () => {
      const removed = this.history.remove([...this.selectedIds]);
      this._closeDialog(this.deleteDialog);
      this.setSelectMode(false);
      this.showToast(fill(this.labels.deletedToast, { n: removed, chats: removed === 1 ? "chat" : "chats" }));
    });

    // Escape closes top-most layer first.
    this.win.addEventListener("keydown", (e) => {
      if (e.key !== "Escape" || e.isComposing || d.hidden) return;
      if (this.exportDialog?.open) { e.preventDefault(); this._closeDialog(this.exportDialog); return; }
      if (this.deleteDialog?.open) { e.preventDefault(); this._closeDialog(this.deleteDialog); return; }
      if (this.doc.querySelector("dialog[open]") || d.querySelector(".ns-consent:focus-within") || d.querySelector(".ns-mention-menu:not([hidden])")) return;
      e.preventDefault();
      if (this.selectMode) this.setSelectMode(false);
      else if (!this.sheet.hidden) this.settings(false);
      else if (this.root.dataset.historyOpen === "true") this.root.dataset.historyOpen = "false";
      else this.close();
    }, { capture: true, signal });

    this.doc.addEventListener("ns-open-settings", () => { if (this.sheet.hidden) this.settings(true, this.q("#ns-byok")); }, { signal });
    this.doc.addEventListener("ns-close-settings", () => {
      if (!this.sheet.hidden) this.settings(false);
      d.querySelector(".ns-inputbar input")?.focus();
    }, { signal });
    this.win.addEventListener("resize", () => { if (!d.hidden) this.layout(); }, { signal });
    if (typeof ResizeObserver === "function") {
      this.observer = new ResizeObserver(() => { if (!d.hidden && this.docked()) this.layout(); });
      this.observer.observe(d);
    }
  }

  /** Forget every chat this browser kept (the runtime keeps one per agent network). */
  clearChats() {
    if (typeof this.win.confirm === "function" && !this.win.confirm(this.labels.clearAllConfirm)) return 0;
    let n = 0;
    try {
      for (const k of Object.keys(this.win.localStorage)) {
        if (k.startsWith("nsweb-chat:")) { this.win.localStorage.removeItem(k); n++; }
      }
    } catch { /* Storage off: nothing was kept. */ }
    this.history.clear();
    this.renderHistory();
    this.doc.getElementById("ns-newchat")?.click();
    this.q('[data-psa="cleared"]').textContent = fill(this.labels.cleared, { n });
    return n;
  }

  /**
   * One quiet line on what the assistant is doing, read from the runtime's own state.
   */
  status() {
    const app = this.q("#agent-app"), line = this.q("#assistant-status");
    if (!app.querySelector("#ns-msgs")) return null;
    const badge = app.querySelector(".ns-llmbadge");
    const busy = app.querySelector('.ns-inputbar[data-turn-active="true"]');
    let state = "ok", text = this.labels.ready;
    if (busy) { state = "busy"; text = this.labels.working; }
    else if (badge && badge.classList.contains("error")) {
      state = "warn";
      text = /required/i.test(badge.textContent) ? this.labels.needModel : this.labels.modelErr;
    }
    line.parentElement.dataset.state = state;
    if (line.textContent !== text) line.textContent = text;
    app.classList.toggle("psa-needs-model", state === "warn");
    return state;
  }

  /** Show a status line before the runtime takes over (connecting, failed). */
  say(text, state = "busy") {
    const line = this.q("#assistant-status");
    line.parentElement.dataset.state = state;
    line.textContent = text;
  }
}
