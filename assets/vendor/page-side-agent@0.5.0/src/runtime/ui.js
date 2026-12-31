// ui.js — the themeable chat + execution-trace inspector.
// Changed by agentic-web. See README.md in this folder for what changed.
//
// Renders three surfaces from the trace bus: a chat pane, a live network/origin
// graph, and a chronological execution log. Businesses restyle via CSS variables
// (--ns-primary, --ns-bg, --ns-font, etc.) set on the host page; this module
// imposes layout, not brand.

import { ChatMessageType } from "./kernel.js";
import {
  canUseByokCookie,
  deleteByokProfile,
  getSelectedByokProfile,
  guessByokProfileName,
  loadByokStore,
  loadTabByokSetup,
  portableByokRouter,
  resolveByokRouter,
  saveTabByokSetup,
  selectByokProfile,
  upsertByokProfile,
} from "./byok.js";
import { effectiveModel, isPlaceholderModel, isPublishedModel, normalizeModelName } from "./model.js";
import { normalizePresentation } from "./cruse.js";
import { PRESENTATION_CSS, renderMarkdown, renderRichComponent } from "./cruse-render.js";
import { createTurnStatusController, statusTextForEvent } from "./turn-status.js";
import { createStepLog, describeStep, formatSeconds, word } from "./turn-steps.js";
import { reviewActions, setActionWindowPrompt } from "./action-transport.js";
import { OpenRouterConnect } from "./openrouter-connect.js";
import { OtariConnect } from "./otari-connect.js";
import { InUseLine } from "./in-use-line.js";
import { EnterKey } from "./enter-key.js";
import { isPublisherFundedRouter } from "./engine.js";
import { trustedHtml } from "./trusted-types.js";
import { mayGoWithoutKey } from "./llm.js";
import { partnerLabel } from "./partners.js";
import {
  buildMentionAgents,
  filterMentionCandidates,
  findActiveMentionQuery,
  parseAgentMentions,
} from "./mentions.js";
import { ownServerProvider } from "../providers/own-server.js";

export const AI_MODEL_SETTINGS_LABEL = "Assistant settings";
/** The last successful endpoint test in this tab, shown again after the reload that applies it. */
const TEST_ITEM = "nsweb-byok-tested";
export const API_KEY_HELP_URL = "https://ai.google.dev/gemini-api/docs/api-key";
export const API_KEY_PROVIDERS = [
  // First, because sites built with the agentify-website skill use hosted Otari by default.
  // Only hosted Otari keys start with "otk_". A self-hosted Otari's keys start with "tk-"
  // and belong to the visitor's own Otari, so they are not matched here. The Connect with
  // Otari button (otari-connect.js) gets a key without pasting.
  {
    name: OtariConnect.NAME,
    keyUrl: OtariConnect.KEYS_PAGE_URL,
    router: OtariConnect.ROUTER,
    model: OtariConnect.MODEL,
    keyPrefixes: [OtariConnect.KEY_PREFIX],
    accessNote: "Billing may be required",
  },
  // An otari.ai key belongs to one region, and the other region's gateway refuses it with
  // HTTP 421. EU keys start with "otk_v1_eu_" and go to the EU gateway. This entry has no
  // button, because visitors make keys for both regions on the same Otari dashboard.
  {
    name: OtariConnect.EU_NAME,
    keyUrl: OtariConnect.KEYS_PAGE_URL,
    router: OtariConnect.EU_ROUTER,
    model: OtariConnect.MODEL,
    keyPrefixes: [OtariConnect.EU_KEY_PREFIX],
    accessNote: "Billing may be required",
    button: false,
  },
  {
    name: "Google AI Studio",
    keyUrl: "https://aistudio.google.com/apikey",
    router: "https://generativelanguage.googleapis.com/v1beta/openai",
    model: "models/gemini-3.8-flash",
    // AI Studio now creates "AQ." keys; keys made earlier start with "AIza".
    keyPrefixes: ["AIza", "AQ."],
    accessNote: "Free tier",
  },
  {
    name: "Groq",
    keyUrl: "https://console.groq.com/keys",
    router: "https://api.groq.com/openai/v1",
    model: "openai/gpt-oss-120b",
    keyPrefixes: ["gsk_"],
    accessNote: "Free tier",
  },
  // The Connect with OpenRouter button (openrouter-connect.js) gets a key without pasting.
  // This entry is for a pasted OpenRouter key, and it lets the panel recognize either one.
  {
    name: OpenRouterConnect.NAME,
    keyUrl: "https://openrouter.ai/settings/keys",
    router: OpenRouterConnect.ROUTER,
    model: OpenRouterConnect.MODEL,
    keyPrefixes: [OpenRouterConnect.KEY_PREFIX],
    accessNote: "Free tier",
  },
  {
    name: "OpenAI",
    keyUrl: "https://platform.openai.com/api-keys",
    router: "https://api.openai.com/v1",
    model: "gpt-5.5",
    keyPrefixes: ["sk-proj-", "sk-svcacct-"],
    accessNote: "Billing may be required",
  },
  {
    name: "Anthropic",
    keyUrl: "https://console.anthropic.com/settings/keys",
    router: "https://api.anthropic.com/v1",
    model: "claude-sonnet-4-6",
    keyPrefixes: ["sk-ant-"],
    accessNote: "Billing may be required",
  },
];

// The provider whose longest prefix matches the key, so an Otari EU key finds the EU
// entry and not the general "otk_" one.
export function providerForApiKey(apiKey) {
  const key = String(apiKey || "").trim();
  let match = null;
  let matchLength = 0;
  for (const provider of API_KEY_PROVIDERS) {
    for (const prefix of provider.keyPrefixes) {
      if (key.startsWith(prefix) && prefix.length > matchLength) {
        match = provider;
        matchLength = prefix.length;
      }
    }
  }
  return match;
}

// The providers shown as buttons in the settings panel.
export function providerButtons() {
  return API_KEY_PROVIDERS.filter((provider) => provider.button !== false);
}

const BASE_CSS = PRESENTATION_CSS + `
/* Legacy themes get two resizable panes side by side. Composed themes provide
   header/chat/agents mount slots and own their placement; the runtime continues
   to own the components' internal layout and behavior. */
.ns-app{display:grid;
  grid-template-columns:minmax(300px,var(--ns-mainw,1fr)) 8px minmax(220px,var(--ns-railw,340px));
  grid-template-rows:auto 1fr;column-gap:8px;row-gap:12px;height:100%;min-height:0;
  overflow-x:auto;overflow-y:hidden;
  font-family:var(--ns-font,system-ui,sans-serif);color:var(--ns-fg,#1a1a1a);background:var(--ns-bg,#fff);box-sizing:border-box;padding:12px}
.ns-composed-app{min-width:0;min-height:0;font-family:var(--ns-font,system-ui,sans-serif);color:var(--ns-fg,#1a1a1a)}
.ns-composed-app [data-ns-slot]{box-sizing:border-box;min-width:0;min-height:0}
.ns-composed-app [data-ns-slot="chat"]>.ns-chat{width:100%;height:100%;min-height:480px}
.ns-composed-app [data-ns-slot="agents"]>.ns-agents,
.ns-composed-app [data-ns-slot="agents"]>.ns-dev{box-sizing:border-box;width:100%;height:100%;min-height:0}
.ns-composed-app [data-ns-slot="activity"][hidden]{display:none!important}
.ns-header{grid-column:1/-1;display:flex;align-items:center;gap:12px;border-bottom:2px solid var(--ns-accent,var(--ns-primary,#2563eb));background:var(--ns-header-bg,transparent);color:var(--ns-header-fg,inherit);padding:var(--ns-header-pad,0 0 8px)}
.ns-header .ns-logo{height:32px}
.ns-title{font-weight:700;font-size:18px}
.ns-main{grid-column:1;grid-row:2;min-height:0;min-width:0;overflow:hidden;display:flex;justify-content:center}
.ns-main>.ns-chat{flex:1 1 auto;width:100%;max-width:1100px;min-width:0;min-height:0}
.ns-split{grid-column:2;grid-row:2;align-self:stretch;width:8px;justify-self:center;border-radius:6px;cursor:col-resize;background:var(--ns-border,#e2e2e2);opacity:.5;transition:opacity .15s,background .15s;touch-action:none}
.ns-split:hover,.ns-split.dragging{opacity:1;background:var(--ns-primary,#2563eb)}
.ns-agents{grid-column:3;grid-row:2;display:flex;flex-direction:column;gap:10px;border:1px solid var(--ns-border,#e2e2e2);border-radius:12px;padding:12px;background:var(--ns-panelbg,#fbfcfe);min-height:0;min-width:0;overflow:auto}
:is(.ns-app,.ns-composed-app)[data-dev="true"] .ns-agents{display:none}
.ns-agents h3{margin:0;font-size:13px;font-weight:600;color:var(--ns-muted,#5d5f5d);letter-spacing:0.01em}
.ns-status{font-size:13px;color:var(--ns-fg,#333);display:flex;align-items:center;gap:8px;min-height:20px}
.ns-status[hidden]{display:none!important}
.ns-status .ns-spin{width:12px;height:12px;border:2px solid var(--ns-primary,#2563eb);border-top-color:transparent;border-radius:50%;animation:ns-spin .8s linear infinite;display:none}
.ns-status.busy .ns-spin{display:inline-block}
@keyframes ns-spin{to{transform:rotate(360deg)}}
.ns-anodes-grid{display:grid;grid-template-columns:1fr;gap:10px;align-items:start}
.ns-solo-note{margin:0;padding:14px 16px;border:1px solid var(--ns-border,#d9dad7);border-radius:10px;background:var(--ns-msgbg,#fff);font-size:13.5px;line-height:1.5;color:var(--ns-muted,#5d5f5d)}
.ns-anode{border:1px solid var(--ns-border,#d9dad7);border-radius:14px;background:var(--ns-msgbg,#fff);overflow:hidden;transition:border-color .15s ease,background-color .15s ease}
.ns-anode.is-open{border-color:color-mix(in srgb,var(--ns-fg,#313331) 35%,var(--ns-border,#d9dad7))}
.ns-anode-trigger{display:flex;align-items:center;gap:12px;width:100%;min-height:60px;padding:10px 12px;border:0;background:transparent;color:inherit;font-family:inherit;text-align:left;cursor:pointer;transition:background-color .15s ease}
.ns-anode-trigger:hover{background:color-mix(in srgb,var(--ns-fg,#313331) 5%,transparent)}
.ns-anode-trigger:focus-visible{outline:2px solid var(--ns-primary,#57615b);outline-offset:-2px}
.ns-anode .ns-aicon{display:inline-flex;align-items:center;justify-content:center;width:36px;height:36px;border-radius:8px;background:var(--ns-bg,#f5f3f1);color:var(--ns-primary,#57615b);flex-shrink:0}
.ns-anode.is-primary .ns-aicon{background:color-mix(in srgb,var(--ns-primary,#57615b) 16%,var(--ns-msgbg,#fff));color:var(--ns-fg,#313331)}
.ns-anode .ns-ameta{flex:1;min-width:0}
.ns-anode .ns-aname{font-weight:600;font-size:14px;line-height:20px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;color:var(--ns-fg,#313331)}
.ns-anode .ns-arole{font-size:13px;line-height:18px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;color:var(--ns-muted,#5d5f5d)}
.ns-anode-right{display:flex;align-items:center;gap:8px;flex-shrink:0}
.ns-status-pill{display:inline-flex;align-items:center;gap:5px;padding:3px 8px;border-radius:9999px;font-size:12px;font-weight:500;line-height:16px}
.ns-status-pill[data-status="idle"]{background:color-mix(in srgb,#8f918f 18%,transparent);color:var(--ns-muted,#5d5f5d)}
.ns-status-pill[data-status="working"]{background:color-mix(in srgb,#b47b2b 16%,transparent);color:#9a661e}
.ns-status-pill[data-status="done"]{background:color-mix(in srgb,#3d7a5a 16%,transparent);color:#2e6548}
.ns-anode .ns-adot{width:7px;height:7px;border-radius:9999px;background:currentColor;flex:0 0 auto}
.ns-status-pill[data-status="working"] .ns-adot{animation:ns-calm-pulse 1.8s ease-in-out infinite}
@keyframes ns-calm-pulse{0%,100%{opacity:1;transform:scale(1)}50%{opacity:.45;transform:scale(.85)}}
@media (prefers-reduced-motion:reduce){.ns-status-pill[data-status="working"] .ns-adot{animation:none}}
.ns-anode-chevron{display:inline-flex;align-items:center;justify-content:center;width:24px;height:24px;color:var(--ns-muted,#5d5f5d);transition:transform .2s ease}
.ns-anode.is-open .ns-anode-chevron{transform:rotate(180deg)}
.ns-anode-details{padding:12px 14px 14px;border-top:1px solid var(--ns-border,#d9dad7);background:var(--ns-bg,#f5f3f1);font-size:13px;line-height:18px;display:flex;flex-direction:column;gap:12px}
.ns-anode-details[hidden]{display:none}
.ns-detail-block{display:flex;flex-direction:column;gap:4px}
.ns-detail-label{margin:0;font-size:12px;font-weight:600;color:var(--ns-muted,#5d5f5d)}
.ns-detail-text{margin:0;color:var(--ns-fg,#313331);white-space:pre-wrap;overflow-wrap:anywhere}
.ns-session-list{margin:0;padding:0;list-style:none;display:flex;flex-direction:column;gap:4px}
.ns-session-list li{position:relative;padding-left:14px;color:var(--ns-fg,#313331);overflow-wrap:anywhere}
.ns-session-list li::before{content:"";position:absolute;left:0;top:7px;width:5px;height:5px;border-radius:9999px;background:var(--ns-muted,#8f918f)}
.ns-anode .ns-aaddr{font-size:12px;color:var(--ns-muted,#5d5f5d);overflow-wrap:anywhere;font-family:ui-monospace,monospace}
@keyframes ns-pulse{0%,100%{opacity:1}50%{opacity:.3}}
.ns-modal{position:fixed;inset:0;background:rgba(0,0,0,.45);display:flex;align-items:center;justify-content:center;z-index:50;padding:16px}
.ns-modal[hidden]{display:none}
.ns-modal-card{background:var(--ns-bg,var(--ns-card,#fff));color:var(--ns-fg,inherit);border:1px solid var(--ns-border,#ddd);border-radius:12px;max-width:560px;width:92%;max-height:80vh;overflow:auto;padding:18px;box-shadow:0 12px 40px rgba(0,0,0,.25)}
.ns-modal-card h4{margin:0 0 4px;font-size:16px;color:var(--ns-fg,inherit)}
.ns-modal-card .ns-mrole{font-size:12px;color:var(--ns-muted,#888);margin-bottom:12px}
.ns-modal-card h5{margin:14px 0 6px;font-size:11px;text-transform:uppercase;letter-spacing:.05em;color:var(--ns-muted,#888)}
.ns-modal-card pre{white-space:pre-wrap;background:var(--ns-card,transparent);color:var(--ns-fg,inherit);border:1px solid var(--ns-border,#ddd);border-radius:8px;padding:10px;font-size:12px;line-height:1.4;margin:0}
.ns-mact{font-size:12px;border-left:3px solid var(--ns-border,#ddd);padding:4px 8px;margin:4px 0;background:var(--ns-card,transparent);color:var(--ns-fg,inherit);border-radius:4px}
.ns-modal-close{float:right;border:0;background:transparent;font-size:20px;cursor:pointer;color:var(--ns-muted,#888);line-height:1}
.ns-consent{background:#fffbeb;border:1px solid #f59e0b;max-width:95%}
.ns-consent-title{font-size:14px;margin-bottom:2px}
.ns-consent-sub{font-size:12px;color:var(--ns-muted,#92704a);font-family:ui-monospace,monospace;margin-bottom:6px}
.ns-consent-req{font-size:12px;font-style:italic;color:#555;margin-bottom:8px}
.ns-consent-actions{display:flex;gap:8px}
.ns-consent-actions button{padding:6px 14px;border:0;border-radius:8px;background:var(--ns-primary,#2563eb);color:#fff;font-weight:600;cursor:pointer;font-size:13px}
.ns-consent-actions button.ghost{background:transparent;color:#b45309;border:1px solid #f59e0b}
.ns-consent-done{font-weight:700;color:#166534}
.ns-linker{background:#f0f9ff;border:1px solid #38bdf8;max-width:95%}
.ns-linker-title{font-size:14px;font-weight:700;margin-bottom:4px}
.ns-linker-sub{font-size:12px;color:var(--ns-muted,#555);margin-bottom:8px}
.ns-linker-form{display:flex;gap:8px;flex-wrap:wrap}
.ns-linker-form input{flex:1 1 280px;min-width:0;padding:7px 9px;border:1px solid var(--ns-border,#bbb);border-radius:8px;font-size:13px}
.ns-linker-form button{padding:7px 13px;border:0;border-radius:8px;background:var(--ns-primary,#2563eb);color:#fff;font-weight:600;cursor:pointer}
.ns-linker-form button.ghost{background:transparent;color:var(--ns-muted,#555);border:1px solid var(--ns-border,#bbb)}
.ns-widget{box-sizing:border-box;align-self:flex-start;max-width:95%;min-width:0;overflow-wrap:anywhere;border:1px solid var(--ns-border,#e2e2e2);border-top:3px solid var(--w,var(--ns-primary,#2563eb));border-radius:12px;padding:14px;background:#fff;display:flex;flex-direction:column;gap:8px}
.ns-widget *{box-sizing:border-box}
.ns-widget.done{opacity:.7}
.ns-w-head{display:flex;align-items:center;gap:8px;font-size:15px}
.ns-w-icon{font-size:18px}
.ns-w-desc{font-size:13px;color:var(--ns-muted,#666)}
.ns-w-form{display:flex;flex-direction:column;gap:10px}
.ns-w-row{display:flex;flex-direction:column;gap:3px}
fieldset.ns-w-row{min-width:0;margin:0;padding:0;border:0}
.ns-w-label{font-size:13px;font-weight:600}
.ns-w-fdesc{font-size:11px;color:var(--ns-muted,#999)}
.ns-w-row input[type=text],.ns-w-row input[type=number],.ns-w-row input[type=date],.ns-w-row input[type=time],.ns-w-row select,.ns-w-row textarea{width:100%;max-width:100%;padding:7px 9px;border:1px solid var(--ns-border,#ccc);border-radius:8px;font-size:14px;font-family:inherit}
.ns-w-radio,.ns-w-multi{display:flex;flex-wrap:wrap;gap:10px;font-size:13px}
.ns-w-radio label,.ns-w-multi label,.ns-w-toggle{display:flex;align-items:center;gap:4px}
.ns-w-actions{display:flex;flex-wrap:wrap;gap:8px;margin-top:4px}
.ns-w-btn{padding:8px 16px;border:0;border-radius:8px;background:var(--w,var(--ns-primary,#2563eb));color:#fff;font-weight:600;cursor:pointer;font-size:14px}
.ns-w-btn.ghost{background:transparent;color:var(--ns-muted,#666);border:1px solid var(--ns-border,#ccc)}
.ns-w-btn:disabled,.ns-w-choice:disabled{opacity:.55;cursor:default}
.ns-w-choices{display:flex;flex-direction:column;gap:8px}
.ns-w-choice{text-align:left;padding:10px 12px;border:1px solid var(--ns-border,#ddd);border-radius:10px;background:#fafbfc;cursor:pointer}
.ns-w-choice:hover:not(:disabled){border-color:var(--w,var(--ns-primary,#2563eb));background:#fff}
.ns-w-ctitle{font-weight:600;font-size:14px}
.ns-w-csub{font-size:12px;color:var(--ns-muted,#666)}
.ns-w-cmeta{font-size:12px;font-weight:600;color:var(--w,var(--ns-primary,#2563eb))}
.ns-w-fields{display:flex;flex-direction:column;gap:4px}
.ns-w-field{display:flex;justify-content:space-between;gap:12px;font-size:13px;border-bottom:1px dashed var(--ns-border,#eee);padding:3px 0}
.ns-w-fk{color:var(--ns-muted,#888)}
.ns-w-fv{font-weight:600}
.ns-devtoggle{display:inline-flex;align-items:center;justify-content:space-between;gap:10px;min-height:44px;padding:0 4px;border:0;border-radius:8px;background:transparent;color:var(--ns-muted,#5d5f5d);font-family:inherit;font-size:14px;font-weight:500;cursor:pointer}
.ns-devtoggle:hover{color:var(--ns-fg,#313331)}
.ns-switch-track{position:relative;width:40px;height:24px;border-radius:9999px;background:var(--ns-border,#d9dad7);transition:background-color .15s ease-out;flex-shrink:0}
.ns-devtoggle[aria-checked="true"] .ns-switch-track,.ns-devtoggle.on .ns-switch-track{background:var(--ns-primary,#57615b)}
.ns-switch-thumb{position:absolute;top:4px;left:4px;width:16px;height:16px;border-radius:9999px;background:#fff;transition:transform .15s ease-out;box-shadow:0 1px 2px rgba(0,0,0,.18)}
.ns-devtoggle[aria-checked="true"] .ns-switch-thumb,.ns-devtoggle.on .ns-switch-thumb{transform:translateX(16px)}
.ns-dev{grid-column:3;grid-row:2;display:none;flex-direction:column;gap:12px;min-height:0;min-width:0;overflow:auto}
:is(.ns-app,.ns-composed-app)[data-dev="true"] .ns-dev{display:flex}
:is(.ns-app,.ns-composed-app):not([data-dev="true"]) .ns-breadcrumb{display:none}
.ns-breadcrumb{font-size:12px;color:var(--ns-muted,#666);font-family:ui-monospace,monospace}
.ns-llmbadge{margin-left:auto;font-size:12px;font-weight:700;padding:3px 10px;border-radius:12px}
.ns-llmbadge.mock{background:#fef3c7;color:#b45309;border:1px solid #f59e0b}
.ns-llmbadge.real{background:#dcfce7;color:#166534;border:1px solid #16a34a}
.ns-llmbadge.pending{background:#e0f2fe;color:#075985;border:1px solid #38bdf8}
.ns-llmbadge.error{background:#fee2e2;color:#991b1b;border:1px solid #ef4444}
.ns-chat{display:flex;flex-direction:column;border:1px solid var(--ns-border,#e2e2e2);border-radius:10px;overflow:hidden;min-height:0}
.ns-msgs{flex:1;overflow:auto;padding:12px;display:flex;flex-direction:column;gap:10px}
.ns-msgs:has(.ns-msg.user) > .ns-msg[data-greeting="true"],
.ns-msgs:has(.psa-start) > .ns-msg[data-greeting="true"]{display:none}
.ns-msg[data-greeting="true"]{align-self:center;text-align:center;max-width:340px;margin:auto 0;padding:12px 16px;background:transparent;border:0;color:var(--ns-muted,#6b7280);font-size:14px;line-height:1.5;opacity:.72}
.ns-msg{max-width:85%;padding:8px 12px;border-radius:var(--ns-radius,12px);white-space:pre-wrap;line-height:1.4}
.ns-msg.user{align-self:flex-end;background:var(--ns-user-bg,var(--ns-primary,#2563eb));color:var(--ns-user-fg,#fff)}
.ns-msg.bot{align-self:flex-start;background:var(--ns-msgbg,#f1f3f5)}
.ns-msg.ns-error{user-select:text;overflow-wrap:anywhere;display:flex;flex-direction:column;gap:6px;max-width:100%}
.ns-error-more summary{cursor:pointer;font-size:.9em;opacity:.8}
.ns-error-more pre{margin:6px 0 0;padding:8px;max-height:16em;overflow:auto;white-space:pre-wrap;overflow-wrap:anywhere;font:12px/1.4 ui-monospace,monospace;background:rgba(127,127,127,.12);border-radius:6px;user-select:text}
.ns-error-copy{align-self:flex-start;font:inherit;font-size:.85em;padding:2px 10px;border-radius:999px;border:1px solid currentColor;background:transparent;color:inherit;cursor:pointer;opacity:.85}
.ns-turn-status{display:flex;align-items:center;gap:8px;max-width:min(85%,680px);min-width:0;white-space:normal;color:var(--ns-muted,#666)}
.ns-turn-status-spinner{width:12px;height:12px;flex:0 0 12px;border:2px solid var(--ns-primary,#2563eb);border-top-color:transparent;border-radius:50%;animation:ns-spin .8s linear infinite}
.ns-turn-status-text{min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;font-size:13px}
.ns-turn-status-col{display:flex;flex-direction:column;min-width:0;flex:1}
.ns-turn-status-peek{min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;font-size:12px;font-style:italic;opacity:.75}
.ns-turn-status-peek:empty{display:none}
.ns-turn-status-clock{flex:none;font-size:12px;font-variant-numeric:tabular-nums;opacity:.7}
.ns-turn-status-note{font-size:12px;font-weight:600}
.ns-turn-status-note:empty{display:none}
.ns-msg.bot.ns-steps-msg{padding:0;background:transparent;max-width:min(85%,680px);white-space:normal}
.ns-steps{font-size:12.5px;color:var(--ns-muted,#666)}
.ns-steps summary{cursor:pointer;width:max-content;max-width:100%;padding:2px 8px;border-radius:999px;list-style-position:inside}
.ns-steps summary:hover{background:color-mix(in srgb,currentColor 10%,transparent)}
.ns-steps summary:focus-visible{outline:2px solid var(--ns-primary,#2563eb);outline-offset:1px}
.ns-steps-list{margin:4px 0 2px;padding:6px 10px 6px 28px;border-left:2px solid var(--ns-border,#e2e2e2);display:flex;flex-direction:column;gap:3px}
.ns-step-time{font-variant-numeric:tabular-nums;opacity:.8}
.ns-step-failed .ns-step-state{color:var(--ns-danger,#b42318);font-weight:600}
.ns-step-skipped .ns-step-state{font-style:italic}
.ns-step-running .ns-step-state{font-style:italic}
.ns-msg.bot.ns-streaming::after{content:"▍";animation:ns-blink 1s steps(2) infinite;margin-left:1px}
@keyframes ns-blink{50%{opacity:0}}
@media (prefers-reduced-motion:reduce){.ns-msg.bot.ns-streaming::after{animation:none}}
.ns-inputbar{position:relative;display:flex;flex-wrap:wrap;gap:8px;padding:10px;border-top:1px solid var(--ns-border,#e2e2e2)}
.ns-mention-menu{position:absolute;left:10px;right:10px;bottom:calc(100% + 6px);z-index:25;display:flex;flex-direction:column;gap:2px;max-height:240px;overflow-y:auto;padding:6px;border:1px solid var(--ns-border,#d9dad7);border-radius:12px;background:var(--ns-msgbg,#fff);box-shadow:0 8px 24px rgba(0,0,0,.14)}
.ns-mention-menu[hidden]{display:none}
.ns-mention-item{display:flex;align-items:center;justify-content:space-between;gap:10px;width:100%;min-height:44px;padding:8px 12px;border:0;border-radius:8px;background:transparent;color:var(--ns-fg,#313331);font:inherit;text-align:left;cursor:pointer}
.ns-mention-item:hover,.ns-mention-item[aria-selected="true"]{background:color-mix(in srgb,var(--ns-primary,#57615b) 14%,var(--ns-msgbg,#fff))}
.ns-mention-handle{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:12.5px;font-weight:500;color:var(--ns-primary,#57615b);white-space:nowrap}
.ns-mention-meta{display:flex;flex-direction:column;min-width:0;flex:1}
.ns-mention-label{font-size:13.5px;font-weight:600;color:var(--ns-fg,#313331);white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.ns-mention-role{font-size:12px;color:var(--ns-muted,#5d5f5d);white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.ns-inputbar input{flex:1 1 220px;min-width:0;padding:8px 10px;border:1px solid var(--ns-border,#ccc);border-radius:8px;font-size:14px}
.ns-inputbar button{padding:8px 16px;background:var(--ns-primary,#2563eb);color:#fff;border:0;border-radius:8px;cursor:pointer;font-weight:600}
.ns-inputbar button:disabled{opacity:.5;cursor:default}
.ns-inputbar[data-turn-active="true"]{border-top-color:color-mix(in srgb,var(--ns-primary,#2563eb) 45%,var(--ns-border,#e2e2e2))}
.ns-inputbar[data-turn-active="true"] .ns-input{box-shadow:0 0 0 2px color-mix(in srgb,var(--ns-primary,#2563eb) 12%,transparent)}
.ns-send.ns-send-steering{background:var(--ns-accent,var(--ns-primary,#2563eb))}
.ns-msg.user.ns-steering-message{outline:1px solid color-mix(in srgb,currentColor 35%,transparent);outline-offset:-3px}
.ns-queue-tag{display:flex;align-items:center;justify-content:flex-end;gap:8px;margin-top:6px;font-size:12px;opacity:.85}
.ns-queue-cancel{min-height:26px;padding:2px 10px;font:inherit;font-weight:600;border-radius:999px;border:1px solid currentColor;background:transparent;color:inherit;cursor:pointer}
.ns-msg.user.ns-withdrawn{opacity:.55}
.ns-msg-meta{display:flex;align-items:center;gap:8px;margin-top:8px;font-size:12px;line-height:16px;opacity:.75;white-space:normal}
.ns-msg-copy,.ns-msg-retry{position:static;display:inline-flex;align-items:center;justify-content:center;flex:none;width:28px;height:28px;min-width:28px;min-height:28px;padding:4px;border:0;border-radius:6px;background:transparent;box-shadow:none;color:inherit;line-height:1;cursor:pointer;box-sizing:border-box}
.ns-msg-copy:hover,.ns-msg-retry:hover{background:rgba(127,127,127,.14)}
.ns-msg-copy svg,.ns-msg-retry svg{width:16px!important;height:16px!important;max-width:16px;max-height:16px;display:block;flex-shrink:0}
.ns-msg-failed{display:inline-flex;align-items:center;gap:4px;font-size:12px;line-height:16px;color:#b45309}
.ns-msg-failed svg{width:14px!important;height:14px!important;max-width:14px;max-height:14px;display:block;flex-shrink:0}
.ns-setup-banner{display:flex;align-items:center;gap:10px;padding:10px 14px;border-bottom:1px solid var(--ns-border,#e5e7eb);background:rgba(245,158,11,.10);color:var(--ns-fg,inherit);font-size:13px;line-height:18px}
.ns-setup-banner[hidden]{display:none}
.ns-setup-banner svg{width:16px!important;height:16px!important;max-width:16px;max-height:16px;flex:none;color:#b45309}
.ns-setup-banner-text{flex:1;min-width:0}
.ns-setup-banner-btn{flex:none;border:1px solid currentColor;border-radius:6px;background:transparent;color:inherit;font:500 12px/16px inherit;padding:5px 10px;cursor:pointer;white-space:nowrap}
.ns-msg-meta a{color:inherit}
.ns-journal-sep{align-self:center;margin:6px 0;font-size:12px;opacity:.7}
.ns-journal-sep::before,.ns-journal-sep::after{content:"—";margin:0 8px}
.ns-msg.bot.ns-interrupted{font-style:italic}
.ns-msg.bot.ns-interrupted button{font-style:normal;margin-top:6px}
.ns-msg.bot.ns-private-note{border:1px dashed var(--ns-border,#c8c8c8);background:transparent}
.ns-private-note strong{display:block;font-size:13px;margin-bottom:4px}
.ns-private-note .ns-private-value{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-weight:600;letter-spacing:.03em}
.ns-right{display:flex;flex-direction:column;gap:12px;min-height:0}
.ns-graph{border:1px solid var(--ns-border,#e2e2e2);border-radius:10px;padding:10px;font-size:13px}
.ns-graph h3,.ns-log h3{margin:0 0 8px;font-size:12px;text-transform:uppercase;letter-spacing:.05em;color:var(--ns-muted,#888)}
.ns-node{display:inline-block;margin:3px;padding:4px 8px;border-radius:8px;border:1px solid var(--ns-border,#ddd);font-family:ui-monospace,monospace;font-size:12px}
.ns-node.active{background:var(--ns-primary,#2563eb);color:#fff;border-color:var(--ns-primary,#2563eb)}
.ns-node.origin{background:#fef3c7;border-color:#f59e0b}
/* hierarchical agent graph: boxes joined by elbow connectors, active box glows */
.ns-tree,.ns-tchildren{list-style:none;margin:0;padding:0}
.ns-tree li{position:relative}
.ns-tchildren{margin-left:11px;padding-left:16px;border-left:1.5px solid var(--ns-border,#dde3ea)}
.ns-tchildren>li::before{content:"";position:absolute;left:-16px;top:17px;width:13px;height:1.5px;background:var(--ns-border,#dde3ea)}
.ns-tchildren>li:last-child::after{content:"";position:absolute;left:-17.5px;top:18px;bottom:0;width:1.5px;background:var(--ns-panelbg,#fbfcfe)}
.ns-tbox{display:inline-flex;align-items:center;gap:6px;margin:3px 0;padding:5px 10px;border:1px solid var(--ns-border,#dde3ea);border-radius:10px;background:#fff;font-family:ui-monospace,monospace;font-size:12px;position:relative;transition:box-shadow .15s,border-color .15s,background .15s}
.ns-tbox .ns-ticon{font-size:13px;line-height:1}
.ns-tbox .ns-tdot{width:8px;height:8px;border-radius:50%;background:#cbd5e1;margin-left:2px}
.ns-tbox.root{font-weight:700;border-color:var(--ns-primary,#2563eb)}
.ns-tbox.leaf{color:var(--ns-muted,#7a869a);border-style:dashed;background:var(--ns-panelbg,#fafbfe)}
.ns-tbox.active{border-color:var(--ns-primary,#2563eb);background:color-mix(in srgb,var(--ns-primary,#2563eb) 10%,#fff);box-shadow:0 0 0 3px color-mix(in srgb,var(--ns-primary,#2563eb) 20%,transparent)}
.ns-tbox.active .ns-tdot{background:var(--ns-primary,#2563eb);animation:ns-pulse 1s ease-in-out infinite}
.ns-log{flex:1;border:1px solid var(--ns-border,#e2e2e2);border-radius:10px;padding:10px;overflow:auto;min-height:0}
.ns-row{font-family:ui-monospace,monospace;font-size:12px;border-left:3px solid #cbd5e1;padding:4px 8px;margin:3px 0;background:#fafafa;border-radius:4px;cursor:pointer}
.ns-row .ns-tag{font-weight:700;margin-right:6px}
.ns-row .ns-meta{color:var(--ns-muted,#888)}
.ns-row.k-run{border-left-color:#7c3aed}
.ns-row.k-agent{border-left-color:#2563eb}
.ns-row.k-model_call{border-left-color:#0891b2}
.ns-row.k-tool,
.ns-row.k-tool_call{border-left-color:#16a34a}
.ns-row.k-rest_call{border-left-color:#ca8a04}
.ns-row.k-remote_fetch{border-left-color:#db2777}
.ns-row.k-remote_call{border-left-color:#db2777;background:#fdf2f8}
.ns-row.k-mcp_call{border-left-color:#0d9488;background:#f0fdfa}
.ns-row.k-error,.ns-row.status-error{border-left-color:#dc2626;background:#fef2f2}
.ns-row pre{margin:6px 0 0;white-space:pre-wrap;word-break:break-word;background:#fff;border:1px solid #eee;border-radius:4px;padding:6px;max-height:240px;overflow:auto}
.ns-toolbar{display:flex;gap:8px;align-items:center;margin-bottom:6px}
.ns-toolbar input{font-size:12px;padding:4px 6px;border:1px solid #ccc;border-radius:6px}
.ns-pill{font-size:11px;padding:1px 6px;border-radius:10px;background:#eef;color:#446;margin-left:6px}
.ns-settings{border-top:1px solid var(--ns-border,#e2e2e2);font-size:12px}
.ns-settings summary{padding:6px 10px;cursor:pointer;color:var(--ns-muted,#666)}
.ns-settings-body{padding:6px 10px;display:flex;flex-direction:column;gap:6px}
.ns-settings-body label{display:flex;flex-direction:column;gap:2px;color:var(--ns-muted,#666)}
.ns-settings-body input[type=text],.ns-settings-body input[type=password],.ns-settings-body input:not([type]),.ns-settings-body select{padding:5px 7px;border:1px solid var(--ns-border,#ccc);border-radius:6px;font-size:12px}
.ns-settings-body .ns-row-inline{flex-direction:row;align-items:center;gap:6px}
.ns-settings-body button{padding:6px 12px;background:var(--ns-primary,#2563eb);color:#fff;border:0;border-radius:6px;cursor:pointer;align-self:flex-start}
.ns-settings-body button.ghost{background:transparent;color:var(--ns-muted,#666);border:1px solid var(--ns-border,#ccc)}
.ns-profile-actions{display:flex;flex-wrap:wrap;gap:6px;align-items:center}
.ns-key-help{padding:10px;border:1px solid color-mix(in srgb,var(--ns-primary,#2563eb) 30%,var(--ns-border,#ccc));border-radius:8px;background:color-mix(in srgb,var(--ns-primary,#2563eb) 6%,var(--ns-panelbg,#fff));display:flex;flex-direction:column;gap:6px}
.ns-key-help[hidden]{display:none}
.ns-key-help p{margin:0;line-height:1.45}
.ns-key-help>a{color:var(--ns-primary,#2563eb);font-weight:600}
.ns-key-providers{display:flex;flex-wrap:wrap;gap:6px}
.ns-key-providers a{padding:6px 9px;border:1px solid var(--ns-primary,#2563eb);border-radius:6px;color:var(--ns-primary,#2563eb);font-weight:600;text-decoration:none;background:var(--ns-panelbg,#fff)}
.ns-key-providers small{display:block;color:var(--ns-muted,#777);font-size:10px;font-weight:400;margin-top:2px}
.ns-in-use{font-size:12px;font-weight:600;color:var(--ns-fg,#333);overflow-wrap:anywhere}
.ns-start-actions{display:flex;flex-wrap:wrap;align-items:center;gap:8px}
.ns-start-actions button{align-self:center}
.ns-or{color:var(--ns-muted,#666)}
.ns-openrouter-key{display:flex;flex-direction:column;gap:2px}
.ns-openrouter-key[hidden]{display:none}
.ns-openrouter-key a{color:var(--ns-primary,#2563eb);font-weight:600}
.ns-otari-key{display:flex;flex-direction:column;gap:2px}
.ns-otari-key[hidden]{display:none}
.ns-otari-key a{color:var(--ns-primary,#2563eb);font-weight:600}
.ns-settings-advanced{border-top:1px solid var(--ns-border,#e2e2e2);margin-top:2px}
.ns-settings-advanced>summary{padding:7px 0;color:var(--ns-muted,#666)}
.ns-settings-advanced-body{display:flex;flex-direction:column;gap:6px;padding:2px 0 4px}
.ns-ai-choice{gap:10px}
.ns-choice{border:1px solid var(--ns-border,#ddd);border-radius:12px;padding:12px;display:flex;flex-direction:column;gap:10px}
.ns-choice.on{border:2px solid var(--ns-primary,#2563eb);padding:11px}
.ns-settings-body label.ns-choice-head{flex-direction:row;align-items:center;gap:10px;cursor:pointer;color:inherit}
.ns-choice-text{display:flex;flex-direction:column;gap:2px;min-width:0}
.ns-choice-title{display:flex;flex-wrap:wrap;align-items:center;gap:6px}
.ns-choice-name{font-weight:700}
.ns-choice-desc{color:var(--ns-muted,#666)}
.ns-badge{font-size:11px;font-weight:700;border-radius:999px;padding:1px 8px;border:1px solid currentColor}
.ns-choice-note{border-top:1px solid var(--ns-border,#ddd);padding-top:8px;font-weight:600}
.ns-choice-note[hidden],.ns-own-form[hidden],.ns-in-use[hidden]{display:none}
.ns-own-form{border-top:1px solid var(--ns-border,#ddd);padding-top:10px;display:flex;flex-direction:column;gap:10px}
.ns-field{display:flex;flex-direction:column;gap:4px}
.ns-field-row{display:flex;align-items:center;justify-content:space-between;gap:8px}
.ns-key-row{display:flex;gap:6px;align-items:center}
.ns-key-row input{flex:1;min-width:0}
.ns-settings-body button.ns-mini{padding:3px 10px;font-size:12px;background:transparent;color:inherit;border:1px solid var(--ns-border,#ccc);border-radius:999px;align-self:center}
.ns-mono{font-family:ui-monospace,monospace}
.ns-test{display:inline-flex;align-items:center;gap:6px;font-size:12px;font-weight:600;color:var(--ns-muted,#666)}
.ns-test-dot{width:8px;height:8px;border-radius:50%;background:#f4a261}
.ns-test[data-state="ok"] .ns-test-dot{background:#4ade80}
.ns-test[data-state="bad"] .ns-test-dot{background:#e07a5f}
.ns-test[data-state="busy"] .ns-test-dot{background:#7fa8d4}
details.ns-key-help>summary{cursor:pointer;font-weight:600}
.ns-hint{font-size:11px;color:var(--ns-muted,#777);margin-top:-2px}
.ns-hint.warn{color:#b45309;font-weight:600}
`;

const KIND_TAG = {
  run: "RUN",
  compile: "COMPILE",
  agent: "AGENT",
  model_call: "LLM",
  tool_call: "TOOL",
  rest_call: "REST",
  remote_fetch: "FETCH",
  remote_call: "REMOTE CALL",
  mcp_call: "MCP",
  tool_result: "RESULT",
};

// labels: the panel's words, read when shown, so a site can translate the running turn's
// status and steps too (keys of TURN_WORDS in turn-steps.js).
export function mountApp(root, { engine, trace, manifest, connect = null, provider = null, renderProvider = null, labels = null }) {
  // A strict page policy (style-src 'self') blocks an inline <style>, which left the
  // runtime unstyled. A constructed stylesheet is not inline markup, so policies allow
  // it; an older browser without one still gets the <style>.
  if (!document.__nsBaseCss) {
    let adopted = false;
    try {
      const sheet = new CSSStyleSheet();
      sheet.replaceSync(BASE_CSS);
      document.adoptedStyleSheets = [...document.adoptedStyleSheets, sheet];
      adopted = true;
    } catch {}
    if (!adopted) {
      const style = document.createElement("style");
      style.textContent = BASE_CSS;
      document.head.appendChild(style);
    }
    document.__nsBaseCss = true;
  }

  const theme = manifest?.theme || {};
  if (theme.primary) root.style.setProperty("--ns-primary", theme.primary);

  const net = engine.top?.network;
  const title = manifest?.networks?.[0]?.description || net?.name || "Agent network";
  // A key is needed, except for a model server on this computer, which may take none.
  const hasUsableSetup = () => !!(engine.byokKey && engine.byokKey !== "demo")
    || (!engine.byokKey && !!engine.routerOverride && mayGoWithoutKey(engine.routerOverride));
  const needsByok = !engine.mockLLM && !engine.publisherFundedLLM && !hasUsableSetup();
  const chatSlot = root.querySelector('[data-ns-slot="chat"]');
  const agentsSlot = root.querySelector('[data-ns-slot="agents"]');
  const activitySlot = root.querySelector('[data-ns-slot="activity"]');
  const composed = Boolean(chatSlot && agentsSlot);
  // Prompt v13 gives themes a dedicated settings mount. Older composed themes and
  // the fixed shell have no such slot, so their settings stay beneath the chat.
  const settingsSlot = composed ? root.querySelector('[data-ns-slot="settings"]') : null;
  // Two choices, as cards: the helper this site pays for (when its manifest has
  // one), or the visitor's own AI endpoint with its saved profiles.
  const siteRoute = manifest?.llm_router?.publisher_funded === true && manifest?.llm_router?.mock !== true;
  const brandName = String(manifest?.brand || net?.name || "this site").replace(/^[^\p{L}\p{N}]+/u, "").trim() || "this site";
  const ownActive = !siteRoute || !engine.publisherFundedLLM;
  // The AI provider draws its picker in the settings: the site's provider (for example
  // connect-llm-provider, see ../providers/connect-llm-provider.js), a renderProvider
  // callback, or the built-in form for an OpenAI-compatible server. renderProvider false
  // leaves the picker out.
  const plugin = renderProvider === false ? null
    : typeof renderProvider === "function" ? { mount: renderProvider }
    : provider || ownServerProvider();
  // The provider may say in its own words how to start.
  const setupMessage = typeof plugin?.setupMessage === "string" && plugin.setupMessage
    ? plugin.setupMessage
    : `To start, choose your AI in ⚙ ${AI_MODEL_SETTINGS_LABEL}. Your key is saved in this browser.`;
  const settingsBodyHtml = `
    <div class="ns-settings-body ns-ai-choice">
      ${plugin ? '<div id="ns-provider-mount" tabindex="-1"></div>' : ""}
      <div id="ns-profile-hint" class="ns-hint" role="status" hidden></div>
    </div>`;
  const settingsHtml = `
    <details class="ns-settings">
      <summary>⚙ ${AI_MODEL_SETTINGS_LABEL}</summary>
      ${settingsBodyHtml}
    </details>`;

  const headerHtml = `
    <div class="ns-header">
      ${theme.logo ? `<img class="ns-logo" src="${escapeHtml(theme.logo)}" alt="logo">` : ""}
      <div class="ns-title">${escapeHtml(manifest?.brand || net?.name || "neuro-san-web")}</div>
      ${engine.mockLLM
        ? `<div class="ns-llmbadge mock" title="The default router is a deterministic mock — it ignores the model name. Add a real key + router in ⚙ settings.">⚠ MOCK LLM — no real model</div>`
        : needsByok
          ? `<div class="ns-llmbadge error" title="${escapeHtml(setupMessage)}">API key required</div>`
        : `<div class="ns-llmbadge pending" title="Configured router: ${escapeHtml(engine.top?.llm?.baseUrl || "")}. It will be verified by the first response.">LLM configured — awaiting verification</div>`}
      <div class="ns-breadcrumb" id="ns-breadcrumb">${escapeHtml(location.host)}</div>
      <button type="button" class="ns-devtoggle" id="ns-devtoggle" role="switch" aria-checked="false" title="Show the technical execution trace"><span class="ns-devtoggle-label">Developer view</span><span class="ns-switch-track" aria-hidden="true"><span class="ns-switch-thumb"></span></span></button>
    </div>`;
  const COPY_ICON = '<svg viewBox="0 0 24 24" width="16" height="16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><rect x="9" y="9" width="11" height="11" rx="2"/><path d="M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1"/></svg>';
  const RETRY_ICON = '<svg viewBox="0 0 24 24" width="16" height="16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M21 12a9 9 0 1 1-2.64-6.36"/><polyline points="21 3 21 9 15 9"/></svg>';
  const WARN_ICON = '<svg viewBox="0 0 24 24" width="14" height="14" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M10.29 3.86 1.82 18a2 2 0 0 0 1.71 3h16.94a2 2 0 0 0 1.71-3L13.71 3.86a2 2 0 0 0-3.42 0z"/><line x1="12" y1="9" x2="12" y2="13"/><line x1="12" y1="17" x2="12.01" y2="17"/></svg>';
  const CHECK_ICON = '<svg viewBox="0 0 24 24" width="16" height="16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><polyline points="20 6 9 17 4 12"/></svg>';
  const setupBannerHtml = `<div class="ns-setup-banner" id="ns-setup-banner" role="status"${needsByok ? "" : " hidden"}>${WARN_ICON}<span class="ns-setup-banner-text">No AI model connected yet. Connect a provider or add an API key in settings to send messages.</span><button type="button" class="ns-setup-banner-btn" id="ns-setup-banner-btn">Assistant settings</button></div>`;
  const chatHtml = `
    <div class="ns-chat">
      ${setupBannerHtml}
      <div class="ns-msgs" id="ns-msgs">
        <div class="ns-msg bot" data-greeting="true">${escapeHtml(title)}\n\nAsk me anything to see the web of agents in action.</div>
      </div>
      ${settingsSlot ? "" : settingsHtml}
      <div class="ns-inputbar" data-turn-active="false">
        <div class="ns-mention-menu" id="ns-mention-menu" role="listbox" aria-label="Available agents" hidden></div>
        <input id="ns-input" class="ns-input" placeholder="Ask anything, or type @ for an agent" autocomplete="off" data-bwignore data-lpignore="true" data-1p-ignore aria-autocomplete="list" aria-controls="ns-mention-menu" aria-expanded="false" />
        <button id="ns-send" class="ns-send" aria-label="Send message"><svg viewBox="0 0 24 24" width="20" height="20" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M12 19V5"/><path d="M5 12l7-7 7 7"/></svg></button>
        <button id="ns-newchat" hidden aria-hidden="true" tabindex="-1" title="Clear conversation history">New chat</button>
      </div>
    </div>`;
  const agentsHtml = `
    <aside class="ns-agents">
      <h3>Who helps with your question</h3>
      <div class="ns-status" id="ns-status" hidden><span class="ns-spin"></span><span id="ns-status-text">Ready when you are.</span></div>
      <div id="ns-anodes"></div>
    </aside>`;
  const devHtml = `
    <aside class="ns-dev">
      <div class="ns-graph" id="ns-graph"><h3>Agent graph &amp; origins</h3><div id="ns-nodes"></div></div>
      <div class="ns-log" id="ns-log">
        <div class="ns-toolbar">
          <h3 style="margin:0">Execution log</h3>
          <span class="ns-pill" id="ns-count">0 events</span>
          <button type="button" id="ns-copylog" class="ns-copylog" style="margin-left:auto;font-size:12px">Copy log</button>
          <button type="button" id="ns-export" style="font-size:12px">Export JSON</button>
        </div>
        <div id="ns-rows"></div>
      </div>
    </aside>`;
  const modalHtml = `<div class="ns-modal" id="ns-modal" hidden><div class="ns-modal-card" id="ns-modal-card"></div></div>`;

  let app;
  if (composed) {
    let headerSlot = root.querySelector('[data-ns-slot="header"]');
    if (!headerSlot) {
      headerSlot = document.createElement("div");
      headerSlot.dataset.nsSlot = "header";
      root.prepend(headerSlot);
    }
    root.classList.add("ns-composed-app");
    root.dataset.nsLayout = "composed";
    root.dataset.dev = "false";
    headerSlot.innerHTML = trustedHtml(headerHtml);
    chatSlot.innerHTML = trustedHtml(chatHtml);
    agentsSlot.innerHTML = trustedHtml(agentsHtml + devHtml);
    if (settingsSlot) {
      // A theme can wrap the empty slot in native <details>/<summary> to choose
      // its own gear label and drawer placement. Otherwise the runtime supplies
      // the accessible default disclosure component inside the chosen slot.
      const disclosure = settingsSlot.closest("details");
      // data-ns-bare: the page gives the settings their own sheet, so no disclosure at all.
      if (settingsSlot.dataset.nsBare !== undefined) {
        settingsSlot.innerHTML = trustedHtml(settingsBodyHtml);
      } else if (disclosure && root.contains(disclosure)) {
        disclosure.classList.add("ns-settings");
        if (needsByok) disclosure.open = true;
        settingsSlot.innerHTML = trustedHtml(settingsBodyHtml);
      } else {
        settingsSlot.innerHTML = trustedHtml(settingsHtml);
      }
    }
    if (activitySlot) {
      // Theme prompt v10 briefly exposed a separate activity rail. Keep those
      // themes valid, but retire the empty rail now that status lives in chat.
      activitySlot.replaceChildren();
      activitySlot.hidden = true;
    }
    root.insertAdjacentHTML("beforeend", trustedHtml(modalHtml));
    app = root;
  } else {
    root.removeAttribute("data-ns-layout");
    root.innerHTML = trustedHtml(`
      <div class="ns-app" data-dev="false">
        ${headerHtml}
        <main class="ns-main">${chatHtml}</main>
        <div class="ns-split" id="ns-split" role="separator" aria-orientation="vertical" tabindex="0" title="Drag to resize the panels"></div>
        ${agentsHtml}
        ${modalHtml}
        ${devHtml}
      </div>`);
    app = root.querySelector(".ns-app");
  }

  const msgs = root.querySelector("#ns-msgs");
  const rows = root.querySelector("#ns-rows");
  const nodesEl = root.querySelector("#ns-nodes");
  const input = root.querySelector("#ns-input");
  const sendBtn = root.querySelector("#ns-send");
  const inputBar = root.querySelector(".ns-inputbar");
  const newChatBtn = root.querySelector("#ns-newchat");
  const countEl = root.querySelector("#ns-count");
  const breadcrumb = root.querySelector("#ns-breadcrumb");

  // The chat survives a reload: requests, replies and the page each was asked on
  // are kept in this browser (localStorage), with the conversation the model
  // reads, so a follow-up still has its context. Private notes (sly_data) and
  // widgets are never kept. "New chat" forgets it all.
  const journalKey = "nsweb-chat:" + (net?.name || "default");
  const journalStore = (() => { try { return window.localStorage; } catch { return null; } })();
  let journal = [];
  try { journal = JSON.parse(journalStore?.getItem(journalKey) || "[]").log || []; } catch { journal = []; }
  const saveJournal = () => {
    journal = journal.slice(-80);
    const history = (engine.history || []).slice(-24).map((m) => ({ role: m.role, content: String(m.content || "").slice(0, 12000) }));
    for (let keep = journal.length; keep >= 0; keep -= 20) {
      try { journalStore?.setItem(journalKey, JSON.stringify({ v: 1, log: journal.slice(-keep), history })); return; } catch { /* over quota: keep less */ }
    }
  };
  const journalAdd = (entry) => {
    const e = { at: Date.now(), page: location.pathname + location.search, ...entry, text: String(entry.text || "").slice(0, 12000) };
    if (e.debug) e.debug = String(e.debug).slice(0, 6000);
    journal.push(e);
    saveJournal();
    return e;
  };
  // What is typed or prefilled in the box (a story's starter question) is kept
  // too, so a reload from the model settings does not lose it.
  const draftKey = journalKey + ":draft";
  const draftSave = (v) => { try { if (v && v.trim()) journalStore?.setItem(draftKey, v.slice(0, 12000)); else journalStore?.removeItem(draftKey); } catch {} };
  const attachCopyButton = (bubble, getText) => {
    if (!bubble || bubble.querySelector(".ns-msg-copy") || bubble.classList.contains("ns-error")) return;
    let bar = bubble.querySelector(".ns-msg-meta");
    if (!bar) {
      bar = document.createElement("div");
      bar.className = "ns-msg-meta";
      bubble.append(bar);
    }
    const btn = document.createElement("button");
    btn.type = "button";
    btn.className = "ns-msg-copy";
    btn.setAttribute("aria-label", "Copy message");
    btn.title = "Copy";
    btn.innerHTML = trustedHtml(COPY_ICON);
    btn.addEventListener("click", async () => {
      const ok = await copyPlain(getText());
      if (ok) {
        btn.dataset.copied = "true";
        btn.setAttribute("aria-label", "Copied");
        btn.title = "Copied";
        btn.innerHTML = trustedHtml(CHECK_ICON);
        setTimeout(() => {
          delete btn.dataset.copied;
          btn.setAttribute("aria-label", "Copy message");
          btn.title = "Copy";
          btn.innerHTML = trustedHtml(COPY_ICON);
        }, 1800);
      }
    });
    bar.append(btn);
  };
  const attachRetryControls = (bubble, entry) => {
    if (!bubble || bubble.querySelector(".ns-msg-retry")) return;
    let bar = bubble.querySelector(".ns-msg-meta");
    if (!bar) {
      bar = document.createElement("div");
      bar.className = "ns-msg-meta";
      bubble.append(bar);
    }
    const warn = document.createElement("span");
    warn.className = "ns-msg-failed";
    warn.setAttribute("role", "status");
    warn.title = entry.state === "waiting"
      ? "Asked before the AI model was set up"
      : "The page reload cut this request off";
    warn.innerHTML = trustedHtml(`${WARN_ICON}<span>Failed</span>`);
    const retry = document.createElement("button");
    retry.type = "button";
    retry.className = "ns-msg-retry";
    retry.setAttribute("aria-label", "Retry message");
    retry.title = "Retry";
    retry.innerHTML = trustedHtml(RETRY_ICON);
    retry.addEventListener("click", () => {
      if (activeTurnStream) return;
      journal = journal.filter((x) => x !== entry);
      saveJournal();
      bubble.remove();
      runUserTurn(entry.text);
    });
    bar.append(warn, retry);
  };
  const metaLine = (bubble, e) => {
    const m = document.createElement("div");
    m.className = "ns-msg-meta";
    const when = new Date(e.at);
    const time = document.createElement("time");
    time.dateTime = when.toISOString();
    time.textContent = when.toLocaleString([], { month: "short", day: "numeric", hour: "2-digit", minute: "2-digit" });
    m.append(time);
    if (e.page && e.page !== location.pathname + location.search) {
      const a = document.createElement("a");
      a.href = e.page;
      a.textContent = e.page === "/" ? "front page" : e.page;
      a.title = "Asked on this page";
      m.append(" · ", a);
    }
    bubble.append(m);
    if (e.text) attachCopyButton(bubble, () => e.text);
  };

  renderNodes(nodesEl, net, new Set());

  // --- trace rendering -------------------------------------------------------
  const activeOrigins = new Set();
  const activeAgents = new Set();
  let routingViolation = false;
  let count = 0;
  trace.addEventListener("event", (e) => {
    const ev = e.detail;
    count++;
    countEl.textContent = `${count} events`;

    if (ev.phase === "start") {
      if (ev.origin) activeOrigins.add(ev.origin);
      if (ev.kind === "agent" && ev.agent) activeAgents.add(ev.agent);
      addRow(rows, ev, "▶ start");
      if (ev.peerOrigin) breadcrumb.textContent = `${ev.origin} ▸ ${ev.peerOrigin}`;
    } else if (ev.phase === "end") {
      if (ev.kind === "agent" && ev.agent) activeAgents.delete(ev.agent);
      // Authoritative badge: derived from what the LLM endpoint actually returned.
      if (ev.kind === "model_call") {
        const badge = root.querySelector(".ns-llmbadge");
        if (badge) {
          if (ev.status === "error") {
            badge.className = "ns-llmbadge error";
            badge.textContent = "LLM ERROR — not verified";
            badge.title = ev.error || "The configured LLM request failed.";
          } else if (ev.mock) {
            if (!engine.mockLLM) {
              routingViolation = true;
              badge.className = "ns-llmbadge error";
              badge.textContent = "LLM ROUTING ERROR — peer used mock";
              badge.title = `A model call from ${ev.origin || "a linked network"} reached the mock router.`;
            } else {
              badge.className = "ns-llmbadge mock";
              badge.textContent = "⚠ MOCK LLM — no real model";
              badge.title = "The endpoint returned the nsDeploy mock model.";
            }
          } else if (routingViolation) {
            // Keep the violation visible; a later successful call must not hide it.
          } else if (ev.verifiedReal || ev.respModel) {
            badge.className = "ns-llmbadge real";
            badge.textContent = `● real LLM (${ev.respModel || ev.model})`;
            badge.title = `Verified response from ${ev.respModel || ev.model}.`;
            emitModelSummary(ev.respModel || ev.model);
          } else if (ev.phase === "end") {
            badge.className = "ns-llmbadge real";
            const requestedModel = ev.model || engine.modelOverride || "unknown";
            badge.textContent = requestedModel === "unknown"
              ? "LLM active — provider omitted model"
              : `LLM active (requested: ${requestedModel})`;
            badge.title = "The configured non-mock router returned a successful response, but the provider did not identify the actual model.";
            if (requestedModel !== "unknown") emitModelSummary(requestedModel);
          }
        }
      }
      updateRow(rows, ev);
    } else if (ev.phase === "update") {
      // stream chunk: append to the active bot bubble handled via onAnswerDelta
    } else if (ev.phase === "note") {
      addRow(rows, ev, "•");
    }
    renderNodes(nodesEl, net, activeAgents, activeOrigins);
    rows.parentElement.scrollTop = rows.parentElement.scrollHeight;
  });

  // --- transient turn status + generative UI (CRUSE widgets) -----------------
  let currentBot = null;
  let turnStatus = null;
  const turnStatusController = createTurnStatusController({
    words: labels,
    show(text, event) {
      if (!turnStatus) {
        turnStatus = document.createElement("div");
        turnStatus.className = "ns-msg bot ns-turn-status";
        turnStatus.setAttribute("role", "status");
        turnStatus.setAttribute("aria-live", "polite");
        turnStatus.setAttribute("aria-atomic", "true");
        const spinner = document.createElement("span");
        spinner.className = "ns-turn-status-spinner";
        spinner.setAttribute("aria-hidden", "true");
        const copy = document.createElement("span");
        copy.className = "ns-turn-status-text";
        // Seconds since the turn began, so a slow free model still shows life.
        const clock = document.createElement("span");
        clock.className = "ns-turn-status-clock";
        // What a helper agent is writing right now, a line at a time.
        const peek = document.createElement("span");
        peek.className = "ns-turn-status-peek";
        // A short word to the visitor, such as "already sent".
        const note = document.createElement("span");
        note.className = "ns-turn-status-note";
        const col = document.createElement("span");
        col.className = "ns-turn-status-col";
        col.append(copy, peek, note);
        turnStatus.append(spinner, col, clock);
        msgs.appendChild(turnStatus);
      }
      turnStatus.dataset.statusType = event.type;
      turnStatus.querySelector(".ns-turn-status-text").textContent = text;
      if (event.type !== "agent.output.delta") turnStatus.querySelector(".ns-turn-status-peek").textContent = "";
      msgs.scrollTop = msgs.scrollHeight;
    },
    hide() {
      turnStatus?.remove();
      turnStatus = null;
    },
  });
  let validateConfiguredModel = async () => true;
  // Keep the chat to one transient line while the turn is running. The final
  // cleaned answer replaces it atomically when turn.completed arrives.
  engine.onAnswerDelta = undefined;

  let activeTurnStream = null;
  // The question being answered, and a turn that is starting (setup check).
  let activeTurnText = "";
  let turnStarting = null;
  const sameRequest = (a, b) => !!a && !!b
    && a.replace(/\s+/g, " ").trim().toLowerCase() === b.replace(/\s+/g, " ").trim().toLowerCase();
  let noteTimer = 0;
  function flashStatusNote(text) {
    const note = turnStatus?.querySelector(".ns-turn-status-note");
    if (!note) return;
    note.textContent = text;
    clearTimeout(noteTimer);
    noteTimer = setTimeout(() => { note.textContent = ""; }, 4000);
  }
  // The turn's steps, folded: an arrow opens the list of what the agents did, how
  // long each step took and where one failed. Closed by default; a <details>, so
  // the keyboard and screen readers work it as they do any disclosure.
  function startStepsView(t0) {
    const log = createStepLog({ startedAt: t0, words: labels });
    const view = stepsElement(labels);
    msgs.appendChild(view.wrap);
    let running = true;
    const paint = () => { if (running) paintSteps(view, log.rows(), { running, now: Date.now() - t0 }); };
    view.details.addEventListener("toggle", paint);
    paint();
    return {
      log,
      paint,
      // The turn ended: the list moves above the answer (or the error) and keeps its total.
      finish(ok, before) {
        if (!running) return;
        running = false;
        log.finish(ok);
        paintSteps(view, log.rows(), { running: false, total: Date.now() - t0 });
        if (before && before.parentNode === msgs) msgs.insertBefore(view.wrap, before);
        if (!log.size) view.wrap.remove();
      },
      saved: () => ({ total: Date.now() - t0, rows: log.rows().slice(0, STEPS_KEPT) }),
    };
  }
  engine.onActionConfirm = items => reviewActions(items);
  let actionSubmissionBusy = false;
  const idlePlaceholder = input.getAttribute("placeholder") || "Type a request…";
  function setTurnInputState(active) {
    inputBar.dataset.turnActive = String(active);
    inputBar.classList.toggle("ns-steering-active", active);
    sendBtn.classList.toggle("ns-send-steering", active);
    if (active) {
      sendBtn.textContent = "Update";
      sendBtn.setAttribute("aria-label", "Update running request");
    } else {
      sendBtn.innerHTML = trustedHtml('<svg viewBox="0 0 24 24" width="20" height="20" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M12 19V5"/><path d="M5 12l7-7 7 7"/></svg>');
      sendBtn.setAttribute("aria-label", "Send message");
    }
    sendBtn.title = active ? "Add guidance to the running turn" : "Send a new request";
    input.placeholder = active ? "Add guidance while the agents work…" : idlePlaceholder;
    newChatBtn.disabled = active;
  }

  async function runUserTurn(text, interaction) {
    if (actionSubmissionBusy) return false;
    if (interaction?.executeActions) {
      if (activeTurnStream) return false;
      actionSubmissionBusy = true;
      newChatBtn.disabled = true; input.disabled = true; sendBtn.disabled = true;
      try {
        const receipts = await engine.submitActions(interaction);
        if (!receipts) return false;
        const bubble = addBubble(msgs, "bot", "");
        bubble.textContent = receipts.map(r => `${r.action}: ${r.result?.businessOutcome === "unverified" ? "response received; business outcome unverified" : r.status}\n${JSON.stringify(r.result ?? r.error ?? "", null, 2)}`).join("\n\n");
        // Receipts are already in history; the next chat turn can interpret them.
        return true;
      } catch (error) { addBubble(msgs, "bot", error.message); return false; }
      finally { actionSubmissionBusy = false; newChatBtn.disabled = false; input.disabled = false; sendBtn.disabled = false; }
    }
    text = (text || "").trim();
    if (!text || activeTurnStream || turnStarting) return false;
    // Taken at once, before any wait: the question shows, the box empties and the
    // status line starts, so a second press of Send cannot start the same turn again.
    turnStarting = { text };
    const t0 = Date.now();
    input.value = "";
    draftSave("");
    // The same question kept while waiting for a model is asked now: keep it once.
    journal = journal.filter((x) => !(x.role === "user" && x.state === "waiting" && x.text === text));
    const askedBubble = addBubble(msgs, "user", text);
    const asked = journalAdd({ role: "user", text, state: "pending" });
    metaLine(askedBubble, asked);
    setTurnInputState(true);
    turnStatusController.handle({ type: "turn.preparing" });
    let ready = false;
    try { ready = await validateConfiguredModel(); }
    catch { ready = false; }
    finally { turnStarting = null; }
    if (!ready) {
      // Kept so a reload from settings does not lose it; show inline warning + retry right next to copy.
      turnStatusController.clear();
      setTurnInputState(false);
      asked.state = "waiting";
      saveJournal();
      attachRetryControls(askedBubble, asked);
      return false;
    }
    currentBot = null;
    // The engine adds the private context it keeps for this chat.
    // Route directly to the connected LLM unless the user explicitly @mentions an agent.
    const { matched, strippedText } = interaction ? { matched: null, strippedText: text } : parseAgentMentions(text, mentionAgents());
    const promptText = matched && matched.length ? strippedText : text;
    const stream = engine.streamTurn(promptText, { interaction, agents: interaction ? undefined : matched });
    activeTurnStream = stream;
    activeTurnText = text;
    // The steps, folded under the status line, then under the answer.
    const steps = startStepsView(t0);
    // The turn's steps as plain lines, kept for the record of a failed turn too.
    const log = [];
    try {
      let result = null;
      // The reply as it streams in (the front agent's own words), written into its
      // bubble progressively; helper agents' working text shows as a peek line.
      let streamed = "", painted = 0, peekText = "";
      const tick = setInterval(() => {
        const c = turnStatus?.querySelector(".ns-turn-status-clock");
        if (c) c.textContent = Math.round((Date.now() - t0) / 1000) + " s";
        steps.paint();
      }, 1000);
      const paint = () => {
        if (painted === -1) return;
        painted = 0;
        const shown = visibleText(streamed);
        // An envelope or a widget being written is not prose: wait for the end.
        if (!shown || /^\s*[{[]|```cruse/i.test(shown)) return;
        if (!currentBot) { currentBot = addBubble(msgs, "bot", ""); currentBot.classList.add("ns-streaming"); }
        currentBot.textContent = shown;
        msgs.scrollTop = msgs.scrollHeight;
      };
      try {
        for await (const event of stream) {
          if (event.type === "agent.output.delta") {
            if (event.visibility === "user") {
              streamed += event.delta || "";
              if (!painted) painted = requestAnimationFrame(paint);
            } else if (turnStatus) {
              peekText = (peekText + (event.delta || "")).replace(/\s+/g, " ").slice(-140);
              turnStatus.querySelector(".ns-turn-status-peek").textContent = peekText.trim() ? "“…" + peekText.trim() + "”" : "";
            }
            continue;
          }
          if (event.type === "turn.steering.applied") refreshQueued(false);
          if (event.visibility !== "developer" && steps.log.handle(event)) steps.paint();
          if (event.visibility !== "developer") {
            turnStatusController.handle(event);
            const line = statusTextForEvent(event, labels);
            if (line) log.push(`+${((Date.now() - t0) / 1000).toFixed(1)}s ${line}`);
          }
          if (event.type === "turn.completed") result = event.result;
          if (event.type === "turn.failed") log.push(`+${((Date.now() - t0) / 1000).toFixed(1)}s failed: ${event.error?.message || event.message || ""}`);
        }
      } finally {
        clearInterval(tick);
        // Altera News: a paint still queued for the last words would run after the
        // formatted answer below and put the raw Markdown back. Drop it.
        if (painted) cancelAnimationFrame(painted);
        painted = -1;
      }
      if (!result) throw Object.assign(new Error("The agent turn ended without a result."), { log });
      turnStatusController.finalAnswerStarted();
      const clean = visibleText(result.text);
      // Always show the cleaned text — never the raw answer or retained streamed text
      // (which could be an AAOSA envelope / cruse-ui JSON). Empty is fine: widgets carry the turn.
      if (!currentBot) currentBot = addBubble(msgs, "bot", clean);
      currentBot.classList.remove("ns-streaming");
      steps.finish(true, currentBot);
      renderMarkdown(currentBot, clean);
      // For the page's "copy for debugging" option: the question, the raw answer
      // and the steps, kept on the bubble (never sent anywhere).
      currentBot.dataset.debug = JSON.stringify({ question: text, steps: log, seconds: Math.round((Date.now() - t0) / 100) / 10, raw: String(result.text || "").slice(0, 20000) });
      // The host page may keep a record of each turn (Altera News: its server log).
      root.dispatchEvent(new CustomEvent("ns-turn-log", { bubbles: true, detail: { question: text, steps: log, seconds: Math.round((Date.now() - t0) / 100) / 10, reply: clean, raw: String(result.text || "").slice(0, 20000) } }));
      asked.state = "done";
      if (clean) {
        const botEntry = journalAdd({ role: "bot", text: clean, debug: currentBot.dataset.debug, steps: steps.saved() });
        metaLine(currentBot, botEntry);
      } else {
        saveJournal();
      }
      if (!clean) { steps.finish(true, currentBot.nextSibling); currentBot.remove(); }
      renderPresentation(msgs, result.presentation, runUserTurn, result.turnId);
      renderPrivateNote(msgs, result.privateData);
      requestAnimationFrame(() => { msgs.scrollTop = msgs.scrollHeight; });
    } catch (err) {
      turnStatusController.clear();
      currentBot?.classList.remove("ns-streaming");
      const full = errorDetail(err);
      const failed = errorBubble(msgs, "⚠️ " + err.message, full);
      steps.finish(false, failed);
      failed.dataset.debug = JSON.stringify({ question: text, error: err.message, steps: err.log || [] });
      root.dispatchEvent(new CustomEvent("ns-turn-log", { bubbles: true, detail: { question: text, error: full ? err.message + "\n" + full : err.message, steps: err.log || log, seconds: Math.round((Date.now() - t0) / 100) / 10 } }));
      asked.state = "failed";
      journalAdd({ role: "bot", text: "⚠️ " + err.message, detail: full, debug: failed.dataset.debug, failed: true, steps: steps.saved() });
    } finally {
      turnStatusController.clear();
      refreshQueued(true);
      saveJournal();
      if (activeTurnStream === stream) { activeTurnStream = null; activeTurnText = ""; }
      setTurnInputState(false);
      currentBot = null;
    }
    return true;
  }
  // Queued guidance: marked "Applied" once the agent has read it, and "Not used"
  // if the turn ended first.
  const queuedInputs = [];
  function settleQueued(bubble, applied) {
    bubble.classList.remove("ns-queued");
    const tag = bubble.querySelector(".ns-queue-tag");
    if (!tag) return;
    tag.replaceChildren(Object.assign(document.createElement("span"), { textContent: applied ? "Applied" : "Not used: the reply ended first" }));
  }
  function refreshQueued(ended) {
    for (let i = queuedInputs.length - 1; i >= 0; i--) {
      const q = queuedInputs[i];
      if (!q.bubble.classList.contains("ns-queued")) { queuedInputs.splice(i, 1); continue; }
      const still = q.stream.isPending?.(q.queued);
      if (!still || ended) { settleQueued(q.bubble, !still); queuedInputs.splice(i, 1); }
    }
  }
  const send = () => {
    const text = (input.value || "").trim();
    if (!text) return false;
    // The question that is already being answered, sent again, starts no more work.
    if (turnStarting || activeTurnStream) {
      const same = sameRequest(text, turnStarting?.text || activeTurnText)
        || queuedInputs.some((q) => q.bubble.classList.contains("ns-queued") && sameRequest(text, q.text));
      if (same || turnStarting) {
        if (same) { input.value = ""; draftSave(""); }
        flashStatusNote(word(labels, same ? "alreadySent" : "stillStarting"));
        return false;
      }
    }
    if (activeTurnStream) {
      const stream = activeTurnStream;
      const queued = stream.steer?.(text);
      if (!queued) return false;
      input.value = "";
      const bubble = addBubble(msgs, "user", text);
      bubble.classList.add("ns-steering-message", "ns-queued");
      bubble.dataset.inputKind = "steering";
      // Queued until the agent reads it: until then it can be taken back.
      const tag = document.createElement("div");
      tag.className = "ns-queue-tag";
      const label = document.createElement("span");
      label.textContent = "Queued";
      const cancel = document.createElement("button");
      cancel.type = "button";
      cancel.className = "ns-queue-cancel";
      cancel.textContent = "Cancel";
      cancel.title = "Take this message back before the assistant reads it";
      cancel.addEventListener("click", () => {
        if (stream.withdraw?.(queued)) {
          bubble.classList.add("ns-withdrawn");
          bubble.classList.remove("ns-queued");
          label.textContent = "Cancelled: not sent to the assistant";
          cancel.remove();
          if (!input.value.trim()) { input.value = text; }
        } else {
          settleQueued(bubble, true);
        }
      });
      tag.append(label, cancel);
      bubble.append(tag);
      const entry = journalAdd({ role: "user", text, steering: true });
      cancel.addEventListener("click", () => {
        if (bubble.classList.contains("ns-withdrawn")) { journal = journal.filter((x) => x !== entry); saveJournal(); }
      });
      queuedInputs.push({ bubble, queued, stream, text });
      msgs.scrollTop = msgs.scrollHeight;
      return true;
    }
    return runUserTurn(text);
  };

  // --- @agent autocomplete ---------------------------------------------------
  const mentionMenu = root.querySelector("#ns-mention-menu");
  let mentionState = { open: false, start: 0, end: 0, items: [], activeIdx: 0 };
  const closeMentionMenu = () => {
    mentionState = { open: false, start: 0, end: 0, items: [], activeIdx: 0 };
    if (mentionMenu) {
      mentionMenu.hidden = true;
      mentionMenu.replaceChildren();
    }
    input.setAttribute("aria-expanded", "false");
    input.removeAttribute("aria-activedescendant");
  };
  const renderMentionMenu = () => {
    if (!mentionMenu) return;
    if (!mentionState.open || !mentionState.items.length) { closeMentionMenu(); return; }
    mentionMenu.replaceChildren();
    mentionState.items.forEach((item, idx) => {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.id = `ns-mention-opt-${idx}`;
      btn.className = "ns-mention-item";
      btn.setAttribute("role", "option");
      const selected = idx === mentionState.activeIdx;
      btn.setAttribute("aria-selected", String(selected));
      btn.dataset.handle = item.handle;
      const meta = document.createElement("span");
      meta.className = "ns-mention-meta";
      const label = document.createElement("span");
      label.className = "ns-mention-label";
      label.textContent = item.label;
      meta.append(label);
      if (item.role) {
        const role = document.createElement("span");
        role.className = "ns-mention-role";
        role.textContent = item.role;
        meta.append(role);
      }
      const handle = document.createElement("span");
      handle.className = "ns-mention-handle";
      handle.textContent = `@${item.handle}`;
      btn.append(handle, meta);
      btn.addEventListener("mousedown", (e) => { e.preventDefault(); });
      btn.addEventListener("click", () => { insertMention(item); });
      mentionMenu.append(btn);
    });
    mentionMenu.hidden = false;
    input.setAttribute("aria-expanded", "true");
    input.setAttribute("aria-activedescendant", `ns-mention-opt-${mentionState.activeIdx}`);
  };
  const insertMention = (item) => {
    if (!item) return;
    const before = input.value.slice(0, mentionState.start);
    const after = input.value.slice(mentionState.end);
    const token = `@${item.handle} `;
    input.value = `${before}${token}${after}`;
    const nextPos = before.length + token.length;
    try { input.setSelectionRange(nextPos, nextPos); } catch {}
    if (inputBar.dataset.turnActive !== "true") draftSave(input.value);
    closeMentionMenu();
    input.focus();
  };
  const syncMentionMenu = () => {
    const pos = typeof input.selectionStart === "number" ? input.selectionStart : input.value.length;
    const found = findActiveMentionQuery(input.value, pos);
    if (!found) { closeMentionMenu(); return; }
    const items = filterMentionCandidates(mentionAgents(), found.query);
    if (!items.length) { closeMentionMenu(); return; }
    mentionState = {
      open: true,
      start: found.start,
      end: found.end,
      items,
      activeIdx: Math.min(mentionState.activeIdx || 0, items.length - 1),
    };
    renderMentionMenu();
  };

  sendBtn.addEventListener("click", () => { closeMentionMenu(); send(); });
  input.addEventListener("input", () => {
    if (inputBar.dataset.turnActive !== "true") draftSave(input.value);
    syncMentionMenu();
  });
  input.addEventListener("click", syncMentionMenu);
  input.addEventListener("keyup", (e) => {
    if (["ArrowDown", "ArrowUp", "Enter", "Tab", "Escape"].includes(e.key)) return;
    syncMentionMenu();
  });
  if (!input.value) { try { input.value = journalStore?.getItem(draftKey) || ""; } catch {} }
  input.addEventListener("keydown", (e) => {
    if (mentionState.open && mentionState.items.length) {
      if (e.key === "ArrowDown") {
        e.preventDefault();
        mentionState.activeIdx = (mentionState.activeIdx + 1) % mentionState.items.length;
        renderMentionMenu();
        return;
      }
      if (e.key === "ArrowUp") {
        e.preventDefault();
        mentionState.activeIdx = (mentionState.activeIdx - 1 + mentionState.items.length) % mentionState.items.length;
        renderMentionMenu();
        return;
      }
      if (e.key === "Enter" || e.key === "Tab") {
        e.preventDefault();
        insertMention(mentionState.items[mentionState.activeIdx]);
        return;
      }
      if (e.key === "Escape") {
        e.preventDefault();
        e.stopPropagation();
        closeMentionMenu();
        return;
      }
    }
    // Not the Enter that confirms Japanese, Chinese or Korean input (enter-key.js).
    if (EnterKey.sendsMessage(e)) { closeMentionMenu(); send(); }
  });
  newChatBtn.addEventListener("click", () => {
    engine.resetHistory();
    journal = [];
    try { journalStore?.removeItem(journalKey); } catch {}
    input.value = "";
    draftSave("");
    currentBot = null;
    [...msgs.children].forEach((el) => { if (el !== msgs.firstElementChild && el.dataset.welcome !== "true") el.remove(); });
    const welcome = msgs.querySelector('[data-welcome="true"]');
    if (welcome) lockWidget(welcome, false);
  });

  // Developer mode: the technical execution trace is hidden by default. Reveal it
  // with the ⚙ Developer toggle or ?dev=1; the choice persists in this browser.
  const devToggle = root.querySelector("#ns-devtoggle");
  const store = (() => { try { return window.localStorage; } catch { return null; } })();
  let devOn = new URLSearchParams(location.search).get("dev") === "1" || store?.getItem("nsweb-dev") === "1";
  const applyDev = () => {
    app.dataset.dev = devOn ? "true" : "false";
    devToggle.classList.toggle("on", devOn);
    devToggle.setAttribute("aria-checked", devOn ? "true" : "false");
    if (devOn) agentsSlot?.closest("details")?.setAttribute("open", "");
  };
  applyDev();
  devToggle.addEventListener("click", () => {
    devOn = !devOn;
    try { store?.setItem("nsweb-dev", devOn ? "1" : "0"); } catch {}
    applyDev();
  });

  // --- Draggable splitter between the chat and the right rail ----------------
  // Lets the user re-disperse the two panes by dragging the gutter; the rail
  // width is clamped (chat keeps a usable minimum) and persisted across reloads.
  const splitter = root.querySelector("#ns-split");
  if (splitter) {
    const RAIL_KEY = "nsweb-railw";
    const clampRail = (px) => {
      const total = app.clientWidth || 1000;     // content box (excludes padding)
      const max = Math.max(260, total - 360);     // always leave the chat ~360px
      return Math.round(Math.min(Math.max(px, 220), max));
    };
    const setRail = (px, persist) => {
      const v = clampRail(px);
      app.style.setProperty("--ns-railw", v + "px");
      if (persist) { try { store?.setItem(RAIL_KEY, String(v)); } catch {} }
      return v;
    };
    const curRail = () => parseInt(getComputedStyle(app).getPropertyValue("--ns-railw"), 10) || app.clientWidth * 0.34;
    const saved = parseInt(store?.getItem(RAIL_KEY) || "", 10);
    if (Number.isFinite(saved)) setRail(saved, false);
    let dragging = false;
    splitter.addEventListener("pointerdown", (e) => {
      dragging = true; splitter.classList.add("dragging");
      document.body.style.cursor = "col-resize";
      try { splitter.setPointerCapture(e.pointerId); } catch {}
      e.preventDefault();
    });
    splitter.addEventListener("pointermove", (e) => {
      if (!dragging) return;
      const rect = app.getBoundingClientRect();
      setRail(rect.right - e.clientX - 12, false);   // 12 = app right padding
      e.preventDefault();
    });
    const endDrag = () => {
      if (!dragging) return;
      dragging = false; splitter.classList.remove("dragging");
      document.body.style.cursor = "";
      setRail(curRail(), true);
    };
    splitter.addEventListener("pointerup", endDrag);
    splitter.addEventListener("pointercancel", endDrag);
    splitter.addEventListener("keydown", (e) => {     // a11y: arrows nudge the divide
      if (e.key === "ArrowLeft") setRail(curRail() + 24, true);
      else if (e.key === "ArrowRight") setRail(curRail() - 24, true);
      else return;
      e.preventDefault();
    });
  }

  // --- "Who helps with your question" cards (Calm Assistant progressive disclosure) ---
  const HELPER_ICONS = {
    local: '<svg viewBox="0 0 24 24" width="18" height="18" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M12 3l1.9 5.1L19 10l-5.1 1.9L12 17l-1.9-5.1L5 10l5.1-1.9L12 3z"/><path d="M19 16l.8 2.2L22 19l-2.2.8L19 22l-.8-2.2L16 19l2.2-.8L19 16z"/></svg>',
    remote: '<svg viewBox="0 0 24 24" width="18" height="18" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M4 19.5A2.5 2.5 0 0 1 6.5 17H20"/><path d="M6.5 2H20v20H6.5A2.5 2.5 0 0 1 4 19.5v-15A2.5 2.5 0 0 1 6.5 2z"/></svg>',
    mcp: '<svg viewBox="0 0 24 24" width="18" height="18" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><circle cx="12" cy="12" r="9"/><path d="M3 12h18"/><path d="M12 3a14 14 0 0 1 0 18"/><path d="M12 3a14 14 0 0 0 0 18"/></svg>',
    chevron: '<svg viewBox="0 0 24 24" width="18" height="18" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M6 9l6 6 6-6"/></svg>',
  };
  const splitBrand = (brand) => {
    const ch = Array.from(brand || "");
    if (ch[0] && ch[0].codePointAt(0) > 0x2000) return { icon: ch[0], label: ch.slice(1).join("").trim() };
    return { icon: "🧭", label: brand || "" };
  };
  const localHost = location.host;
  const nodeMeta = new Map(); // host -> {label, role, icon, kind, origin, address}
  const nodeStatus = new Map(); // host -> idle|active|done
  const openNodes = new Set(); // hosts whose inline accordion is expanded
  // A partner's address is its host and path, such as localhost:8081/marrow_point_harbor_tours,
  // so the visitor sees which network on that host works for them.
  const addressOf = (u) => u.host + u.pathname.replace(/\/+$/, "");
  const networkNameOf = (u) => u.pathname.split("/").filter(Boolean).pop() || u.host;
  {
    const b = splitBrand(manifest?.brand || net?.name);
    nodeMeta.set(localHost, { label: b.label || net?.name || "This site’s assistant", role: "Reads this site’s pages and guides", icon: b.icon, kind: "local" });
  }
  const frontSpec = net?.getAgentSpec(net.findFrontMan());
  // The partners the front agent may ask, from its tools: drawn again when the visitor
  // turns one on or off in the settings (engine.setPartners notes "partners_changed").
  const partnerNodes = () => {
  for (const [host, meta] of nodeMeta) if (meta.fromTools) nodeMeta.delete(host);
  const spec = net?.getAgentSpec(net.findFrontMan());
  for (const ref of spec?.tools || []) {
    const c = net.classifyTool(ref);
    try {
      if (c.kind === "remote") {
        const u = new URL(ref);
        // The same name the consent card uses: this page's link_labels, else the network's.
        const label = net.linkLabels?.[ref] || networkNameOf(u);
        const role = net.config?.link_roles?.[ref] || "Partner site";
        if (!nodeMeta.has(u.host)) nodeMeta.set(u.host, { label, role, icon: "🏢", kind: "remote", origin: u.origin, address: addressOf(u), fromTools: true });
      } else if (c.kind === "mcp") {
        const u = new URL(typeof ref === "string" ? ref : ref.url);
        const href = u.href.replace(/\/+$/, "");
        const named = partnerLabel(net, u.href);
        const role = net.config?.link_roles?.[href] || (named ? "Partner service" : "Connected service");
        if (!nodeMeta.has(u.host)) nodeMeta.set(u.host, { label: named || "Destination service", role, icon: "🌐", kind: "mcp", origin: u.origin, address: addressOf(u), fromTools: true });
      }
    } catch {}
  }
  };
  partnerNodes();

  const anodesEl = root.querySelector("#ns-anodes");
  const statusEl = root.querySelector("#ns-status");
  const statusText = root.querySelector("#ns-status-text");
  const labelOf = (host) => nodeMeta.get(host)?.label || host;
  const ensureRemoteNode = (host, { brand = "", network = "", url = "" } = {}) => {
    if (!host || host === localHost) return null;
    let address = "";
    try { if (url) address = addressOf(new URL(url)); } catch {}
    let meta = nodeMeta.get(host);
    if (!meta) {
      const display = brand || network || host;
      const b = splitBrand(display);
      meta = {
        label: b.label || display,
        role: "partner network",
        icon: b.icon || "🏢",
        kind: "remote",
        origin: host.startsWith("http") ? host : `http://${host}`,
        address: address,
      };
      nodeMeta.set(host, meta);
      return meta;
    }
    if (address && !meta.address) meta.address = address;
    if (brand || network) {
      const b = splitBrand(brand || network);
      meta.label = b.label || network || meta.label;
      if (brand) meta.icon = b.icon;
    }
    return meta;
  };

  function helperInstructions(host, meta) {
    if (meta.kind === "local") {
      return net?.getAgentSpec(net.findFrontMan())?.instructions?.trim() || "";
    }
    const sess = [...(engine.registry?.cache?.values() || [])].find((s) => { try { return new URL(s.base).host === host; } catch { return false; } });
    return sess ? sess.network.getAgentSpec(sess.network.findFrontMan())?.instructions?.trim() || "" : "";
  }

  function renderANodes() {
    anodesEl.replaceChildren();
    if (nodeMeta.size <= 1) {
      const note = document.createElement("p");
      note.className = "ns-solo-note";
      note.textContent = "Only this site’s assistant is helping right now — no partner sites are connected, so your questions stay right here.";
      anodesEl.appendChild(note);
      return;
    }
    const grid = document.createElement("div");
    grid.className = "ns-anodes-grid";
    for (const [host, meta] of nodeMeta) {
      const raw = nodeStatus.get(host) || "idle";
      const status = raw === "active" ? "working" : raw === "done" ? "done" : "idle";
      const statusLabel = status === "working" ? "Working" : status === "done" ? "Done" : "Idle";
      const isOpen = openNodes.has(host);
      const isPrimary = meta.kind === "local";
      const iconSvg = HELPER_ICONS[meta.kind] || HELPER_ICONS.remote;
      const instructions = helperInstructions(host, meta);
      const acts = trace.events
        .filter((ev) => ev.phase !== "update" && (ev.origin === host || ev.peerOrigin === host))
        .map(friendlyActivity)
        .filter(Boolean);
      const card = document.createElement("article");
      card.className = `ns-anode ${raw}${isPrimary ? " is-primary" : ""}${isOpen ? " is-open" : ""}`;
      card.dataset.host = host;
      const addrHtml = meta.address
        ? `<div class="ns-detail-block"><p class="ns-detail-label">Address</p><div class="ns-aaddr">${escapeHtml(meta.address).replace(/[/_]/g, "$&<wbr>")}</div></div>`
        : "";
      const sessionHtml = acts.length
        ? `<ul class="ns-session-list">${acts.map((a) => `<li>${escapeHtml(a)}</li>`).join("")}</ul>`
        : `<p class="ns-detail-text">Standing by — hasn’t been needed yet.</p>`;
      card.innerHTML = trustedHtml(
        `<button type="button" class="ns-anode-trigger" aria-expanded="${isOpen ? "true" : "false"}">` +
          `<span class="ns-aicon" aria-hidden="true">${iconSvg}</span>` +
          `<span class="ns-ameta"><span class="ns-aname" style="display:block">${escapeHtml(meta.label)}</span><span class="ns-arole" style="display:block">${escapeHtml(meta.role)}</span></span>` +
          `<span class="ns-anode-right">` +
            `<span class="ns-status-pill" data-status="${status}"><span class="ns-adot" aria-hidden="true"></span><span>${statusLabel}</span></span>` +
            `<span class="ns-anode-chevron" aria-hidden="true">${HELPER_ICONS.chevron}</span>` +
          `</span>` +
        `</button>` +
        `<div class="ns-anode-details"${isOpen ? "" : " hidden"}>` +
          `<div class="ns-detail-block"><p class="ns-detail-label">Instructions</p><p class="ns-detail-text">${escapeHtml(instructions || "Loaded when first contacted.")}</p></div>` +
          `<div class="ns-detail-block"><p class="ns-detail-label">What it did this session</p>${sessionHtml}</div>` +
          addrHtml +
        `</div>`
      );
      const trigger = card.querySelector(".ns-anode-trigger");
      trigger.addEventListener("click", () => {
        if (openNodes.has(host)) openNodes.delete(host);
        else openNodes.add(host);
        const nowOpen = openNodes.has(host);
        card.classList.toggle("is-open", nowOpen);
        trigger.setAttribute("aria-expanded", nowOpen ? "true" : "false");
        card.querySelector(".ns-anode-details").hidden = !nowOpen;
      });
      grid.appendChild(card);
    }
    anodesEl.appendChild(grid);
  }
  renderANodes();

  // NB: we deliberately do NOT fetch peer manifests here to pretty-up the labels.
  // That would contact partner origins on page load — before the user has consented
  // to anything. Partner nodes show the name and address from this page's own config
  // until the user approves a call and resolveRemote fetches the peer; the label
  // is then updated from that already-fetched metadata (see the remote_fetch "end"
  // handler below).

  const setActive = (host, busyText) => {
    for (const k of nodeStatus.keys()) if (nodeStatus.get(k) === "active") nodeStatus.set(k, "done");
    if (host && host !== localHost) ensureRemoteNode(host);
    if (host && nodeMeta.has(host)) nodeStatus.set(host, "active");
    if (busyText) { statusText.textContent = busyText; statusEl.classList.add("busy"); }
    renderANodes();
  };

  const mentionAgents = () => buildMentionAgents(
    [...nodeMeta.entries()].map(([host, meta]) => ({
      host,
      label: meta.label,
      role: meta.role,
      kind: meta.kind,
    })),
  );
  let agentActiveInRun = false;
  trace.addEventListener("event", (e) => {
    const ev = e.detail;
    if (ev.phase === "note" && ev.kind === "partners_changed") { partnerNodes(); renderANodes(); return; }
    if (ev.phase === "start") {
      switch (ev.kind) {
        case "run":
          agentActiveInRun = false;
          for (const k of nodeStatus.keys()) nodeStatus.set(k, "idle");
          renderANodes();
          break;
        case "agent":
          agentActiveInRun = true;
          if (nodeMeta.has(ev.origin)) setActive(ev.origin, ev.origin === localHost ? "Thinking…" : undefined);
          break;
        case "remote_fetch":
          ensureRemoteNode(ev.peerOrigin, { network: ev.network, url: ev.url });
          setActive(ev.peerOrigin, `Loading ${labelOf(ev.peerOrigin)}…`);
          break;
        case "remote_call":
          ensureRemoteNode(ev.peerOrigin, { brand: ev.brand, network: ev.network });
          setActive(ev.peerOrigin, `Contacting ${labelOf(ev.peerOrigin)}…`);
          break;
        case "mcp_call": setActive(ev.peerOrigin, `Asking ${labelOf(ev.peerOrigin)}…`); break;
        case "rest_call": statusText.textContent = `Checking ${labelOf(ev.origin)} systems…`; break;
        case "tool_call": statusText.textContent = `Running ${ev.tool}…`; break;
        case "model_call": if (agentActiveInRun && nodeMeta.has(ev.origin)) setActive(ev.origin, ev.origin === localHost ? "Thinking…" : undefined); break;
        default: break;
      }
    } else if (ev.phase === "end" && ev.kind === "remote_fetch") {
      // The peer was just fetched (after the user consented). Upgrade its label
      // from the now-available published brand — no pre-consent network call.
      const host = ev.peerOrigin;
      const meta = ensureRemoteNode(host, { brand: ev.brand, network: ev.network });
      if (meta) {
        if (ev.brand) {
          const b = splitBrand(ev.brand);
          meta.label = b.label || ev.network || meta.label;
          meta.icon = b.icon;
        }
        renderANodes();
      }
    } else if (ev.phase === "end" && ev.kind === "run") {
      agentActiveInRun = false;
      for (const k of nodeStatus.keys()) if (nodeStatus.get(k) === "active") nodeStatus.set(k, "done");
      statusEl.classList.remove("busy");
      statusText.textContent = "Done — see your answer on the left.";
      renderANodes();
    }
  });

  // A dangling agent reference becomes a tool-call-time linker. The entered URL
  // is validated against the peer's published manifest by Engine before storage.
  engine.onLinkRequired = (info) => new Promise((resolve) => {
    statusEl.classList.remove("busy");
    statusText.textContent = `Waiting for the ${info.reference} network URL…`;
    const el = document.createElement("div");
    el.className = "ns-msg bot ns-linker";
    el.innerHTML = trustedHtml(
      `<div class="ns-linker-title">Link ${escapeHtml(info.reference)}</div>` +
      `<div class="ns-linker-sub">Enter the root URL of the nsDeploy site that provides this network.</div>` +
      `<form class="ns-linker-form"><input type="url" required placeholder="https://airline.example.com" aria-label="Target nsDeploy site URL">` +
      `<button type="submit">Link</button><button type="button" class="ghost">Cancel</button></form>`);
    msgs.appendChild(el);
    msgs.scrollTop = msgs.scrollHeight;
    const form = el.querySelector("form");
    const input = el.querySelector("input");
    form.addEventListener("submit", (event) => {
      event.preventDefault();
      const target = input.value.trim();
      let host = "";
      try { host = new URL(target).host; } catch {}
      if (!host) { input.setCustomValidity("Enter a complete http:// or https:// URL."); input.reportValidity(); return; }
      input.setCustomValidity("");
      if (!nodeMeta.has(host)) {
        nodeMeta.set(host, { label: host, role: "linked partner network", icon: "🏢", kind: "remote", origin: new URL(target).origin });
        renderANodes();
      }
      form.innerHTML = trustedHtml(`<div class="ns-consent-done">Linked to ${escapeHtml(host)}. Validating…</div>`);
      statusEl.classList.add("busy");
      statusText.textContent = `Validating ${host}…`;
      resolve(target);
    }, { once: true });
    el.querySelector("button.ghost").addEventListener("click", () => {
      form.innerHTML = trustedHtml(`<div class="ns-consent-done">Linking cancelled.</div>`);
      statusText.textContent = "Continuing without that network…";
      resolve(null);
    }, { once: true });
    input.focus();
  });

  // --- cross-network consent (approve calls to other hosted networks) ------
  // Each partner's name by host, from its consent card, for the window prompt below.
  const peerLabels = new Map();
  engine.onConsent = (info) => new Promise((resolve) => {
    peerLabels.set(info.peerOrigin, info.peerLabel);
    statusEl.classList.remove("busy");
    statusText.textContent = `Waiting for your OK to contact ${info.peerLabel}…`;
    const tokens = info.est?.totalTokens ? `~${Number(info.est.totalTokens).toLocaleString()} tokens` : "";
    const cost = info.est?.costText ? ` (~${info.est.costText})` : "";
    const el = document.createElement("div");
    el.className = "ns-msg bot ns-consent";
    el.innerHTML = trustedHtml(
      `<div class="ns-consent-title">🔗 Contact <b>${escapeHtml(info.peerLabel)}</b> on your behalf?</div>` +
      `<div class="ns-consent-sub">${escapeHtml(info.peerOrigin)}${tokens ? " · est. " + escapeHtml(tokens) + escapeHtml(cost) : ""}</div>` +
      (info.requestText ? `<div class="ns-consent-req">“${escapeHtml(info.requestText.slice(0, 140))}”</div>` : "") +
      `<div class="ns-consent-actions">` +
        `<button data-d="allow">Allow</button>` +
        `<button data-d="always">Always allow</button>` +
        `<button data-d="decline" class="ghost">Decline</button>` +
      `</div>`);
    msgs.appendChild(el);
    msgs.scrollTop = msgs.scrollHeight;
    el.querySelectorAll("button").forEach((b) =>
      b.addEventListener("click", () => {
        const d = b.dataset.d;
        el.querySelector(".ns-consent-actions").outerHTML =
          trustedHtml(`<div class="ns-consent-done">${d === "decline" ? "✕ Declined" : "✓ Allowed"}</div>`);
        statusEl.classList.add("busy");
        statusText.textContent = d === "decline" ? "Skipping that partner…" : `Contacting ${info.peerLabel}…`;
        resolve(d);
      }, { once: true }),
    );
  });

  // --- partner action window (a partner's write opens its own site's window) ----
  // Asked in the chat, with the partner's name, in place of the transport's generic
  // dialog. The window opens in the visitor's click, so the browser does not block it.
  setActionWindowPrompt(({ url, origin, brand, signal }) => new Promise((resolve, reject) => {
    const host = new URL(origin).host;
    const label = peerLabels.get(host) || brand || host;
    statusEl.classList.remove("busy");
    statusText.textContent = `Waiting for you to open ${label}…`;
    const el = document.createElement("div");
    el.className = "ns-msg bot ns-consent ns-action-window";
    el.innerHTML = trustedHtml(
      `<div class="ns-consent-title"><b>${escapeHtml(label)}</b> will open its own window, so you can check and finish this there.</div>` +
      `<div class="ns-consent-sub">Opens on ${escapeHtml(host)}</div>` +
      `<div class="ns-consent-actions">` +
        `<button data-d="open">Open ${escapeHtml(label)}</button>` +
        `<button data-d="cancel" class="ghost">Cancel</button>` +
      `</div>`);
    msgs.appendChild(el);
    msgs.scrollTop = msgs.scrollHeight;
    const finish = (text) => {
      const done = document.createElement("div");
      done.className = "ns-consent-done";
      done.textContent = text;
      el.querySelector(".ns-consent-actions")?.replaceWith(done);
    };
    const stop = () => {
      finish("✕ Cancelled");
      statusEl.classList.add("busy");
      reject(new Error("Action window cancelled; action not started."));
    };
    signal?.addEventListener("abort", stop, { once: true });
    el.querySelector('[data-d="open"]').addEventListener("click", () => {
      const popup = window.open(url, "_blank", "popup,width=700,height=650");
      if (!popup) {
        el.querySelector(".ns-consent-sub").textContent = "Your browser blocked the window. Allow pop-ups for this page, then click again.";
        return;
      }
      signal?.removeEventListener("abort", stop);
      finish(`✓ Opened ${label}`);
      statusEl.classList.add("busy");
      statusText.textContent = `Waiting for ${label}…`;
      resolve(popup);
    });
    el.querySelector('[data-d="cancel"]').addEventListener("click", () => {
      signal?.removeEventListener("abort", stop);
      stop();
    }, { once: true });
  }));

  // --- node inspector (instructions + what the agent did) ------------------
  const modal = root.querySelector("#ns-modal");
  const modalCard = root.querySelector("#ns-modal-card");
  const closeModal = () => { modal.hidden = true; };
  modal.addEventListener("click", (e) => { if (e.target === modal) closeModal(); });

  function friendlyActivity(ev) {
    switch (ev.kind) {
      case "remote_call": return ev.phase === "start"
        ? `→ Asked: “${(ev.requestPayload?.user_message?.text || "").slice(0, 120)}”`
        : `← Replied: ${(ev.responsePreview || "").slice(0, 140)}`;
      case "mcp_call": return ev.phase === "end" ? `MCP ${ev.method}` : null;
      case "tool_call": return ev.phase === "end" ? `Ran tool: ${ev.tool}` : null;
      case "rest_call": return ev.phase === "end" ? `Backend call: ${ev.url}` : null;
      case "model_call": return ev.phase === "end" ? `LLM call (${ev.model || "?"})${ev.mock ? " [mock]" : ""}` : null;
      case "agent": return ev.phase === "start" ? `Agent “${ev.agent}” started` : null;
      default: return null;
    }
  }

  function openInspector(host) {
    const meta = nodeMeta.get(host);
    if (!meta) return;
    let instructions = "";
    if (meta.kind === "local") {
      instructions = net.getAgentSpec(net.findFrontMan())?.instructions?.trim() || "";
    } else {
      const sess = [...(engine.registry?.cache?.values() || [])].find((s) => { try { return new URL(s.base).host === host; } catch { return false; } });
      if (sess) instructions = sess.network.getAgentSpec(sess.network.findFrontMan())?.instructions?.trim() || "";
    }
    const acts = trace.events.filter((ev) => ev.phase !== "update" && (ev.origin === host || ev.peerOrigin === host)).map(friendlyActivity).filter(Boolean);
    modalCard.innerHTML = trustedHtml(
      `<button class="ns-modal-close" title="Close">×</button>` +
      `<h4>${escapeHtml(meta.icon)} ${escapeHtml(meta.label)}</h4>` +
      `<div class="ns-mrole">${escapeHtml(meta.role)} · ${escapeHtml(meta.address || host)}</div>` +
      `<h5>Instructions</h5>` +
      (instructions ? `<pre>${escapeHtml(instructions)}</pre>` : `<div class="ns-mrole">Loaded when first contacted.</div>`) +
      `<h5>What it did this session</h5>` +
      (acts.length ? acts.map((a) => `<div class="ns-mact">${escapeHtml(a)}</div>`).join("") : `<div class="ns-mrole">Nothing yet.</div>`));
    modalCard.querySelector(".ns-modal-close").addEventListener("click", closeModal);
    modal.hidden = false;
  }

  // The page's settings may show the front agent's instructions (Advanced tools).
  root.addEventListener("ns-show-instructions", () => openInspector(localHost));

  // Restore a selected conversation from the panel's history sidebar.
  root.addEventListener("psa-load-chat", (ev) => {
    const chat = ev.detail?.chat;
    if (!chat) return;
    const messages = Array.isArray(chat.messages) ? chat.messages : [];
    msgs.replaceChildren();
    journal = [];
    engine.history = [];
    if (!messages.length) {
      const greet = addBubble(msgs, "bot", `${title}\n\nAsk me anything to see the web of agents in action.`);
      greet.dataset.greeting = "true";
      saveJournal();
      return;
    }
    for (const msg of messages) {
      const role = msg.role === "user" ? "user" : "bot";
      const text = String(msg.text || "");
      const at = msg.at || Date.now();
      const entry = { role, text, at, page: location.pathname + location.search };
      if (msg.failed) entry.failed = true;
      journal.push(entry);
      if (!msg.failed) {
        engine.history.push({ role: role === "user" ? "user" : "assistant", content: text });
      }
      const b = addBubble(msgs, role, "");
      if (role === "user") b.textContent = text;
      else if (msg.failed) fillError(b, text, "");
      else renderMarkdown(b, text);
      b.dataset.restored = "true";
      metaLine(b, entry);
    }
    saveJournal();
    requestAnimationFrame(() => { msgs.scrollTop = msgs.scrollHeight; });
  });

  // AI model settings: the provider's picker, or none when renderProvider is false.
  const providerMount = root.querySelector("#ns-provider-mount");
  const profileHintEl = root.querySelector("#ns-profile-hint");
  // Settings are wanted (no key, a model to fix): the page opens its settings sheet.
  const openSettings = () => {
    const d = root.querySelector(".ns-settings");
    if (d) d.open = true;
    root.dispatchEvent(new CustomEvent("ns-open-settings", { bubbles: true }));
  };
  const setProfileHint = (text = "", cls = "") => {
    profileHintEl.className = cls ? `ns-hint ${cls}` : "ns-hint";
    profileHintEl.textContent = text;
    profileHintEl.hidden = !text;
  };
  // Without a visitor-chosen model, each agent sends its declared model, then the
  // network's, or else the mock placeholder. Check the same model the runner sends.
  let everyAgentHasModel = true;
  // The front man and "agent" tools call a model; coded and toolbox tools do not.
  for (const spec of net?.config?.tools || []) {
    const callsModel = spec === frontSpec || net.classifyTool(spec?.name).kind === "agent";
    const sent = effectiveModel("", spec?.llm_config?.model_name, net?.config?.llm_config?.model_name);
    if (callsModel && isPlaceholderModel(sent)) everyAgentHasModel = false;
  }
  const byokRouter = engine.byokRouter || "";
  // Live active model summary for the panel's "How your assistant works" bar.
  function formatModelSummary(verifiedModel = "") {
    if (engine.mockLLM) return "Demo mock (no real model)";
    const setup = loadTabByokSetup(getSelectedByokProfile());
    const modelRaw = verifiedModel || engine.modelOverride || setup.model || "";
    const model = normalizeModelName(modelRaw);
    const hasModel = model && !isPlaceholderModel(model);
    if (engine.publisherFundedLLM) {
      return hasModel ? `${model} via this site, included` : "Site default, included";
    }
    if (!hasUsableSetup()) return "No AI chosen yet";
    const router = engine.top?.llm?.baseUrl || engine.routerOverride || setup.router || engine.byokRouter || "";
    const provider = InUseLine.providerLabel(router, API_KEY_PROVIDERS, false);
    const siteModel = normalizeModelName(frontSpec?.llm_config?.model_name || net?.config?.llm_config?.model_name || "");
    const modelName = hasModel ? model : (!isPlaceholderModel(siteModel) ? siteModel : "");
    const source = !engine.byokKey && mayGoWithoutKey(router) ? "local server" : "your key";
    if (modelName && provider && provider !== "no provider set") return `${modelName} via ${provider}, ${source}`;
    if (provider && provider !== "no provider set") return `${provider}, ${source}`;
    return modelName ? `${modelName}, ${source}` : "Configured, ready to use";
  }
  function syncSetupWarnings() {
    const ready = engine.mockLLM || engine.publisherFundedLLM || hasUsableSetup();
    const banner = root.querySelector("#ns-setup-banner");
    if (banner) banner.hidden = ready;
    const badge = root.querySelector(".ns-llmbadge");
    if (ready) {
      setProfileHint("");
      if (badge && badge.classList.contains("error")) {
        badge.className = "ns-llmbadge pending";
        badge.textContent = "LLM configured — awaiting verification";
        badge.title = `Configured router: ${engine.top?.llm?.baseUrl || ""}. It will be verified by the first response.`;
      }
    } else {
      setProfileHint(setupMessage, "warn");
      if (badge && !badge.classList.contains("error")) {
        badge.className = "ns-llmbadge error";
        badge.textContent = "API key required";
        badge.title = setupMessage;
      }
    }
  }
  function emitModelSummary(verifiedModel = "") {
    syncSetupWarnings();
    root.dispatchEvent(new CustomEvent("ns-model-change", {
      detail: { summary: formatModelSummary(verifiedModel) },
      bubbles: true,
    }));
  }
  // Hand the setup pinned to this tab to the engine, so the next question uses it.
  const applyTabSetup = () => {
    engine.applySetup(loadTabByokSetup(getSelectedByokProfile()));
    setProfileHint("");
    emitModelSummary();
  };
  emitModelSummary();
  const isSiteRoute = (router) => !!router && isPublisherFundedRouter(manifest, router);
  const closeSettings = () => {
    root.dispatchEvent(new CustomEvent("ns-close-settings", { bubbles: true }));
    const d = root.querySelector(".ns-settings");
    if (d && !settingsSlot) d.open = false;
    root.querySelector(".ns-inputbar input")?.focus();
  };
  // Use the setup saved in this browser (the provider saved it, or saveSetup did).
  const useSaved = () => {
    try { sessionStorage.removeItem(TEST_ITEM); } catch {}
    // The key-free query string stays.
    const p = new URLSearchParams(location.search);
    p.delete("key");
    const qs = p.toString();
    try { history.replaceState(null, "", location.pathname + (qs ? "?" + qs : "") + location.hash); } catch {}
    applyTabSetup();
  };
  const providerContext = {
    engine,
    manifest,
    siteName: brandName,
    /** The sign-in the provider's finishSignIn() ended as the page loaded, or null. */
    signInResult: connect?.providerId ? connect : null,
    savedSetup: () => loadTabByokSetup(getSelectedByokProfile()),
    isSiteRoute,
    // Use a setup in this tab only.
    applySetup: (setup) => {
      if (isSiteRoute(setup?.router)) {
        setProfileHint("That setup points at this site's own model route, which takes no key.", "warn");
        return false;
      }
      engine.applySetup(setup || {});
      setProfileHint("");
      emitModelSummary();
      return true;
    },
    // Keep a setup in this browser and use it.
    saveSetup: (setup, { name = "" } = {}) => {
      if (!setup || isSiteRoute(setup.router)) {
        setProfileHint("That setup points at this site's own model route, which takes no key.", "warn");
        return false;
      }
      const { profile } = upsertByokProfile({ name, router: setup.router || "", key: setup.key || "", model: setup.model || "" });
      if (!profile) return false;
      saveTabByokSetup({ router: profile.router, key: profile.key, model: profile.model });
      useSaved();
      return true;
    },
    useSaved,
    // Say in the chat that the visitor is connected, and go back to it.
    connected: ({ name = "", model = "" } = {}) => {
      const setup = loadTabByokSetup(getSelectedByokProfile());
      const m = model || setup.model;
      const saved = setup.key ? "Your key is saved in this browser for this site." : "This setup is saved in this browser for this site.";
      addBubble(msgs, "bot", `✅ Connected${name ? ` to ${name}` : ""}${m ? ` with ${m}` : ""}. ${saved} Ask your question below.`);
      emitModelSummary();
      closeSettings();
    },
    openSettings,
    closeSettings,
    setHint: setProfileHint,
  };
  if (plugin && providerMount) {
    try {
      plugin.mount(providerMount, providerContext);
    } catch (e) {
      console.error("The AI provider's settings could not load:", e);
      setProfileHint("The AI provider's settings could not load.", "warn");
    }
  }
  // Report the sign-in that boot() finished before this panel existed. Older sign-ins
  // (otari-connect.js, openrouter-connect.js) report a message; a provider shows its own.
  if (connect?.message && !connect?.providerId) {
    const connected = connect.status === "connected";
    setProfileHint(connect.message, connected ? "" : "warn");
    addBubble(msgs, "bot", connected ? connect.message : `⚠️ ${connect.message}`);
    if (!connected) openSettings();
  }
  // Ask the active router whether it publishes the chosen model.
  const fetchAvailableModels = async (router, key) => {
    if (!router || engine.mockLLM) return null;
    // The model check must not send a visitor's key to the router this site pays for.
    if (key && isPublisherFundedRouter(manifest, router)) return null;
    try {
      const headers = key ? { Authorization: `Bearer ${key}` } : {};
      // Anthropic answers a web page only with this header (see llm.js).
      if (/^https:\/\/api\.anthropic\.com\//.test(router)) headers["anthropic-dangerous-direct-browser-access"] = "true";
      const response = await fetch(`${router.replace(/\/$/, "")}/models`, { cache: "no-store", headers });
      if (!response.ok) return null;
      const body = await response.json();
      return (Array.isArray(body?.data) ? body.data : []).map((item) => normalizeModelName(item?.id)).filter(Boolean);
    } catch {
      // Not every OpenAI-compatible provider publishes a model catalog.
      return null;
    }
  };
  // Before a send: the applied setup must have a key (unless the site pays) and a
  // model the router publishes. Otherwise the panel opens with the reason.
  validateConfiguredModel = async () => {
    if (engine.mockLLM || engine.publisherFundedLLM) return true;
    if (!hasUsableSetup()) {
      setProfileHint(setupMessage, "warn");
      return false;
    }
    const model = engine.modelOverride ? normalizeModelName(engine.modelOverride) : "";
    if (model ? isPlaceholderModel(model) : !everyAgentHasModel) {
      const message = `This site needs a model name before it can answer with your key. In ⚙ ${AI_MODEL_SETTINGS_LABEL}, pick a model your provider supports under Model.`;
      setProfileHint(message, "warn");
      openSettings();
      addBubble(msgs, "bot", `⚠️ ${message}`);
      return false;
    }
    if (!model) return true;
    const router = engine.top?.llm?.baseUrl || engine.routerOverride || byokRouter;
    const availableModels = await fetchAvailableModels(router, engine.byokKey);
    if (!availableModels?.length || isPublishedModel(model, availableModels)) return true;
    const shown = availableModels.slice(0, 6);
    const remainder = availableModels.length - shown.length;
    const message = `Model "${model}" is not published by ${router}. Available: ${shown.join(", ")}${remainder > 0 ? `, and ${remainder} more` : ""}.`;
    setProfileHint(message, "warn");
    openSettings();
    addBubble(msgs, "bot", `⚠️ ${message}`);
    return false;
  };
  if (needsByok) setProfileHint(setupMessage, "warn");
  root.querySelector("#ns-setup-banner-btn")?.addEventListener("click", () => {
    openSettings();
    (root.querySelector("#ns-byok") || providerMount)?.focus?.();
  });

  root.querySelector("#ns-copylog")?.addEventListener("click", async (e) => {
    const btn = e.currentTarget;
    const lines = trace.events
      .filter((ev) => ev.phase !== "update")
      .map((ev) => {
        const d = new Date(ev.wall || Date.now());
        const pad = (n, l = 2) => String(n).padStart(l, "0");
        const stamp = `${pad(d.getHours())}:${pad(d.getMinutes())}:${pad(d.getSeconds())}.${pad(d.getMilliseconds(), 3)}`;
        const tag = (KIND_TAG[ev.kind] || String(ev.kind || "EVENT").toUpperCase()).padEnd(10);
        const bits = [ev.phase, ev.agent || ev.tool || ev.model || ev.peerOrigin || ev.origin || ""].filter(Boolean);
        if (ev.durationMs != null) bits.push(`${Math.round(ev.durationMs)}ms`);
        if (ev.status === "error" && ev.error) bits.push(`error="${ev.error}"`);
        return `${stamp}  [${tag}] ${bits.join(" ")}`;
      })
      .join("\n");
    const ok = await copyPlain(lines || "No events yet.");
    const prev = btn.textContent;
    btn.textContent = ok ? "Copied" : "Copy failed";
    setTimeout(() => { btn.textContent = prev; }, 2000);
  });

  root.querySelector("#ns-export").addEventListener("click", () => {
    const blob = new Blob([JSON.stringify(trace.export(), null, 2)], { type: "application/json" });
    const a = document.createElement("a");
    a.href = URL.createObjectURL(blob);
    a.download = "agent-trace.json";
    a.click();
  });

  // Optional landing form: if this site's manifest declares a `welcome` widget,
  // render it on load (with an intro line) so the site doesn't open as a bare
  // chatbot. Submitting it passes the composed input to the agent; the user can
  // also just type a query instead. Authored by the site, collects customer info.
  if (manifest?.welcome?.widget) {
    const greet = msgs.querySelector(".ns-msg.bot");
    if (manifest.welcome.message && greet) greet.textContent = manifest.welcome.message;
    const welcome = renderWidget(msgs, { ...manifest.welcome.widget, id: "welcome" }, runUserTurn, "welcome");
    welcome.dataset.welcome = "true";
  }

  // After a reload: the earlier chat, then a way to ask again what the reload cut off.
  if (journal.length) {
    try {
      const saved = JSON.parse(journalStore?.getItem(journalKey) || "{}");
      if (!engine.history?.length && Array.isArray(saved.history)) engine.history = saved.history;
    } catch {}
    for (let i = 0; i < journal.length; i++) {
      const e = journal[i];
      const b = addBubble(msgs, e.role === "user" ? "user" : "bot", "");
      if (e.role === "user") {
        b.textContent = e.text;
        if (e.steering) b.classList.add("ns-steering-message");
      } else if (e.failed) fillError(b, e.text, e.detail || "");
      else renderMarkdown(b, e.text);
      if (e.role !== "user" && Array.isArray(e.steps?.rows) && e.steps.rows.length) {
        const view = stepsElement(labels);
        paintSteps(view, e.steps.rows, { running: false, total: e.steps.total });
        msgs.insertBefore(view.wrap, b);
      }
      if (e.debug) b.dataset.debug = e.debug;
      b.dataset.restored = "true";
      metaLine(b, e);
      if (e.role === "user" && !e.steering && (e.state === "pending" || e.state === "waiting")) {
        // Failed / unanswered turn: compact warning + refresh button next to copy.
        attachRetryControls(b, e);
      }
    }
    requestAnimationFrame(() => { msgs.scrollTop = msgs.scrollHeight; });
  }
}

// The whole of a failed call: the provider's status and reply as it sent them
// (the message above it is cut short for reading). Looks through wrapped errors.
function errorDetail(err) {
  for (let e = err, i = 0; e && i < 5; e = e.cause, i++) {
    if (e.body) return (e.status ? `HTTP ${e.status}\n` : "") + prettyBody(String(e.body));
  }
  return "";
}
function prettyBody(text) {
  try { return JSON.stringify(JSON.parse(text), null, 2); } catch { return text; }
}

// The folded list of a turn's steps (see startStepsView).
const STEPS_KEPT = 60;
function stepsElement(words = null) {
  const wrap = document.createElement("div");
  wrap.className = "ns-msg bot ns-steps-msg";
  const details = document.createElement("details");
  details.className = "ns-steps";
  const summary = document.createElement("summary");
  const list = document.createElement("ol");
  list.className = "ns-steps-list";
  details.append(summary, list);
  wrap.append(details);
  return { wrap, details, summary, list, words };
}
function paintSteps(view, rows, { running, now = 0, total = null }) {
  const failed = rows.filter((r) => r.state === "failed").length;
  const vars = { count: rows.length, failed, time: total != null ? formatSeconds(total) : "" };
  view.summary.textContent = word(view.words, running ? "stepsRunning" : failed ? "stepsDoneFailed" : "stepsDone", vars);
  if (!view.details.open && running) return; // nothing to paint while it is closed
  const shown = rows.slice(-STEPS_KEPT);
  const items = shown.map((row) => {
    const d = describeStep(row, now, view.words);
    const li = document.createElement("li");
    li.className = `ns-step ns-step-${row.state}`;
    const label = document.createElement("span");
    label.className = "ns-step-label";
    label.textContent = d.label;
    const state = document.createElement("span");
    state.className = "ns-step-state";
    state.textContent = ` — ${d.state}`;
    li.append(label, state);
    if (d.time) {
      const time = document.createElement("span");
      time.className = "ns-step-time";
      time.textContent = `, ${d.time}`;
      li.append(time);
    }
    return li;
  });
  if (rows.length > shown.length) {
    const more = document.createElement("li");
    more.textContent = word(view.words, "stepsEarlier", { count: rows.length - shown.length });
    items.unshift(more);
  }
  view.list.replaceChildren(...items);
}

// An error in the chat: the message in full, selectable, with a Copy button and,
// when the provider said more, its whole reply folded under "Full error".
function errorBubble(msgs, message, detail) {
  const b = addBubble(msgs, "bot", "");
  fillError(b, message, detail);
  msgs.scrollTop = msgs.scrollHeight;
  return b;
}
function fillError(b, message, detail) {
  b.textContent = "";
  b.classList.add("ns-error");
  const text = document.createElement("div");
  text.className = "ns-error-text";
  text.textContent = message;
  b.append(text);
  if (detail) {
    const more = document.createElement("details");
    more.className = "ns-error-more";
    const sum = document.createElement("summary");
    sum.textContent = "Full error";
    const pre = document.createElement("pre");
    pre.textContent = detail;
    more.append(sum, pre);
    b.append(more);
  }
  const copy = document.createElement("button");
  copy.type = "button";
  copy.className = "ns-error-copy";
  copy.dataset.icon = "copy";
  copy.textContent = "Copy";
  copy.addEventListener("click", async () => {
    const all = detail ? message + "\n\n" + detail : message;
    copy.textContent = (await copyPlain(all)) ? "Copied" : "Select the text to copy it";
    setTimeout(() => { copy.textContent = "Copy"; }, 2500);
  });
  b.append(copy);
}
// The clipboard, also on a plain-http page where navigator.clipboard is missing.
async function copyPlain(text) {
  try { if (navigator.clipboard && window.isSecureContext) { await navigator.clipboard.writeText(text); return true; } } catch {}
  const ta = document.createElement("textarea");
  ta.value = text;
  ta.setAttribute("readonly", "");
  ta.style.cssText = "position:fixed;top:0;left:0;opacity:0";
  document.body.append(ta);
  ta.select();
  let ok = false;
  try { ok = document.execCommand("copy"); } catch {}
  ta.remove();
  return ok;
}

function addBubble(msgs, cls, text) {
  const el = document.createElement("div");
  el.className = `ns-msg ${cls}`;
  el.textContent = text;
  msgs.appendChild(el);
  msgs.scrollTop = msgs.scrollHeight;
  return el;
}

// Show the visitor the private context this turn kept or changed, such as a booking
// code. The agents never see it: it is sly_data, kept by the engine for this chat.
// Plain text only, since a partner site wrote the values.
function renderPrivateNote(msgs, changes) {
  if (!Array.isArray(changes) || !changes.length) return;
  const note = addBubble(msgs, "bot", "");
  note.classList.add("ns-private-note");
  const heading = document.createElement("strong");
  heading.textContent = "Private to you. The assistant can't see this.";
  note.append(heading);
  for (const change of changes) {
    const line = document.createElement("div");
    const label = String(change.key).replace(/_/g, " ").replace(/^./, c => c.toUpperCase());
    const value = document.createElement("span");
    value.className = "ns-private-value";
    value.textContent = typeof change.value === "string" ? change.value : JSON.stringify(change.value);
    line.append(`${label}: `, value);
    note.append(line);
  }
}

// --- CRUSE generative-UI: parse a fenced ```cruse-ui {json}``` block ---------
function visibleText(s) {
  if (!s) return "";
  let out = s.replace(/```cruse-ui[\s\S]*?```/gi, "").trim();
  const i = out.search(/```cruse-ui/i);
  if (i >= 0) out = out.slice(0, i).trim();
  return unwrapAaosa(out);
}

// neuro-san agents speak the AAOSA wire format: a JSON envelope with a "Mode" plus
// Name/Inquiry (and Response/Requirements/…), sometimes wrapped in <tool_response>
// tags. Only the human-facing parts are meant for the user; the rest is inter-agent
// protocol the framework normally unwraps. Surface that and drop the envelope/tags so
// they never leak into the chat. Applied only at display time — inter-agent results
// keep their structure.
function unwrapAaosa(s) {
  if (!s) return s;
  const t = s.replace(/<\/?tool_(?:response|call)>/gi, "").trim();
  // Only act on an AAOSA envelope: a JSON object with a "Mode" plus "Name"/"Inquiry".
  if (!/"Mode"\s*:/.test(t) || !t.includes("{")) return t;
  const start = t.indexOf("{");
  const end = t.lastIndexOf("}");
  if (end <= start) return t;
  const obj = tolerantParse(t.slice(start, end + 1));
  if (!obj || obj.Mode === undefined || (obj.Name === undefined && obj.Inquiry === undefined)) return t;
  // Fulfill / clarify mode: the human-facing answer.
  if (typeof obj.Response === "string" && obj.Response.trim()) return obj.Response.trim();
  // Determine mode: a request for info — surface the requirement prompts as a question.
  if (Array.isArray(obj.Requirements)) {
    const qs = obj.Requirements.map((r) => r && (r.description || r.title)).filter(Boolean);
    if (qs.length) return qs.join("\n");
  }
  return "";  // pure protocol with nothing user-facing → show nothing (never the raw JSON)
}

function tolerantParse(s) {
  try { return JSON.parse(s); } catch {}
  try { return JSON.parse(s.replace(/[“”]/g, '"').replace(/[‘’]/g, "'").replace(/,\s*([}\]])/g, "$1")); } catch {}
  return null;
}
function lockWidget(card, locked = true) {
  card.querySelectorAll("button,input,select,textarea").forEach((el) => (el.disabled = locked));
  card.classList.toggle("done", locked);
}

// Render one schema property. Widgets are generated by LLMs / partner agents, so
// every interpolated value is untrusted. We never put the schema KEY (or any other
// untrusted string) into an HTML attribute or a CSS selector: each field gets a
// runtime-assigned, selector-safe id (`f0`, `f1`, …). Titles/enums are HTML-escaped;
// numeric bounds are coerced to real numbers. This closes the widget XSS surface.
function renderField(fid, key, f, req) {
  const ui = f["x-ui"] || {};
  const radio = Array.isArray(f.enum) && f.enum.length && ui.widget === "radio";
  const labelTag = radio ? "legend" : "label";
  const label = `<${labelTag} class="ns-w-label">${escapeHtml(f.title || key)}${req ? " *" : ""}</${labelTag}>`;
  const desc = f.description ? `<div class="ns-w-fdesc">${escapeHtml(f.description)}</div>` : "";
  const enumVals = Array.isArray(f.enum) ? f.enum.map((v) => escapeHtml(v)) : [];
  const enumLabels = enumVals.map((value, i) => Array.isArray(ui.enumLabels) && typeof ui.enumLabels[i] === "string" ? escapeHtml(ui.enumLabels[i]) : value);
  const itemVals = Array.isArray(f.items?.enum) ? f.items.enum.map((v) => escapeHtml(v)) : [];
  const min = Number(f.minimum);
  const max = Number(f.maximum);
  let ctl;
  if (enumVals.length && ui.widget === "radio") {
    ctl = `<div class="ns-w-radio">` + enumVals.map((v, i) => `<label><input type="radio" name="${fid}" value="${v}"><span>${enumLabels[i]}</span></label>`).join("") + `</div>`;
  } else if (enumVals.length) {
    ctl = `<select data-field="${fid}"><option value="">—</option>` + enumVals.map((v, i) => `<option value="${v}">${enumLabels[i]}</option>`).join("") + `</select>`;
  } else if (f.type === "boolean") {
    ctl = `<label class="ns-w-toggle"><input type="checkbox" data-field="${fid}"> Yes</label>`;
  } else if (f.type === "array" && itemVals.length) {
    ctl = `<div class="ns-w-multi" data-field="${fid}">` + itemVals.map((v) => `<label><input type="checkbox" value="${v}"> ${v}</label>`).join("") + `</div>`;
  } else if (f.type === "number" || f.type === "integer") {
    ctl = `<input type="number" data-field="${fid}"${Number.isFinite(min) ? ` min="${min}"` : ""}${Number.isFinite(max) ? ` max="${max}"` : ""}>`;
  } else if (f.format === "date") {
    ctl = `<input type="date" data-field="${fid}">`;
  } else if (f.format === "time") {
    ctl = `<input type="time" data-field="${fid}" step="60">`;
  } else if (ui.widget === "textarea") {
    ctl = `<textarea data-field="${fid}" rows="3"></textarea>`;
  } else {
    ctl = `<input type="text" data-field="${fid}">`;
  }
  const rowTag = radio ? "fieldset" : "div";
  return `<${rowTag} class="ns-w-row">${label}${desc}${ctl}</${rowTag}>`;
}

// `entries` is the same Object.entries(props) array used to render, so index i
// maps to the field id `f${i}` (selector-safe; the untrusted key is never queried).
function collectForm(card, entries) {
  const vals = Object.create(null);
  entries.forEach(([key, f], i) => {
    const fid = "f" + i;
    if (Array.isArray(f.enum) && f["x-ui"]?.widget === "radio") {
      const sel = card.querySelector(`input[name="${fid}"]:checked`);
      vals[key] = sel ? sel.value : "";
    } else if (f.type === "array" && f.items?.enum) {
      const box = card.querySelector(`[data-field="${fid}"]`);
      vals[key] = box ? [...box.querySelectorAll("input:checked")].map((i2) => i2.value) : [];
    } else if (f.type === "boolean") {
      const el = card.querySelector(`[data-field="${fid}"]`);
      vals[key] = !!el?.checked;
    } else {
      const el = card.querySelector(`[data-field="${fid}"]`);
      vals[key] = el ? el.value : "";
      if (["number", "integer"].includes(f.type) && vals[key] !== "") vals[key] = Number(vals[key]);
    }
  });
  return vals;
}

// Only called with the root's consolidated proposal (or the welcome widget).
export function renderPresentation(container, presentation, onSubmit, turnId) {
  const normalized = normalizePresentation(presentation);
  if (!normalized.presentation) return null;
  const surface = document.createElement("section");
  surface.className = "ns-presentation";
  surface.setAttribute("aria-label", "Response");
  for (const spec of normalized.presentation.components) renderWidget(surface, spec, onSubmit, turnId);
  container.append(surface);
  return surface;
}

function renderWidget(container, spec, onSubmit, turnId) {
  const kind = spec.kind || (spec.schema ? "form" : "info");
  const card = document.createElement("div");
  card.className = "ns-widget";
  card.dataset.componentId = spec.id || "welcome";
  const submit = async (text, data) => {
    lockWidget(card);
    try {
      const accepted = await onSubmit(text, { turnId, componentId: spec.id || "welcome", kind, ...data, ...(spec.submit?.actions || kind === "action" ? { executeActions: true } : {}) });
      if (accepted === false) lockWidget(card, false);
    } catch { lockWidget(card, false); }
  };
  // spec.color is untrusted (LLM/partner-supplied). Only accept a plain CSS color
  // token (#hex, rgb()/hsl(), or a bare keyword) so it can't smuggle extra CSS.
  if (spec.color && /^(#[0-9a-fA-F]{3,8}|[a-zA-Z]+|(rgb|hsl)a?\([0-9.,%\s/]+\))$/.test(String(spec.color).trim())) {
    card.style.setProperty("--w", String(spec.color).trim());
  }
  let html = `<div class="ns-w-head">${spec.icon ? `<span class="ns-w-icon">${escapeHtml(spec.icon)}</span>` : ""}<b>${escapeHtml(spec.title || "")}</b></div>`;
  if (spec.description) html += `<div class="ns-w-desc">${escapeHtml(spec.description)}</div>`;

  if (kind === "action") {
    card.innerHTML = trustedHtml(html);
    const button = document.createElement("button");
    button.className = "ns-w-btn"; button.textContent = spec.label || "Review action";
    button.onclick = () => submit(button.textContent, {});
    card.append(button);
  } else if (["report", "table", "chart", "html"].includes(kind)) {
    card.innerHTML = trustedHtml(html);
    const body = document.createElement("div");
    renderRichComponent(body, spec);
    card.append(body);
  } else if (kind === "confirm") {
    html += `<div class="ns-w-actions"><button class="ns-w-btn" data-act="confirm">${escapeHtml(spec.confirmLabel || "Confirm")}</button><button class="ns-w-btn ghost" data-act="cancel">${escapeHtml(spec.cancelLabel || "Cancel")}</button></div>`;
    card.innerHTML = trustedHtml(html);
    card.querySelector('[data-act="confirm"]').addEventListener("click", () => submit(spec.confirmText || spec.confirmLabel || "Confirm", { action: "confirm" }));
    card.querySelector('[data-act="cancel"]').addEventListener("click", () => submit(spec.cancelText || "Not yet, hold off.", { action: "cancel" }));
  } else if (kind === "choice") {
    html += `<div class="ns-w-choices">` + (spec.options || []).map((o, idx) =>
      `<button class="ns-w-choice" data-idx="${idx}"><div class="ns-w-ctitle">${escapeHtml(o.title || o.value || "")}</div>${o.subtitle ? `<div class="ns-w-csub">${escapeHtml(o.subtitle)}</div>` : ""}${o.meta ? `<div class="ns-w-cmeta">${escapeHtml(o.meta)}</div>` : ""}</button>`).join("") + `</div>`;
    card.innerHTML = trustedHtml(html);
    card.querySelectorAll(".ns-w-choice").forEach((b) => b.addEventListener("click", () => {
      const o = (spec.options || [])[+b.dataset.idx];
      submit(`${spec.choosePrefix || "I'll go with"}: ${o.title || o.value}`, { value: o.value ?? o.title });
    }));
  } else if (kind === "info") {
    html += `<div class="ns-w-fields">` + Object.entries(spec.fields || {}).map(([k, v]) =>
      `<div class="ns-w-field"><span class="ns-w-fk">${escapeHtml(k)}</span><span class="ns-w-fv">${escapeHtml(String(v))}</span></div>`).join("") + `</div>`;
    card.innerHTML = trustedHtml(html);
  } else { // form
    const props = (spec.schema && spec.schema.properties) || {};
    const required = (spec.schema && spec.schema.required) || [];
    const entries = Object.entries(props);
    html += `<form class="ns-w-form">` + entries.map(([key, f], i) => renderField("f" + i, key, f, required.includes(key))).join("") +
      `<div class="ns-w-actions"><button type="submit" class="ns-w-btn">${escapeHtml(spec.submitLabel || "Submit")}</button></div></form>`;
    card.innerHTML = trustedHtml(html);
    entries.forEach(([key, field], i) => {
      const control = card.querySelector(`[data-field="f${i}"]`) || card.querySelector(`input[name="f${i}"]`);
      if (!control) return;
      control.id = `${turnId || "welcome"}-${spec.id || "welcome"}-f${i}`;
      const label = control.closest(".ns-w-row")?.querySelector(".ns-w-label");
      if (label?.tagName === "LABEL") label.htmlFor = control.id;
      const description = control.closest(".ns-w-row")?.querySelector(".ns-w-fdesc");
      if (description) {
        description.id = `${control.id}-description`;
        control.setAttribute("aria-describedby", description.id);
      }
      if (required.includes(key) && field.type !== "boolean" && field.type !== "array") control.required = true;
      if (field.type === "number") control.step = "any";
      if (field.type === "integer") control.step = "1";
      if (field.default !== undefined) {
        if (field.type === "boolean") control.checked = field.default === true;
        else if (field["x-ui"]?.widget === "radio") {
          card.querySelectorAll(`input[name="f${i}"]`).forEach((el) => { el.checked = el.value === String(field.default); });
        } else if (field.type !== "array") control.value = String(field.default);
      }
    });
    card.querySelector("form").addEventListener("submit", (e) => {
      e.preventDefault();
      const vals = collectForm(card, entries);
      const summary = (spec.title ? `${spec.title} — ` : "") +
        Object.entries(vals).filter(([, v]) => v !== "" && v != null && !(Array.isArray(v) && v.length === 0))
          .map(([k, v]) => `${props[k]?.title || k}: ${Array.isArray(v) ? v.join(", ") : v}`).join("; ");
      submit(summary || "(submitted)", { values: vals });
    });
  }
  container.appendChild(card);
  container.scrollTop = container.scrollHeight;
  return card;
}

// Render the network as a hierarchy of boxes joined by elbow connectors: the
// front-man is the root, each agent's `tools` nest beneath it (sub-agents recurse;
// MCP/remote/coded tools are typed leaf boxes). A shared sub-agent is expanded once;
// later references show as "↩ name" (also breaks cycles). The active agent/origin
// box glows + its dot pulses.
function renderNodes(el, net, activeAgents, activeOrigins = new Set()) {
  if (!net) return;
  const tools = net.config.tools || [];
  const specByName = new Map(tools.filter((a) => a && a.name).map((a) => [a.name, a]));
  const isAgent = (n) => { const s = specByName.get(n); return !!(s && s.instructions && !s.class && !s.toolbox); };
  const hostOfRef = (ref) => { try { return new URL(ref).host; } catch { return String(ref); } };
  const front = net.findFrontMan();
  const rendered = new Set();

  function box(cls, icon, label, { active = false, dot = false, title = "" } = {}) {
    return `<div class="ns-tbox ${cls}${active ? " active" : ""}"${title ? ` title="${escapeHtml(title)}"` : ""}>` +
      `${icon ? `<span class="ns-ticon">${escapeHtml(icon)}</span>` : ""}<span>${escapeHtml(label)}</span>` +
      `${dot ? '<span class="ns-tdot"></span>' : ""}</div>`;
  }

  function node(name) {
    const spec = specByName.get(name);
    rendered.add(name);
    const kids = [];
    for (const ref of spec?.tools || []) {
      let kind = "missing";
      try { kind = net.classifyTool(ref).kind; } catch {}
      if (kind === "agent" && isAgent(ref)) {
        kids.push(`<li>${rendered.has(ref) ? box("leaf", "↩", ref, { title: "defined above" }) : node(ref)}</li>`);
      } else if (kind === "mcp") {
        const h = hostOfRef(ref); kids.push(`<li>${box("leaf", "🌐", h, { active: activeOrigins.has(h) })}</li>`);
      } else if (kind === "remote") {
        const h = hostOfRef(ref); kids.push(`<li>${box("leaf", "🏢", h, { active: activeOrigins.has(h) })}</li>`);
      } else if (kind === "link") {
        kids.push(`<li>${box("leaf", "🔗", ref, { title: "pending agent-network link" })}</li>`);
      } else if (kind === "coded" || kind === "toolbox") {
        kids.push(`<li>${box("leaf", "⚙", typeof ref === "string" ? ref : (ref.url || "tool"))}</li>`);
      }
    }
    const self = box("agent" + (name === front ? " root" : ""), "", name,
      { active: activeAgents.has(name), dot: true, title: spec?.function?.description || "" });
    return self + (kids.length ? `<ul class="ns-tchildren">${kids.join("")}</ul>` : "");
  }

  const top = [];
  if (front) top.push(`<li>${node(front)}</li>`);
  for (const n of specByName.keys()) if (isAgent(n) && !rendered.has(n)) top.push(`<li>${node(n)}</li>`);  // orphans
  el.innerHTML = trustedHtml(`<ul class="ns-tree">${top.join("")}</ul>`);
}

function rowLabel(ev) {
  const tag = ev.kind === "model_call" && ev.mock ? "MOCK" : KIND_TAG[ev.kind] || ev.kind.toUpperCase();
  let detail = "";
  switch (ev.kind) {
    case "run": detail = escapeHtml(ev.input || ""); break;
    case "agent": detail = `${escapeHtml(ev.agent)} <span class="ns-meta">@ ${escapeHtml(ev.origin || "")}</span>`; break;
    case "model_call": {
      const via = ev.routerHost ? ` via ${escapeHtml(ev.routerHost)}` : "";
      const flag = ev.mock ? ' <span style="color:#b45309;font-weight:700">[MOCK — not a real LLM]</span>' : "";
      detail = `${escapeHtml(ev.model || "")}${flag} <span class="ns-meta">${via} · key: ${escapeHtml(ev.keySource || "")}</span>`;
      break;
    }
    case "tool_call": detail = `${escapeHtml(ev.tool || "")} <span class="ns-meta">(${escapeHtml(ev.toolKind || "")})</span>`; break;
    case "rest_call": detail = `${escapeHtml(ev.method || "GET")} ${escapeHtml(ev.url || "")}`; break;
    case "remote_fetch": detail = `${escapeHtml(ev.brand || ev.network || ev.peerOrigin || "")} <span class="ns-meta">${escapeHtml(ev.peerOrigin || ev.url || "")}</span>`; break;
    case "remote_call": detail = `${escapeHtml(ev.brand || ev.network || ev.peerOrigin || "")} <span class="ns-meta">@ ${escapeHtml(ev.peerOrigin || "")} · via ${escapeHtml(ev.method || "")}</span>`; break;
    case "mcp_call": detail = `${escapeHtml(ev.method || "")} <span class="ns-meta">@ ${escapeHtml(ev.peerOrigin || "")}</span>`; break;
    case "tool_result": detail = `${escapeHtml(ev.tool || "")} <span class="ns-meta">${escapeHtml((ev.preview || "").slice(0, 80))}</span>`; break;
    case "presentation_proposal": detail = `${escapeHtml(ev.agent || "")} <span class="ns-meta">${Number(ev.presentation?.components?.length) || 0} components</span>`; break;
    default: detail = "";
  }
  return `<span class="ns-tag">${escapeHtml(tag)}</span>${detail}`;
}

function detailJson(ev) {
  const keep = {};
  for (const k of ["fetchedUrls", "requestPayload", "args", "result", "presentation", "issues", "invocation", "headers", "toolNames", "usage", "responsePreview", "preview", "errors", "warnings", "peers", "error", "httpStatus", "responseText", "url", "method", "endpoint", "routerHost", "mock"]) {
    if (ev[k] !== undefined) keep[k] = ev[k];
  }
  return Object.keys(keep).length ? JSON.stringify(keep, null, 2) : "";
}

function addRow(rows, ev, marker) {
  const div = document.createElement("div");
  div.className = `ns-row k-${ev.kind}` + (ev.status === "error" ? " status-error" : "");
  if (ev.id) div.dataset.id = ev.id;
  const json = detailJson(ev);
  div.innerHTML = trustedHtml(`<div class="ns-line">${rowLabel(ev)}</div>` + (json ? `<pre style="display:none">${escapeHtml(json)}</pre>` : ""));
  if (json) {
    div.addEventListener("click", () => {
      const pre = div.querySelector("pre");
      pre.style.display = pre.style.display === "none" ? "block" : "none";
    });
  }
  rows.appendChild(div);
}

function updateRow(rows, ev) {
  const existing = ev.id ? rows.querySelector(`[data-id="${ev.id}"]`) : null;
  if (!existing) {
    addRow(rows, ev, "✓");
    return;
  }
  if (ev.status === "error") existing.classList.add("status-error");
  const ms = ev.durationMs != null ? ` <span class="ns-meta">· ${Math.round(ev.durationMs)}ms</span>` : "";
  const err = ev.error ? ` <span class="ns-meta" style="color:#dc2626">· ${escapeHtml(ev.error)}</span>` : "";
  existing.querySelector(".ns-line").innerHTML = trustedHtml(rowLabel(ev) + ms + err);
  const json = detailJson(ev);
  if (json) {
    let pre = existing.querySelector("pre");
    if (!pre) {
      pre = document.createElement("pre");
      pre.style.display = "none";
      existing.appendChild(pre);
      existing.addEventListener("click", () => {
        pre.style.display = pre.style.display === "none" ? "block" : "none";
      });
    }
    pre.textContent = json;
  }
}

function escapeHtml(s) {
  return String(s == null ? "" : s).replace(/[&<>"']/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
}
