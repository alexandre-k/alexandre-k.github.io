// mount.js: boots the browser runtime (./runtime) inside a panel's #agent-app and puts
// the site's own confirmation dialog in front of each irreversible action.
//
// Adapted from Altera News' static/agent/site.js, itself from the agentify-website
// skill's template (Apache-2.0).

import { enabledPartners, partnerChoices, wireSettings } from "./settings.js";

/**
 * Work out what the dialog says for one action. Plain data, so tests can check it.
 *
 * :param item: An action waiting for confirmation: {action, origin, effect, arguments}.
 * :param dialogs: The site's words for each irreversible action, by action name.
 * :param reviewDetails: Optional (action, args) => details by label, or {refusal}.
 * :return: Title, sentence, button labels, details, the exact call and any refusal.
 */
export function dialogContent(item, dialogs, reviewDetails) {
  let details = {};
  try {
    details = (reviewDetails && reviewDetails(item.action, item.arguments)) || {};
  } catch (error) {
    console.error("Could not add details to the confirmation dialog", error);
  }
  const { refusal, ...shown } = details;
  return {
    ...dialogs[item.action],
    details: shown,
    refusal,
    exact: `${item.action} on ${item.origin} (${item.effect})\n${JSON.stringify(item.arguments, null, 2)}`,
  };
}

/**
 * Open the confirmation dialog.
 *
 * :param doc: The document.
 * :param content: What the dialog says, from dialogContent().
 * :param technical: The label of the folded exact call.
 * :return: A promise of true when the visitor confirms.
 */
export function openDialog(doc, content, technical = "Technical details") {
  return new Promise((resolve) => {
    const dialog = doc.createElement("dialog");
    dialog.className = "psa-review";
    dialog.setAttribute("aria-labelledby", "psa-review-title");
    const heading = doc.createElement("h2");
    heading.id = "psa-review-title";
    heading.textContent = content.title || "Run this action?";
    heading.tabIndex = -1;
    heading.autofocus = true;
    const sentence = doc.createElement("p");
    sentence.textContent = content.sentence || "";
    dialog.append(heading, sentence);
    const exact = doc.createElement("details");
    const exactLabel = doc.createElement("summary");
    exactLabel.textContent = technical;
    const exactText = doc.createElement("pre");
    exactText.textContent = content.exact;
    exact.append(exactLabel, exactText);
    const entries = Object.entries(content.details || {}).filter(([, v]) => v !== undefined && v !== "");
    if (entries.length) {
      const list = doc.createElement("dl");
      for (const [label, value] of entries) {
        const term = doc.createElement("dt");
        term.textContent = label;
        const description = doc.createElement("dd");
        description.textContent = String(value);
        list.append(term, description);
      }
      dialog.append(list);
    } else {
      exact.open = true;
    }
    const confirmButton = doc.createElement("button");
    confirmButton.textContent = content.confirm || "Confirm";
    confirmButton.addEventListener("click", () => dialog.close("confirm"));
    const declineButton = doc.createElement("button");
    declineButton.className = "psa-decline";
    declineButton.textContent = content.decline || "Don't run it";
    declineButton.addEventListener("click", () => dialog.close("decline"));
    dialog.addEventListener("close", () => {
      dialog.remove();
      resolve(dialog.returnValue === "confirm");
    });
    dialog.append(exact, confirmButton, declineButton);
    doc.body.append(dialog);
    dialog.showModal();
  });
}

/**
 * Boot the runtime in a panel and hook the site's dialogs, guard and provenance.
 *
 * :param panel: A SidePanel.
 * :param options: See createSidePanel() in index.js.
 * :return: {engine, trace} once ready, {relayed: true} in a sign-in window, or null when
 *   boot failed (the status line then says so).
 */
export async function mountAgent(panel, options = {}) {
  const doc = panel.doc;
  const base = new URL(options.agentBase || "./", doc.baseURI).href;
  const { boot } = await import("./runtime/index.js");
  // The partner sites that are on: the site's, less those the visitor turned off, and the visitor's own.
  const choices = partnerChoices(panel, options.partners);
  if (options.wallet && !options.provider) {
    console.warn('page-side-agent: the wallet option moved to the AI provider. Pass provider: connectLlmProvider(clp, { wallet }) from "page-side-agent/connect-llm-provider".');
  }
  const booted = await boot(panel.q("#agent-app"), {
    originUrl: base,
    // Written out in full so bundlers (Vite, webpack, esbuild) copy the worker with the build.
    sandboxWorkerUrl: options.sandboxWorkerUrl || new URL("./runtime/sandbox-worker.js", import.meta.url).href,
    partners: enabledPartners(choices),
    provider: options.provider ?? null,
    renderProvider: options.renderProvider ?? null,
    // The panel's words, kept live: the chat's status and steps read them when shown.
    labels: panel.labels,
  });
  // This page is the AI provider's sign-in window: it handed its code back and is closing.
  if (booted.relayed) return { relayed: true };
  const engine = booted.engine;
  wireSettings(panel, engine, { choices, visitorPartners: options.visitorPartners });
  if (options.guard) {
    try {
      await options.guard(engine);
    } catch (e) {
      console.error("The partner guard could not load, so partner sites are off:", e);
      engine.resolveRemote = async () => { throw new Error("Partner sites are off: their safety check could not load."); };
    }
  }
  if (options.provenance !== false) {
    try {
      const { TurnProvenance } = await import("./provenance.js");
      TurnProvenance.attach(engine, booted.trace, doc.querySelector("#ns-msgs"), options.provenance || {});
    } catch (e) {
      console.error("The answer's provenance list could not load:", e);
    }
  }
  const dialogs = options.dialogs || {};
  const pageOrigin = new URL(doc.URL).origin;
  const defaultReview = engine.onActionConfirm;
  engine.onActionConfirm = async (items) => {
    if (items.length > 1) {
      for (const item of items) {
        if (item.origin === pageOrigin && Object.hasOwn(dialogs, item.action)) {
          throw new Error(`Nothing ran. "${dialogs[item.action].confirm}" needs its own confirmation, so ask the assistant to do that on its own.`);
        }
      }
    }
    let confirmed;
    if (items.length === 1 && items[0].origin === pageOrigin && Object.hasOwn(dialogs, items[0].action)) {
      const content = dialogContent(items[0], dialogs, options.reviewDetails);
      if (content.refusal) throw new Error(content.refusal);
      confirmed = await openDialog(doc, content, options.labels?.technical);
    } else {
      confirmed = await defaultReview.call(engine, items);
    }
    keepFocusInChat(doc);
    return confirmed;
  };
  const defaultConsent = engine.onConsent;
  engine.onConsent = async (info) => {
    const answer = defaultConsent.call(engine, info);
    focusConsentCard(doc);
    const decision = await answer;
    keepFocusInChat(doc);
    return decision;
  };
  if (options.greeting) {
    const first = doc.querySelector("#ns-msgs .ns-msg.bot");
    if (first) first.textContent = options.greeting;
  }
  if (options.onTurn) panel.q("#agent-app").addEventListener("ns-turn-log", (ev) => options.onTurn(ev.detail || {}));
  return { engine, trace: booted.trace, actions: booted.actions };
}

/** Name the newest consent card after its title and focus it, for screen readers. */
function focusConsentCard(doc) {
  const cards = doc.querySelectorAll("#ns-msgs .ns-consent");
  const card = cards[cards.length - 1];
  const title = card ? card.querySelector(".ns-consent-title") : null;
  if (!title) return;
  card.setAttribute("role", "group");
  card.setAttribute("aria-label", title.textContent);
  const active = doc.activeElement;
  if (active && active !== doc.body && !active.closest("#agent-app")) return;
  title.tabIndex = -1;
  title.focus();
}

function keepFocusInChat(doc) {
  if (doc.activeElement === doc.body || doc.activeElement === null) doc.querySelector("#ns-input")?.focus();
}

/**
 * The welcome card and one-tap questions at the top of the chat. They stay through
 * "New chat" (the runtime keeps welcome items) and hide once the visitor asks.
 *
 * :param panel: The SidePanel.
 * :param welcome: A sentence for the card, or "".
 * :param starters: [{label, prompt?, run?}]: prompt is sent as the question; run(panel) does
 *   anything else instead.
 */
export function drawStarters(panel, welcome, starters = []) {
  const doc = panel.doc, msgs = doc.getElementById("ns-msgs");
  if (!msgs || (!welcome && !starters.length)) return;
  const ask = (s) => {
    if (typeof s.run === "function") { s.run(panel); return; }
    const input = doc.getElementById("ns-input"), send = doc.getElementById("ns-send");
    if (!input || !send) return;
    input.value = s.prompt || s.label;
    input.dispatchEvent(new Event("input", { bubbles: true }));
    const needs = panel.q("#agent-app").classList.contains("psa-needs-model");
    send.click();
    // Without a model the question is kept in the chat, to continue once one is set up.
    if (needs) panel.settings(true, doc.getElementById("ns-byok"));
  };
  const card = doc.createElement("div");
  card.className = "psa-start";
  card.dataset.welcome = "true";
  if (welcome) {
    const w = doc.createElement("div");
    w.className = "psa-welcome";
    const p = doc.createElement("p");
    p.textContent = welcome;
    w.append(p);
    card.append(w);
  }
  if (starters.length) {
    const row = doc.createElement("div");
    row.className = "psa-starters";
    for (const s of starters) {
      const b = doc.createElement("button");
      b.type = "button";
      b.className = "psa-starter";
      b.textContent = s.label;
      b.addEventListener("click", () => ask(s));
      row.append(b);
    }
    card.append(row);
  }
  const old = msgs.querySelector(".psa-start");
  if (old) old.replaceWith(card);
  else msgs.prepend(card);
}
