// settings.js: the parts of the settings sheet that need the assistant. The panel
// (panel.js) draws them and keeps the visitor's choices; this file hands them to the
// engine:
//
// - the preferences (answer length, page links), read by the front agent each turn;
// - the partner sites: the site's own (options.partners), which the visitor may turn
//   off, and the visitor's own, added in the same section. The engine changes its tools
//   at once (engine.setPartners), and each contact still waits for the visitor's yes.

import { normalizePartners } from "./runtime/partners.js";
import { fill } from "./panel.js";

/** Read a JSON value the panel kept, or `fallback`. */
function readJson(panel, name, fallback) {
  try {
    const v = JSON.parse(panel.saved(name) || "null");
    return v ?? fallback;
  } catch {
    return fallback;
  }
}

/** A partner as the `partners` option takes it, from a normalized one. */
function rawOf(p) {
  return p.kind === "mcp" ? { name: p.name, mcp: p.url, use: p.use } : { name: p.name, network: p.url, use: p.use };
}

/**
 * The partner sites the visitor may choose from: the site's, the visitor's own, and
 * those turned off.
 *
 * :param panel: The SidePanel (it keeps the visitor's choices).
 * :param sitePartners: The page's `partners` option.
 * :return: {site, mine, off}: two normalized lists and a Set of turned-off addresses.
 */
export function partnerChoices(panel, sitePartners) {
  const site = normalizePartners(sitePartners).partners;
  const known = new Set(site.map((p) => p.url));
  const mine = normalizePartners(readJson(panel, "partners", [])).partners.filter((p) => !known.has(p.url));
  return { site, mine, off: new Set(readJson(panel, "partners-off", [])) };
}

/** The partners that are on, as the `partners` option takes them. */
export function enabledPartners(choices) {
  return [...choices.site, ...choices.mine].filter((p) => !choices.off.has(p.url)).map(rawOf);
}

/**
 * Hand the visitor's settings to the engine and keep the sheet in step with it.
 *
 * :param panel: The SidePanel.
 * :param engine: The runtime's engine.
 * :param options.choices: partnerChoices(...), as the engine was started with.
 * :param options.visitorPartners: false hides "Connect another partner site".
 */
export function wireSettings(panel, engine, { choices, visitorPartners = true } = {}) {
  const L = panel.labels, doc = panel.doc;
  if (!panel.q('[data-psa="partner-list"]')) return;
  const signal = panel.abort.signal;

  // Preferences: the front agent reads them with each question.
  engine.setPreferences?.(panel.prefs());
  panel.root.addEventListener("psa-prefs", (e) => engine.setPreferences?.(e.detail), { signal });

  // Partner sites.
  const state = choices || partnerChoices(panel, null);
  const list = panel.q('[data-psa="partner-list"]');
  const empty = panel.q('[data-psa="partner-empty"]');
  const count = panel.q('[data-psa="partner-count"]');
  const form = panel.q('[data-psa="partner-form"]');
  const msg = panel.q('[data-psa="partner-msg"]');
  panel.q('[data-psa="partner-add"]').hidden = visitorPartners === false;
  const keep = () => {
    panel.save("partners", JSON.stringify(state.mine.map(rawOf)));
    panel.save("partners-off", JSON.stringify([...state.off]));
  };
  const apply = () => {
    keep();
    engine.setPartners?.(enabledPartners(state));
    draw();
  };
  const say = (text, bad = false) => {
    msg.textContent = text;
    if (bad) msg.dataset.state = "bad";
    else delete msg.dataset.state;
  };
  const item = (p, own) => {
    const on = !state.off.has(p.url);
    const id = `psa-p-${list.children.length}`;
    const sw = doc.createElement("button");
    sw.type = "button";
    sw.className = "psa-switch";
    sw.setAttribute("role", "switch");
    sw.setAttribute("aria-checked", String(on));
    sw.setAttribute("aria-labelledby", id);
    const knob = doc.createElement("span");
    knob.className = "psa-switch-knob";
    sw.append(knob);
    sw.addEventListener("click", () => {
      if (state.off.has(p.url)) state.off.delete(p.url);
      else state.off.add(p.url);
      apply();
      list.querySelector(`[aria-labelledby="${id}"]`)?.focus();
    });
    const text = doc.createElement("span");
    text.className = "psa-pref-text";
    const name = doc.createElement("span");
    name.className = "psa-pref-label";
    name.id = id;
    name.textContent = p.name;
    const use = doc.createElement("span");
    use.className = "psa-note";
    use.textContent = p.use || new URL(p.url).host;
    const from = doc.createElement("span");
    from.className = "psa-pfrom";
    from.textContent = `${own ? L.fromYou : L.fromSite} · ${new URL(p.url).host}`;
    text.append(name, use, from);
    const row = doc.createElement("div");
    row.className = "psa-pitem";
    row.setAttribute("role", "listitem");
    row.append(text);
    if (own) {
      const remove = doc.createElement("button");
      remove.type = "button";
      remove.className = "psa-premove";
      remove.textContent = L.removePartner;
      remove.setAttribute("aria-label", `${L.removePartner} ${p.name}`);
      remove.addEventListener("click", () => {
        state.mine = state.mine.filter((x) => x.url !== p.url);
        state.off.delete(p.url);
        apply();
        say(fill(L.partnerRemoved, { name: p.name }));
        form.querySelector("input")?.focus();
      });
      row.append(remove);
    }
    row.append(sw);
    return row;
  };
  function draw() {
    list.replaceChildren();
    for (const p of state.site) list.append(item(p, false));
    for (const p of state.mine) list.append(item(p, true));
    empty.hidden = list.children.length > 0;
    const n = enabledPartners(state).length;
    count.textContent = n === 0 ? L.partnersNone : n === 1 ? L.partnersOne : fill(L.partnersMany, { n });
  }
  form.addEventListener("submit", (e) => {
    e.preventDefault();
    const data = Object.fromEntries([...form.querySelectorAll("input")].map((i) => [i.name, i.value]));
    const name = String(data.name || "").trim(), url = String(data.url || "").trim();
    for (const input of form.querySelectorAll("input")) input.removeAttribute("aria-invalid");
    const missing = [...form.querySelectorAll("input")].find((i) => i.name !== "use" && !i.value.trim());
    if (missing) {
      missing.setAttribute("aria-invalid", "true");
      missing.focus();
      say(missing.name === "name" ? "Give the partner site a name." : "Give the address of its tool server.", true);
      return;
    }
    const checked = normalizePartners([{ name, mcp: url, use: data.use }]);
    if (!checked.partners.length) {
      const input = form.querySelector('[name="url"]');
      input.setAttribute("aria-invalid", "true");
      input.focus();
      const problem = checked.problems[0] || "";
      say(/must use https/.test(problem) ? "The address must start with https:// (or http:// for a server on this computer)."
        : /no key/.test(problem) ? "Put no key in the address: a key in an address can leak."
        : "That is not a full address. It looks like https://example.com/mcp.", true);
      return;
    }
    const p = checked.partners[0];
    if ([...state.site, ...state.mine].some((x) => x.url === p.url)) {
      say(`${p.name} is already in the list.`, true);
      return;
    }
    state.mine.push(p);
    state.off.delete(p.url);
    apply();
    form.reset();
    say(fill(L.partnerAdded, { name: p.name }));
  }, { signal });
  draw();
}
