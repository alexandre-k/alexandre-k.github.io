// provenance.js: "How this answer was made", under each of the assistant's replies.
//
// The runtime's trace bus (runtime/trace.js) records every agent, tool, model and
// partner call of a turn. This turns one turn's events into a short list a reader can
// follow: which of the site's agents worked on it, what each read or did on this site,
// which partner site answered and what the partner guard decided about it, and which
// model wrote it. It shows no tool arguments, keys or partner text beyond the request
// the visitor already saw on the consent card.
//
// From Altera News (static/agent/provenance.js). The site passes its own readable names
// for its agents and tools; any other name is shown plainly ("website_get_story" as
// "get story").

/** Tool labels that start with these words are things the assistant did, not read. */
export const WRITES = /^(opened|weighed|asked|posted|published|sent|booked|added|saved|drafted)/;

export class TurnProvenance {
  /**
   * One turn's work, from the trace events between its run's start and end.
   *
   * :param events: Trace events (runtime/trace.js), oldest first.
   * :param options.siteHost: This site's host, to tell its agents from partners'.
   * :param options.guardLog: Agent Customs' reports (engine.__agentCustoms.log), if any.
   * :param options.agents: Readable names for this site's agents, by name.
   * :param options.tools: Readable names for its tools, by the name the agents call;
   *   null hides a tool.
   * :return: {agents, reads, acts, partners, models, failed}.
   */
  static summarize(events, { siteHost = "", guardLog = [], agents: AGENTS = {}, tools = {} } = {}) {
    // The chat-form tool draws forms and tables; it is no step worth naming.
    const TOOLS = { render_cruse: null, ...tools };
    const ends = events.filter((e) => e.phase === "end");
    const agents = [];
    const reads = [];
    const acts = [];
    const models = new Map();
    const partners = new Map();
    let failed = 0;
    const add = (list, v) => { if (v && !list.includes(v)) list.push(v); };
    for (const e of events) {
      if (e.phase === "start" && e.kind === "agent" && (!siteHost || e.origin === siteHost)) {
        add(agents, AGENTS[e.agent] || e.agent);
      }
    }
    for (const e of ends) {
      if (e.status === "error" && ["tool", "remote_call", "mcp_call", "model_call"].includes(e.kind)) failed += 1;
      if (e.kind === "tool" && (!siteHost || e.origin === siteHost)) {
        if (e.toolKind === "remote network" || e.toolKind === "linked network" || e.toolKind === "agent") continue;
        const label = Object.prototype.hasOwnProperty.call(TOOLS, e.tool) ? TOOLS[e.tool] : TurnProvenance.plain(e.tool);
        if (!label) continue;
        const writes = WRITES.test(label);
        add(writes ? acts : reads, label);
      } else if (e.kind === "model_call" && !e.mock && e.model) {
        const k = `${e.model}|${e.routerHost || ""}`;
        models.set(k, { model: e.model, router: e.routerHost || "", calls: (models.get(k)?.calls || 0) + 1 });
      } else if (e.kind === "remote_call" && e.peerOrigin) {
        const p = partners.get(e.peerOrigin) || { host: e.peerOrigin, name: TurnProvenance.brandName(e.brand) || e.network || e.peerOrigin, request: "", answered: false, error: "" };
        p.request = String(e.requestPayload?.user_message?.text || "").slice(0, 140);
        p.answered = e.status !== "error";
        p.error = e.status === "error" ? TurnProvenance.short(e.error) : "";
        partners.set(e.peerOrigin, p);
      }
    }
    // A partner that was refused before it ran shows up as a failed tool call only.
    for (const e of ends) {
      if (e.kind !== "tool" || (e.toolKind !== "remote network" && e.toolKind !== "linked network")) continue;
      const preview = String(e.resultPreview || "");
      const refused = /^Agent Customs refused|^The user declined|^Skipped|^Error from/.test(preview);
      if (!refused) continue;
      const host = TurnProvenance.hostIn(preview) || e.tool;
      if (![...partners.values()].some((p) => p.host === host)) {
        partners.set(host, { host, name: host, request: "", answered: false, error: TurnProvenance.short(preview) });
      }
    }
    for (const p of partners.values()) {
      const r = [...guardLog].reverse().find((x) => x?.target?.host === p.host);
      if (r) p.customs = `${r.verdict?.title || r.verdict?.code || "checked"}${r.guard?.decision ? `, ${r.guard.decision}` : ""}`;
    }
    return { agents, reads, acts, partners: [...partners.values()], models: [...models.values()], failed };
  }

  /** "website_foo_bar" as "foo bar". */
  static plain(name) {
    return String(name || "").replace(/^(website|mcp)_/, "").replace(/_/g, " ");
  }

  /** The name part of a brand such as "🌐 Lingo Bridge". */
  static brandName(brand) {
    return String(brand || "").replace(/^[^\p{L}\p{N}]+/u, "").trim();
  }

  static hostIn(text) {
    const m = /\bfrom ([a-z0-9.-]+\.[a-z]{2,})/i.exec(text);
    return m ? m[1] : "";
  }

  static short(text) {
    const s = String(text || "").split(/(?<=\.)\s/)[0];
    return s.length > 160 ? `${s.slice(0, 157)}…` : s;
  }

  /**
   * The summary as a closed <details> list.
   *
   * :param doc: The document.
   * :param s: A summary from summarize().
   * :param siteName: This site's name.
   * :return: The element, or null when the turn did nothing worth listing.
   */
  static render(doc, s, siteName = "This site") {
    if (!s.agents.length && !s.partners.length && !s.models.length) return null;
    const box = doc.createElement("details");
    box.className = "ns-provenance";
    const head = doc.createElement("summary");
    head.textContent = "How this answer was made";
    box.append(head);
    const list = doc.createElement("ul");
    const item = (strong, text) => {
      const li = doc.createElement("li");
      const b = doc.createElement("strong");
      b.textContent = strong;
      li.append(b, doc.createTextNode(` ${text}`));
      list.append(li);
    };
    if (s.agents.length) item(`${siteName}:`, `${s.agents.join(", then ")}${s.reads.length ? `, reading ${s.reads.join(", ")}` : ""}.`);
    if (s.acts.length) item("On this site:", `${s.acts.join(", ")}, after you confirmed.`);
    for (const p of s.partners) {
      const did = p.answered ? "answered" : `did not answer${p.error ? ` (${p.error})` : ""}`;
      const checked = p.customs ? ` Agent Customs: ${p.customs}.` : "";
      item(`${p.name} (${p.host}):`, `${p.request ? `asked “${p.request}”, ` : ""}${did}.${checked}`);
    }
    for (const m of s.models) item("Model:", `${m.model}${m.router ? ` via ${m.router}` : ""}, ${m.calls} call${m.calls === 1 ? "" : "s"}.`);
    if (s.failed) item("Failed steps:", `${s.failed}. The answer says what it could not get.`);
    box.append(list);
    return box;
  }

  /**
   * Add the list under each reply: watch the trace for a run to end, then put the list
   * in the reply the chat adds next.
   *
   * :param engine: The booted engine (its trace and Agent Customs' log).
   * :param trace: The runtime's TraceBus.
   * :param msgs: The chat's message list element.
   * :param options: {siteName, agents, tools}, as for summarize() and render().
   */
  static attach(engine, trace, msgs, options = {}) {
    if (!trace || !msgs) return;
    let from = 0;
    trace.addEventListener("event", (ev) => {
      const e = ev.detail;
      if (e.kind !== "run") return;
      if (e.phase === "start") { from = trace.events.length - 1; return; }
      if (e.phase !== "end") return;
      const events = trace.events.slice(from);
      const summary = TurnProvenance.summarize(events, {
        siteHost: e.origin || location.host,
        guardLog: engine?.__agentCustoms?.log || [],
        agents: options.agents,
        tools: options.tools,
      });
      const box = TurnProvenance.render(document, summary, options.siteName);
      if (!box) return;
      const place = () => {
        const last = [...msgs.querySelectorAll(".ns-msg.bot")].filter((m) => !m.classList.contains("ns-turn-status")).pop();
        if (last && !last.querySelector(".ns-provenance")) last.append(box);
      };
      // The reply is added right after the run ends.
      const seen = new MutationObserver(() => { seen.disconnect(); place(); });
      seen.observe(msgs, { childList: true });
      setTimeout(() => { seen.disconnect(); if (!box.isConnected) place(); }, 1500);
    });
  }
}
