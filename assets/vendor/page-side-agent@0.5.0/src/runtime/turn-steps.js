// turn-steps.js — the visitor's view of what a turn is doing, step by step.
//
// The status line (turn-status.js) says what is happening now. This keeps the
// whole list: each agent, tool, partner site, MCP server and model call, when it
// started, how long it took, and why it failed. The chat panel shows it folded
// under the status line while the turn runs, and under the answer afterwards.
//
// Only words built here go into a row: names, hosts, model names, durations and a
// cleaned error message. No arguments, payloads, headers, keys or hidden values.

// The words, in English. A site passes its own through the panel's `labels` (same keys),
// so the status line and the steps read in the page's language. {name} marks a value.
export const TURN_WORDS = {
  turnPreparing: "Sending your request…",
  turnStarted: "Planning your request…",
  steeringReceived: "Update received; adjusting the plan…",
  steeringApplied: "Applying your latest guidance…",
  agentWorking: "{agent} is working…",
  agentDone: "{agent} finished; bringing the answer together…",
  agentFailed: "{agent} could not complete; continuing with available results…",
  toolAsking: "Asking {tool}…",
  toolContacting: "Contacting {tool}…",
  toolChecking: "Checking {tool}…",
  toolRunning: "Running {tool}…",
  toolStillWorking: "{tool} is still working…",
  toolDone: "{tool} finished; reviewing the result…",
  toolFailed: "{tool} could not complete; continuing with available results…",
  stepFailedNow: "A step failed: {error}; continuing…",
  stepSkippedNow: "{step}; continuing…",
  stepAgent: "{agent} is working",
  stepAsking: "Asking {tool}",
  stepContacting: "Contacting {tool}",
  stepChecking: "Checking {tool}",
  stepRunning: "Running {tool}",
  stepLoadSite: "Loading this site's agents",
  stepLoadPeer: "Loading the agents of {host}",
  stepPeerAnswering: "{host} is answering",
  stepModel: "Waiting for the model: {model}",
  stepCall: "Calling {host}",
  stepConsent: "Waiting for your OK to contact {name}",
  stepUnreachable: "{host} could not be reached",
  stepNotMade: "The call to {host} was not made",
  someAgent: "An agent",
  someService: "A service",
  somePartner: "a partner site",
  someModel: "the AI",
  stateRunning: "still running",
  stateDone: "done",
  stateFailed: "failed",
  stateSkipped: "skipped",
  stoppedAtEnd: "stopped when the request ended",
  stepsRunning: "Show what the agents are doing ({count})",
  stepsDone: "Steps ({count}), {time}",
  stepsDoneFailed: "Steps ({count}, {failed} failed), {time}",
  stepsEarlier: "…and {count} earlier steps",
  alreadySent: "Already sent: still working on it",
  stillStarting: "One moment: your request is starting",
};

// One of the words, from the site's labels when it gave that key, with its values filled in.
export function word(words, key, vars = {}) {
  const raw = (words && typeof words[key] === "string" && words[key]) || TURN_WORDS[key] || key;
  return raw.replace(/\{(\w+)\}/g, (_, name) => (vars[name] ?? ""));
}

function humanize(value, fallback) {
  const text = String(value || "")
    .replace(/^mcp_/, "")
    .replace(/[_-]+/g, " ")
    .replace(/\s+/g, " ")
    .trim();
  if (!text) return fallback;
  return text.replace(/\b\w/g, (letter) => letter.toUpperCase());
}

// An error as a visitor may read it: one line, no tokens or keys, cut short.
export function readableError(value, limit = 200) {
  let text = String(value || "").replace(/\s+/g, " ").trim();
  text = text
    .replace(/("?(?:authorization|api[-_]?key|x-api-key|cookie|password|secret|token)"?\s*[:=]\s*)((?:Bearer|Basic)\s+\S+|"[^"]*"|\S+)/gi, "$1[hidden]")
    .replace(/\b(Bearer|Basic)\s+[A-Za-z0-9._~+/=-]+/gi, "$1 [hidden]")
    .replace(/\b(sk|pk|rk|bk|ghp|gho|xox[abpr])[-_][A-Za-z0-9_-]{6,}/g, "[hidden]")
    .replace(/([?&](?:key|api_key|apikey|token|access_token|auth|signature|sig)=)[^&\s]+/gi, "$1[hidden]");
  if (!text) return "";
  return text.length > limit ? `${text.slice(0, limit - 1)}…` : text;
}

// The row a started event opens, or null for events that open none.
export function stepForEvent(event, words) {
  const agent = humanize(event.source?.agent, word(words, "someAgent"));
  switch (event.type) {
    case "agent.started":
      return { key: `agent:${event.source?.invocationId || event.id}`, label: word(words, "stepAgent", { agent }), kind: "agent" };
    case "tool.started": {
      const tool = humanize(event.tool?.name, word(words, "someService"));
      const kind = event.tool?.kind;
      const key = kind === "agent" ? "stepAsking"
        : kind === "remote network" || kind === "linked network" ? "stepContacting"
        : kind === "MCP" ? "stepChecking"
        : "stepRunning";
      return { key: event.id, label: word(words, key, { tool }), kind: "tool" };
    }
    case "step.started": {
      const s = event.step || {};
      const host = s.host || word(words, "somePartner");
      const label = s.kind === "compile" ? word(words, "stepLoadSite")
        : s.kind === "remote_fetch" ? word(words, "stepLoadPeer", { host })
        : s.kind === "remote_call" ? word(words, "stepPeerAnswering", { host })
        : s.kind === "model_call" ? word(words, "stepModel", { model: [s.model, s.host].filter(Boolean).join(", ") || word(words, "someModel") })
        : s.kind === "mcp_call" || s.kind === "rest_call" ? word(words, "stepCall", { host: s.method ? `${host} (${s.method})` : host })
        : word(words, "stepRunning", { tool: humanize(s.kind, word(words, "someService")) });
      return { key: event.id, label, kind: s.kind };
    }
    case "step.waiting":
      return { key: `wait:${event.id}`, label: word(words, "stepConsent", { name: event.step?.label || event.step?.host || word(words, "somePartner") }), kind: "consent" };
    default:
      return null;
  }
}

// The label of a skipped step: a partner that could not be reached, or a call not made.
export function skippedLabel(step = {}, words) {
  if (step.label) return step.label;
  const host = step.host || word(words, "somePartner");
  return word(words, step.kind === "unreachable" ? "stepUnreachable" : "stepNotMade", { host });
}

/**
 * The rows of one turn. handle(event) returns true when something changed.
 * rows() gives a copy: {label, state: running|done|failed|skipped, startedAt, ms, error}.
 */
export function createStepLog({ now = () => Date.now(), startedAt = now(), words = null } = {}) {
  const rows = [];
  const open = new Map();
  const add = (step, at) => {
    const row = { key: step.key, label: step.label, kind: step.kind, state: "running", startedAt: at, ms: null, error: "" };
    rows.push(row);
    open.set(step.key, row);
    return row;
  };
  const close = (key, state, error, at) => {
    const row = open.get(key);
    if (!row) return false;
    row.state = state;
    row.ms = Math.max(0, at - row.startedAt);
    if (error) row.error = readableError(error);
    open.delete(key);
    return true;
  };
  const closeWaits = (host, at, state) => {
    let changed = false;
    for (const [key, row] of open) {
      if (row.kind === "consent" && (!host || row.host === host)) changed = close(key, state, "", at) || changed;
    }
    return changed;
  };
  return {
    startedAt,
    handle(event) {
      const at = now();
      const step = stepForEvent(event, words);
      if (step) {
        if (open.has(step.key)) return false;
        const row = add(step, at);
        if (event.type === "step.waiting") row.host = event.step?.host || "";
        return true;
      }
      switch (event.type) {
        case "step.answered":
          return closeWaits(event.step?.host, at, event.step?.decision === "declined" ? "skipped" : "done");
        case "agent.completed":
          return close(`agent:${event.source?.invocationId || ""}`, "done", "", at);
        case "agent.failed":
          return close(`agent:${event.source?.invocationId || event.id}`, "failed", event.error, at) || close(event.id, "failed", event.error, at);
        case "tool.completed":
        case "step.completed":
          return close(event.id, "done", "", at);
        case "tool.failed":
        case "step.failed":
          return close(event.id, "failed", event.error, at);
        case "step.skipped": {
          const label = skippedLabel(event.step, words);
          const row = add({ key: `skip:${event.id}`, label, kind: "skip" }, at);
          return close(row.key, "skipped", event.step?.reason, at);
        }
        default:
          return false;
      }
    },
    // The turn ended: steps still open are done (or stopped, when it failed).
    finish(ok = true) {
      const at = now();
      for (const key of [...open.keys()]) close(key, ok ? "done" : "failed", ok ? "" : word(words, "stoppedAtEnd"), at);
    },
    rows() {
      return rows.map(({ label, state, startedAt: s, ms, error }) => ({ label, state, offset: Math.max(0, s - startedAt), ms, error }));
    },
    get size() { return rows.length; },
  };
}

export function formatSeconds(ms) {
  if (ms == null) return "";
  const s = ms / 1000;
  return s < 10 ? `${s.toFixed(1)} s` : `${Math.round(s)} s`;
}

// One row as plain words, for the list and for screen readers.
export function describeStep(row, nowMs = null, words = null) {
  const time = row.state === "running"
    ? (nowMs == null ? "" : formatSeconds(nowMs - row.offset))
    : formatSeconds(row.ms);
  const name = { running: "stateRunning", failed: "stateFailed", skipped: "stateSkipped" }[row.state] || "stateDone";
  const reason = (row.state === "failed" || row.state === "skipped") && row.error ? `: ${row.error}` : "";
  return { label: row.label, state: word(words, name) + reason, time };
}
