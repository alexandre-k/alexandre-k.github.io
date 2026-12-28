// turn-status.js — user-facing projection of detailed execution events.
//
// The trace and stream APIs retain every event for developer consumers. This
// controller deliberately reduces them to one transient, non-technical status
// line for the chat UI.

import { readableError, skippedLabel, stepForEvent, word } from "./turn-steps.js";

function humanize(value, fallback) {
  const text = String(value || "")
    .replace(/^mcp_/, "")
    .replace(/[_-]+/g, " ")
    .replace(/\s+/g, " ")
    .trim();
  if (!text) return fallback;
  return text.replace(/\b\w/g, (letter) => letter.toUpperCase());
}

function concise(value, limit = 120) {
  const text = String(value || "").replace(/\s+/g, " ").trim();
  if (!text) return "";
  return text.length > limit ? `${text.slice(0, limit - 1)}…` : text;
}

// :param words: the site's labels, when it translated them (see TURN_WORDS).
export function statusTextForEvent(event, words = null) {
  const agent = humanize(event.source?.agent, word(words, "someAgent"));
  const tool = humanize(event.tool?.name, word(words, "someService"));
  switch (event.type) {
    case "turn.preparing": return word(words, "turnPreparing");
    case "turn.started": return word(words, "turnStarted");
    case "turn.steering.received": return word(words, "steeringReceived");
    case "turn.steering.applied": return word(words, "steeringApplied");
    case "agent.started": return word(words, "agentWorking", { agent });
    case "agent.completed": return word(words, "agentDone", { agent });
    case "agent.failed": return word(words, "agentFailed", { agent });
    case "tool.started": {
      const kind = event.tool?.kind;
      const key = kind === "agent" ? "toolAsking"
        : kind === "remote network" || kind === "linked network" ? "toolContacting"
        : kind === "MCP" ? "toolChecking"
        : "toolRunning";
      return word(words, key, { tool });
    }
    case "tool.progress":
      return concise(event.message || event.progress?.message) || word(words, "toolStillWorking", { tool });
    case "step.started":
    case "step.waiting": {
      const step = stepForEvent(event, words);
      return step ? `${step.label}…` : "";
    }
    case "step.failed": return word(words, "stepFailedNow", { error: readableError(event.error, 100) || "?" });
    case "step.skipped": return word(words, "stepSkippedNow", { step: skippedLabel(event.step, words) });
    case "tool.completed": return word(words, "toolDone", { tool });
    case "tool.failed": return word(words, "toolFailed", { tool });
    default: return "";
  }
}

export function createTurnStatusController({ show, hide, words = null }) {
  let visible = false;
  const clear = () => {
    if (visible) hide();
    visible = false;
  };
  return {
    handle(event) {
      if (event.type === "turn.completed" || event.type === "turn.failed") {
        clear();
        return;
      }
      const text = statusTextForEvent(event, words);
      if (!text) return;
      visible = true;
      show(text, event);
    },
    finalAnswerStarted: clear,
    clear,
    get visible() { return visible; },
  };
}
