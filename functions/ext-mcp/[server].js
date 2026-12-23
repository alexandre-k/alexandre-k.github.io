// /ext-mcp/<server>: passes the assistant's MCP requests (streamable HTTP, JSON-RPC) to one
// of the free MCP servers below, for browsers that can't call them directly. page-side-agent
// still asks the visitor before it contacts a partner through this path: its runtime treats
// /ext-mcp/ as another site (requiresThirdPartyApproval in runtime/runner.js).
import { fromThisSite, plain } from "../../relay-lib/relay.js";

/**
 * The servers this relay reaches, by the name in its path. No other address is reachable.
 */
export const SERVERS = {
  deepwiki: "https://mcp.deepwiki.com/mcp",
  gitmcp: "https://gitmcp.io/docs",
  "cloudflare-docs": "https://docs.mcp.cloudflare.com/mcp",
};

/** Request headers MCP needs. */
const FORWARD = ["content-type", "accept", "mcp-protocol-version", "mcp-session-id", "last-event-id"];

/** Answer headers MCP needs. */
const BACK = ["content-type", "mcp-session-id"];

/** The largest request body passed on: MCP requests are small. */
const MAX_BODY = 256 * 1024;

export async function onRequest({ request, params }) {
  const upstream = SERVERS[params.server];
  if (!upstream) return plain(404, "No such MCP server here.");
  if (!fromThisSite(request)) return plain(403, "This relay serves only this site's own pages.");
  if (!["POST", "GET", "DELETE"].includes(request.method)) {
    return plain(405, "MCP uses POST, GET and DELETE.", { Allow: "POST, GET, DELETE" });
  }
  const headers = new Headers();
  for (const name of FORWARD) {
    const value = request.headers.get(name);
    if (value) headers.set(name, value);
  }
  let body;
  if (request.method === "POST") {
    body = await request.arrayBuffer();
    if (body.byteLength > MAX_BODY) return plain(413, "The request is too large.");
  }
  let resp;
  try {
    resp = await fetch(upstream, { method: request.method, headers, body, redirect: "manual" });
  } catch {
    return plain(502, `${new URL(upstream).host} could not be reached.`);
  }
  if (resp.status >= 300 && resp.status < 400) return plain(502, `${new URL(upstream).host} answered with a redirect.`);
  const out = new Headers({ "Cache-Control": "no-store" });
  for (const name of BACK) {
    const value = resp.headers.get(name);
    if (value) out.set(name, value);
  }
  // The body streams through, so server-sent events arrive as they come.
  return new Response(resp.body, { status: resp.status, headers: out });
}
