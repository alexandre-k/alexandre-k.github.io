// relay.js — shared checks for the site's two small relays (Cloudflare Pages Functions):
// /ext-mcp/<server> (ext-mcp/[server].js) and /api/read-page (api/read-page.js).
// It is kept outside functions/, which holds only routes.
//
// The assistant runs in the visitor's browser, and some free services it uses don't let a
// browser read their answers from another site (CORS). These relays pass a request from
// this site's own pages on to one fixed service and hand the answer back. They forward no
// cookies and no other headers than the few each protocol needs, and they serve only
// requests made by this site's pages, so they are not an open proxy.

/**
 * Tell whether a request comes from one of this site's own pages.
 *
 * :param request: The incoming request.
 * :return: True for a same-origin fetch.
 */
export function fromThisSite(request) {
  const site = request.headers.get("Sec-Fetch-Site");
  if (site) return site === "same-origin";
  const origin = request.headers.get("Origin");
  return !!origin && origin === new URL(request.url).origin;
}

/**
 * A short plain-text answer.
 *
 * :param status: The HTTP status.
 * :param text: What it says.
 * :param headers: More headers.
 * :return: The response.
 */
export function plain(status, text, headers = {}) {
  return new Response(text, {
    status,
    headers: { "Content-Type": "text/plain; charset=utf-8", "Cache-Control": "no-store", ...headers },
  });
}
