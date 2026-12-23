// /api/read-page?url=<address>: reads one of Alexandre's live project pages through Jina
// Reader (r.jina.ai, free without a key) and answers with its text, for browsers that
// can't read Jina's answer directly (assets/live-sources.js asks Jina itself first).
// Only pages on packetwraith.site and its subdomains can be read.
import { fromThisSite, plain } from "../../relay-lib/relay.js";

/** The site whose pages can be read, with its subdomains. */
export const HOST = "packetwraith.site";

/**
 * Tell whether an address may be read.
 *
 * :param raw: The address asked for.
 * :return: The URL, or null.
 */
export function allowed(raw) {
  let url;
  try { url = new URL(raw); } catch { return null; }
  if (url.protocol !== "https:" || url.username || url.password || url.port) return null;
  if (url.hostname !== HOST && !url.hostname.endsWith(`.${HOST}`)) return null;
  return url;
}

export async function onRequestGet({ request }) {
  if (!fromThisSite(request)) return plain(403, "This relay serves only this site's own pages.");
  const url = allowed(new URL(request.url).searchParams.get("url") || "");
  if (!url) return plain(400, `Only https pages on ${HOST} can be read.`);
  let resp;
  try {
    // Cloudflare keeps the answer for ten minutes, so repeated questions cost Jina nothing.
    resp = await fetch(`https://r.jina.ai/${url.href}`, {
      headers: { Accept: "text/plain" },
      cf: { cacheTtl: 600, cacheEverything: true },
    });
  } catch {
    return plain(502, "Jina Reader could not be reached.");
  }
  if (!resp.ok) return plain(resp.status === 429 ? 429 : 502, `Jina Reader answered HTTP ${resp.status}.`);
  return plain(200, (await resp.text()).slice(0, 200000), { "Cache-Control": "private, max-age=600" });
}
