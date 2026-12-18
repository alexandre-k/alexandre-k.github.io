/* The deployed version, shown small in the header so you can tell whether the live site
   matches the newest commit on GitHub.

   The Cloudflare Pages deploy writes version.json (commit and date) next to index.html.
   Where there is none, such as on GitHub Pages, which serves the repository as it is,
   nothing shows. Selecting the version asks GitHub for the newest commit on master and
   says whether this is it. GitHub is asked only then, so visitors' browsers don't
   contact it on every page view. */
export class SiteVersion {
  static REPO = "alexandre-k/alexandre-k.github.io";
  static BRANCH = "master";

  /** The short form of a commit hash. */
  static short(sha) {
    return String(sha || "").slice(0, 7);
  }

  /** "2026-12-18T12:40:31+09:00" -> "2026-12-18". */
  static day(date) {
    const m = /^\d{4}-\d{2}-\d{2}/.exec(String(date || ""));
    return m ? m[0] : "";
  }

  /** The header text for a version.json, or "" when it holds no commit. */
  static label(info) {
    const sha = SiteVersion.short(info?.commit);
    if (!/^[0-9a-f]{7}$/.test(sha)) return "";
    const day = SiteVersion.day(info.date);
    return day ? `${sha} · ${day}` : sha;
  }

  /** Compare the deployed commit with GitHub's newest one. */
  static compare(deployed, latest) {
    if (!latest) return { state: "unknown", text: "couldn't check GitHub" };
    if (deployed === latest) return { state: "latest", text: "latest" };
    return { state: "behind", text: `GitHub has ${SiteVersion.short(latest)}` };
  }

  /** The commit's page on GitHub. */
  static commitUrl(sha) {
    return `https://github.com/${SiteVersion.REPO}/commit/${sha}`;
  }

  /** Read version.json, or null when the deploy wrote none. */
  static async deployed(fetchFn = globalThis.fetch) {
    try {
      const response = await fetchFn(new URL("version.json", document.baseURI), { cache: "no-store" });
      if (!response.ok) return null;
      const info = await response.json();
      return SiteVersion.label(info) ? info : null;
    } catch {
      return null;
    }
  }

  /** GitHub's newest commit on master, or "" when GitHub doesn't answer. */
  static async latest(fetchFn = globalThis.fetch) {
    try {
      const url = `https://api.github.com/repos/${SiteVersion.REPO}/commits/${SiteVersion.BRANCH}`;
      const response = await fetchFn(url, { cache: "no-store", headers: { Accept: "application/vnd.github+json" } });
      if (!response.ok) return "";
      const body = await response.json();
      return typeof body?.sha === "string" ? body.sha : "";
    } catch {
      return "";
    }
  }

  /** Show the version in its header element, and check GitHub when it is selected. */
  static async show(el, fetchFn = globalThis.fetch) {
    if (!el) return null;
    const info = await SiteVersion.deployed(fetchFn);
    if (!info) return null;
    const label = SiteVersion.label(info);
    el.textContent = label;
    el.title = `Deployed commit ${info.commit}. Select to check GitHub for a newer one.`;
    el.hidden = false;
    let checking = false;
    el.addEventListener("click", async () => {
      if (checking) return;
      checking = true;
      el.textContent = `${label} · checking…`;
      const result = SiteVersion.compare(info.commit, await SiteVersion.latest(fetchFn));
      el.textContent = `${label} · ${result.text}`;
      el.dataset.state = result.state;
      el.title = result.state === "behind"
        ? "A newer commit is on GitHub. Its deploy may still be running, or the page may be cached."
        : `Deployed commit ${info.commit}.`;
      checking = false;
    });
    return info;
  }
}

if (typeof window !== "undefined" && typeof document !== "undefined") {
  SiteVersion.show(document.getElementById("ver"));
}
