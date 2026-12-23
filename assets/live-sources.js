// live-sources.js — two reads the assistant makes outside this page, both read-only:
//
// - GitHubActivity: Alexandre's public GitHub numbers now (repositories, stars, latest
//   pushes, a repository's recent commits), from GitHub's REST API. GitHub allows any
//   origin and gives each visitor's browser 60 requests an hour without a key.
// - LivePageReader: what one of his live projects (SITE.live in assets/data.js) shows now,
//   as text, through Jina Reader (r.jina.ai, 20 requests a minute without a key). The
//   browser asks Jina directly; when Jina's answer can't be read from this page, it asks
//   the site's own relay (functions/api/read-page.js) instead.
//
// site-actions.js wraps both as actions. Neither touches the page, and each takes the
// fetch to use, so tests can run them without a network.

/**
 * Alexandre's public GitHub activity.
 */
export class GitHubActivity {
  /**
   * The only account these reads cover.
   */
  static OWNER = "alexandre-k";

  /**
   * GitHub's REST API.
   */
  static API = "https://api.github.com";

  /**
   * How many repositories and commits to return.
   */
  static LIMIT = 8;

  /**
   * Read the account's numbers, or one repository's details and latest commits.
   *
   * :param args: {repo}: a repository name of the account, or nothing for the account.
   * :param fetchFn: The fetch to use.
   * :return: The activity, or {ok: false, reason}.
   */
  static async read(args = {}, fetchFn = globalThis.fetch) {
    const repo = String(args.repo || "").trim();
    if (repo && !/^[A-Za-z0-9._-]{1,100}$/.test(repo)) {
      return { ok: false, reason: `"${repo}" is not a repository name. Give only the name, such as trailgraph.` };
    }
    const get = (path) => GitHubActivity.get(fetchFn, path);
    try {
      if (repo) {
        const r = await get(`/repos/${GitHubActivity.OWNER}/${repo}`);
        if (r.missing) return { ok: false, reason: `Alexandre has no public repository called ${repo} on GitHub.` };
        const commits = await get(`/repos/${GitHubActivity.OWNER}/${repo}/commits?per_page=${GitHubActivity.LIMIT}`);
        return {
          ok: true,
          source: "GitHub, read just now",
          repository: GitHubActivity.repository(r),
          latestCommits: (commits.missing ? [] : commits).map((c) => ({
            date: c.commit?.committer?.date || c.commit?.author?.date || "",
            message: String(c.commit?.message || "").split("\n")[0].slice(0, 200),
            url: c.html_url,
          })),
        };
      }
      const user = await get(`/users/${GitHubActivity.OWNER}`);
      const pushed = await get(`/users/${GitHubActivity.OWNER}/repos?sort=pushed&per_page=100&type=owner`);
      const own = (pushed.missing ? [] : pushed).filter((r) => !r.fork && !r.private);
      const byStars = [...own].sort((a, b) => b.stargazers_count - a.stargazers_count);
      return {
        ok: true,
        source: "GitHub, read just now",
        account: {
          login: user.login,
          url: user.html_url,
          publicRepositories: user.public_repos,
          followers: user.followers,
          since: user.created_at,
        },
        totalStars: own.reduce((sum, r) => sum + (r.stargazers_count || 0), 0),
        mostStarred: byStars.slice(0, GitHubActivity.LIMIT).map(GitHubActivity.repository),
        recentlyPushed: own.slice(0, GitHubActivity.LIMIT).map(GitHubActivity.repository),
      };
    } catch (error) {
      return { ok: false, reason: error.message };
    }
  }

  /**
   * GET one API path.
   *
   * :param fetchFn: The fetch to use.
   * :param path: The path under the API.
   * :return: The parsed JSON, or {missing: true} for a 404.
   * :raises Error: A sentence for the visitor when GitHub can't answer.
   */
  static async get(fetchFn, path) {
    let resp;
    try {
      resp = await fetchFn(`${GitHubActivity.API}${path}`, {
        headers: { Accept: "application/vnd.github+json" },
        credentials: "omit",
      });
    } catch {
      throw new Error("GitHub could not be reached from this browser just now.");
    }
    if (resp.status === 404) return { missing: true };
    if ((resp.status === 403 || resp.status === 429) && resp.headers?.get?.("x-ratelimit-remaining") === "0") {
      const reset = Number(resp.headers.get("x-ratelimit-reset")) * 1000;
      const when = reset ? ` after ${new Date(reset).toISOString().slice(11, 16)} UTC` : " in an hour";
      throw new Error(`GitHub's hourly limit for this browser is used up. It works again${when}.`);
    }
    if (!resp.ok) throw new Error(`GitHub answered HTTP ${resp.status}.`);
    return resp.json();
  }

  /**
   * The parts of a repository worth telling a visitor.
   *
   * :param r: A repository from GitHub.
   * :return: Its name, link, description, language, stars, forks and dates.
   */
  static repository(r) {
    return {
      name: r.name,
      url: r.html_url,
      description: r.description || "",
      language: r.language || "",
      stars: r.stargazers_count,
      forks: r.forks_count,
      openIssues: r.open_issues_count,
      lastPush: r.pushed_at,
      archived: !!r.archived,
    };
  }
}

/**
 * What one of Alexandre's live projects shows now.
 */
export class LivePageReader {
  /**
   * Jina Reader: GET it with the page's address after it.
   */
  static READER = "https://r.jina.ai/";

  /**
   * The site's own relay to Jina Reader (functions/api/read-page.js), for browsers that
   * can't read Jina's answer directly.
   */
  static RELAY = "/api/read-page";

  /**
   * The most text an answer carries, so the model's context stays small.
   */
  static MAX_CHARS = 8000;

  /**
   * The live projects with a website.
   *
   * :param site: The page's data (window.SITE).
   * :return: [{id, name, url}].
   */
  static pages(site = globalThis.SITE) {
    return (site?.live || []).filter((p) => p.url).map((p) => ({ id: p.id, name: p.name, url: p.url }));
  }

  /**
   * Read one live project's page as text.
   *
   * :param args: {project}: the project's id, from pages().
   * :param fetchFn: The fetch to use.
   * :param base: The page's address, for the relay.
   * :param site: The page's data.
   * :return: {ok, project, url, text, truncated}, or {ok: false, reason}.
   */
  static async read(args = {}, fetchFn = globalThis.fetch, base = globalThis.location?.href, site = globalThis.SITE) {
    const pages = LivePageReader.pages(site);
    const page = pages.find((p) => p.id === args.project);
    if (!page) {
      return { ok: false, reason: `Choose one of the live projects: ${pages.map((p) => p.id).join(", ")}.` };
    }
    let text = null;
    try {
      // A plain GET with no custom headers, so the browser sends no preflight.
      const resp = await fetchFn(LivePageReader.READER + page.url, { credentials: "omit" });
      if (resp.ok) text = await resp.text();
      else if (resp.status === 429) return { ok: false, reason: "Jina Reader is busy for this browser. Try again in a minute." };
    } catch {
      // Jina's answer could not be read from this page: ask the site's relay.
    }
    if (text === null) {
      try {
        const relay = new URL(LivePageReader.RELAY, base);
        relay.searchParams.set("url", page.url);
        const resp = await fetchFn(relay.href, { credentials: "same-origin" });
        if (!resp.ok) return { ok: false, reason: `The page could not be read just now (HTTP ${resp.status}). Its address is ${page.url}.` };
        text = await resp.text();
      } catch {
        return { ok: false, reason: `The page could not be read just now. Its address is ${page.url}.` };
      }
    }
    const clean = String(text).trim();
    return {
      ok: true,
      project: page.name,
      url: page.url,
      source: "the live page, read just now through Jina Reader",
      text: clean.slice(0, LivePageReader.MAX_CHARS),
      truncated: clean.length > LivePageReader.MAX_CHARS,
    };
  }
}
