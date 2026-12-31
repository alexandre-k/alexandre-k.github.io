/*
 * The portfolio's data, as plain JSON for the page and for the assistant.
 *
 * Reads window.SITE (data.js) and window.I18N (i18n.js) when called, and touches no
 * page element, so the page, the assistant's actions and the action bridge that other
 * agent sites load all share these rules.
 */
const EMAIL = ["career.21ero", "simplelogin.com"].join("@");
/* Links point to the site the visitor or the calling agent site has open: the page or
   the action bridge both run on this site's origin. */
const SITE_URL = "https://me.packetwraith.site/";
/** What scripts/sync-portfolio.mjs found for a repository: Devpost page and Android release. */
const synced = id => (id && site().synced && site().synced[id]) || {};
const siteUrl = () => (globalThis.location && /^https?:$/.test(globalThis.location.protocol) ? globalThis.location.origin + "/" : SITE_URL);
const OSM = "https://www.openstreetmap.org/user/Big%20Gay%20Al";

/* Limits of the email the assistant drafts. A mailto link longer than about 2,000
   characters is cut by some mail apps, so the message stays well under that. */
const LIMITS = { senderName: 100, subject: 150, message: 1500 };

const site = () => window.SITE;
const en = key => (window.I18N.en && window.I18N.en[key]) || key;
const text = value => (value && (value.en || "")) || "";
const repoUrl = r => `https://github.com/${r.owner || "alexandre-k"}/${r.id}`;
const pageAnchor = r => (r.featured ? "#p-" : "#r-") + r.id;
const WEEKDAYS = ["Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"];
const pad = n => String(n).padStart(2, "0");

/* The toolbox on the About section: an interface-text key, then the tools. */
const SKILLS = [
  ["skills.lang", "Python · Rust · Go · TypeScript · Java · PHP · Clojure · Dart · Haskell · C (Arduino)"],
  ["skills.infra", "Kubernetes · Helm · FluxCD · Grafana & Loki · Podman · Docker · KVM / libkrun · Harbor · Linux · Routing & switching"],
  ["skills.sec", "Hardware key attestation · OpenPGP · YubiKey · Bitcoin · Lightning · Nostr · IPFS"],
  ["skills.ai", "Gemini / Firebase AI · LLM memory & embeddings · Supabase · PostgreSQL · MongoDB · Neo4j"],
  ["skills.web", "React · Vue · Laravel · Flutter · Qt5 / QML · axum · FastAPI · Node.js · OAuth"]
];

export class Portfolio {
  static EMAIL = EMAIL;
  static SKILLS = SKILLS;
  static LIMITS = LIMITS;

  /** The project lines (categories), as keys. */
  static lineIds() {
    return Object.keys(site().lines);
  }

  /** Every repository id, for the actions' enums. */
  static projectIds() {
    return site().repos.map(r => r.id);
  }

  /**
   * Tell whether a repository matches the page's own repository filter: a line, then a
   * search term over its name, language, description (in the given text picker) and tags.
   */
  static matches(r, line, term, tx = text) {
    if (line && line !== "all" && r.line !== line) return false;
    const t = String(term || "").trim().toLowerCase();
    return !t || [r.id, r.lang, tx(r.d), ...r.tags].join(" ").toLowerCase().includes(t);
  }

  /** Newest first, then by name, as the page lists them. */
  static byNewest(a, b) {
    return b.year - a.year || a.id.localeCompare(b.id);
  }

  /** The hackathon a project was built for, if any. */
  static hackathonFor(id) {
    const h = site().hackathons.find(x => x.repo === id);
    return h ? Portfolio.hackathon(h) : null;
  }

  static hackathon(h) {
    const status = h.prize ? "award" : h.status === "open" ? "in progress" : h.status === "judging" ? "judging" : "finished";
    const out = { name: h.name, url: h.url, status: status };
    if (h.year) out.year = h.year;
    if (h.project) out.project = h.project;
    if (h.projectUrl) out.projectUrl = h.projectUrl;
    if (h.prize) out.award = text(h.prize);
    return out;
  }

  /** One project as the page shows it. */
  static project(r) {
    const out = {
      id: r.id,
      repository: r.owner ? `${r.owner}/${r.id}` : r.id,
      line: r.line,
      lineName: text(site().lines[r.line].name),
      language: r.lang,
      year: r.year,
      featured: Boolean(r.featured),
      tags: [...r.tags],
      description: text(r.d),
      code: repoUrl(r),
      onThisSite: siteUrl() + pageAnchor(r),
    };
    if (r.owner) out.contribution = `Contributed to ${r.owner}/${r.id}; not owned by Alexandre`;
    const sy = synced(r.id);
    if (sy.devpost) out.devpost = sy.devpost;
    if (sy.apk) out.android = { release: sy.apk, version: sy.apkVersion, published: sy.apkDate };
    return out;
  }

  /**
   * List projects, filtered like the page's repository list, newest first.
   *
   * :param filters: line, query, featured, sinceYear and limit, all optional.
   * :return: {ok, total, count, projects}, or {ok: false, reason, field} for a bad filter.
   */
  static listProjects(filters = {}) {
    const f = filters || {};
    if (f.line && f.line !== "all" && !Portfolio.lineIds().includes(f.line)) {
      return { ok: false, reason: `There is no project line "${f.line}". Lines: ${Portfolio.lineIds().join(", ")}.`, field: "line" };
    }
    const limit = Number.isInteger(f.limit) && f.limit > 0 ? f.limit : 30;
    const rows = site().repos
      .filter(r => Portfolio.matches(r, f.line, f.query))
      .filter(r => f.featured === undefined || Boolean(r.featured) === f.featured)
      .filter(r => !f.sinceYear || r.year >= f.sinceYear)
      .sort(Portfolio.byNewest);
    return {
      ok: true,
      total: rows.length,
      count: Math.min(rows.length, limit),
      projects: rows.slice(0, limit).map(r => {
        const p = Portfolio.project(r);
        delete p.onThisSite;
        return p;
      }),
    };
  }

  /**
   * One project in full, with the hackathon it was built for.
   *
   * :param id: The repository id.
   * :return: {ok, project}, or {ok: false, reason, field}.
   */
  static getProject(id) {
    const r = site().repos.find(x => x.id === id);
    if (!r) return { ok: false, reason: `There is no project "${id}" on this site.`, field: "id" };
    const project = Portfolio.project(r);
    const hackathon = Portfolio.hackathonFor(r.id);
    if (hackathon) project.hackathon = hackathon;
    return { ok: true, project: project };
  }

  /** One project that is online now, as the "Selected work" section shows it. */
  static live(p) {
    const sy = synced(p.repo);
    const out = {
      name: p.name,
      what: text(p.kind),
      summary: text(p.d),
      built: p.built.map(text),
      tags: [...p.tags],
      onThisSite: siteUrl() + "#" + (p.repo ? "p-" + p.repo : "live-" + p.id),
    };
    if (p.url) out.url = p.url;
    if (sy.apk) out.android = { release: sy.apk, version: sy.apkVersion, published: sy.apkDate };
    if (!p.url && sy.apk) out.what += " (Android app, no website)";
    if (sy.devpost) out.devpost = sy.devpost;
    if (p.code) out.code = p.code;
    if (p.repo) out.repository = p.repo;
    if (p.credit) out.credit = [text(p.credit.text), ...p.credit.links].join(" ");
    return out;
  }

  /** One of his books, as the "Books" section shows it. */
  static book(b) {
    const home = `${siteUrl()}docs/${b.id}/`;
    return { title: `${b.name}: ${b.subtitle}`, about: text(b.d), language: "English", read: home, pdf: home + b.pdf, onThisSite: siteUrl() + "#book-" + b.id };
  }

  /** Today's date, worked out from the clock on each call. */
  static today(now = new Date()) {
    return `${now.getFullYear()}-${pad(now.getMonth() + 1)}-${pad(now.getDate())} (${WEEKDAYS[now.getDay()]})`;
  }

  static period(e) {
    return { start: e.start, end: e.end || "present" };
  }

  /**
   * Who Alexandre is: background, skills, experience, education, languages, hackathons,
   * the projects online now, his books, interests and how to reach him.
   *
   * :param withEmail: Whether to include the email address the page shows.
   * :return: The profile as plain JSON.
   */
  static profile(withEmail = true) {
    const S = site();
    const contact = {
      availability: en("contact.lede"),
      linkedin: S.links.linkedin,
      github: S.links.github,
      devpost: S.links.devpost,
      openstreetmap: OSM,
      page: siteUrl() + "#contact",
    };
    if (withEmail) contact.email = EMAIL;
    return {
      today: Portfolio.today(),
      name: "Alexandre Krispin",
      role: en("hero.role"),
      summary: en("hero.lede"),
      about: [en("about.p1"), en("about.p2"), en("about.p3")],
      skills: SKILLS.map(([label, value]) => ({ area: en(label), tools: value })),
      experience: S.experience.map(e => ({
        role: text(e.role), organisation: e.org, where: text(e.where), ...Portfolio.period(e),
        highlights: e.pts.map(text),
      })),
      education: S.education.map(e => {
        const out = { degree: text(e.deg), institution: e.org, ...Portfolio.period(e) };
        if (e.credits) {
          out.credits = e.credits;
          out.modulesDone = e.done.map(m => `${m[0]} ${m[1]} (${m[2]})`);
          out.modulesEnrolled = e.enrolled.map(m => `${m[0]} ${m[1]} (${m[2]})`);
        }
        return out;
      }),
      languages: S.spoken.map(l => ({ language: text(l.n), level: text(l.l) })),
      hackathons: S.hackathons.map(Portfolio.hackathon),
      projectLines: Object.entries(S.lines).map(([id, l]) => ({ id: id, name: text(l.name) })),
      projectCount: S.repos.filter(r => !r.owner).length,
      liveProjects: (S.live || []).map(Portfolio.live),
      books: (S.books || []).map(Portfolio.book),
      beyondWork: S.beyond.map(b => ({ title: text(b.h), text: text(b.p) })),
      contact: contact,
    };
  }

  /**
   * The read-only check of an email draft to Alexandre. Changes nothing.
   *
   * :param args: message, and optional subject and senderName.
   * :return: {ok, to, subject, body, url}, or {ok: false, reason, field}.
   */
  static checkEmail(args = {}) {
    const name = String(args.senderName || "").trim();
    const subject = String(args.subject || "").trim();
    const message = String(args.message || "").trim();
    if (!message) return { ok: false, reason: "The message is empty. Ask the visitor what they want to say.", field: "message" };
    if (message.length > LIMITS.message) return { ok: false, reason: `The message is ${message.length} characters long; keep it under ${LIMITS.message}.`, field: "message" };
    if (subject.length > LIMITS.subject) return { ok: false, reason: `The subject is longer than ${LIMITS.subject} characters.`, field: "subject" };
    if (name.length > LIMITS.senderName) return { ok: false, reason: `The name is longer than ${LIMITS.senderName} characters.`, field: "senderName" };
    const finalSubject = subject || (name ? `Hello from ${name}` : "Hello from your portfolio site");
    const body = name ? `${message}\n\n${name}` : message;
    return {
      ok: true,
      to: EMAIL,
      subject: finalSubject,
      body: body,
      url: Portfolio.mailtoUrl(finalSubject, body),
    };
  }

  /** A mailto link to Alexandre, with an optional subject and body. */
  static mailtoUrl(subject, body) {
    const parts = [];
    if (subject) parts.push("subject=" + encodeURIComponent(subject));
    if (body) parts.push("body=" + encodeURIComponent(body));
    return "mailto:" + EMAIL + (parts.length ? "?" + parts.join("&") : "");
  }
}
