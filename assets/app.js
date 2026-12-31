/* Page script, loaded as a module. It renders the page from data.js and i18n.js. App.page
   holds the operations that the page's own controls and the assistant share. */
import { Portfolio } from "./portfolio.js";

export class App {
  static page = null;
}

{
  const S = window.SITE, I = window.I18N, root = document.documentElement;
  const LANGS = ["en", "ja", "fr", "pt"];
  const esc = s => String(s).replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
  const store = { get(k) { try { return localStorage.getItem(k); } catch (e) { return null; } }, set(k, v) { try { localStorage.setItem(k, v); } catch (e) {} } };

  let lang = (() => {
    const q = new URLSearchParams(location.search).get("lang") || store.get("ak-lang");
    return LANGS.includes(q) ? q : "en";
  })();
  const t = k => (I[lang] && I[lang][k]) || I.en[k] || k;
  const tx = o => (o && (o[lang] || o.en)) || "";
  const byId = Object.fromEntries(S.repos.map(r => [r.id, r]));
  const repoUrl = r => `https://github.com/${r.owner || "alexandre-k"}/${r.id}`;
  const anchor = r => (r.featured ? "p-" : "r-") + r.id;

  root.dataset.theme = "dark";
  root.classList.add("dark");
  const applyTheme = () => {
    root.dataset.theme = "dark";
    root.classList.add("dark");
  };

  const MAP = {
    lines: [
      { line: "green", d: "M120 20 L520 420" },
      { line: "amber", d: "M120 420 L520 20" },
      { line: "blue", d: "M320 20 L320 420" },
      { line: "red", d: "M30 220 L610 220" }
    ],
    stations: []
  };
  const metro = document.getElementById("metro");
  const legendEl = document.getElementById("legend");
  const drawMap = () => {
    if (!metro || !legendEl) return;
  };

  const drawStats = () => {
    const years = new Date().getFullYear() - 2015;
    const wins = S.hackathons.filter(h => h.prize).length;
    const own = S.repos.filter(r => !r.owner).length;
    const items = [[years + "+", "stat.years"], [S.hackathons.length, "stat.hack"], [wins, "stat.award"], [own, "stat.repos"]];
    document.getElementById("stats").innerHTML = items
      .map(([n, k]) => `<div><dt>${esc(t(k))}</dt><dd>${esc(n)}</dd></div>`).join("");
  };

  const host = url => new URL(url).host;
  const label = url => { const u = new URL(url); return (u.host + u.pathname).replace(/^www\./, "").replace(/\/$/, ""); };
  const ext = (url, label) => `<a href="${esc(url)}" target="_blank" rel="noopener">${esc(label)}</a>`;
  const synced = id => (S.synced || {})[id] || {};
  const drawFeatured = () => {
    document.getElementById("featured").innerHTML = (S.live || []).map((p, i) => {
      const L = S.lines[p.line];
      const id = p.repo ? "p-" + p.repo : "live-" + p.id;
      const sy = synced(p.repo);
      // A card with no website is an Android app: it opens the app's newest release.
      const app = !p.url && sy.apk;
      const href = p.url || sy.apk || p.code;
      const shot = app && sy.shot ? sy.shot : null;
      const img = shot ? shot.src : p.img;
      const phone = shot && shot.h > shot.w;
      const alt = p.alt ? tx(p.alt) : t(shot ? "work.shotApp" : "work.shot").replace("{name}", p.name);
      const credit = p.credit ? `<p class="credit">${esc(tx(p.credit.text))} ${p.credit.links.map(u => ext(u, label(u))).join(" · ")}</p>` : "";
      const badge = p.url ? t("work.live") : app ? t("work.android") : "";
      const open = p.url ? ext(p.url, t("work.visit").replace("{host}", host(p.url)))
        : app ? ext(sy.apk, t("work.apk").replace("{v}", sy.apkVersion || "")) : "";
      return `<li class="card work${phone ? " app" : ""}" id="${esc(id)}" style="--c:${L.color}">
        <div class="work-copy">
          <div class="kicker"><span class="dot"></span>${esc(tx(p.kind))}</div>
          <h3><a href="${esc(href)}" target="_blank" rel="noopener">${esc(p.name)}</a>${badge ? `<span class="live"><i aria-hidden="true"></i>${esc(badge)}</span>` : ""}</h3>
          <p class="why">${esc(tx(p.d))}</p>
          <ul class="built">${(p.built||[]).map(b => `<li>${esc(tx(b))}</li>`).join("")}</ul>
          ${credit}
          <ul class="tags">${p.tags.map(g => `<li>${esc(g)}</li>`).join("")}</ul>
          <div class="links">${open}${p.code ? ext(p.code, t("card.code")) : ""}${sy.devpost ? ext(sy.devpost, t("card.devpost")) : ""}</div>
        </div>
        <a class="shot${phone ? " phone" : ""}" href="${esc(href)}" target="_blank" rel="noopener" tabindex="-1"><img src="${esc(img)}" width="${shot ? shot.w : 1200}" height="${shot ? shot.h : 750}" alt="${esc(alt)}" loading="lazy" decoding="async"></a>
      </li>`;
    }).join("");
  };

  // The books come with the deploy (docs/<id>/, see README "Books"), covers included.
  const drawBooks = () => {
    document.getElementById("book-list").innerHTML = (S.books || []).map(b => {
      const L = S.lines[b.line];
      const home = `docs/${b.id}/`;
      return `<li class="card book" id="book-${esc(b.id)}" style="--c:${L.color}">
        <a class="cover" href="${esc(home)}" tabindex="-1"><img src="${esc(home)}cover.jpg" width="600" height="740" alt="${esc(t("books.cover").replace("{name}", b.name))}" loading="lazy" decoding="async"></a>
        <div class="book-copy">
          <div class="kicker"><span class="dot"></span>${esc(t("books.kind"))}</div>
          <h3><a href="${esc(home)}">${esc(b.name)}</a></h3>
          <p class="book-sub">${esc(b.subtitle)}</p>
          <p class="why">${esc(tx(b.d))}</p>
          <div class="links"><a href="${esc(home)}">${esc(t("books.read"))}</a><a href="${esc(home + b.pdf)}">${esc(t("books.pdf"))}</a></div>
        </div>
      </li>`;
    }).join("");
  };

  const drawHack = () => {
    const row = h => {
      const r = h.repo && byId[h.repo];
      const color = r ? S.lines[r.line].color : "var(--rule)";
      const status = h.prize ? `<span class="pill prize">★ ${esc(tx(h.prize))}</span>`
        : h.status === "open" ? `<span class="pill open">${esc(t(h.project ? "hack.open" : "hack.registered"))}</span>`
        : h.status === "judging" ? `<span class="pill judging">${esc(t("hack.judging"))}</span>` : "";
      let pj = "";
      if (h.project) {
        const name = h.projectUrl ? `<a href="${esc(h.projectUrl)}" target="_blank" rel="noopener">${esc(h.project)}</a>`
          : r ? `<a href="#${anchor(r)}">${esc(h.project)}</a>` : esc(h.project);
        pj = `<p>${esc(t("hack.project"))}: ${name}${r ? ` · <a href="${repoUrl(r)}" target="_blank" rel="noopener">${esc(t("hack.code"))}</a>` : ""}</p>`;
      } else if (!h.status) pj = `<p>${esc(t("hack.joined"))}</p>`;
      return `<li class="hk${h.prize ? " win" : ""}" style="--hl:${color}">
        <h3><a href="${esc(h.url)}" target="_blank" rel="noopener">${esc(h.name)}</a></h3>
        <div class="pj">${pj}${status}</div>
      </li>`;
    };
    const groups = [];
    for (const h of S.hackathons) {
      const key = h.status === "open" || h.status === "judging" ? "now" : String(h.year || "");
      let g = groups.find(x => x.key === key);
      if (!g) groups.push(g = { key, items: [] });
      g.items.push(h);
    }
    const title = document.querySelector('[data-i18n="hack.title"]');
    if (title) title.textContent = t("hack.title").replace("{n}", S.hackathons.length);
    document.getElementById("hack").innerHTML = groups.map(g => `<li class="hgroup">
        <h3 class="hy">${esc(g.key === "now" ? t("hack.now") : g.key)}</h3>
        <ol class="line">${g.items.map(row).join("")}</ol>
      </li>`).join("");
  };

  let filter = "all", shown = 0, showAll = false;
  const FIRST = 8;
  const more = document.getElementById("more");
  const q = document.getElementById("q");
  const drawChips = () => {
    const opts = [["all", t("repos.all"), "var(--ink)"], ...Object.entries(S.lines).map(([k, l]) => [k, tx(l.name), l.color])];
    document.getElementById("chips").innerHTML = opts.map(([k, name, c]) =>
      `<button type="button" class="chip" data-f="${k}" aria-pressed="${k === filter}" style="--c:${c}">${k === "all" ? "" : '<span class="dot"></span>'}${esc(name)}</button>`).join("");
  };
  const drawList = () => {
    const all = S.repos.filter(r => Portfolio.matches(r, filter, q.value, tx)).sort(Portfolio.byNewest);
    const cut = !showAll && filter === "all" && !q.value.trim() && all.length > FIRST;
    const rows = cut ? all.slice(0, FIRST) : all;
    more.hidden = !(filter === "all" && !q.value.trim() && all.length > FIRST);
    more.textContent = t(cut ? "repos.more" : "repos.less").replace("{n}", cut ? all.length : FIRST);
    more.setAttribute("aria-expanded", String(!cut));
    document.getElementById("count").textContent = t("repos.count").replace("{n}", all.length);
    document.getElementById("list").innerHTML = rows.length ? rows.map(r => {
      const L = S.lines[r.line];
      return `<li class="repo" id="r-${esc(r.id)}" style="--c:${L.color}">
        <div class="repo-h"><h3><a href="${repoUrl(r)}" target="_blank" rel="noopener">${esc(r.owner ? r.owner + "/" + r.id : r.id)}</a></h3><span class="yr">${esc(r.year)}</span></div>
        <p>${esc(tx(r.d))}</p>
        <div class="repo-f"><span class="lang"><span class="dot"></span>${esc(r.lang)}</span>${synced(r.id).apk ? `<a href="${esc(synced(r.id).apk)}" target="_blank" rel="noopener">${esc(t("card.apk"))}</a>` : ""}${synced(r.id).devpost ? `<a href="${esc(synced(r.id).devpost)}" target="_blank" rel="noopener">Devpost</a>` : ""}${r.featured ? `<span class="badge">${esc(t("card.featured"))}</span>` : ""}</div>
      </li>`;
    }).join("") : `<li class="empty">${esc(t("repos.none"))}</li>`;
    shown = rows.length;
  };
  const showProjects = (args = {}) => {
    const line = args.line || "all";
    if (line !== "all" && !Portfolio.lineIds().includes(line)) {
      return { ok: false, reason: `There is no project line "${line}".`, field: "line" };
    }
    const query = String(args.query === undefined ? q.value : args.query);
    filter = line;
    if (q.value !== query) q.value = query;
    drawChips(); drawList();
    return { ok: true, line, query: query.trim(), shown, onThisSite: "#repos" };
  };
  document.getElementById("chips").addEventListener("click", e => {
    const b = e.target.closest("[data-f]"); if (!b) return;
    showProjects({ line: b.dataset.f });
  });
  q.addEventListener("input", () => showProjects({ line: filter }));
  more.addEventListener("click", () => { showAll = !showAll; drawList(); });
  legendEl && legendEl.addEventListener("click", e => {
    const a = e.target.closest("[data-line]"); if (a) showProjects({ line: a.dataset.line, query: "" });
  });

  const SKILLS = Portfolio.SKILLS;
  const drawSkills = () => {
    document.getElementById("skills").innerHTML = SKILLS.map(([k, v]) => `<div><dt>${esc(t(k))}</dt><dd>${esc(v)}</dd></div>`).join("");
  };

  const ym = v => { const [y, m] = v.split("-").map(Number); return m ? new Intl.DateTimeFormat(lang === "pt" ? "pt-BR" : lang, { year: "numeric", month: "long" }).format(new Date(y, m - 1, 1)) : String(y); };
  const span = e => `<span class="when">${esc(ym(e.start))} – ${esc(e.end ? ym(e.end) : t("cv.present"))}</span>`;
  const JOBC = ["var(--red)", "var(--blue)", "var(--amber)", "var(--green)"];
  const drawResume = () => {
    document.getElementById("jobs").innerHTML = S.experience.map((e, i) => `<li class="hk" style="--hl:${JOBC[i % 4]}">
        <p class="range">${span(e)}</p>
        <h3>${esc(tx(e.role))}</h3>
        <p><span class="org">${esc(e.org)}</span> · ${esc(tx(e.where))}</p>
        <ul>${e.pts.map(x => `<li>${esc(tx(x))}</li>`).join("")}</ul>
      </li>`).join("");
    document.getElementById("edu").innerHTML = S.education.map(e => `<li class="hk${e.now ? " win" : ""}" style="--hl:var(--amber)">
        <p class="range">${span(e)}</p>
        <h3>${esc(tx(e.deg))}</h3>
        <p>${esc(e.org)}</p>
        ${e.credits ? `<div class="mods"><p class="cred"><span class="bar"><i style="width:${e.credits / 3.6}%"></i></span>${esc(t("cv.credits").replace("{n}", e.credits))}</p>
          <p><b>${esc(t("cv.enrolled"))}</b> ${e.enrolled.map(m => `<span class="mod">${esc(m[0])} · ${esc(m[1])}</span>`).join("")}</p>
          <p><b>${esc(t("cv.done"))}</b> ${e.done.map(m => `<span class="mod">${esc(m[0])} · ${esc(m[1])}</span>`).join("")}</p></div>` : ""}
      </li>`).join("");
    document.getElementById("spoken").innerHTML = S.spoken.map((l, i) => `<li style="--c:${JOBC[i % 4]}">
        <b>${esc(tx(l.n))}</b><span>${esc(tx(l.l))}</span><div class="bar" role="img" aria-label="${l.lvl}/5"><i style="width:${l.lvl * 20}%"></i></div>
      </li>`).join("");
  };

  const ICONS = {
    drone: '<circle cx="14" cy="14" r="9"/><circle cx="50" cy="14" r="9"/><circle cx="14" cy="50" r="9"/><circle cx="50" cy="50" r="9"/><path class="k" d="M20 20l8 8M44 20l-8 8M20 44l8-8M44 44l-8-8"/><rect class="k" x="26" y="26" width="12" height="12" rx="3"/>',
    radio: '<path class="k" d="M32 30v30M22 60h20M32 30l-10 30M32 30l10 30"/><circle class="k" cx="32" cy="26" r="4"/><path d="M22 16a14 14 0 0 0 0 20M42 16a14 14 0 0 1 0 20M14 9a24 24 0 0 0 0 34M50 9a24 24 0 0 1 0 34"/>',
    math: '<path class="k" d="M40 8H10l18 24-18 24h30"/><path d="M44 38l14 14M58 38L44 52"/>',
    run: '<path class="k" d="M22 6l10 18 10-18"/><circle cx="32" cy="40" r="16"/><path d="M32 31v18M27 35l5-4"/>',
    map: '<path class="k" d="M6 14l16-6 20 6 16-6v42l-16 6-20-6-16 6z"/><path class="k" d="M22 8v42M42 14v42"/><path d="M32 22c-5 0-8 4-8 8 0 6 8 14 8 14s8-8 8-14c0-4-3-8-8-8z"/><circle cx="32" cy="30" r="2.5"/>'
  };
  const drawBeyond = () => {
    document.getElementById("beyond-list").innerHTML = S.beyond.map(b => `<article class="tile" style="--c:${b.c}">
        <svg viewBox="0 0 64 64" aria-hidden="true">${ICONS[b.icon]}</svg>
        <h3>${esc(tx(b.h))}</h3><p>${esc(tx(b.p))}</p>
        ${b.url ? `<div class="links"><a href="${esc(b.url)}" target="_blank" rel="noopener">${esc(b.link)}</a></div>` : ""}
      </article>`).join("");
  };
  document.getElementById("print").addEventListener("click", () => { try { window.print(); } catch (e) {} });
  document.getElementById("print-hero").addEventListener("click", () => { try { window.print(); } catch (e) {} });

  const mail = document.getElementById("mail");
  mail.href = Portfolio.mailtoUrl(); mail.textContent = Portfolio.EMAIL; mail.hidden = false;

  const setLang = (l, save) => {
    lang = l;
    root.lang = l === "pt" ? "pt-BR" : l;
    document.querySelectorAll("[data-i18n]").forEach(el => { el.textContent = t(el.dataset.i18n); });
    document.querySelectorAll("[data-i18n-ph]").forEach(el => { el.placeholder = t(el.dataset.i18nPh); });
    document.querySelectorAll("[data-i18n-aria]").forEach(el => { el.setAttribute("aria-label", t(el.dataset.i18nAria)); });
    document.querySelectorAll("[data-lang]").forEach(b => b.setAttribute("aria-pressed", String(b.dataset.lang === l)));
    document.title = t("meta.title");
    const meta = document.querySelector('meta[name="description"]');
    if (meta) meta.content = t("meta.desc");
    drawMap(); drawStats(); drawFeatured(); drawBooks(); drawHack(); drawChips(); drawList(); drawSkills(); drawResume(); drawBeyond(); applyTheme();
    if (save) {
      store.set("ak-lang", l);
      const u = new URL(location.href);
      if (l === "en") u.searchParams.delete("lang"); else u.searchParams.set("lang", l);
      try { history.replaceState(null, "", u); } catch (e) {}
    }
  };
  document.querySelector(".langs").addEventListener("click", e => {
    const b = e.target.closest("[data-lang]"); if (b) setLang(b.dataset.lang, true);
  });

  document.getElementById("yr").textContent = new Date().getFullYear();
  setLang(lang, false);
  if (metro && !matchMedia("(prefers-reduced-motion: reduce)").matches) metro.classList.add("draw");

  // The assistant's actions (site-actions.js) call these. Reads come from portfolio.js, the
  // same data the page shows. draftEmail opens the visitor's email app with the message
  // filled in, after the visitor confirmed it; the site sends nothing.
  const draftEmail = (args) => {
    const check = Portfolio.checkEmail(args);
    if (!check.ok) return check;
    location.href = check.url;
    return { ok: true, opened: "the visitor's email app", to: check.to, subject: check.subject };
  };
  App.page = {
    showProjects, setLang, applyTheme, t, tx, lang: () => lang,
    profile: () => Portfolio.profile(),
    listProjects: (filters) => Portfolio.listProjects(filters),
    getProject: (id) => Portfolio.getProject(id),
    checkEmail: (args) => Portfolio.checkEmail(args),
    draftEmail,
  };
}
