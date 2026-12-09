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

  /* ---------- Theme ---------- */
  const mq = matchMedia("(prefers-color-scheme: dark)");
  const themeBtn = document.getElementById("theme");
  const applyTheme = () => {
    const dark = root.dataset.theme ? root.dataset.theme === "dark" : mq.matches;
    root.classList.toggle("dark", dark);
    themeBtn.setAttribute("aria-label", t(dark ? "theme.toLight" : "theme.toDark"));
    themeBtn.title = themeBtn.getAttribute("aria-label");
  };
  themeBtn.addEventListener("click", () => {
    const next = root.classList.contains("dark") ? "light" : "dark";
    root.dataset.theme = next;
    store.set("ak-theme", next);
    applyTheme();
  });
  mq.addEventListener("change", applyTheme);

  /* ---------- Metro map ---------- */
  const MAP = {
    lines: [
      { line: "green", d: "M120 20 L520 420" },
      { line: "amber", d: "M120 420 L520 20" },
      { line: "blue", d: "M320 20 L320 420" },
      { line: "red", d: "M30 220 L610 220" }
    ],
    stations: [
      { id: "box", x: 80, y: 220, l: "box", pos: "below" },
      { id: "attest-gate", x: 170, y: 220, l: "attest-gate", pos: "below" },
      { id: "homelab-gitops", x: 450, y: 220, l: "homelab-gitops", pos: "below" },
      { id: "harbor-api-client", x: 570, y: 220, l: "harbor-api", pos: "below" },
      { id: "edge-mapper", x: 320, y: 60, l: "Edge Mapper", pos: "right" },
      { id: "gemini-hackathon", x: 320, y: 130, l: "Unblind", pos: "right" },
      { id: "trailgraph", x: 320, y: 310, l: "TrailGraph", pos: "right" },
      { id: "memory-enhanced-llm-chat-app", x: 320, y: 380, l: "Chat Memorizer", pos: "right" },
      { id: "share-document-signatures", x: 180, y: 360, l: "Encrypted Signer ★", pos: "left" },
      { id: "smart-block-bot", x: 240, y: 300, l: "Invoice bot", pos: "left" },
      { id: "btc-transaction", x: 420, y: 120, l: "btc-transaction", pos: "right" },
      { id: "nostr-search", x: 480, y: 60, l: "Nostr search", pos: "right" },
      { id: "ur-scanner", x: 180, y: 80, l: "ur-scanner", pos: "left" },
      { id: "speedometer", x: 240, y: 140, l: "speedometer", pos: "left" },
      { id: "square-booking-app", x: 430, y: 330, l: "Booking app", pos: "right" },
      { id: "house_manager", x: 490, y: 390, l: "Household", pos: "right" }
    ]
  };
  const metro = document.getElementById("metro");
  const drawMap = () => {
    const lines = MAP.lines.map(l => `<path class="mline" d="${l.d}" stroke="var(--${l.line})"/>`).join("");
    const st = MAP.stations.map(s => {
      const r = byId[s.id]; if (!r) return "";
      const lx = s.pos === "below" ? s.x : s.pos === "right" ? s.x + 18 : s.x - 18;
      const ly = s.pos === "below" ? s.y + 34 : s.y + 5;
      const anc = s.pos === "below" ? "middle" : s.pos === "right" ? "start" : "end";
      return `<g class="st"><a href="#${anchor(r)}"><title>${esc(r.id)}</title><circle cx="${s.x}" cy="${s.y}" r="8"/><text x="${lx}" y="${ly}" text-anchor="${anc}">${esc(s.l)}</text></a></g>`;
    }).join("");
    const hub = `<g class="hub"><rect x="298" y="198" width="44" height="44" rx="22"/><text x="362" y="206">${esc(t("map.hub"))}</text></g>`;
    metro.innerHTML = `<title>${esc(t("map.title"))}</title>${lines}${st}${hub}`;
    document.getElementById("legend").innerHTML = Object.values(S.lines)
      .map(l => `<li style="--c:${l.color}"><i></i>${esc(tx(l.name))}</li>`).join("");
  };

  /* ---------- Stats ---------- */
  const drawStats = () => {
    const years = new Date().getFullYear() - 2014;
    const wins = S.hackathons.filter(h => h.prize).length;
    const own = S.repos.filter(r => !r.owner).length;
    const items = [[years + "+", "stat.years"], [S.hackathons.length, "stat.hack"], [wins, "stat.award"], [own, "stat.repos"]];
    document.getElementById("stats").innerHTML = items
      .map(([n, k]) => `<div><dt>${esc(t(k))}</dt><dd>${esc(n)}</dd></div>`).join("");
  };

  /* ---------- Featured ---------- */
  const links = r => {
    const out = [`<a href="${repoUrl(r)}" target="_blank" rel="noopener">${esc(t("card.code"))}</a>`];
    if (r.devpost) out.push(`<a href="${esc(r.devpost)}" target="_blank" rel="noopener">${esc(t("card.devpost"))}</a>`);
    return out.join("");
  };
  const drawFeatured = () => {
    document.getElementById("featured").innerHTML = S.repos.filter(r => r.featured).map(r => {
      const L = S.lines[r.line];
      return `<article class="card" id="p-${esc(r.id)}" style="--c:${L.color}">
        <div class="kicker"><span class="dot"></span>${esc(tx(L.name))}</div>
        <h3><a href="${repoUrl(r)}" target="_blank" rel="noopener">${esc(r.id)}</a></h3>
        <p>${esc(tx(r.d))}</p>
        <ul class="tags">${r.tags.map(g => `<li>${esc(g)}</li>`).join("")}</ul>
        <div class="links">${links(r)}</div>
      </article>`;
    }).join("");
  };

  /* ---------- Hackathons ---------- */
  const drawHack = () => {
    document.getElementById("hack").innerHTML = S.hackathons.map(h => {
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
        <span class="yr">${h.year ? esc(h.year) : ""}</span>
        <h3><a href="${esc(h.url)}" target="_blank" rel="noopener">${esc(h.name)}</a></h3>
        <div class="pj">${pj}${status}</div>
      </li>`;
    }).join("");
  };

  /* ---------- Repository index ---------- */
  let filter = "all";
  const q = document.getElementById("q");
  const drawChips = () => {
    const opts = [["all", t("repos.all"), "var(--ink)"], ...Object.entries(S.lines).map(([k, l]) => [k, tx(l.name), l.color])];
    document.getElementById("chips").innerHTML = opts.map(([k, name, c]) =>
      `<button type="button" class="chip" data-f="${k}" aria-pressed="${k === filter}" style="--c:${c}">${k === "all" ? "" : '<span class="dot"></span>'}${esc(name)}</button>`).join("");
  };
  const drawList = () => {
    const term = q.value.trim().toLowerCase();
    const rows = S.repos
      .filter(r => filter === "all" || r.line === filter)
      .filter(r => !term || [r.id, r.lang, tx(r.d), ...r.tags].join(" ").toLowerCase().includes(term))
      .sort((a, b) => b.year - a.year || a.id.localeCompare(b.id));
    document.getElementById("count").textContent = t("repos.count").replace("{n}", rows.length);
    document.getElementById("list").innerHTML = rows.length ? rows.map(r => {
      const L = S.lines[r.line];
      return `<li class="repo" id="r-${esc(r.id)}" style="--c:${L.color}">
        <div class="repo-h"><h3><a href="${repoUrl(r)}" target="_blank" rel="noopener">${esc(r.owner ? r.owner + "/" + r.id : r.id)}</a></h3><span class="yr">${esc(r.year)}</span></div>
        <p>${esc(tx(r.d))}</p>
        <div class="repo-f"><span class="lang"><span class="dot"></span>${esc(r.lang)}</span>${r.devpost ? `<a href="${esc(r.devpost)}" target="_blank" rel="noopener">Devpost</a>` : ""}${r.featured ? `<span class="badge">${esc(t("card.featured"))}</span>` : ""}</div>
      </li>`;
    }).join("") : `<li class="empty">${esc(t("repos.none"))}</li>`;
  };
  document.getElementById("chips").addEventListener("click", e => {
    const b = e.target.closest("[data-f]"); if (!b) return;
    filter = b.dataset.f; drawChips(); drawList();
  });
  q.addEventListener("input", drawList);

  /* ---------- Skills ---------- */
  const SKILLS = [
    ["skills.lang", "Rust · Go · TypeScript · Python · Java · Dart · Haskell"],
    ["skills.infra", "Kubernetes (k3s) · Flux GitOps · Podman · Docker · KVM / libkrun · Harbor · nginx"],
    ["skills.sec", "Hardware key attestation · OpenPGP · YubiKey · Bitcoin · Lightning · Nostr · IPFS"],
    ["skills.ai", "Gemini / Firebase AI · LLM memory & embeddings · Supabase · PostgreSQL · MongoDB · Neo4j"],
    ["skills.web", "React · Vue · Flutter · Qt / QML · axum · FastAPI · Node.js"]
  ];
  const drawSkills = () => {
    document.getElementById("skills").innerHTML = SKILLS.map(([k, v]) => `<div><dt>${esc(t(k))}</dt><dd>${esc(v)}</dd></div>`).join("");
  };

  /* ---------- Language ---------- */
  const setLang = (l, save) => {
    lang = l;
    root.lang = l === "pt" ? "pt-BR" : l;
    document.querySelectorAll("[data-i18n]").forEach(el => { el.textContent = t(el.dataset.i18n); });
    document.querySelectorAll("[data-i18n-ph]").forEach(el => { el.placeholder = t(el.dataset.i18nPh); });
    document.querySelectorAll("[data-i18n-aria]").forEach(el => { el.setAttribute("aria-label", t(el.dataset.i18nAria)); });
    document.querySelectorAll("[data-lang]").forEach(b => b.setAttribute("aria-pressed", String(b.dataset.lang === l)));
    document.title = t("meta.title");
    document.querySelector('meta[name="description"]').content = t("meta.desc");
    drawMap(); drawStats(); drawFeatured(); drawHack(); drawChips(); drawList(); drawSkills(); applyTheme();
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
  if (!matchMedia("(prefers-reduced-motion: reduce)").matches) metro.classList.add("draw");
}
