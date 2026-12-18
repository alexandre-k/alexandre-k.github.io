/**
 * Clerk-inspired page motion: scroll reveals + hero entrance.
 * Respects prefers-reduced-motion.
 */
(function () {
  const reduce = matchMedia('(prefers-reduced-motion: reduce)').matches;

  const hero = document.querySelector('.hero');
  if (hero) {
    requestAnimationFrame(() => {
      requestAnimationFrame(() => hero.classList.add('is-ready'));
    });
  }
  if (reduce) return;

  const sectionHeads = document.querySelectorAll(
    '.band > .wrap > h2, .band > .wrap > .sub, .assistant-intro, .agent-panel, .about > div, .kit, .contact .cta'
  );
  sectionHeads.forEach((el) => el.classList.add('reveal'));

  document.querySelectorAll('.work-list > li, .card.work').forEach((el) => {
    el.classList.add('reveal-item');
    const parent = el.parentElement;
    if (parent) parent.classList.add('reveal-stagger');
  });

  ['#list', '#hack', '#beyond-list', '#jobs', '#edu', '#featured'].forEach((sel) => {
    const el = document.querySelector(sel);
    if (el) el.classList.add('reveal-stagger');
  });

  const io = new IntersectionObserver(
    (entries) => {
      for (const e of entries) {
        if (!e.isIntersecting) continue;
        e.target.classList.add('is-in');
        if (e.target.classList.contains('reveal-stagger')) {
          [...e.target.children].forEach((c) => c.classList.add('reveal-item'));
        }
        io.unobserve(e.target);
      }
    },
    { rootMargin: '0px 0px -8% 0px', threshold: 0.12 }
  );

  document.querySelectorAll('.reveal, .reveal-stagger').forEach((el) => io.observe(el));

  const mo = new MutationObserver((muts) => {
    for (const m of muts) {
      if (m.type !== 'childList') continue;
      const parent = m.target;
      if (!(parent instanceof Element)) continue;
      if (parent.classList.contains('reveal-stagger')) {
        [...parent.children].forEach((c) => c.classList.add('reveal-item'));
        if (parent.classList.contains('is-in')) {
          parent.classList.remove('is-in');
          requestAnimationFrame(() => parent.classList.add('is-in'));
        } else {
          io.observe(parent);
        }
      }
    }
  });
  document.querySelectorAll('.reveal-stagger').forEach((el) => {
    mo.observe(el, { childList: true });
  });
})();
