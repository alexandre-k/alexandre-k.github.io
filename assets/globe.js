/**
 * Loads Stitch particle Earth into #globe-canvas via iframe (self-contained).
 */
(function () {
  const host = document.getElementById('globe-canvas');
  if (!host) return;
  host.innerHTML = '';
  host.classList.add('motion-sphere-wrap');
  const iframe = document.createElement('iframe');
  iframe.src = 'assets/stitch-earth.html';
  iframe.title = 'Interactive particle Earth';
  iframe.setAttribute('loading', 'eager');
  iframe.style.cssText = 'border:0;width:100%;height:100%;background:transparent;display:block;';
  host.appendChild(iframe);
})();
