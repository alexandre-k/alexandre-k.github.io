(function () {
  var host = document.getElementById('globe-canvas');
  if (!host) {
    console.warn('[globe] #globe-canvas missing');
    return;
  }
  host.innerHTML = '';
  host.classList.add('motion-sphere-wrap');
  host.setAttribute('role', 'img');
  host.setAttribute('aria-label', 'Interactive particle Earth sphere');

  var canvas = document.createElement('canvas');
  canvas.id = 'sculptural-sphere';
  canvas.width = 680;
  canvas.height = 680;
  canvas.className = 'globe-canvas-el';
  host.appendChild(canvas);

  var stage = host;
  var shadow = document.getElementById('sphere-shadow');
  if (!shadow) {
    shadow = document.createElement('div');
    shadow.id = 'sphere-shadow';
    shadow.className = 'sphere-floor-shadow';
    shadow.setAttribute('aria-hidden', 'true');
    var stageParent = host.closest('.globe-stage') || host.parentElement;
    if (stageParent) stageParent.appendChild(shadow);
  }
  var readout = null;
  if (!canvas || !stage) return;

  var ctx = canvas.getContext('2d');
  if (!ctx) return;

  var prefersReduced = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var W = canvas.width;
  var H = canvas.height;
  var CX = W * 0.5;
  var CY = H * 0.5;
  var R = W * 0.305;

  function clamp(v, a, b) { return Math.max(a, Math.min(b, v)); }

  var CONTINENT_POLYS = [[[70,-165],[71,-155],[69,-135],[70,-110],[68,-82],[62,-78],[53,-80],[52,-60],[47,-53],[44,-66],[41,-70],[35,-76],[25,-80],[30,-85],[29,-95],[22,-97],[18,-95],[21,-87],[16,-84],[9,-78],[8,-82],[14,-92],[19,-104],[24,-107],[32,-117],[38,-123],[48,-125],[58,-137],[60,-148],[55,-162],[61,-166],[66,-168]],[[83,-35],[81,-18],[74,-20],[68,-30],[60,-44],[65,-53],[73,-56],[78,-70],[82,-52]],[[11,-74],[10,-62],[6,-52],[0,-49],[-5,-35],[-13,-38],[-23,-42],[-34,-53],[-42,-64],[-52,-68],[-55,-67],[-53,-74],[-42,-74],[-30,-71],[-18,-70],[-5,-81],[2,-79],[8,-77]],[[36,-6],[37,10],[33,12],[31,32],[22,37],[12,44],[12,51],[2,45],[-10,40],[-25,35],[-34,26],[-34,18],[-22,14],[-12,13],[-4,11],[4,9],[5,-4],[10,-15],[20,-17],[30,-10]],[[-12,49],[-16,50],[-25,47],[-25,44],[-17,44]],[[36,-9],[43,-9],[44,-2],[48,-5],[51,2],[54,8],[58,6],[63,5],[70,20],[71,28],[69,42],[68,65],[73,82],[76,104],[72,130],[70,160],[66,178],[60,165],[53,158],[51,141],[43,132],[39,128],[35,129],[35,126],[38,125],[40,121],[37,122],[32,121],[24,118],[21,108],[12,109],[9,105],[13,100],[7,100],[2,103],[8,98],[16,96],[22,91],[19,80],[25,70],[28,60],[30,50],[32,40],[35,30],[38,20],[40,10],[38,0],[36,-9]],[[-10,113],[-12,130],[-20,145],[-25,150],[-35,150],[-38,145],[-35,135],[-30,120],[-20,115],[-12,113]],[[-35,18],[-30,25],[-25,30],[-20,35],[-15,40],[-10,45],[-5,40],[0,35],[5,30],[10,25],[15,20],[20,15],[25,10],[30,5],[35,0],[30,-5],[25,-10],[20,-15],[15,-10],[10,-5],[5,0],[0,5],[-5,10],[-10,15],[-15,20],[-20,25],[-25,20],[-30,15],[-35,18]]];

  function pointInPoly(lat, lon, poly) {
    var inside = false;
    for (var i = 0, j = poly.length - 1; i < poly.length; j = i++) {
      var yi = poly[i][0], xi = poly[i][1];
      var yj = poly[j][0], xj = poly[j][1];
      var intersect = ((yi > lat) !== (yj > lat)) && (lon < (xj - xi) * (lat - yi) / (yj - yi + 1e-12) + xi);
      if (intersect) inside = !inside;
    }
    return inside;
  }

  function isEarthLand(latRad, lonRad) {
    var latDeg = latRad * 180 / Math.PI;
    var lonDeg = lonRad * 180 / Math.PI;
    for (var p = 0; p < CONTINENT_POLYS.length; p++) {
      if (pointInPoly(latDeg, lonDeg, CONTINENT_POLYS[p])) return true;
    }
    return false;
  }

  var particles = [];
  var GOLDEN = Math.PI * (3 - Math.sqrt(5));
  var N_SURFACE = 4200;
  for (var i = 0; i < N_SURFACE; i++) {
    var y = 1 - (i / (N_SURFACE - 1)) * 2;
    var radius = Math.sqrt(Math.max(0, 1 - y * y));
    var theta = GOLDEN * i;
    var x = Math.cos(theta) * radius;
    var z = Math.sin(theta) * radius;
    var lat = Math.asin(clamp(y, -1, 1));
    var lon = Math.atan2(x, z);
    var isLand = isEarthLand(lat, lon);
    particles.push({
      x: x, y: y, z: z, lat: lat, lon: lon,
      kind: isLand ? 'land' : 'sea',
      baseSize: isLand ? 1.35 + Math.random() * 0.55 : 1.05 + Math.random() * 0.4,
      phase: Math.random() * Math.PI * 2,
      speed: 0.7 + Math.random() * 0.6,
      sx: 0, sy: 0, sz: 0, vx: 0, vy: 0, vz: 0
    });
  }

  for (var j = 0; j < 900; j++) {
    var jLat = (Math.random() - 0.5) * Math.PI;
    var jLon = (Math.random() - 0.5) * Math.PI * 2;
    if (!isEarthLand(jLat, jLon)) continue;
    var jy = Math.sin(jLat);
    var jr = Math.cos(jLat);
    particles.push({
      x: Math.cos(jLon) * jr, y: jy, z: Math.sin(jLon) * jr,
      lat: jLat, lon: jLon, kind: 'land',
      baseSize: 1.2 + Math.random() * 0.5,
      phase: Math.random() * Math.PI * 2,
      speed: 0.6 + Math.random() * 0.5,
      sx: 0, sy: 0, sz: 0, vx: 0, vy: 0, vz: 0
    });
  }

  for (var c = 0; c < 380; c++) {
    var cy = (Math.random() - 0.5) * 1.7;
    var cr = Math.sqrt(Math.max(0, 1 - cy * cy));
    var ct = Math.random() * Math.PI * 2;
    particles.push({
      x: Math.cos(ct) * cr * 1.04, y: cy * 1.04, z: Math.sin(ct) * cr * 1.04,
      kind: 'cloud', baseSize: 1.6 + Math.random() * 1.2,
      phase: Math.random() * Math.PI * 2, speed: 0.3 + Math.random() * 0.4,
      sx: 0, sy: 0, sz: 0, vx: 0, vy: 0, vz: 0
    });
  }

  for (var a = 0; a < 520; a++) {
    var ay = (Math.random() - 0.5) * 2;
    var ar = Math.sqrt(Math.max(0, 1 - ay * ay));
    var at = Math.random() * Math.PI * 2;
    var elev = 1.08 + Math.random() * 0.12;
    particles.push({
      x: Math.cos(at) * ar * elev, y: ay * elev, z: Math.sin(at) * ar * elev,
      kind: 'atmo', baseSize: 0.9 + Math.random() * 0.7,
      phase: Math.random() * Math.PI * 2, speed: 0.4 + Math.random() * 0.5,
      sx: 0, sy: 0, sz: 0, vx: 0, vy: 0, vz: 0
    });
  }

  var ripples = [];
  var drag = { active: false, lx: 0, ly: 0 };
  var rotY = -0.55;
  var rotX = 0.18;
  var velY = 0;
  var velX = 0;
  var spinning = false;
  var spring = { x: 0, y: 0, scale: 1, vx: 0, vy: 0, vScale: 0 };
  var swarmImpulse = 0;
  var sunDir = { x: 0.55, y: 0.25, z: 0.8 };
  var lastT = performance.now() / 1000;

  function project(x, y, z) {
    var scale = R / (1.35 - z * 0.55);
    return { x: CX + x * scale, y: CY - y * scale, z: z, scale: scale };
  }

  function rotatePoint(p, ry, rx) {
    var cosY = Math.cos(ry), sinY = Math.sin(ry);
    var cosX = Math.cos(rx), sinX = Math.sin(rx);
    var x1 = p.x * cosY + p.z * sinY;
    var z1 = -p.x * sinY + p.z * cosY;
    var y2 = p.y * cosX - z1 * sinX;
    var z2 = p.y * sinX + z1 * cosX;
    return { x: x1, y: y2, z: z2 };
  }

  function spawnRipple(clientX, clientY, strength) {
    var rect = canvas.getBoundingClientRect();
    var sx = ((clientX - rect.left) / rect.width) * W;
    var sy = ((clientY - rect.top) / rect.height) * H;
    var dx = (sx - CX) / R;
    var dy = -(sy - CY) / R;
    var r2 = dx * dx + dy * dy;
    if (r2 > 1.05) return;
    var dz = Math.sqrt(Math.max(0, 1 - r2));
    var lat = Math.asin(clamp(dy, -1, 1));
    var lon = Math.atan2(dx, dz) - rotY;
    if (isEarthLand(lat, lon)) return;
    var world = rotatePoint({ x: dx, y: dy, z: dz }, -rotY, -rotX);
    ripples.push({ ox: world.x, oy: world.y, oz: world.z, age: 0, strength: strength || 1 });
    if (ripples.length > 6) ripples.shift();
  }

  function onPointerDown(e) {
    e.preventDefault();
    var pt = e.touches ? e.touches[0] : e;
    drag.active = true;
    drag.lx = pt.clientX;
    drag.ly = pt.clientY;
    spinning = true;
    spawnRipple(pt.clientX, pt.clientY, 1.15);
    swarmImpulse = 1;
  }
  function onPointerMove(e) {
    var pt = e.touches ? e.touches[0] : e;
    if (!drag.active) return;
    e.preventDefault();
    var dx = pt.clientX - drag.lx;
    var dy = pt.clientY - drag.ly;
    drag.lx = pt.clientX;
    drag.ly = pt.clientY;
    velY = dx * 0.006;
    velX = dy * 0.004;
    rotY += velY;
    rotX = clamp(rotX + velX, -1.05, 1.05);
    spring.vx += dx * 0.08;
    spring.vy += dy * 0.08;
    if (Math.hypot(dx, dy) > 2) spawnRipple(pt.clientX, pt.clientY, 0.55);
  }
  function onPointerUp() {
    drag.active = false;
    spinning = false;
  }

  stage.addEventListener('mousedown', onPointerDown);
  window.addEventListener('mousemove', onPointerMove);
  window.addEventListener('mouseup', onPointerUp);
  stage.addEventListener('touchstart', onPointerDown, { passive: false });
  window.addEventListener('touchmove', onPointerMove, { passive: false });
  window.addEventListener('touchend', onPointerUp);
  stage.addEventListener('click', function (e) {
    spawnRipple(e.clientX, e.clientY, 1.2);
    swarmImpulse = Math.max(swarmImpulse, 0.85);
  });

  function isDarkTheme() {
    return document.documentElement.classList.contains('dark') ||
      (window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches && !document.documentElement.classList.contains('light'));
  }

  function tick(now) {
    var t = now / 1000;
    var dt = Math.min(0.05, t - lastT);
    lastT = t;
    ctx.clearRect(0, 0, W, H);
    var dark = isDarkTheme();
    var drawn = [];

    for (var i = 0; i < particles.length; i++) {
      var p = particles[i];
      var tx = p.x, ty = p.y, tz = p.z;
      var wx, wy, wz;
      if (p.kind === 'atmo') {
        var ang = t * 0.08 * p.speed + p.phase;
        var rr = Math.sqrt(tx * tx + tz * tz);
        wx = Math.cos(ang) * rr;
        wz = Math.sin(ang) * rr;
        wy = ty + Math.sin(t * 0.6 + p.phase) * 0.02;
      } else {
        var swarmAmp = (0.012 + swarmImpulse * 0.028) * (p.kind === 'cloud' ? 1.4 : 1);
        var wave1 = Math.sin(t * 1.15 * p.speed + p.phase + ty * 3.2);
        var wave2 = Math.cos(t * 0.95 * p.speed + p.phase * 1.3 + tx * 3.5);
        wx = tx + wave1 * swarmAmp + p.sx;
        wy = ty + wave2 * swarmAmp + p.sy;
        wz = tz + p.sz;
      }

      var rippleGlow = 0;
      if (ripples.length > 0 && p.kind === 'sea') {
        for (var rIdx = 0; rIdx < ripples.length; rIdx++) {
          var rp = ripples[rIdx];
          var dxr = wx - rp.ox, dyr = wy - rp.oy, dzr = wz - rp.oz;
          var angR = Math.sqrt(dxr * dxr + dyr * dyr + dzr * dzr);
          var waveFront = rp.age * 2.1;
          var band = angR - waveFront;
          var crest = Math.exp(-band * band * 28) * Math.cos(band * 14);
          var env = Math.exp(-rp.age * 1.1) * rp.strength;
          var disp = crest * env * 0.045;
          wx += dxr * disp; wy += dyr * disp; wz += dzr * disp;
          if (Math.abs(band) < 0.35) rippleGlow = Math.max(rippleGlow, clamp(env * 0.65, 0, 1));
        }
      }

      var rpnt = rotatePoint({ x: wx, y: wy, z: wz }, rotY, rotX);
      if (rpnt.z < -0.15 && p.kind !== 'atmo') continue;
      var pr = project(rpnt.x, rpnt.y, rpnt.z);
      var depth = (rpnt.z + 1) * 0.5;
      var ndot = rpnt.x * sunDir.x + rpnt.y * sunDir.y + rpnt.z * sunDir.z;
      var lit = clamp(0.35 + ndot * 0.75, 0.12, 1);

      drawn.push({
        x: pr.x, y: pr.y, z: rpnt.z, depth: depth, lit: lit,
        kind: p.kind, rippleGlow: rippleGlow,
        size: p.baseSize * (0.72 + depth * 0.52) + rippleGlow * 0.8
      });
    }

    drawn.sort(function (a, b) { return a.z - b.z; });

    for (var d = 0; d < drawn.length; d++) {
      var pt = drawn[d];
      var alpha = clamp(0.15 + pt.depth * 0.85, 0.08, 1);
      var rg = pt.rippleGlow;
      var col;
      if (pt.kind === 'atmo') {
        var warm = clamp(1 - Math.abs(pt.lit - 0.45) * 2, 0, 1);
        col = dark
          ? 'rgba(' + (180 + warm * 60) + ',' + (140 + warm * 40) + ',' + (120 + warm * 20) + ',' + (0.18 * alpha) + ')'
          : 'rgba(' + (200 + warm * 40) + ',' + (170 + warm * 30) + ',' + (150 + warm * 20) + ',' + (0.16 * alpha) + ')';
      } else if (pt.kind === 'cloud') {
        col = dark
          ? 'rgba(240,235,230,' + (0.35 * alpha * pt.lit) + ')'
          : 'rgba(255,252,248,' + (0.5 * alpha * pt.lit) + ')';
      } else if (pt.kind === 'land') {
        var lr = Math.floor(150 + pt.lit * 70 + 20);
        var lg = Math.floor(120 + pt.lit * 50 + 10);
        var lb = Math.floor(90 + pt.lit * 30);
        col = 'rgba(' + lr + ',' + lg + ',' + lb + ',' + (0.75 * alpha) + ')';
      } else {
        var sr = Math.floor(30 + pt.lit * 40 + rg * 80);
        var sg = Math.floor(60 + pt.lit * 70 + rg * 60);
        var sb = Math.floor(110 + pt.lit * 90 + rg * 40);
        col = 'rgba(' + sr + ',' + sg + ',' + sb + ',' + ((0.55 + rg * 0.35) * alpha) + ')';
      }
      ctx.beginPath();
      ctx.fillStyle = col;
      ctx.arc(pt.x, pt.y, pt.size, 0, Math.PI * 2);
      ctx.fill();
    }

    for (var r = ripples.length - 1; r >= 0; r--) {
      ripples[r].age += dt;
      if (ripples[r].age > 2.2) ripples.splice(r, 1);
    }
    swarmImpulse *= Math.pow(0.18, dt);

    for (var i2 = 0; i2 < particles.length; i2++) {
      var pp = particles[i2];
      if (pp.sx || pp.sy || pp.sz || pp.vx || pp.vy || pp.vz) {
        pp.vx += (-95 * pp.sx - 12 * pp.vx) * dt;
        pp.vy += (-95 * pp.sy - 12 * pp.vy) * dt;
        pp.vz += (-95 * pp.sz - 12 * pp.vz) * dt;
        pp.sx += pp.vx * dt;
        pp.sy += pp.vy * dt;
        pp.sz += pp.vz * dt;
      }
    }

    if (!prefersReduced) {
      spring.vx += (-18 * spring.x - 8 * spring.vx) * dt;
      spring.vy += (-18 * spring.y - 8 * spring.vy) * dt;
      spring.vScale += ((1 - spring.scale) * 12 - 6 * spring.vScale) * dt;
      spring.x += spring.vx * dt;
      spring.y += spring.vy * dt;
      spring.scale = clamp(spring.scale + spring.vScale * dt, 0.92, 1.08);
      stage.style.transform = 'translate3d(' + spring.x.toFixed(2) + 'px,' + spring.y.toFixed(2) + 'px,0) scale(' + spring.scale.toFixed(4) + ')';
      if (shadow) {
        var sScale = clamp(1 - spring.y * 0.004, 0.94, 1.06);
        shadow.style.transform = 'translate3d(' + (spring.x * 0.45).toFixed(2) + 'px,0,0) scale(' + sScale.toFixed(3) + ')';
        shadow.style.opacity = clamp(0.78 - spring.y * 0.01, 0.45, 0.95).toFixed(2);
      }
      if (!spinning) {
        rotY += (-0.14 + velY) * dt;
        rotX = clamp(rotX + velX * dt, -1.05, 1.05);
        velY *= Math.pow(0.06, dt);
        velX *= Math.pow(0.06, dt);
      }
      requestAnimationFrame(tick);
    }
  }

  if (!prefersReduced) requestAnimationFrame(tick);
  else tick(performance.now());
})();
