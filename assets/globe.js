(function () {
  // Interactive 3D Particle Earth Background
  var canvas = document.getElementById('sculptural-sphere');
  var stage = document.getElementById('sphere-stage');
  if (!canvas || !stage) return;

  var ctx = canvas.getContext('2d');
  if (!ctx) return;

  var prefersReduced = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var W = canvas.width;
  var H = canvas.height;
  var CX = W * 0.64;
  var CY = H * 0.46;
  var R = Math.min(W, H) * 0.36;

  function syncCanvasSize() {
    var rect = stage.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    var dpr = Math.min(window.devicePixelRatio || 1, 2);
    W = Math.round(rect.width * dpr);
    H = Math.round(rect.height * dpr);
    canvas.width = W;
    canvas.height = H;
    if (rect.width < 1024) {
      CX = W * 0.5;
      R = Math.min(W * 0.34, H * 0.19, 148 * dpr);
      CY = Math.round(64 * dpr + R * 1.24);
    } else {
      CX = W * 0.66;
      CY = H * 0.46;
      R = Math.min(W, H) * 0.36;
    }
  }
  syncCanvasSize();
  window.addEventListener('resize', syncCanvasSize, { passive: true });

  function clamp(val, min, max) {
    return Math.max(min, Math.min(max, val));
  }

  // High-precision Earth continent polygons ([latDeg, lonDeg])
  var CONTINENT_POLYS = [
    [[70,-165],[71,-155],[69,-135],[70,-110],[68,-82],[62,-78],[53,-80],[52,-60],[47,-53],[44,-66],[41,-70],[35,-76],[25,-80],[30,-85],[29,-95],[22,-97],[18,-95],[21,-87],[16,-84],[9,-78],[8,-82],[14,-92],[19,-104],[24,-107],[32,-117],[38,-123],[48,-125],[58,-137],[60,-148],[55,-162],[61,-166],[66,-168]],
    [[83,-35],[81,-18],[74,-20],[68,-30],[60,-44],[65,-53],[73,-56],[78,-70],[82,-52]],
    [[11,-74],[10,-62],[6,-52],[0,-49],[-5,-35],[-13,-38],[-23,-42],[-34,-53],[-42,-64],[-52,-68],[-55,-67],[-53,-74],[-42,-74],[-30,-71],[-18,-70],[-5,-81],[2,-79],[8,-77]],
    [[36,-6],[37,10],[33,12],[31,32],[22,37],[12,44],[12,51],[2,45],[-10,40],[-25,35],[-34,26],[-34,18],[-22,14],[-12,13],[-4,11],[4,9],[5,-4],[10,-15],[20,-17],[30,-10]],
    [[-12,49],[-16,50],[-25,47],[-25,44],[-17,44]],
    [[36,-9],[43,-9],[44,-2],[48,-5],[51,2],[54,8],[58,6],[63,5],[70,20],[71,28],[69,42],[68,65],[73,82],[76,104],[72,130],[70,160],[66,178],[60,165],[53,158],[51,141],[43,132],[39,128],[35,129],[35,126],[38,125],[40,121],[37,122],[32,121],[24,118],[21,108],[12,109],[9,105],[13,100],[7,100],[2,103],[8,98],[16,96],[22,91],[19,85],[8,77],[21,72],[25,66],[25,57],[29,48],[25,51],[22,59],[13,45],[21,39],[30,33],[36,36],[38,27],[41,28],[40,24],[38,21],[42,18],[45,14],[40,18],[38,15],[44,9],[42,3],[37,-2]],
    [[58,-5],[57,-2],[52,2],[50,-5],[54,-4]],
    [[55,-8],[54,-6],[52,-6],[52,-10]],
    [[45.6,141.6],[44.3,145.6],[42.7,144.6],[41.3,141.0],[42.6,139.6]],
    [[41.5,140.2],[40.6,142.0],[38.2,141.6],[35.4,141.1],[34.3,137.0],[33.3,135.8],[34.1,132.4],[33.0,131.8],[31.1,130.6],[32.8,129.5],[34.4,130.7],[35.7,133.5],[37.1,136.8],[38.7,139.1]],
    [[25.2,121.5],[22.0,120.8],[23.5,120.1]],
    [[18.4,121.5],[14.0,123.5],[7.0,126.2],[6.0,124.2],[12.0,121.5],[16.5,120.2]],
    [[5.5,95.3],[1.0,103.5],[-6.0,105.8],[-8.5,114.5],[-7.5,111.0],[-4.0,102.0],[1.5,98.5]],
    [[6.8,116.8],[2.0,118.2],[-3.5,115.5],[-3.0,110.2],[2.0,109.5]],
    [[-1.0,131.0],[-4.0,141.0],[-10.0,150.0],[-8.0,138.0],[-4.0,133.5]],
    [[-11,132],[-12,136],[-15,136],[-12,142],[-20,149],[-28,153],[-37,150],[-38,144],[-35,136],[-32,128],[-34,115],[-22,114],[-15,124]],
    [[-35,173],[-38,178],[-42,174],[-46,168],[-44,169],[-39,174]]
  ];

  function pointInPoly(latDeg, lonDeg, poly) {
    var inside = false;
    for (var i = 0, j = poly.length - 1; i < poly.length; j = i++) {
      var yi = poly[i][0], xi = poly[i][1];
      var yj = poly[j][0], xj = poly[j][1];
      var intersect = ((yi > latDeg) !== (yj > latDeg)) &&
        (lonDeg < (xj - xi) * (latDeg - yi) / ((yj - yi) || 1e-6) + xi);
      if (intersect) inside = !inside;
    }
    return inside;
  }

  function isEarthLand(latRad, lonRad) {
    var latDeg = latRad * 57.2957795;
    var lonDeg = lonRad * 57.2957795;
    if (latDeg < -70 + 2.5 * Math.sin(lonRad * 3.0)) return true;
    for (var p = 0; p < CONTINENT_POLYS.length; p++) {
      if (pointInPoly(latDeg, lonDeg, CONTINENT_POLYS[p])) return true;
    }
    return false;
  }

  var TOTAL_SURFACE = 11500;
  var TOTAL_LAND_EXTRA = 14000;
  var TOTAL_SEA_EXTRA = 11500;
  var TOTAL_CLOUDS = 360;
  var TOTAL_ATMO = 520;
  var particles = [];
  var goldenAngle = Math.PI * (3 - Math.sqrt(5));

  for (var i = 0; i < TOTAL_SURFACE; i++) {
    var y = 1 - (i / (TOTAL_SURFACE - 1)) * 2;
    var radAtY = Math.sqrt(Math.max(0, 1 - y * y));
    var theta = goldenAngle * i;
    var x = Math.cos(theta) * radAtY;
    var z = Math.sin(theta) * radAtY;
    var lat = Math.asin(clamp(-y, -1, 1));
    var lon = Math.atan2(x, z);
    var isLand = isEarthLand(lat, lon);

    particles.push({
      bx: x, by: y, bz: z,
      isLand: isLand,
      isSwarm: false,
      isAtmo: false,
      isAurora: false,
      isMagField: false,
      isSolarWind: false,
      phase: (i * 0.6180339) % (Math.PI * 2),
      speed: 0.7 + ((i * 17) % 100) / 160,
      baseSize: isLand ? 1.42 : 1.02,
      sx: 0, sy: 0, sz: 0,
      vx: 0, vy: 0, vz: 0
    });
  }

  // Finer interleaved Fibonacci pass strictly for continents to tighten dot spacing on land
  for (var le = 0; le < TOTAL_LAND_EXTRA; le++) {
    var ly = 1 - ((le + 0.5) / TOTAL_LAND_EXTRA) * 2;
    var lRadAtY = Math.sqrt(Math.max(0, 1 - ly * ly));
    var lTheta = goldenAngle * (le + 0.37) + 1.1;
    var lx = Math.cos(lTheta) * lRadAtY;
    var lz = Math.sin(lTheta) * lRadAtY;
    var lLat = Math.asin(clamp(-ly, -1, 1));
    var lLon = Math.atan2(lx, lz);
    if (!isEarthLand(lLat, lLon)) continue;

    particles.push({
      bx: lx, by: ly, bz: lz,
      isLand: true,
      isSwarm: false,
      isAtmo: false,
      isAurora: false,
      isMagField: false,
      isSolarWind: false,
      phase: (le * 0.73205) % (Math.PI * 2),
      speed: 0.7 + ((le * 23) % 100) / 160,
      baseSize: 1.38,
      sx: 0, sy: 0, sz: 0,
      vx: 0, vy: 0, vz: 0
    });
  }

  // Interleaved Fibonacci pass strictly for oceans to make the sea 2x denser
  for (var se = 0; se < TOTAL_SEA_EXTRA; se++) {
    var sy2 = 1 - ((se + 0.5) / TOTAL_SEA_EXTRA) * 2;
    var sRadAtY = Math.sqrt(Math.max(0, 1 - sy2 * sy2));
    var sTheta = goldenAngle * (se + 0.61) + 2.3;
    var sx2 = Math.cos(sTheta) * sRadAtY;
    var sz2 = Math.sin(sTheta) * sRadAtY;
    var sLat = Math.asin(clamp(-sy2, -1, 1));
    var sLon = Math.atan2(sx2, sz2);
    if (isEarthLand(sLat, sLon)) continue;

    particles.push({
      bx: sx2, by: sy2, bz: sz2,
      isLand: false,
      isSwarm: false,
      isAtmo: false,
      isAurora: false,
      isMagField: false,
      isSolarWind: false,
      phase: (se * 0.8512) % (Math.PI * 2),
      speed: 0.7 + ((se * 29) % 100) / 160,
      baseSize: 1.02,
      sx: 0, sy: 0, sz: 0,
      vx: 0, vy: 0, vz: 0
    });
  }

  for (var j = 0; j < TOTAL_CLOUDS; j++) {
    var sy = 1 - (j / (TOTAL_CLOUDS - 1)) * 2;
    var sr = Math.sqrt(Math.max(0, 1 - sy * sy));
    var st = goldenAngle * (j * 2.3);
    var cLat = Math.asin(clamp(-sy, -1, 1));
    var cLon = Math.atan2(Math.cos(st) * sr, Math.sin(st) * sr);
    var cloudNoise = Math.sin(cLat * 4.5 + cLon * 3.0) + Math.cos(cLat * 7.0 - cLon * 5.0);
    if (cloudNoise < -0.25) continue;

    var shell = 1.02 + ((j * 37) % 100) * 0.0007;
    particles.push({
      bx: Math.cos(st) * sr * shell,
      by: sy * shell,
      bz: Math.sin(st) * sr * shell,
      isLand: false,
      isSwarm: true,
      isAtmo: false,
      isAurora: false,
      isMagField: false,
      isSolarWind: false,
      phase: (j * 1.13) % (Math.PI * 2),
      speed: 0.85 + ((j * 29) % 100) / 140,
      baseSize: 1.15 + ((j * 13) % 10) * 0.05,
      sx: 0, sy: 0, sz: 0,
      vx: 0, vy: 0, vz: 0
    });
  }

  for (var a = 0; a < TOTAL_ATMO; a++) {
    var ay = 1 - (a / (TOTAL_ATMO - 1)) * 2;
    var aLat = Math.asin(clamp(-ay, -1, 1));
    var aLon = (goldenAngle * (a * 3.17)) % (Math.PI * 2);
    var atmoShell = 1.048 + ((a * 53) % 100) * 0.0011;
    var driftAng = ((a * 137.5) % 360) * (Math.PI / 180);
    var driftSpd = 0.055 + ((a * 19) % 100) / 950;
    particles.push({
      bx: 0, by: 0, bz: 0,
      aLat: aLat,
      aLon: aLon,
      aShell: atmoShell,
      driftVx: Math.cos(driftAng) * driftSpd,
      driftVy: Math.sin(driftAng) * driftSpd * 0.65,
      isLand: false,
      isSwarm: false,
      isAtmo: true,
      isTyphoon: false,
      isAurora: false,
      isMagField: false,
      isSolarWind: false,
      phase: (a * 0.77) % (Math.PI * 2),
      speed: 0.6 + ((a * 19) % 100) / 160,
      baseSize: 1.05 + ((a * 11) % 10) * 0.075,
      sx: 0, sy: 0, sz: 0,
      vx: 0, vy: 0, vz: 0
    });
  }

  var AURORA_COLS = 130;
  var AURORA_ROWS = 9;
  for (var pole = -1; pole <= 1; pole += 2) {
    for (var band = 0; band < 2; band++) {
      var bandOffset = band === 0 ? 0 : 0.075;
      var cols = band === 0 ? AURORA_COLS : 90;
      for (var col = 0; col < cols; col++) {
        var auLon = (col / cols) * Math.PI * 2 + band * 0.25;
        var ribbonWave = Math.sin(auLon * 4.0 + pole * 1.2 + band) * 0.065 +
                         Math.cos(auLon * 3.0 - band * 0.8) * 0.035;
        var auLat = pole * (1.11 + bandOffset + ribbonWave);
        var aCos = Math.cos(auLat);
        var aSin = Math.sin(auLat);
        for (var row = 0; row < AURORA_ROWS; row++) {
          var altLayer = row / (AURORA_ROWS - 1);
          var auShell = 1.028 + altLayer * (band === 0 ? 0.17 : 0.14);
          particles.push({
            bx: Math.sin(auLon) * aCos * auShell,
            by: -aSin * auShell,
            bz: Math.cos(auLon) * aCos * auShell,
            isLand: false,
            isSwarm: false,
            isAtmo: false,
            isAurora: true,
            isMagField: false,
            isSolarWind: false,
            auLon: auLon,
            pole: pole,
            auBand: band,
            altLayer: altLayer,
            phase: auLon * 2.0 + band * 1.4,
            speed: 1.2,
            baseSize: (band === 0 ? 1.7 : 1.4) + (1 - Math.abs(altLayer - 0.32)) * 0.85,
            sx: 0, sy: 0, sz: 0,
            vx: 0, vy: 0, vz: 0
          });
        }
      }
    }
  }

  var MAG_MERIDIANS = 10;
  var MAG_L_SHELLS = [1.38, 1.56];
  for (var ls = 0; ls < MAG_L_SHELLS.length; ls++) {
    var Lval = MAG_L_SHELLS[ls];
    for (var m = 0; m < MAG_MERIDIANS; m++) {
      var mLon = (m / MAG_MERIDIANS) * Math.PI * 2 + ls * 0.31;
      for (var s = 0; s < 26; s++) {
        var mLat = (-1.12 + (s / 25) * 2.24);
        var mCos = Math.cos(mLat);
        var mR = Lval * mCos * mCos;
        if (mR < 1.02) continue;
        particles.push({
          bx: Math.sin(mLon) * mCos * mR,
          by: -Math.sin(mLat) * mR,
          bz: Math.cos(mLon) * mCos * mR,
          isLand: false,
          isSwarm: false,
          isAtmo: false,
          isAurora: false,
          isMagField: true,
          isSolarWind: false,
          phase: (s * 0.35 + m * 0.7) % (Math.PI * 2),
          speed: 1.1,
          baseSize: 1.2,
          sx: 0, sy: 0, sz: 0,
          vx: 0, vy: 0, vz: 0
        });
      }
    }
  }

  var TOTAL_SOLAR_WIND = 200;
  for (var sw = 0; sw < TOTAL_SOLAR_WIND; sw++) {
    var swAngle = ((sw * 2.399963) % (Math.PI * 2));
    var swSpread = 0.28 + Math.sqrt(((sw * 47) % 100) / 100) * 1.32;
    particles.push({
      bx: 0, by: 0, bz: 0,
      isLand: false,
      isSwarm: false,
      isAtmo: false,
      isAurora: false,
      isMagField: false,
      isSolarWind: true,
      swAngle: swAngle,
      swSpread: swSpread,
      swOffset: (sw / TOTAL_SOLAR_WIND),
      phase: (sw * 0.83) % (Math.PI * 2),
      speed: 0.32 + ((sw * 19) % 100) / 360,
      baseSize: 0.9 + ((sw * 7) % 10) * 0.08,
      sx: 0, sy: 0, sz: 0,
      vx: 0, vy: 0, vz: 0
    });
  }

  // Artificial satellites in varied inclined Low/Medium Earth Orbits
  var SATELLITES = [
    { orbitR: 1.18, incX: 0.48, incZ: 0.22, speed: 0.13, phase0: 0.65, scale: 1.0 },
    { orbitR: 1.25, incX: -0.64, incZ: -0.30, speed: -0.10, phase0: 2.85, scale: 0.92 },
    { orbitR: 1.22, incX: 1.05, incZ: -0.45, speed: 0.11, phase0: 4.55, scale: 0.95 },
    { orbitR: 1.30, incX: -0.22, incZ: 0.78, speed: -0.09, phase0: 1.75, scale: 0.88 }
  ];
  for (var si = 0; si < SATELLITES.length; si++) {
    // Central metallic bus (2x2x2 cluster)
    for (var bxI = -1; bxI <= 1; bxI++) {
      for (var byI = -1; byI <= 1; byI++) {
        if (Math.abs(bxI) + Math.abs(byI) > 1) continue;
        particles.push({
          bx: 0, by: 0, bz: 0,
          isLand: false, isSwarm: false, isAtmo: false, isAurora: false, isMagField: false, isSolarWind: false,
          isSat: true,
          satIdx: si,
          satRole: 'bus',
          locX: bxI * 0.0085,
          locY: byI * 0.0085,
          locZ: 0,
          phase: si * 1.7,
          speed: 1.0,
          baseSize: 1.9,
          sx: 0, sy: 0, sz: 0, vx: 0, vy: 0, vz: 0
        });
      }
    }
    // Twin solar array wings extending along local X
    for (var side = -1; side <= 1; side += 2) {
      for (var wxI = 1; wxI <= 4; wxI++) {
        for (var wzI = -1; wzI <= 1; wzI += 2) {
          particles.push({
            bx: 0, by: 0, bz: 0,
            isLand: false, isSwarm: false, isAtmo: false, isAurora: false, isMagField: false, isSolarWind: false,
            isSat: true,
            satIdx: si,
            satRole: 'panel',
            locX: side * (0.015 + wxI * 0.009),
            locY: 0,
            locZ: wzI * 0.006,
            phase: si * 2.1 + wxI * 0.3,
            speed: 1.0,
            baseSize: 1.45,
            sx: 0, sy: 0, sz: 0, vx: 0, vy: 0, vz: 0
          });
        }
      }
    }
    // Blinking telemetry beacon on top of bus
    particles.push({
      bx: 0, by: 0, bz: 0,
      isLand: false, isSwarm: false, isAtmo: false, isAurora: false, isMagField: false, isSolarWind: false,
      isSat: true,
      satIdx: si,
      satRole: 'beacon',
      locX: 0,
      locY: -0.013,
      locZ: 0,
      phase: si * 2.4,
      speed: 1.0,
      baseSize: 2.1,
      sx: 0, sy: 0, sz: 0, vx: 0, vy: 0, vz: 0
    });
  }

  var spring = { x: 0, vx: 0, targetX: 0, y: 0, vy: 0, targetY: 0 };
  var ripples = [];
  var landPulses = [];
  var lastHoverRipple = 0;
  var impulse = 0;
  var lastTime = performance.now();
  var startTime = lastTime;

  var spinYaw = 2.41;
  var spinPitch = -0.25;
  var spinVelYaw = 0;
  var spinVelPitch = 0;
  var isPressing = false;
  var isDraggingSpin = false;
  var pressTimer = null;
  var dragState = { lastX: 0, lastY: 0, pointerId: null };

  var Lx = -0.84, Ly = -0.26, Lz = 0.48;
  var Llen = Math.sqrt(Lx * Lx + Ly * Ly + Lz * Lz);
  Lx /= Llen; Ly /= Llen; Lz /= Llen;

  function spawnRippleFromClient(clientX, clientY, strength) {
    var rect = canvas.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    var canvasX = (clientX - rect.left) / rect.width * W;
    var canvasY = (clientY - rect.top) / rect.height * H;
    var sx = (canvasX - CX) / R;
    var sy = (canvasY - CY) / R;
    var r2 = sx * sx + sy * sy;
    if (r2 > 1.25) return;
    if (r2 > 1.0) {
      var inv = 1 / Math.sqrt(r2);
      sx *= inv;
      sy *= inv;
      r2 = 1.0;
    }
    var sz = Math.sqrt(Math.max(0.04, 1 - r2));

    var rot = spinYaw + spring.x * 0.015;
    var cosR = Math.cos(rot), sinR = Math.sin(rot);
    var cosT = Math.cos(spinPitch), sinT = Math.sin(spinPitch);
    var ry = sy * cosT + sz * sinT;
    var rz = -sy * sinT + sz * cosT;
    var rx = sx;
    var bx = rx * cosR + rz * sinR;
    var bz = -rx * sinR + rz * cosR;
    var by = ry;
    var lat = Math.asin(clamp(-by, -1, 1));
    var lon = Math.atan2(bx, bz);
    if (isEarthLand(lat, lon)) {
      landPulses.push({ ox: sx, oy: sy, oz: sz, age: 0, strength: strength });
      if (landPulses.length > 5) landPulses.shift();
      return;
    }

    ripples.push({ ox: sx, oy: sy, oz: sz, age: 0, strength: strength });
    if (ripples.length > 6) ripples.shift();
  }

  function isDarkTheme() {
    return true;
  }

  function renderFrame(t, rotAngle, tiltAngle) {
    var dark = isDarkTheme();
    ctx.clearRect(0, 0, W, H);

    var coreGrad = ctx.createLinearGradient(
      CX - R * 0.95, CY - R * 0.28,
      CX + R * 0.92, CY + R * 0.28
    );
    if (dark) {
      coreGrad.addColorStop(0.0, 'rgba(64, 92, 148, 0.32)');
      coreGrad.addColorStop(0.45, 'rgba(24, 32, 54, 0.42)');
      coreGrad.addColorStop(0.72, 'rgba(10, 12, 22, 0.72)');
      coreGrad.addColorStop(1.0, 'rgba(8, 10, 18, 0.80)');
    } else {
      coreGrad.addColorStop(0.0, 'rgba(18, 46, 104, 0.88)');
      coreGrad.addColorStop(0.42, 'rgba(12, 30, 74, 0.92)');
      coreGrad.addColorStop(0.72, 'rgba(8, 16, 42, 0.96)');
      coreGrad.addColorStop(1.0, 'rgba(6, 10, 28, 0.98)');
    }
    ctx.fillStyle = coreGrad;
    ctx.beginPath();
    ctx.arc(CX, CY, R * 1.0, 0, Math.PI * 2);
    ctx.fill();

    var cosR = Math.cos(rotAngle);
    var sinR = Math.sin(rotAngle);
    var tilt = typeof tiltAngle === 'number' ? tiltAngle : -0.25;
    var cosT = Math.cos(tilt);
    var sinT = Math.sin(tilt);

    var atmoRot = 0.65 + t * 0.22;
    var cosAR = Math.cos(atmoRot);
    var sinAR = Math.sin(atmoRot);
    var atmoTilt = 0.18 + Math.sin(t * 0.25) * 0.08;
    var cosAT = Math.cos(atmoTilt);
    var sinAT = Math.sin(atmoTilt);

    var Hx = Lx, Hy = Ly, Hz = Lz + 1.0;
    var Hlen = Math.sqrt(Hx * Hx + Hy * Hy + Hz * Hz) || 1;
    Hx /= Hlen; Hy /= Hlen; Hz /= Hlen;

    var Ux = 0, Uy = Lz, Uz = -Ly;
    var Ulen = Math.sqrt(Ux * Ux + Uy * Uy + Uz * Uz) || 1;
    Ux /= Ulen; Uy /= Ulen; Uz /= Ulen;
    var Vx = Ly * Uz - Lz * Uy;
    var Vy = Lz * Ux - Lx * Uz;
    var Vz = Lx * Uy - Ly * Ux;

    function getSatPos(sat, ang) {
      var x0 = Math.cos(ang) * sat.orbitR;
      var z0 = Math.sin(ang) * sat.orbitR;
      var cIx = Math.cos(sat.incX), sIx = Math.sin(sat.incX);
      var cIz = Math.cos(sat.incZ), sIz = Math.sin(sat.incZ);
      var y1 = -z0 * sIx;
      var z1 = z0 * cIx;
      var x2 = x0 * cIz - y1 * sIz;
      var y2 = x0 * sIz + y1 * cIz;
      return { x: x2, y: y2, z: z1 };
    }

    var satFrames = [];
    for (var sfIdx = 0; sfIdx < SATELLITES.length; sfIdx++) {
      var st = SATELLITES[sfIdx];
      var sAng = st.phase0 + t * st.speed;
      var sPos = getSatPos(st, sAng);
      var sNext = getSatPos(st, sAng + (st.speed >= 0 ? 0.04 : -0.04));
      // Forward (velocity), Radial (nadir/zenith), and Binormal (solar wing axis)
      var fx = sNext.x - sPos.x, fy = sNext.y - sPos.y, fz = sNext.z - sPos.z;
      var fLen = Math.sqrt(fx * fx + fy * fy + fz * fz) || 1;
      fx /= fLen; fy /= fLen; fz /= fLen;
      var rLenS = Math.sqrt(sPos.x * sPos.x + sPos.y * sPos.y + sPos.z * sPos.z) || 1;
      var rxU = sPos.x / rLenS, ryU = sPos.y / rLenS, rzU = sPos.z / rLenS;
      // Binormal = forward x radial
      var bxU = fy * rzU - fz * ryU;
      var byU = fz * rxU - fx * rzU;
      var bzU = fx * ryU - fy * rxU;
      var bLenU = Math.sqrt(bxU * bxU + byU * byU + bzU * bzU) || 1;
      bxU /= bLenU; byU /= bLenU; bzU /= bLenU;
      satFrames.push({ pos: sPos, ang: sAng, fx: fx, fy: fy, fz: fz, rx: rxU, ry: ryU, rz: rzU, bx: bxU, by: byU, bz: bzU });
    }

    var projected = [];

    // Shorter, smoothly fading continuous dark-orange satellite trail beams
    var TRAIL_SEGS = 36;
    var TRAIL_ARC = 1.05;
    for (var sbIdx = 0; sbIdx < SATELLITES.length; sbIdx++) {
      var sbSat = SATELLITES[sbIdx];
      var sbDir = sbSat.speed >= 0 ? 1 : -1;
      var sbHead = satFrames[sbIdx].ang;
      for (var bs = 0; bs < TRAIL_SEGS; bs++) {
        var frac0 = bs / TRAIL_SEGS;
        var frac1 = (bs + 1) / TRAIL_SEGS;
        var a0 = sbHead - sbDir * frac0 * TRAIL_ARC;
        var a1 = sbHead - sbDir * frac1 * TRAIL_ARC;
        var p0 = getSatPos(sbSat, a0);
        var p1 = getSatPos(sbSat, a1);
        var mwx = (p0.x + p1.x) * 0.5;
        var mwy = (p0.y + p1.y) * 0.5;
        var mwz = (p0.z + p1.z) * 0.5;
        if (mwz < 0 && (mwx * mwx + mwy * mwy) < 1.005) continue;
        var persp0 = 1 / (1 - p0.z * 0.22);
        var persp1 = 1 / (1 - p1.z * 0.22);
        var bi0 = Math.pow(1 - frac0, 2.5);
        var bi1 = Math.pow(1 - frac1, 2.5);
        projected.push({
          isSatBeam: true,
          x0: CX + p0.x * R * persp0,
          y0: CY + p0.y * R * persp0,
          x1: CX + p1.x * R * persp1,
          y1: CY + p1.y * R * persp1,
          wz: mwz,
          depth: clamp((mwz + 1.0) * 0.5, 0.05, 1.2),
          bi0: bi0,
          bi1: bi1
        });
      }
    }

    for (var i = 0; i < particles.length; i++) {
      var p = particles[i];
      var wx, wy, wz;
      var windFade = 1;
      var tx = 0, ty = 0, tz = 0;

      if (p.isSat) {
        var sfrm = satFrames[p.satIdx];
        wx = sfrm.pos.x + sfrm.bx * p.locX + sfrm.rx * p.locY + sfrm.fx * p.locZ;
        wy = sfrm.pos.y + sfrm.by * p.locX + sfrm.ry * p.locY + sfrm.fy * p.locZ;
        wz = sfrm.pos.z + sfrm.bz * p.locX + sfrm.rz * p.locY + sfrm.fz * p.locZ;
        if (wz < 0 && (wx * wx + wy * wy) < 1.01) continue;
      } else if (p.isSolarWind) {
        var prog = (p.swOffset + t * p.speed) % 1;
        var along = 2.05 - prog * 3.85;
        var deflect = p.swSpread + 0.72 * Math.exp(-along * along * 1.15);
        var angSw = p.swAngle + t * 0.14;
        var cSw = Math.cos(angSw), sSw = Math.sin(angSw);
        wx = Lx * along + (Ux * cSw + Vx * sSw) * deflect;
        wy = Ly * along + (Uy * cSw + Vy * sSw) * deflect;
        wz = Lz * along + (Uz * cSw + Vz * sSw) * deflect;
        windFade = Math.sin(prog * Math.PI);
      } else {
        var rx, ry, rz;
        if (p.isAtmo) {
          // Atmosphere moves like clouds in varied random directions around the globe
          var dLon = p.aLon + t * p.driftVx;
          var dLat = clamp(p.aLat + Math.sin(t * p.driftVy + p.phase) * 0.28, -1.42, 1.42);
          var dCosLat = Math.cos(dLat);
          tx = Math.sin(dLon) * dCosLat * p.aShell;
          ty = -Math.sin(dLat) * p.aShell;
          tz = Math.cos(dLon) * dCosLat * p.aShell;
        } else {
          rx = p.bx * cosR - p.bz * sinR;
          rz = p.bx * sinR + p.bz * cosR;
          ry = p.by;
          ty = ry * cosT - rz * sinT;
          tz = ry * sinT + rz * cosT;
          tx = rx;
        }

        if (p.isAurora) {
          var fold = Math.sin(p.auLon * 4.0 - t * 1.35 + p.pole + p.auBand * 1.1) * 0.085 +
                     Math.cos(p.auLon * 7.0 + t * 0.95 - p.auBand) * 0.042;
          var lift = Math.sin(p.auLon * 3.0 + t * 1.55 + p.auBand) * 0.046;
          var sway = 0.25 + p.altLayer * 1.05;
          var rLen = Math.sqrt(tx * tx + ty * ty + tz * tz) || 1;
          var rxU = tx / rLen, ryU = ty / rLen, rzU = tz / rLen;
          wx = tx + rxU * (fold * sway) + Math.cos(p.auLon + t * 0.8) * 0.028 * sway + p.sx;
          wy = ty + ryU * (lift * sway) + p.sy;
          wz = tz + rzU * (fold * sway) + Math.sin(p.auLon + t * 0.8) * 0.028 * sway + p.sz;
        } else if (p.isMagField) {
          var mLen = Math.sqrt(tx * tx + ty * ty + tz * tz) || 1;
          var sunAlign = (tx * Lx + ty * Ly + tz * Lz) / mLen;
          var solarPush = -sunAlign * 0.075;
          var mWave = Math.sin(t * 1.15 * p.speed + p.phase + ty * 3.2) * 0.012;
          wx = tx * (1 + solarPush) - Lx * 0.04 + mWave + p.sx;
          wy = ty * (1 + solarPush) - Ly * 0.04 + mWave + p.sy;
          wz = tz * (1 + solarPush) - Lz * 0.04 + mWave * 0.7 + p.sz;
        } else if (p.isLand) {
          // Subtle radial tectonic breathing along the surface normal (distinct from ocean waves)
          var lLen = Math.sqrt(tx * tx + ty * ty + tz * tz) || 1;
          var lBreath = Math.sin(t * 0.65 + p.phase) * 0.0018;
          wx = tx + (tx / lLen) * lBreath;
          wy = ty + (ty / lLen) * lBreath;
          wz = tz + (tz / lLen) * lBreath;
        } else {
          var swarmAmp = p.isAtmo ? 0.022 : (p.isSwarm ? 0.026 : (0.0045 + impulse * 0.014));
          var wave1 = Math.sin(t * 1.15 * p.speed + p.phase + ty * 3.2);
          var wave2 = Math.cos(t * 0.95 * p.speed + p.phase * 1.3 + tx * 3.5);
          wx = tx + wave1 * swarmAmp + p.sx;
          wy = ty + wave2 * swarmAmp + p.sy;
          wz = tz + Math.sin(t * 1.05 + p.phase + tx * 2.8) * swarmAmp * 0.7 + p.sz;
        }
      }

      var rippleGlow = 0;
      var landGlow = 0;
      var isOcean = !p.isLand && !p.isSwarm && !p.isAtmo && !p.isTyphoon && !p.isAurora && !p.isMagField && !p.isSolarWind && !p.isMoon && !p.isSat;
      if (ripples.length > 0 && isOcean) {
        var pLen = Math.sqrt(tx * tx + ty * ty + tz * tz) || 1;
        var ux = tx / pLen, uy = ty / pLen, uz = tz / pLen;
        for (var rIdx = 0; rIdx < ripples.length; rIdx++) {
          var rp = ripples[rIdx];
          var dot = clamp(ux * rp.ox + uy * rp.oy + uz * rp.oz, -1, 1);
          var ang = Math.acos(dot);
          var waveFront = rp.age * 2.1;
          var band = ang - waveFront;
          var env = Math.exp(-band * band * 14.0) * Math.exp(-rp.age * 1.35) * rp.strength;
          if (env > 0.004) {
            var disp = Math.sin(band * 12.0) * env * 0.052;
            wx += ux * disp;
            wy += uy * disp;
            wz += uz * disp;
            rippleGlow = Math.max(rippleGlow, clamp(env * 0.65, 0, 1));
          }
        }
      } else if (landPulses.length > 0 && p.isLand) {
        var lpLen = Math.sqrt(tx * tx + ty * ty + tz * tz) || 1;
        var lux = tx / lpLen, luy = ty / lpLen, luz = tz / lpLen;
        for (var lIdx = 0; lIdx < landPulses.length; lIdx++) {
          var lp = landPulses[lIdx];
          var lDot = clamp(lux * lp.ox + luy * lp.oy + luz * lp.oz, -1, 1);
          var lAng = Math.acos(lDot);
          var lEnv = Math.exp(-lAng * lAng * 26.0) * Math.sin(Math.min(lp.age * 3.8, Math.PI)) * Math.exp(-lp.age * 1.6) * lp.strength;
          if (lEnv > 0.003) {
            var lDisp = lEnv * 0.026;
            wx += lux * lDisp;
            wy += luy * lDisp;
            wz += luz * lDisp;
            landGlow = Math.max(landGlow, clamp(lEnv * 0.75, 0, 1));
          }
        }
      }

      var persp = 1 / (1 - wz * 0.22);
      var px = CX + wx * R * persp;
      var py = CY + wy * R * persp;

      var depth = (wz + 1.0) * 0.5;
      if (!p.isSat) {
        var minDepth = (p.isMagField || p.isAtmo || p.isAurora || p.isSolarWind) ? 0.03 : 0.12;
        if (depth < minDepth) continue;
      }

      var nLen = Math.sqrt(wx * wx + wy * wy + wz * wz) || 1;
      var nx = wx / nLen, ny = wy / nLen, nz = wz / nLen;
      var rawNdotL = nx * Lx + ny * Ly + nz * Lz;
      var ndotl = Math.max(0, rawNdotL);
      var sTerm = clamp((rawNdotL + 0.18) / 0.50, 0, 1);
      var sunFactor = sTerm * sTerm * (3 - 2 * sTerm);
      var twilight = Math.exp(-Math.pow((rawNdotL + 0.04) / 0.17, 2));
      var spec = isOcean ? Math.pow(Math.max(0, nx * Hx + ny * Hy + nz * Hz), 24) * sunFactor : 0;
      var fresnel = Math.pow(1 - Math.max(0, nz), 2.8);
      var rayStriation = p.isAurora ? (0.52 + 0.48 * Math.sin(p.auLon * 22.0 + t * 2.1 + p.auBand * 1.7)) : 1;

      projected.push({
        px: px, py: py, wz: wz, depth: clamp(depth, 0.05, 1.2),
        ndotl: ndotl, sunFactor: sunFactor, twilight: twilight,
        spec: spec, fresnel: fresnel, rippleGlow: rippleGlow, landGlow: landGlow,
        windFade: windFade, rayStriation: rayStriation,
        isLand: p.isLand, isSwarm: p.isSwarm, isAtmo: p.isAtmo,
        isAurora: p.isAurora, isMagField: p.isMagField, isSolarWind: p.isSolarWind,
        isSat: p.isSat, satRole: p.satRole,
        altLayer: p.altLayer || 0,
        shimmer: 0.65 + 0.35 * Math.sin(t * 2.3 + p.phase),
        beaconPulse: p.isSat && p.satRole === 'beacon' ? (0.5 + 0.5 * Math.sin(t * 5.2 + p.phase)) : 0,
        size: p.baseSize * (0.72 + clamp(depth, 0.1, 1.2) * 0.52) + rippleGlow * 0.65 + landGlow * 0.55
      });
    }

    projected.sort(function (a, b) { return a.wz - b.wz; });

    for (var k = 0; k < projected.length; k++) {
      var pt = projected[k];
      var alpha;
      var r, g, b;
      var rg = pt.rippleGlow;
      var sf = pt.sunFactor;
      var night = 1 - sf;
      var tw = pt.twilight;

      if (pt.isSatBeam) {
        var biMid = (pt.bi0 + pt.bi1) * 0.5;
        if (biMid < 0.008) continue;
        var depthFade = 0.45 + 0.55 * pt.depth;
        ctx.save();
        ctx.lineCap = 'butt';

        // Outer dark-orange luminous halo (continuous linear gradient)
        var haloGrad = ctx.createLinearGradient(pt.x0, pt.y0, pt.x1, pt.y1);
        var hA0 = (pt.bi0 * 0.30 * depthFade).toFixed(3);
        var hA1 = (pt.bi1 * 0.30 * depthFade).toFixed(3);
        if (dark) {
          haloGrad.addColorStop(0, 'rgba(217, 72, 15, ' + hA0 + ')');
          haloGrad.addColorStop(1, 'rgba(217, 72, 15, ' + hA1 + ')');
        } else {
          haloGrad.addColorStop(0, 'rgba(180, 52, 8, ' + hA0 + ')');
          haloGrad.addColorStop(1, 'rgba(180, 52, 8, ' + hA1 + ')');
        }
        ctx.strokeStyle = haloGrad;
        ctx.lineWidth = (2.2 + biMid * 3.8) * (0.75 + pt.depth * 0.35);
        ctx.beginPath();
        ctx.moveTo(pt.x0, pt.y0);
        ctx.lineTo(pt.x1, pt.y1);
        ctx.stroke();

        // Inner concentrated dark-orange light beam (continuous linear gradient)
        var coreGradB = ctx.createLinearGradient(pt.x0, pt.y0, pt.x1, pt.y1);
        var cA0 = (pt.bi0 * 0.85 * depthFade).toFixed(3);
        var cA1 = (pt.bi1 * 0.85 * depthFade).toFixed(3);
        if (dark) {
          coreGradB.addColorStop(0, 'rgba(251, 118, 36, ' + cA0 + ')');
          coreGradB.addColorStop(1, 'rgba(251, 118, 36, ' + cA1 + ')');
        } else {
          coreGradB.addColorStop(0, 'rgba(214, 72, 12, ' + cA0 + ')');
          coreGradB.addColorStop(1, 'rgba(214, 72, 12, ' + cA1 + ')');
        }
        ctx.strokeStyle = coreGradB;
        ctx.lineWidth = (0.85 + biMid * 1.35) * (0.75 + pt.depth * 0.35);
        ctx.beginPath();
        ctx.moveTo(pt.x0, pt.y0);
        ctx.lineTo(pt.x1, pt.y1);
        ctx.stroke();

        ctx.restore();
        continue;
      } else if (pt.isSat) {
        if (pt.satRole === 'beacon') {
          var bp = pt.beaconPulse;
          r = 255;
          g = Math.round(145 + bp * 90);
          b = Math.round(48 + bp * 60);
          alpha = clamp(0.45 + bp * 0.55, 0.35, 1.0);
          ctx.fillStyle = 'rgba(' + r + ',' + g + ',' + b + ',' + (alpha * 0.28).toFixed(3) + ')';
          ctx.beginPath();
          ctx.arc(pt.px, pt.py, pt.size * 2.2, 0, Math.PI * 2);
          ctx.fill();
        } else if (pt.satRole === 'panel') {
          if (dark) {
            r = Math.round(48 + 90 * sf);
            g = Math.round(138 + 85 * sf);
            b = Math.round(230 + 25 * sf);
            alpha = clamp(0.68 + 0.28 * sf, 0.58, 0.96);
          } else {
            r = Math.round(24 + 38 * sf);
            g = Math.round(88 + 68 * sf);
            b = Math.round(196 + 48 * sf);
            alpha = clamp(0.76 + 0.22 * sf, 0.68, 0.98);
          }
        } else {
          // Metallic gold-foil / silver spacecraft bus
          if (dark) {
            r = Math.round(220 + 35 * sf);
            g = Math.round(196 + 42 * sf);
            b = Math.round(148 + 52 * sf);
            alpha = 0.96;
          } else {
            r = Math.round(168 + 54 * sf);
            g = Math.round(126 + 48 * sf);
            b = Math.round(54 + 42 * sf);
            alpha = 0.96;
          }
        }
      } else if (pt.isSolarWind) {
        if (dark) {
          r = 255;
          g = Math.round(205 + pt.shimmer * 40);
          b = Math.round(110 + pt.shimmer * 75);
          alpha = clamp((0.18 + pt.shimmer * 0.34) * pt.windFade * pt.depth, 0.02, 0.62);
        } else {
          r = 248;
          g = Math.round(124 + pt.shimmer * 64);
          b = Math.round(18 + pt.shimmer * 42);
          alpha = clamp((0.28 + pt.shimmer * 0.44) * pt.windFade * pt.depth, 0.06, 0.78);
          if (alpha > 0.40) {
            ctx.fillStyle = 'rgba(' + r + ',' + g + ',' + b + ',' + (alpha * 0.22).toFixed(3) + ')';
            ctx.beginPath();
            ctx.arc(pt.px, pt.py, pt.size * 2.1, 0, Math.PI * 2);
            ctx.fill();
          }
        }
      } else if (pt.isMagField) {
        var magSun = 0.72 + sf * 0.45;
        if (dark) {
          r = 255;
          g = Math.round((166 + pt.shimmer * 28) * Math.min(1.1, magSun));
          b = Math.round(64 + pt.shimmer * 28 + sf * 36);
          alpha = clamp((0.14 + pt.depth * 0.38 + pt.shimmer * 0.14) * magSun, 0.10, 0.76);
        } else {
          r = 224;
          g = Math.round(98 + pt.shimmer * 34 + sf * 24);
          b = Math.round(18 + pt.shimmer * 22 + sf * 18);
          alpha = clamp((0.24 + pt.depth * 0.44 + pt.shimmer * 0.16) * magSun, 0.16, 0.82);
        }
      } else if (pt.isAurora) {
        var al = pt.altLayer;
        var edgeFade = Math.sin(Math.pow(clamp(al, 0.02, 0.98), 0.68) * Math.PI);
        if (al < 0.25) {
          var f1 = al / 0.25;
          r = Math.round(92 * (1 - f1) + 34 * f1);
          g = Math.round(255 * (1 - f1) + 244 * f1);
          b = Math.round(166 * (1 - f1) + 148 * f1);
        } else if (al < 0.62) {
          var f2 = (al - 0.25) / 0.37;
          r = Math.round(34 * (1 - f2) + 36 * f2);
          g = Math.round(244 * (1 - f2) + 208 * f2);
          b = Math.round(148 * (1 - f2) + 174 * f2);
        } else if (al < 0.82) {
          var f3 = (al - 0.62) / 0.20;
          r = Math.round(36 * (1 - f3) + 144 * f3);
          g = Math.round(208 * (1 - f3) + 84 * f3);
          b = Math.round(174 * (1 - f3) + 196 * f3);
        } else {
          var f4 = (al - 0.82) / 0.18;
          r = Math.round(144 * (1 - f4) + 104 * f4);
          g = Math.round(84 * (1 - f4) + 56 * f4);
          b = Math.round(196 * (1 - f4) + 214 * f4);
        }
        if (!dark) {
          r = Math.round(r * 0.86);
          g = Math.round(g * 0.88);
          b = Math.round(b * 0.90);
        }
        alpha = clamp((0.38 + pt.depth * 0.44) * pt.shimmer * pt.rayStriation * (0.48 + edgeFade * 0.70) * (0.76 + night * 0.44), 0.16, 0.96);

        if (alpha > 0.40) {
          ctx.fillStyle = 'rgba(' + clamp(r, 0, 255) + ',' + clamp(g, 0, 255) + ',' + clamp(b, 0, 255) + ',' + (alpha * (dark ? 0.18 : 0.24)).toFixed(3) + ')';
          ctx.beginPath();
          ctx.arc(pt.px, pt.py, pt.size * 2.15, 0, Math.PI * 2);
          ctx.fill();
        }
      } else if (dark) {
        if (pt.isAtmo) {
          r = Math.round(32 * night + (156 + pt.ndotl * 72) * sf + tw * 58 + rg * 30);
          g = Math.round(48 * night + (202 + pt.ndotl * 46) * sf + tw * 22 + rg * 30);
          b = Math.round(92 * night + (252 + pt.ndotl * 3) * sf - tw * 18);
          alpha = clamp((0.05 + 0.16 * sf) + pt.fresnel * (0.16 + 0.56 * sf) + pt.depth * 0.10 * sf + tw * 0.10 + rg * 0.16, 0.04, 0.84);
        } else if (pt.isSwarm) {
          var cLitD = 54 * night + (226 + pt.ndotl * 29) * sf;
          r = Math.round(cLitD + tw * 32);
          g = Math.round(cLitD + 4 + tw * 10);
          b = Math.round(Math.min(255, cLitD + 12 - tw * 14));
          alpha = clamp(((pt.depth - 0.12) * 0.62 + pt.fresnel * 0.20) * (0.28 + 0.72 * sf) + rg * 0.18, 0.06, 0.94);
        } else if (pt.isLand) {
          var lit = Math.pow(pt.ndotl, 0.82);
          var grayD = 36 * night + (142 + lit * 84) * sf + pt.fresnel * 16 * sf;
          var lgD = pt.landGlow || 0;
          r = Math.round(grayD + 6 * sf + tw * 26 + lgD * 42);
          g = Math.round(grayD + 3 + tw * 8 + lgD * 28);
          b = Math.round(grayD + 8 - tw * 10 + lgD * 10);
          alpha = clamp((0.20 + pt.depth * 0.66) * (0.38 + 0.62 * sf) + pt.fresnel * 0.10 * sf + lgD * 0.18, 0.14, 0.98);
        } else {
          var litSeaD = Math.pow(pt.ndotl, 0.86);
          r = Math.round(8 * night + (26 + litSeaD * 38) * sf + pt.fresnel * 18 * sf + pt.spec * 175 + rg * 32);
          g = Math.round(14 * night + (52 + litSeaD * 58) * sf + pt.fresnel * 24 * sf + pt.spec * 165 + rg * 38);
          b = Math.round(36 * night + (112 + litSeaD * 86) * sf + pt.fresnel * 42 * sf + pt.spec * 115 + rg * 48);
          alpha = clamp((0.18 + pt.depth * 0.56) * (0.42 + 0.58 * sf) + pt.fresnel * 0.12 * sf + pt.spec * 0.35 + rg * 0.22, 0.10, 0.94);
        }
      } else {
        if (pt.isAtmo) {
          // Crisp cerulean atmosphere halo in light theme
          r = Math.round(32 * night + (46 + pt.ndotl * 54) * sf + tw * 68 + rg * 24);
          g = Math.round(52 * night + (124 + pt.ndotl * 64) * sf + tw * 24 + rg * 24);
          b = Math.round(112 * night + (222 + pt.ndotl * 32) * sf - tw * 18);
          alpha = clamp((0.10 + 0.18 * sf) + pt.fresnel * (0.26 + 0.54 * sf) + pt.depth * 0.12 * sf + tw * 0.12 + rg * 0.14, 0.08, 0.86);
        } else if (pt.isSwarm) {
          // Crisp white clouds over navy sea in light theme
          var cLitL = 62 * night + (234 + pt.ndotl * 21) * sf;
          r = Math.round(cLitL + tw * 20);
          g = Math.round(cLitL + 3 + tw * 6);
          b = Math.round(Math.min(255, cLitL + 10 - tw * 10));
          alpha = clamp(((pt.depth - 0.10) * 0.66 + pt.fresnel * 0.20) * (0.38 + 0.62 * sf) + rg * 0.18, 0.14, 0.94);
        } else if (pt.isLand) {
          // Warm white-brown-ish (ivory & sandstone-tan) continents in light theme
          var litL = Math.pow(pt.ndotl, 0.80);
          var lgL = pt.landGlow || 0;
          r = Math.round(78 * night + (196 + litL * 54) * sf + pt.fresnel * 10 * sf + tw * 24 + lgL * 36);
          g = Math.round(66 * night + (170 + litL * 64) * sf + pt.fresnel * 8 * sf + tw * 8 + lgL * 24);
          b = Math.round(54 * night + (136 + litL * 72) * sf + pt.fresnel * 6 * sf - tw * 12 + lgL * 8);
          alpha = clamp((0.36 + pt.depth * 0.62) * (0.54 + 0.46 * sf) + pt.fresnel * 0.08 * sf + lgL * 0.16, 0.28, 0.98);
        } else {
          // Deep navy blue sea with solar glint & ocean-only ripple glow in light theme
          var litSeaL = Math.pow(pt.ndotl, 0.84);
          r = Math.round(6 * night + (14 + litSeaL * 26) * sf + pt.fresnel * 14 * sf + pt.spec * 185 + rg * 32);
          g = Math.round(14 * night + (42 + litSeaL * 54) * sf + pt.fresnel * 22 * sf + pt.spec * 170 + rg * 40);
          b = Math.round(42 * night + (116 + litSeaL * 82) * sf + pt.fresnel * 38 * sf + pt.spec * 115 + rg * 52);
          alpha = clamp((0.32 + pt.depth * 0.60) * (0.54 + 0.46 * sf) + pt.fresnel * 0.12 * sf + pt.spec * 0.38 + rg * 0.22, 0.22, 0.96);
        }
      }

      ctx.fillStyle = 'rgba(' + clamp(r, 0, 255) + ',' + clamp(g, 0, 255) + ',' + clamp(b, 0, 255) + ',' + alpha.toFixed(3) + ')';
      ctx.beginPath();
      ctx.arc(pt.px, pt.py, pt.size, 0, Math.PI * 2);
      ctx.fill();
    }
  }

  stage.style.cursor = 'grab';
  renderFrame(0, spinYaw, spinPitch);

  function endPress() {
    isPressing = false;
    isDraggingSpin = false;
    if (pressTimer) {
      clearTimeout(pressTimer);
      pressTimer = null;
    }
    stage.style.cursor = 'grab';
  }

  stage.addEventListener('contextmenu', function (e) { e.preventDefault(); });

  window.addEventListener('pointermove', function (e) {
    if (prefersReduced) return;
    if (isPressing) {
      var dx = e.clientX - dragState.lastX;
      var dy = e.clientY - dragState.lastY;
      if (!isDraggingSpin && Math.hypot(dx, dy) > 3) {
        isDraggingSpin = true;
        stage.style.cursor = 'grabbing';
      }
      if (isDraggingSpin) {
        dragState.lastX = e.clientX;
        dragState.lastY = e.clientY;
        spinYaw -= dx * 0.0095;
        spinPitch = clamp(spinPitch - dy * 0.0075, -1.05, 1.05);
        spinVelYaw = clamp(-dx * 0.42, -7, 7);
        spinVelPitch = clamp(-dy * 0.3, -5, 5);
        return;
      }
    }
    var nx = (e.clientX / window.innerWidth) * 2 - 1;
    var ny = (e.clientY / window.innerHeight) * 2 - 1;
    spring.targetX = nx * 8;
    spring.targetY = ny * 6;
  }, { passive: true });

  stage.addEventListener('pointermove', function (e) {
    if (prefersReduced || isDraggingSpin) return;
    var now = performance.now();
    if (now - lastHoverRipple > 75) {
      lastHoverRipple = now;
      spawnRippleFromClient(e.clientX, e.clientY, 0.75);
    }
  }, { passive: true });

  stage.addEventListener('pointerdown', function (e) {
    if (prefersReduced) return;
    isPressing = true;
    isDraggingSpin = false;
    dragState.lastX = e.clientX;
    dragState.lastY = e.clientY;
    dragState.pointerId = e.pointerId;
    if (pressTimer) clearTimeout(pressTimer);
    spawnRippleFromClient(e.clientX, e.clientY, 0.9);
  }, { passive: true });

  window.addEventListener('pointerup', endPress, { passive: true });
  window.addEventListener('pointercancel', endPress, { passive: true });

  stage.addEventListener('touchstart', function (e) {
    if (prefersReduced || !e.touches || !e.touches[0]) return;
    isPressing = true;
    isDraggingSpin = false;
    dragState.lastX = e.touches[0].clientX;
    dragState.lastY = e.touches[0].clientY;
    spawnRippleFromClient(e.touches[0].clientX, e.touches[0].clientY, 0.9);
    impulse = 0.85;
  }, { passive: true });

  stage.addEventListener('touchmove', function (e) {
    if (prefersReduced || !isPressing || !e.touches || !e.touches[0]) return;
    var tx = e.touches[0].clientX;
    var ty = e.touches[0].clientY;
    var dx = tx - dragState.lastX;
    var dy = ty - dragState.lastY;
    if (!isDraggingSpin) {
      if (Math.abs(dy) > Math.abs(dx) + 2) {
        isPressing = false;
        return;
      }
      if (Math.abs(dx) > 4 && Math.abs(dx) >= Math.abs(dy)) {
        isDraggingSpin = true;
      } else {
        return;
      }
    }
    dragState.lastX = tx;
    dragState.lastY = ty;
    spinYaw -= dx * 0.011;
    spinPitch = clamp(spinPitch - dy * 0.006, -1.05, 1.05);
    spinVelYaw = clamp(-dx * 0.48, -7, 7);
    spinVelPitch = clamp(-dy * 0.25, -5, 5);
  }, { passive: true });

  stage.addEventListener('touchend', endPress, { passive: true });
  stage.addEventListener('touchcancel', endPress, { passive: true });

  stage.addEventListener('click', function (e) {
    if (prefersReduced || isDraggingSpin) return;
    impulse = 0.85;
    if (e && typeof e.clientX === 'number') {
      spawnRippleFromClient(e.clientX, e.clientY, 0.9);
    }
  });

  function tick(now) {
    var dt = clamp((now - lastTime) / 1000, 0, 0.025);
    lastTime = now;
    var elapsed = (now - startTime) * 0.001;

    var fx = -120 * (spring.x - spring.targetX) - 20 * spring.vx;
    var fy = -120 * (spring.y - spring.targetY) - 20 * spring.vy;
    spring.vx = clamp(spring.vx + fx * dt, -200, 200);
    spring.vy = clamp(spring.vy + fy * dt, -200, 200);
    spring.x = clamp(spring.x + spring.vx * dt, -10, 10);
    spring.y = clamp(spring.y + spring.vy * dt, -10, 10);

    for (var r = ripples.length - 1; r >= 0; r--) {
      ripples[r].age += dt;
      if (ripples[r].age > 2.2) ripples.splice(r, 1);
    }

    for (var l = landPulses.length - 1; l >= 0; l--) {
      landPulses[l].age += dt;
      if (landPulses[l].age > 1.4) landPulses.splice(l, 1);
    }

    impulse *= Math.pow(0.18, dt);

    if (!prefersReduced) {
      if (!isDraggingSpin) {
        spinYaw += (-0.14 + spinVelYaw) * dt;
        spinPitch = clamp(spinPitch + spinVelPitch * dt, -1.05, 1.05);
        spinVelYaw *= Math.pow(0.06, dt);
        spinVelPitch *= Math.pow(0.06, dt);
      }
      renderFrame(elapsed, spinYaw + spring.x * 0.012, spinPitch);
      requestAnimationFrame(tick);
    }
  }

  if (!prefersReduced) {
    requestAnimationFrame(tick);
  }
})();
