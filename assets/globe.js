/**
 * Hero Earth particle swarm — motion.dev-like waves on touch,
 * atmosphere ejection on drag, cool gradient, zoomed-out Earth.
 */
import * as THREE from 'three';
import { OrbitControls } from 'three/addons/controls/OrbitControls.js';

const SERVER = { lat: 35.6762, lon: 139.6503, label: 'Tokyo k3s' };
const R = 1.0;
const AUTO_ROTATE = 0.04;

const MOCK_VISITORS = [
  { lat: 37.7749, lon: -122.4194, label: 'San Francisco', count: 42 },
  { lat: 40.7128, lon: -74.0060,  label: 'New York', count: 31 },
  { lat: 51.5074, lon: -0.1278,   label: 'London', count: 28 },
  { lat: 48.8566, lon: 2.3522,    label: 'Paris', count: 19 },
  { lat: -33.8688, lon: 151.2093, label: 'Sydney', count: 15 },
  { lat: 1.3521, lon: 103.8198,   label: 'Singapore', count: 24 },
  { lat: 22.3193, lon: 114.1694,  label: 'Hong Kong', count: 17 },
  { lat: 19.0760, lon: 72.8777,   label: 'Mumbai', count: 12 },
  { lat: -23.5505, lon: -46.6333, label: 'São Paulo', count: 14 },
  { lat: 52.5200, lon: 13.4050,   label: 'Berlin', count: 11 },
  { lat: 25.2048, lon: 55.2708,   label: 'Dubai', count: 13 },
  { lat: 34.0522, lon: -118.2437, label: 'Los Angeles', count: 22 },
  { lat: 41.9028, lon: 12.4964,   label: 'Rome', count: 7 },
  { lat: 55.7558, lon: 37.6173,   label: 'Moscow', count: 9 },
  { lat: -36.8485, lon: 174.7633, label: 'Auckland', count: 6 },
];

const mount = document.getElementById('globe-canvas');
if (!mount) {
  console.warn('[globe] #globe-canvas missing');
} else {
  boot(mount).catch((err) => {
    console.error('[globe] boot failed', err);
    mount.innerHTML = '<p style="color:#7ec8e3;font:12px system-ui;text-align:center;padding:2rem">Globe failed to load</p>';
  });
}

function latLonToVec3(lat, lon, radius = R) {
  const phi = (90 - lat) * Math.PI / 180;
  const theta = (lon + 180) * Math.PI / 180;
  return new THREE.Vector3(
    -radius * Math.sin(phi) * Math.cos(theta),
     radius * Math.cos(phi),
     radius * Math.sin(phi) * Math.sin(theta)
  );
}

/** Cool motion.dev-ish gradient: deep slate → silver → soft cyan, Japan a bit brighter */
function colorForLat(lat, lon = 0, t = Math.random()) {
  const inJapan = lat > 24 && lat < 46 && lon > 122 && lon < 150;
  const elev = 0.5 + 0.5 * Math.sin((lat * Math.PI) / 180);
  const c = new THREE.Color();
  // dark slate base
  c.setRGB(0.12 + t * 0.08, 0.14 + t * 0.1, 0.18 + t * 0.12);
  // lift toward cool silver / cyan with latitude
  c.lerp(new THREE.Color(0x6a7a88), 0.25 + elev * 0.35);
  c.lerp(new THREE.Color(0x7ec8e3), 0.08 + elev * 0.12);
  if (inJapan) c.lerp(new THREE.Color(0xc5d4de), 0.35);
  return c;
}

function isLand(lat, lon) {
  if (lat > 15 && lat < 72 && lon > -170 && lon < -50) return Math.random() > 0.25;
  if (lat > -56 && lat < 12 && lon > -82 && lon < -34) return Math.random() > 0.3;
  if (lat > 35 && lat < 72 && lon > -12 && lon < 40) return Math.random() > 0.35;
  if (lat > -35 && lat < 38 && lon > -18 && lon < 52) return Math.random() > 0.45;
  if (lat > 0 && lat < 75 && lon > 40 && lon < 150) return Math.random() > 0.35;
  if (lat > -45 && lat < -10 && lon > 112 && lon < 155) return Math.random() > 0.4;
  if (lat > 24 && lat < 46 && lon > 122 && lon < 150) return Math.random() > 0.08;
  if (lat > -47 && lat < -34 && lon > 166 && lon < 179) return Math.random() > 0.5;
  if (lat > 60 && lat < 84 && lon > -60 && lon < -20) return Math.random() > 0.35;
  return false;
}

function buildLandParticles() {
  const positions = [];
  const colors = [];
  const N = 28000;
  let placed = 0;
  let attempts = 0;
  while (placed < N && attempts < N * 8) {
    attempts++;
    const lat = (Math.random() * 160) - 80;
    const lon = (Math.random() * 360) - 180;
    if (!isLand(lat, lon)) continue;
    const v = latLonToVec3(lat, lon, R * (1 + Math.random() * 0.006));
    positions.push(v.x, v.y, v.z);
    const c = colorForLat(lat, lon);
    colors.push(c.r, c.g, c.b);
    placed++;
  }
  for (let i = 0; i < 2000; i++) {
    const lat = (Math.random() * 160) - 80;
    const lon = (Math.random() * 360) - 180;
    const v = latLonToVec3(lat, lon, R * 0.995);
    positions.push(v.x, v.y, v.z);
    colors.push(0.04, 0.05, 0.07);
  }
  return { positions, colors };
}

async function tryTopoLand() {
  try {
    const topojson = await import('https://cdn.jsdelivr.net/npm/topojson-client@3.1.0/+esm');
    const res = await fetch('https://cdn.jsdelivr.net/npm/world-atlas@2/land-110m.json');
    if (!res.ok) throw new Error('land fetch ' + res.status);
    const topo = await res.json();
    const land = topojson.feature(topo, topo.objects.land);
    const features = land.type === 'FeatureCollection' ? land.features : [land];
    const positions = [];
    const colors = [];

    function pointInRing(x, y, ring) {
      let inside = false;
      for (let i = 0, j = ring.length - 1; i < ring.length; j = i++) {
        const xi = ring[i][0], yi = ring[i][1];
        const xj = ring[j][0], yj = ring[j][1];
        if (((yi > y) !== (yj > y)) &&
            (x < (xj - xi) * (y - yi) / ((yj - yi) || 1e-12) + xi)) inside = !inside;
      }
      return inside;
    }

    function sampleRing(ring, density) {
      if (!ring || ring.length < 3) return;
      let minLon = Infinity, maxLon = -Infinity, minLat = Infinity, maxLat = -Infinity;
      for (const [lon, lat] of ring) {
        minLon = Math.min(minLon, lon); maxLon = Math.max(maxLon, lon);
        minLat = Math.min(minLat, lat); maxLat = Math.max(maxLat, lat);
      }
      const area = Math.max(0.05, (maxLon - minLon) * (maxLat - minLat));
      const n = Math.max(8, Math.floor(density * Math.sqrt(area) * 1.65));
      for (let i = 0; i < n; i++) {
        const lon = minLon + Math.random() * (maxLon - minLon);
        const lat = minLat + Math.random() * (maxLat - minLat);
        if (!pointInRing(lon, lat, ring)) continue;
        const v = latLonToVec3(lat, lon, R * (1 + Math.random() * 0.005));
        positions.push(v.x, v.y, v.z);
        const c = colorForLat(lat, lon);
        colors.push(c.r, c.g, c.b);
      }
    }

    function walk(geom) {
      if (!geom) return;
      if (geom.type === 'Polygon') sampleRing(geom.coordinates[0], 42);
      else if (geom.type === 'MultiPolygon') {
        for (const p of geom.coordinates) sampleRing(p[0], 42);
      }
    }

    for (const f of features) walk(f.geometry);
    if (positions.length / 3 < 4000) throw new Error('too few land points');
    for (let i = 0; i < 1800; i++) {
      const lat = (Math.random() * 160) - 80;
      const lon = (Math.random() * 360) - 180;
      const v = latLonToVec3(lat, lon, R * 0.995);
      positions.push(v.x, v.y, v.z);
      colors.push(0.035, 0.04, 0.055);
    }
    return { positions, colors };
  } catch (e) {
    console.warn('[globe] TopoJSON land unavailable, using approx mask', e);
    return buildLandParticles();
  }
}

function arcCurve(from, to, altitude = 0.28) {
  const start = from.clone().normalize();
  const end = to.clone().normalize();
  const mid = start.clone().add(end).normalize().multiplyScalar(R * (1 + altitude));
  return new THREE.QuadraticBezierCurve3(
    start.clone().multiplyScalar(R * 1.01),
    mid,
    end.clone().multiplyScalar(R * 1.01)
  );
}

async function boot(mount) {
  const renderer = new THREE.WebGLRenderer({
    antialias: true,
    alpha: true,
    powerPreference: 'high-performance',
  });
  renderer.setClearColor(0x000000, 0);
  renderer.setPixelRatio(Math.min(window.devicePixelRatio || 1, 2));
  mount.appendChild(renderer.domElement);

  const scene = new THREE.Scene();
  const camera = new THREE.PerspectiveCamera(28, 1, 0.1, 50);
  camera.position.set(0, 0.18, 4.4);

  const controls = new OrbitControls(camera, renderer.domElement);
  controls.enableDamping = true;
  controls.dampingFactor = 0.08;
  controls.enablePan = false;
  controls.minDistance = 3.2;
  controls.maxDistance = 6.8;
  controls.rotateSpeed = 0.55;
  controls.enableZoom = true;

  const globe = new THREE.Group();
  scene.add(globe);

  // Invisible hit sphere for wave raycasts
  const hitSphere = new THREE.Mesh(
    new THREE.SphereGeometry(R * 1.02, 32, 32),
    new THREE.MeshBasicMaterial({ visible: false })
  );
  globe.add(hitSphere);

  const land = await tryTopoLand();
  const landBase = new Float32Array(land.positions);
  const landPos = new Float32Array(land.positions);
  const landCol = new Float32Array(land.colors);
  const landCount = landPos.length / 3;
  const landPhase = new Float32Array(landCount);
  const landSpeed = new Float32Array(landCount);
  for (let i = 0; i < landCount; i++) {
    landPhase[i] = Math.random() * Math.PI * 2;
    landSpeed[i] = 0.5 + Math.random() * 1.4;
  }
  let landPts;
  {
    const geo = new THREE.BufferGeometry();
    geo.setAttribute('position', new THREE.BufferAttribute(landPos, 3));
    geo.setAttribute('color', new THREE.BufferAttribute(landCol, 3));
    landPts = new THREE.Points(geo, new THREE.PointsMaterial({
      size: 0.017,
      vertexColors: true,
      transparent: true,
      opacity: 0.95,
      depthWrite: false,
      sizeAttenuation: true,
      blending: THREE.AdditiveBlending,
    }));
    globe.add(landPts);
  }

  // Atmosphere halo — will eject on drag
  const haloN = 1600;
  const haloBase = new Float32Array(haloN * 3);
  const haloPos = new Float32Array(haloN * 3);
  const haloCol = new Float32Array(haloN * 3);
  const haloPhase = new Float32Array(haloN);
  const haloSpeed = new Float32Array(haloN);
  const haloRadius = new Float32Array(haloN);
  const haloEject = new Float32Array(haloN); // outward impulse residual
  for (let i = 0; i < haloN; i++) {
    const r = R * (1.08 + Math.random() * 1.15);
    const theta = Math.random() * Math.PI * 2;
    const phi = Math.acos(2 * Math.random() - 1);
    haloBase[i * 3] = r * Math.sin(phi) * Math.cos(theta);
    haloBase[i * 3 + 1] = r * Math.sin(phi) * Math.sin(theta);
    haloBase[i * 3 + 2] = r * Math.cos(phi);
    haloPos[i * 3] = haloBase[i * 3];
    haloPos[i * 3 + 1] = haloBase[i * 3 + 1];
    haloPos[i * 3 + 2] = haloBase[i * 3 + 2];
    const g = 0.18 + Math.random() * 0.35;
    // cyan-silver atmosphere
    haloCol[i * 3] = g * 0.75;
    haloCol[i * 3 + 1] = g * 0.95;
    haloCol[i * 3 + 2] = g * 1.15;
    haloPhase[i] = Math.random() * Math.PI * 2;
    haloSpeed[i] = 0.35 + Math.random() * 1.5;
    haloRadius[i] = r;
    haloEject[i] = 0;
  }
  const halo = (() => {
    const geo = new THREE.BufferGeometry();
    geo.setAttribute('position', new THREE.BufferAttribute(haloPos, 3));
    geo.setAttribute('color', new THREE.BufferAttribute(haloCol, 3));
    const p = new THREE.Points(geo, new THREE.PointsMaterial({
      size: 0.02, vertexColors: true, transparent: true, opacity: 0.5,
      blending: THREE.AdditiveBlending, depthWrite: false,
    }));
    scene.add(p);
    return p;
  })();

  const arcsGroup = new THREE.Group();
  globe.add(arcsGroup);
  const serverPos = latLonToVec3(SERVER.lat, SERVER.lon, R);

  const beaconMat = new THREE.MeshBasicMaterial({
    color: 0xff6a00, transparent: true, opacity: 1, depthWrite: false,
  });
  const beacon = new THREE.Mesh(new THREE.SphereGeometry(0.014, 12, 12), beaconMat);
  beacon.position.copy(serverPos.clone().multiplyScalar(1.025));
  globe.add(beacon);

  let pulses = [];
  let pings = [];

  function clearArcs() {
    while (arcsGroup.children.length) {
      const c = arcsGroup.children.pop();
      c.geometry?.dispose?.();
      c.material?.dispose?.();
    }
    pulses = [];
    pings = [];
  }

  function buildArcs(visitors) {
    clearArcs();
    const lineMat = new THREE.LineBasicMaterial({
      color: 0xff6a00, transparent: true, opacity: 0.7, depthWrite: false,
    });
    for (const v of visitors) {
      const from = latLonToVec3(v.lat, v.lon, R);
      const curve = arcCurve(from, serverPos, 0.2 + Math.min(0.18, (v.count || 1) * 0.006));
      arcsGroup.add(new THREE.Line(
        new THREE.BufferGeometry().setFromPoints(curve.getPoints(40)),
        lineMat.clone()
      ));
      const ping = new THREE.Mesh(
        new THREE.SphereGeometry(0.012, 8, 8),
        new THREE.MeshBasicMaterial({ color: 0xa8b4bc, transparent: true, opacity: 0.85, depthWrite: false })
      );
      ping.position.copy(from.clone().multiplyScalar(1.02));
      arcsGroup.add(ping);
      pings.push(ping);
      const pulse = new THREE.Mesh(
        new THREE.SphereGeometry(0.014, 8, 8),
        new THREE.MeshBasicMaterial({ color: 0xff8c1a, transparent: true, opacity: 1, depthWrite: false })
      );
      arcsGroup.add(pulse);
      pulses.push({ mesh: pulse, curve, t: Math.random(), speed: 0.1 + Math.random() * 0.1 });
    }
  }

  window.updateVisitors = (data) => {
    if (Array.isArray(data)) buildArcs(data);
  };

  {
    const tokyo = latLonToVec3(SERVER.lat, SERVER.lon, 1).normalize();
    globe.setRotationFromQuaternion(
      new THREE.Quaternion().setFromUnitVectors(tokyo, new THREE.Vector3(0, 0, 1))
    );
  }

  buildArcs(MOCK_VISITORS);

  // --- Interaction: waves + atmosphere eject ---
  const raycaster = new THREE.Raycaster();
  const pointer = new THREE.Vector2();
  const waveHits = []; // { dir: Vector3, t0: number, amp: number }
  let interacting = false;
  let tEnd = null;
  let lastPointer = { x: 0, y: 0 };
  let dragSpeed = 0;

  function spawnWave(worldPoint, amp = 1) {
    const dir = worldPoint.clone().normalize();
    // transform to globe-local
    const inv = new THREE.Matrix4().copy(globe.matrixWorld).invert();
    dir.applyMatrix4(inv).normalize();
    waveHits.push({ dir, t0: performance.now() * 0.001, amp });
    if (waveHits.length > 8) waveHits.shift();
  }

  function pointerToNDC(e) {
    const rect = renderer.domElement.getBoundingClientRect();
    const cx = e.clientX ?? (e.touches && e.touches[0]?.clientX) ?? 0;
    const cy = e.clientY ?? (e.touches && e.touches[0]?.clientY) ?? 0;
    pointer.x = ((cx - rect.left) / rect.width) * 2 - 1;
    pointer.y = -((cy - rect.top) / rect.height) * 2 + 1;
    return { cx, cy };
  }

  function onPointerDown(e) {
    interacting = true;
    if (tEnd) clearTimeout(tEnd);
    const { cx, cy } = pointerToNDC(e);
    lastPointer = { x: cx, y: cy };
    raycaster.setFromCamera(pointer, camera);
    const hits = raycaster.intersectObject(hitSphere);
    if (hits.length) spawnWave(hits[0].point, 1.2);
    else spawnWave(camera.getWorldDirection(new THREE.Vector3()).multiplyScalar(-1).add(camera.position), 0.7);
  }

  function onPointerMove(e) {
    if (!interacting) return;
    const { cx, cy } = pointerToNDC(e);
    const dx = cx - lastPointer.x;
    const dy = cy - lastPointer.y;
    dragSpeed = Math.min(1, Math.hypot(dx, dy) * 0.08);
    lastPointer = { x: cx, y: cy };

    // Eject atmosphere particles proportional to drag speed
    if (dragSpeed > 0.02) {
      const boost = dragSpeed * 0.55;
      for (let i = 0; i < haloN; i++) {
        if (Math.random() < 0.04 * dragSpeed) {
          haloEject[i] = Math.max(haloEject[i], boost * (0.5 + Math.random()));
        }
      }
    }

    // Occasional ripple while dragging
    if (Math.random() < 0.08 * (0.3 + dragSpeed)) {
      raycaster.setFromCamera(pointer, camera);
      const hits = raycaster.intersectObject(hitSphere);
      if (hits.length) spawnWave(hits[0].point, 0.5 + dragSpeed);
    }
  }

  function onPointerUp() {
    dragSpeed = 0;
    if (tEnd) clearTimeout(tEnd);
    tEnd = setTimeout(() => { interacting = false; }, 1200);
  }

  controls.addEventListener('start', () => { interacting = true; if (tEnd) clearTimeout(tEnd); });
  controls.addEventListener('end', onPointerUp);
  renderer.domElement.addEventListener('pointerdown', onPointerDown);
  renderer.domElement.addEventListener('pointermove', onPointerMove);
  renderer.domElement.addEventListener('pointerup', onPointerUp);
  renderer.domElement.addEventListener('pointerleave', onPointerUp);
  renderer.domElement.addEventListener('touchstart', onPointerDown, { passive: true });
  renderer.domElement.addEventListener('touchmove', onPointerMove, { passive: true });
  renderer.domElement.addEventListener('touchend', onPointerUp);

  function resize() {
    const w = Math.max(mount.clientWidth, 200);
    const h = Math.max(mount.clientHeight, 200);
    camera.aspect = w / h;
    camera.updateProjectionMatrix();
    renderer.setPixelRatio(Math.min(window.devicePixelRatio || 1, 2));
    renderer.setSize(w, h, false);
  }
  resize();
  requestAnimationFrame(resize);
  window.addEventListener('resize', resize);
  if (typeof ResizeObserver !== 'undefined') new ResizeObserver(resize).observe(mount);

  const reduce = matchMedia('(prefers-reduced-motion: reduce)').matches;
  const clock = new THREE.Clock();

  const _v = new THREE.Vector3();
  const _n = new THREE.Vector3();
  const _t1 = new THREE.Vector3();
  const _t2 = new THREE.Vector3();
  const _wave = new THREE.Vector3();

  function waveDisplacement(nx, ny, nz, now) {
    let d = 0;
    for (let w = 0; w < waveHits.length; w++) {
      const hit = waveHits[w];
      const age = now - hit.t0;
      if (age > 1.6) continue;
      const dot = nx * hit.dir.x + ny * hit.dir.y + nz * hit.dir.z;
      // angular distance on sphere
      const ang = Math.acos(Math.max(-1, Math.min(1, dot)));
      const waveR = age * 2.2; // expanding ring
      const ring = Math.exp(-Math.pow((ang - waveR) * 4.5, 2));
      const decay = Math.exp(-age * 1.4);
      d += ring * decay * hit.amp * 0.22;
    }
    return d;
  }

  // prune old waves
  function pruneWaves(now) {
    for (let i = waveHits.length - 1; i >= 0; i--) {
      if (now - waveHits[i].t0 > 1.8) waveHits.splice(i, 1);
    }
  }

  function animate() {
    requestAnimationFrame(animate);
    const dt = Math.min(clock.getDelta(), 0.05);
    const t = clock.elapsedTime;
    const now = performance.now() * 0.001;

    if (!interacting && !reduce) globe.rotation.y += AUTO_ROTATE * dt;

    if (!reduce) {
      pruneWaves(now);

      for (let i = 0; i < landCount; i++) {
        const i3 = i * 3;
        _v.set(landBase[i3], landBase[i3 + 1], landBase[i3 + 2]);
        const len = _v.length() || 1;
        _n.copy(_v).multiplyScalar(1 / len);
        _t1.set(-_n.z, 0, _n.x);
        if (_t1.lengthSq() < 1e-6) _t1.set(1, 0, 0);
        _t1.normalize();
        _t2.crossVectors(_n, _t1);

        const ph = landPhase[i];
        const sp = landSpeed[i];

        // Base swarm
        const breathe = 1 + 0.1 * Math.sin(t * sp + ph) + 0.06 * Math.sin(t * sp * 0.37 + ph * 2.1);
        const d1 = 0.065 * Math.sin(t * sp * 0.7 + ph * 1.3);
        const d2 = 0.065 * Math.cos(t * sp * 0.9 + ph * 0.8);

        // Touch waves — radial push along surface normal
        const wave = waveDisplacement(_n.x, _n.y, _n.z, now);

        landPos[i3]     = (_n.x * len * (breathe + wave)) + _t1.x * d1 + _t2.x * d2;
        landPos[i3 + 1] = (_n.y * len * (breathe + wave)) + _t1.y * d1 + _t2.y * d2;
        landPos[i3 + 2] = (_n.z * len * (breathe + wave)) + _t1.z * d1 + _t2.z * d2;

        const tw = 0.5 + 0.5 * (0.5 + 0.5 * Math.sin(t * sp * 1.4 + ph));
        const bright = 1 + wave * 2.5;
        landCol[i3]     = Math.min(1, land.colors[i3] * tw * bright);
        landCol[i3 + 1] = Math.min(1, land.colors[i3 + 1] * tw * bright);
        landCol[i3 + 2] = Math.min(1, land.colors[i3 + 2] * tw * bright);
      }
      landPts.geometry.attributes.position.needsUpdate = true;
      landPts.geometry.attributes.color.needsUpdate = true;
      landPts.material.size = 0.014 + 0.01 * (0.5 + 0.5 * Math.sin(t * 1.4));

      // Atmosphere: swarm + eject impulse + mild wave
      for (let i = 0; i < haloN; i++) {
        const i3 = i * 3;
        const ph = haloPhase[i];
        const sp = haloSpeed[i];
        const ang = t * sp * 0.35 + ph;

        // decay eject
        haloEject[i] *= Math.exp(-dt * 1.8);

        const eject = haloEject[i];
        const r = haloRadius[i] * (1 + 0.18 * Math.sin(t * sp + ph) + 0.1 * Math.sin(t * sp * 0.5 + ph * 1.7) + eject * 1.4);
        const x0 = haloBase[i3], y0 = haloBase[i3 + 1], z0 = haloBase[i3 + 2];
        const cos = Math.cos(ang * 0.15), sin = Math.sin(ang * 0.15);
        let x = x0 * cos - z0 * sin;
        let z = x0 * sin + z0 * cos;
        let y = y0 + 0.14 * Math.sin(t * sp * 0.8 + ph);
        const scale = r / (Math.hypot(x, y, z) || 1);
        haloPos[i3] = x * scale;
        haloPos[i3 + 1] = y * scale;
        haloPos[i3 + 2] = z * scale;
      }
      halo.geometry.attributes.position.needsUpdate = true;
      halo.rotation.y += dt * 0.09;
      halo.rotation.x += dt * 0.025;
    }

    const s = 0.85 + 0.2 * Math.sin(t * 3);
    beacon.scale.setScalar(s);
    beaconMat.opacity = 0.75 + 0.25 * Math.sin(t * 3);

    for (const p of pulses) {
      p.t += p.speed * dt;
      if (p.t > 1) p.t = 0;
      p.mesh.position.copy(p.curve.getPoint(p.t));
      p.mesh.scale.setScalar(0.6 + 0.6 * Math.sin(p.t * Math.PI));
    }
    for (let i = 0; i < pings.length; i++) {
      pings[i].material.opacity = 0.5 + 0.45 * (0.5 + 0.5 * Math.sin(t * 2 + i));
    }

    controls.update();
    renderer.render(scene, camera);
  }
  animate();
}
