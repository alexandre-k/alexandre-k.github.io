/**
 * Hero particle Earth — robust Three.js globe with visitor arcs to Tokyo k3s.
 * Mounts into #globe-canvas. Exposes window.updateVisitors(data).
 */
import * as THREE from 'https://cdn.jsdelivr.net/npm/three@0.170.0/build/three.module.js';
import { OrbitControls } from 'https://cdn.jsdelivr.net/npm/three@0.170.0/examples/jsm/controls/OrbitControls.js';

const SERVER = { lat: 35.6762, lon: 139.6503, label: 'Tokyo k3s' };
const R = 1.0;
const AUTO_ROTATE = 0.06;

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
    mount.innerHTML = '<p style="color:#ff9e4a;font:12px system-ui;text-align:center;padding:2rem">Globe failed to load</p>';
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

function colorForLat(lat, t = Math.random()) {
  const warm = 0.4 + 0.4 * (1 - Math.abs(lat) / 90) + t * 0.2;
  const c = new THREE.Color(0xffffff);
  c.lerp(new THREE.Color(0xff9e4a), 0.35 + warm * 0.4);
  c.lerp(new THREE.Color(0xd96b27), warm * 0.2);
  return c;
}

function isLand(lat, lon) {
  if (lat > 15 && lat < 72 && lon > -170 && lon < -50) return Math.random() > 0.25;
  if (lat > -56 && lat < 12 && lon > -82 && lon < -34) return Math.random() > 0.3;
  if (lat > 35 && lat < 72 && lon > -12 && lon < 40) return Math.random() > 0.35;
  if (lat > -35 && lat < 38 && lon > -18 && lon < 52) return Math.random() > 0.45;
  if (lat > 0 && lat < 75 && lon > 40 && lon < 150) return Math.random() > 0.35;
  if (lat > -45 && lat < -10 && lon > 112 && lon < 155) return Math.random() > 0.4;
  if (lat > 24 && lat < 46 && lon > 122 && lon < 146) return Math.random() > 0.2;
  if (lat > -47 && lat < -34 && lon > 166 && lon < 179) return Math.random() > 0.5;
  if (lat > 60 && lat < 84 && lon > -60 && lon < -20) return Math.random() > 0.35;
  return false;
}

function buildLandParticles() {
  const positions = [];
  const colors = [];
  const N = 18000;
  let placed = 0;
  let attempts = 0;
  while (placed < N && attempts < N * 8) {
    attempts++;
    const lat = (Math.random() * 160) - 80;
    const lon = (Math.random() * 360) - 180;
    if (!isLand(lat, lon)) continue;
    const v = latLonToVec3(lat, lon, R * (1 + Math.random() * 0.006));
    positions.push(v.x, v.y, v.z);
    const c = colorForLat(lat);
    colors.push(c.r, c.g, c.b);
    placed++;
  }
  for (let i = 0; i < 2500; i++) {
    const lat = (Math.random() * 160) - 80;
    const lon = (Math.random() * 360) - 180;
    const v = latLonToVec3(lat, lon, R * 0.995);
    positions.push(v.x, v.y, v.z);
    colors.push(0.15, 0.18, 0.22);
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
      const n = Math.max(4, Math.floor(density * Math.sqrt(area)));
      for (let i = 0; i < n; i++) {
        const lon = minLon + Math.random() * (maxLon - minLon);
        const lat = minLat + Math.random() * (maxLat - minLat);
        if (!pointInRing(lon, lat, ring)) continue;
        const v = latLonToVec3(lat, lon, R * (1 + Math.random() * 0.005));
        positions.push(v.x, v.y, v.z);
        const c = colorForLat(lat);
        colors.push(c.r, c.g, c.b);
      }
    }

    function walk(geom) {
      if (!geom) return;
      if (geom.type === 'Polygon') sampleRing(geom.coordinates[0], 28);
      else if (geom.type === 'MultiPolygon') {
        for (const p of geom.coordinates) sampleRing(p[0], 28);
      }
    }

    for (const f of features) walk(f.geometry);
    if (positions.length / 3 < 4000) throw new Error('too few land points');
    for (let i = 0; i < 2000; i++) {
      const lat = (Math.random() * 160) - 80;
      const lon = (Math.random() * 360) - 180;
      const v = latLonToVec3(lat, lon, R * 0.995);
      positions.push(v.x, v.y, v.z);
      colors.push(0.12, 0.15, 0.2);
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
  const camera = new THREE.PerspectiveCamera(40, 1, 0.1, 50);
  camera.position.set(0, 0.2, 2.55);

  const controls = new OrbitControls(camera, renderer.domElement);
  controls.enableDamping = true;
  controls.dampingFactor = 0.08;
  controls.enablePan = false;
  controls.minDistance = 1.6;
  controls.maxDistance = 4.2;
  controls.rotateSpeed = 0.5;

  const globe = new THREE.Group();
  scene.add(globe);

  globe.add(new THREE.Mesh(
    new THREE.SphereGeometry(R * 0.97, 48, 48),
    new THREE.MeshBasicMaterial({ color: 0x07090e })
  ));

  globe.add(new THREE.Mesh(
    new THREE.SphereGeometry(R * 1.06, 48, 48),
    new THREE.MeshBasicMaterial({
      color: 0x3a6090,
      transparent: true,
      opacity: 0.18,
      side: THREE.BackSide,
      depthWrite: false,
    })
  ));

  {
    const wire = new THREE.Mesh(
      new THREE.SphereGeometry(R * 1.002, 32, 24),
      new THREE.MeshBasicMaterial({
        color: 0xff9e4a,
        wireframe: true,
        transparent: true,
        opacity: 0.12,
      })
    );
    globe.add(wire);
  }

  const land = await tryTopoLand();
  {
    const geo = new THREE.BufferGeometry();
    geo.setAttribute('position', new THREE.Float32BufferAttribute(land.positions, 3));
    geo.setAttribute('color', new THREE.Float32BufferAttribute(land.colors, 3));
    const pts = new THREE.Points(geo, new THREE.PointsMaterial({
      size: 0.022,
      vertexColors: true,
      transparent: true,
      opacity: 0.95,
      depthWrite: false,
      sizeAttenuation: true,
      blending: THREE.AdditiveBlending,
    }));
    globe.add(pts);
  }

  const halo = (() => {
    const n = 600;
    const pos = new Float32Array(n * 3);
    const col = new Float32Array(n * 3);
    for (let i = 0; i < n; i++) {
      const r = R * (1.25 + Math.random() * 0.7);
      const theta = Math.random() * Math.PI * 2;
      const phi = Math.acos(2 * Math.random() - 1);
      pos[i * 3] = r * Math.sin(phi) * Math.cos(theta);
      pos[i * 3 + 1] = r * Math.sin(phi) * Math.sin(theta);
      pos[i * 3 + 2] = r * Math.cos(phi);
      const c = new THREE.Color(0xffffff).lerp(new THREE.Color(0xff9e4a), Math.random());
      col[i * 3] = c.r; col[i * 3 + 1] = c.g; col[i * 3 + 2] = c.b;
    }
    const geo = new THREE.BufferGeometry();
    geo.setAttribute('position', new THREE.BufferAttribute(pos, 3));
    geo.setAttribute('color', new THREE.BufferAttribute(col, 3));
    const p = new THREE.Points(geo, new THREE.PointsMaterial({
      size: 0.02, vertexColors: true, transparent: true, opacity: 0.4,
      blending: THREE.AdditiveBlending, depthWrite: false,
    }));
    scene.add(p);
    return p;
  })();

  const arcsGroup = new THREE.Group();
  globe.add(arcsGroup);
  const serverPos = latLonToVec3(SERVER.lat, SERVER.lon, R);

  const beaconMat = new THREE.MeshBasicMaterial({
    color: 0xff9e4a, transparent: true, opacity: 1, depthWrite: false,
  });
  const beacon = new THREE.Mesh(new THREE.SphereGeometry(0.028, 16, 16), beaconMat);
  beacon.position.copy(serverPos.clone().multiplyScalar(1.025));
  globe.add(beacon);

  const beaconRing = new THREE.Mesh(
    new THREE.RingGeometry(0.04, 0.07, 32),
    new THREE.MeshBasicMaterial({
      color: 0xff9e4a, transparent: true, opacity: 0.55,
      side: THREE.DoubleSide, depthWrite: false,
    })
  );
  beaconRing.position.copy(beacon.position);
  beaconRing.lookAt(0, 0, 0);
  globe.add(beaconRing);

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
      color: 0xff9e4a, transparent: true, opacity: 0.45, depthWrite: false,
    });
    for (const v of visitors) {
      const from = latLonToVec3(v.lat, v.lon, R);
      const curve = arcCurve(from, serverPos, 0.2 + Math.min(0.18, (v.count || 1) * 0.006));
      arcsGroup.add(new THREE.Line(
        new THREE.BufferGeometry().setFromPoints(curve.getPoints(40)),
        lineMat.clone()
      ));
      const ping = new THREE.Mesh(
        new THREE.SphereGeometry(0.014, 8, 8),
        new THREE.MeshBasicMaterial({ color: 0xffffff, transparent: true, opacity: 0.9, depthWrite: false })
      );
      ping.position.copy(from.clone().multiplyScalar(1.02));
      arcsGroup.add(ping);
      pings.push(ping);
      const pulse = new THREE.Mesh(
        new THREE.SphereGeometry(0.016, 8, 8),
        new THREE.MeshBasicMaterial({ color: 0xffc078, transparent: true, opacity: 1, depthWrite: false })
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

  let interacting = false;
  let tEnd = null;
  controls.addEventListener('start', () => {
    interacting = true;
    if (tEnd) clearTimeout(tEnd);
  });
  controls.addEventListener('end', () => {
    if (tEnd) clearTimeout(tEnd);
    tEnd = setTimeout(() => { interacting = false; }, 1500);
  });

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

  function animate() {
    requestAnimationFrame(animate);
    const dt = Math.min(clock.getDelta(), 0.05);
    const t = clock.elapsedTime;

    if (!interacting && !reduce) globe.rotation.y += AUTO_ROTATE * dt;

    const s = 0.8 + 0.25 * Math.sin(t * 3);
    beacon.scale.setScalar(s);
    beaconMat.opacity = 0.75 + 0.25 * Math.sin(t * 3);
    beaconRing.scale.setScalar(1 + 0.3 * (0.5 + 0.5 * Math.sin(t * 2.2)));
    beaconRing.material.opacity = 0.3 + 0.3 * (0.5 + 0.5 * Math.sin(t * 2.2));

    for (const p of pulses) {
      p.t += p.speed * dt;
      if (p.t > 1) p.t = 0;
      p.mesh.position.copy(p.curve.getPoint(p.t));
      p.mesh.scale.setScalar(0.6 + 0.6 * Math.sin(p.t * Math.PI));
    }
    for (let i = 0; i < pings.length; i++) {
      pings[i].material.opacity = 0.5 + 0.45 * (0.5 + 0.5 * Math.sin(t * 2 + i));
    }
    if (!reduce) {
      halo.rotation.y += dt * 0.025;
      halo.rotation.x += dt * 0.01;
    }

    controls.update();
    renderer.render(scene, camera);
  }
  animate();
}
