/**
 * Hero particle Earth — Three.js globe with visitor arcs to Tokyo k3s.
 * Mounts into #globe-canvas. Exposes window.updateVisitors(data).
 */
import * as THREE from 'https://cdn.jsdelivr.net/npm/three@0.170.0/build/three.module.js';
import { OrbitControls } from 'https://cdn.jsdelivr.net/npm/three@0.170.0/examples/jsm/controls/OrbitControls.js';
import * as topojson from 'https://cdn.jsdelivr.net/npm/topojson-client@3.1.0/+esm';

const SERVER = { lat: 35.6762, lon: 139.6503, label: 'Tokyo k3s' };
const GLOBE_RADIUS = 1.0;
const HALO_COUNT = 700;
const AUTO_ROTATE_SPEED = 0.07;
const BG = 0x0a0b10;

const MOCK_VISITORS = [
  { lat: 37.7749, lon: -122.4194, label: 'San Francisco', count: 42 },
  { lat: 40.7128, lon: -74.0060,  label: 'New York',      count: 31 },
  { lat: 51.5074, lon: -0.1278,   label: 'London',        count: 28 },
  { lat: 48.8566, lon: 2.3522,    label: 'Paris',         count: 19 },
  { lat: -33.8688, lon: 151.2093, label: 'Sydney',        count: 15 },
  { lat: 1.3521, lon: 103.8198,   label: 'Singapore',     count: 24 },
  { lat: 22.3193, lon: 114.1694,  label: 'Hong Kong',     count: 17 },
  { lat: 19.0760, lon: 72.8777,   label: 'Mumbai',        count: 12 },
  { lat: -23.5505, lon: -46.6333, label: 'São Paulo',     count: 14 },
  { lat: 52.5200, lon: 13.4050,   label: 'Berlin',        count: 11 },
  { lat: 25.2048, lon: 55.2708,   label: 'Dubai',         count: 13 },
  { lat: 34.0522, lon: -118.2437, label: 'Los Angeles',   count: 22 },
  { lat: 41.9028, lon: 12.4964,   label: 'Rome',          count: 7  },
  { lat: 55.7558, lon: 37.6173,   label: 'Moscow',        count: 9  },
  { lat: -36.8485, lon: 174.7633, label: 'Auckland',      count: 6  },
];

const mount = document.getElementById('globe-canvas');
if (!mount) {
  console.warn('[globe] #globe-canvas not found');
} else {
  boot(mount);
}

function latLonToVec3(lat, lon, radius = GLOBE_RADIUS) {
  const phi = (90 - lat) * (Math.PI / 180);
  const theta = (lon + 180) * (Math.PI / 180);
  return new THREE.Vector3(
    -radius * Math.sin(phi) * Math.cos(theta),
     radius * Math.cos(phi),
     radius * Math.sin(phi) * Math.sin(theta)
  );
}

function arcCurve(from, to, altitude = 0.28) {
  const start = from.clone().normalize();
  const end = to.clone().normalize();
  const mid = start.clone().add(end).normalize()
    .multiplyScalar(GLOBE_RADIUS * (1 + altitude));
  return new THREE.QuadraticBezierCurve3(
    start.clone().multiplyScalar(GLOBE_RADIUS * 1.01),
    mid,
    end.clone().multiplyScalar(GLOBE_RADIUS * 1.01)
  );
}

function colorForLat(lat, t) {
  const warm = 0.35 + 0.45 * (1 - Math.abs(lat) / 90) + t * 0.2;
  const c = new THREE.Color(1, 0.72 + (1 - warm) * 0.28, 0.42 + (1 - warm) * 0.55);
  c.lerp(new THREE.Color(0xff9e4a), warm * 0.55);
  c.lerp(new THREE.Color(0xd96b27), warm * 0.15);
  return c;
}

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

function samplePolygon(coords, density, landPositions, landColors) {
  if (!coords || coords.length < 3) return;
  let minLon = Infinity, maxLon = -Infinity, minLat = Infinity, maxLat = -Infinity;
  for (const [lon, lat] of coords) {
    if (lon < minLon) minLon = lon;
    if (lon > maxLon) maxLon = lon;
    if (lat < minLat) minLat = lat;
    if (lat > maxLat) maxLat = lat;
  }
  const area = Math.max(0.01, (maxLon - minLon) * (maxLat - minLat));
  const n = Math.max(2, Math.floor(density * Math.sqrt(area)));
  for (let i = 0; i < n; i++) {
    const lon = minLon + Math.random() * (maxLon - minLon);
    const lat = minLat + Math.random() * (maxLat - minLat);
    if (!pointInRing(lon, lat, coords)) continue;
    const v = latLonToVec3(lat, lon, GLOBE_RADIUS * (1 + Math.random() * 0.004));
    landPositions.push(v.x, v.y, v.z);
    const col = colorForLat(lat, Math.random());
    landColors.push(col.r, col.g, col.b);
  }
}

function processGeometry(geom, density, landPositions, landColors) {
  if (!geom) return;
  if (geom.type === 'Polygon') samplePolygon(geom.coordinates[0], density, landPositions, landColors);
  else if (geom.type === 'MultiPolygon') {
    for (const poly of geom.coordinates) samplePolygon(poly[0], density, landPositions, landColors);
  }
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
  const camera = new THREE.PerspectiveCamera(40, 1, 0.1, 100);
  camera.position.set(0, 0.28, 2.65);

  const controls = new OrbitControls(camera, renderer.domElement);
  controls.enableDamping = true;
  controls.dampingFactor = 0.08;
  controls.enablePan = false;
  controls.minDistance = 1.7;
  controls.maxDistance = 4.5;
  controls.autoRotate = false;
  controls.rotateSpeed = 0.5;

  const globe = new THREE.Group();
  scene.add(globe);
  scene.add(new THREE.AmbientLight(0x334455, 0.4));

  globe.add(new THREE.Mesh(
    new THREE.SphereGeometry(GLOBE_RADIUS * 0.98, 40, 40),
    new THREE.MeshBasicMaterial({ color: 0x06070c, transparent: true, opacity: 0.9 })
  ));
  globe.add(new THREE.Mesh(
    new THREE.SphereGeometry(GLOBE_RADIUS * 1.045, 40, 40),
    new THREE.MeshBasicMaterial({
      color: 0x1a3048, transparent: true, opacity: 0.12,
      blending: THREE.AdditiveBlending, depthWrite: false, side: THREE.BackSide,
    })
  ));

  const landPositions = [];
  const landColors = [];
  try {
    const res = await fetch('https://cdn.jsdelivr.net/npm/world-atlas@2/land-110m.json');
    const topo = await res.json();
    const land = topojson.feature(topo, topo.objects.land);
    const features = land.type === 'FeatureCollection' ? land.features : [land];
    for (const f of features) processGeometry(f.geometry, 20, landPositions, landColors);
    if (landPositions.length / 3 < 5000) {
      for (const f of features) processGeometry(f.geometry, 14, landPositions, landColors);
    }
  } catch (e) {
    console.warn('[globe] land data fallback', e);
    for (let i = 0; i < 6000; i++) {
      const lat = (Math.random() - 0.5) * 160;
      const lon = (Math.random() - 0.5) * 360;
      const landish =
        (lat > -35 && lat < 70 && lon > -15 && lon < 45) ||
        (lat > 10 && lat < 75 && lon > 45 && lon < 150) ||
        (lat > 15 && lat < 72 && lon > -140 && lon < -50) ||
        (lat > -55 && lat < 12 && lon > -80 && lon < -35) ||
        (lat > -40 && lat < -10 && lon > 110 && lon < 155);
      if (!landish || Math.random() > 0.5) continue;
      const v = latLonToVec3(lat, lon);
      landPositions.push(v.x, v.y, v.z);
      const col = colorForLat(lat, Math.random());
      landColors.push(col.r, col.g, col.b);
    }
  }

  {
    const geo = new THREE.BufferGeometry();
    geo.setAttribute('position', new THREE.Float32BufferAttribute(landPositions, 3));
    geo.setAttribute('color', new THREE.Float32BufferAttribute(landColors, 3));
    globe.add(new THREE.Points(geo, new THREE.PointsMaterial({
      size: 0.013,
      vertexColors: true,
      transparent: true,
      opacity: 0.92,
      blending: THREE.AdditiveBlending,
      depthWrite: false,
      sizeAttenuation: true,
    })));
  }

  const halo = (() => {
    const pos = new Float32Array(HALO_COUNT * 3);
    const col = new Float32Array(HALO_COUNT * 3);
    const gold = new THREE.Color(0xff9e4a);
    const white = new THREE.Color(0xffffff);
    for (let i = 0; i < HALO_COUNT; i++) {
      const r = GLOBE_RADIUS * (1.3 + Math.random() * 0.75);
      const theta = Math.random() * Math.PI * 2;
      const phi = Math.acos(2 * Math.random() - 1);
      pos[i * 3]     = r * Math.sin(phi) * Math.cos(theta);
      pos[i * 3 + 1] = r * Math.sin(phi) * Math.sin(theta);
      pos[i * 3 + 2] = r * Math.cos(phi);
      const c = white.clone().lerp(gold, Math.random() * 0.7);
      col[i * 3] = c.r; col[i * 3 + 1] = c.g; col[i * 3 + 2] = c.b;
    }
    const geo = new THREE.BufferGeometry();
    geo.setAttribute('position', new THREE.BufferAttribute(pos, 3));
    geo.setAttribute('color', new THREE.BufferAttribute(col, 3));
    const pts = new THREE.Points(geo, new THREE.PointsMaterial({
      size: 0.016, vertexColors: true, transparent: true, opacity: 0.32,
      blending: THREE.AdditiveBlending, depthWrite: false,
    }));
    scene.add(pts);
    return pts;
  })();

  const arcsGroup = new THREE.Group();
  globe.add(arcsGroup);
  const serverPos = latLonToVec3(SERVER.lat, SERVER.lon, GLOBE_RADIUS);

  const beaconMat = new THREE.MeshBasicMaterial({
    color: 0xff9e4a, transparent: true, opacity: 1,
    blending: THREE.AdditiveBlending, depthWrite: false,
  });
  const beacon = new THREE.Mesh(new THREE.SphereGeometry(0.022, 16, 16), beaconMat);
  beacon.position.copy(serverPos.clone().multiplyScalar(1.02));
  globe.add(beacon);

  const beaconRing = new THREE.Mesh(
    new THREE.RingGeometry(0.03, 0.055, 32),
    new THREE.MeshBasicMaterial({
      color: 0xff9e4a, transparent: true, opacity: 0.55,
      blending: THREE.AdditiveBlending, depthWrite: false, side: THREE.DoubleSide,
    })
  );
  beaconRing.position.copy(beacon.position);
  beaconRing.lookAt(0, 0, 0);
  globe.add(beaconRing);

  let arcPulseDots = [];
  let visitorBeacons = [];

  function clearArcs() {
    while (arcsGroup.children.length) {
      const c = arcsGroup.children.pop();
      c.geometry?.dispose?.();
      if (c.material) {
        if (Array.isArray(c.material)) c.material.forEach(m => m.dispose());
        else c.material.dispose();
      }
    }
    arcPulseDots = [];
    visitorBeacons = [];
  }

  function buildArcs(visitors) {
    clearArcs();
    const arcMat = new THREE.LineBasicMaterial({
      color: 0xff9e4a, transparent: true, opacity: 0.35,
      blending: THREE.AdditiveBlending, depthWrite: false,
    });
    for (const v of visitors) {
      const from = latLonToVec3(v.lat, v.lon, GLOBE_RADIUS);
      const curve = arcCurve(from, serverPos, 0.22 + Math.min(0.2, (v.count || 1) * 0.008));
      const line = new THREE.Line(
        new THREE.BufferGeometry().setFromPoints(curve.getPoints(48)),
        arcMat.clone()
      );
      arcsGroup.add(line);

      const ping = new THREE.Mesh(
        new THREE.SphereGeometry(0.011 + Math.min(0.01, (v.count || 1) * 0.00035), 8, 8),
        new THREE.MeshBasicMaterial({
          color: 0xffffff, transparent: true, opacity: 0.85,
          blending: THREE.AdditiveBlending, depthWrite: false,
        })
      );
      ping.position.copy(from.clone().multiplyScalar(1.02));
      arcsGroup.add(ping);
      visitorBeacons.push(ping);

      const pulse = new THREE.Mesh(
        new THREE.SphereGeometry(0.013, 8, 8),
        new THREE.MeshBasicMaterial({
          color: 0xffc078, transparent: true, opacity: 0.95,
          blending: THREE.AdditiveBlending, depthWrite: false,
        })
      );
      arcsGroup.add(pulse);
      arcPulseDots.push({ mesh: pulse, curve, t: Math.random(), speed: 0.08 + Math.random() * 0.12 });
    }
  }

  window.updateVisitors = function updateVisitors(data) {
    if (Array.isArray(data)) buildArcs(data);
  };

  {
    const tokyo = latLonToVec3(SERVER.lat, SERVER.lon, 1).normalize();
    const q = new THREE.Quaternion().setFromUnitVectors(tokyo, new THREE.Vector3(0, 0, 1));
    globe.setRotationFromQuaternion(q);
  }

  buildArcs(MOCK_VISITORS);

  let userInteracting = false;
  let interactTimeout = null;
  const onStart = () => {
    userInteracting = true;
    if (interactTimeout) clearTimeout(interactTimeout);
  };
  const onEnd = () => {
    if (interactTimeout) clearTimeout(interactTimeout);
    interactTimeout = setTimeout(() => { userInteracting = false; }, 1600);
  };
  controls.addEventListener('start', onStart);
  controls.addEventListener('end', onEnd);

  function resize() {
    const w = mount.clientWidth || 320;
    const h = mount.clientHeight || 320;
    camera.aspect = w / h;
    camera.updateProjectionMatrix();
    renderer.setPixelRatio(Math.min(window.devicePixelRatio || 1, 2));
    renderer.setSize(w, h, false);
  }
  resize();
  window.addEventListener('resize', resize);
  if (typeof ResizeObserver !== 'undefined') {
    new ResizeObserver(resize).observe(mount);
  }

  const reduceMotion = matchMedia('(prefers-reduced-motion: reduce)').matches;
  const clock = new THREE.Clock();
  function animate() {
    requestAnimationFrame(animate);
    const dt = Math.min(clock.getDelta(), 0.05);
    const t = clock.elapsedTime;

    if (!userInteracting && !reduceMotion) {
      globe.rotation.y += AUTO_ROTATE_SPEED * dt;
    }

    const pulse = 0.75 + 0.25 * Math.sin(t * 3.2);
    beacon.scale.setScalar(pulse);
    beaconMat.opacity = 0.7 + 0.3 * Math.sin(t * 3.2);
    beaconRing.scale.setScalar(1 + 0.35 * (0.5 + 0.5 * Math.sin(t * 2.4)));
    beaconRing.material.opacity = 0.25 + 0.35 * (0.5 + 0.5 * Math.sin(t * 2.4));

    for (const p of arcPulseDots) {
      p.t += p.speed * dt;
      if (p.t > 1) p.t = 0;
      p.mesh.position.copy(p.curve.getPoint(p.t));
      p.mesh.scale.setScalar(0.7 + 0.5 * Math.sin(p.t * Math.PI));
    }
    for (let i = 0; i < visitorBeacons.length; i++) {
      visitorBeacons[i].material.opacity = 0.45 + 0.5 * (0.5 + 0.5 * Math.sin(t * 2.1 + i));
    }
    if (!reduceMotion) {
      halo.rotation.y += dt * 0.03;
      halo.rotation.x += dt * 0.01;
    }

    controls.update();
    renderer.render(scene, camera);
  }
  animate();
}
