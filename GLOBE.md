# How the Particle Earth Globe Works

An accessible, from-scratch guide to the interactive 3D Earth background in [`assets/globe.js`](assets/globe.js) — no WebGL, no Three.js, no 3D game engine. Just a plain HTML `<canvas>`, **29,004 tiny dots**, and high-school geometry running at 60 frames per second.

> **New to 3D math?** Every section starts with the plain-English idea before showing the formula and the exact JavaScript from `assets/globe.js`. If a word like *unit vector* or *dot product* sounds unfamiliar, jump to the [Friendly Math Glossary](#9-friendly-math-glossary) at the bottom anytime.

---

## 1. How It Works at a Glance

Your browser has a built-in flat drawing board called a **2D Canvas**. It only knows how to draw flat shapes like circles (`ctx.arc`), lines (`ctx.lineTo`), and gradients.

To make a flat canvas look like a glowing 3D planet floating in space, `assets/globe.js` plays a classic magician's trick **every animation frame**:

1. Keep a list of **29,004 3D points** (continents, oceans, clouds, atmosphere, auroras, magnetic field lines, solar wind, and 4 satellites).
2. **Animate** each point a tiny bit according to the current time `t` (breathing land, waving oceans, drifting clouds, rippling clicks, orbiting satellites).
3. **Spin** the points to match the globe's current yaw (left/right) and pitch (up/down).
4. **Flatten** each 3D point `(x, y, z)` onto a 2D pixel `(px, py)` using a one-line perspective formula — things closer to you look slightly larger and spread apart.
5. **Throw away** dots hiding on the back of the planet.
6. **Sort** the surviving dots from **farthest to closest** (the *Painter's Algorithm*) so closer dots draw cleanly on top of farther ones.
7. **Shade** each dot based on the angle between the planet's surface and a pretend Sun off to the left.

```mermaid
flowchart LR
  A["1. Build 29,004 3D points<br/>(once on page load)"] --> B["2. Advance time &amp; physics<br/>(spring, ripples, spin)"]
  B --> C["3. Animate &amp; rotate<br/>each layer in 3D"]
  C --> D["4. Project 3D → 2D<br/>&amp; cull hidden back side"]
  D --> E["5. Sort back-to-front<br/>(Painter's Algorithm)"]
  E --> F["6. Compute Sun lighting<br/>&amp; draw circles / beams"]
  F -->|next frame| B
```

### Exact Particle Budget

All counts below come directly from the generator loops in `assets/globe.js`:

| Layer | Particles | Purpose |
|---|---:|---|
| Base surface pass (`TOTAL_SURFACE = 11500`) | 11,500 | 3,418 land + 8,082 sea dots |
| Extra land pass (`TOTAL_LAND_EXTRA = 14000`) | 4,157 | Tightens dot spacing on continents only |
| Extra sea pass (`TOTAL_SEA_EXTRA = 11500`) | 8,097 | Roughly doubles ocean density |
| Clouds (`TOTAL_CLOUDS = 360` candidates) | 222 | Kept where trig "noise" is above `-0.25` |
| Drifting atmosphere (`TOTAL_ATMO`) | 520 | Independent wind-blown outer shell |
| Polar auroras (`2 poles × (130 + 90) cols × 9 rows`) | 3,960 | Multi-ribbon northern & southern lights |
| Dipole magnetic field (`2 L-shells × 10 × 26`, filtered) | 260 | Arching field lines outside `r = 1.02` |
| Solar wind (`TOTAL_SOLAR_WIND`) | 200 | Particles curving around Earth's bow shock |
| 4 orbiting satellites (`4 × (5 bus + 16 panel + 1 beacon)`) | 88 | Plus `4 × 36 = 144` continuous trail-beam segments |
| **Total particles** | **29,004** | Every dot is a single `ctx.arc()` call |

---

## 2. Canvas Setup & 3D Coordinate System

### Crisp pixels on Retina / HiDPI screens (`syncCanvasSize`)

A modern phone or laptop packs 2 or 3 physical pixels into every CSS pixel. If you draw onto a `1280×900` canvas on a Retina screen, it looks slightly blurry. `syncCanvasSize()` multiplies the canvas buffer by `devicePixelRatio` (capped at `2` to keep performance snappy):

```js
var dpr = Math.min(window.devicePixelRatio || 1, 2);
W = Math.round(rect.width * dpr);
H = Math.round(rect.height * dpr);
canvas.width = W;
canvas.height = H;

if (rect.width < 1024) {
  CX = W * 0.5;                       // centered on mobile/tablet
  R = Math.min(W * 0.34, H * 0.19, 148 * dpr);
  CY = Math.round(64 * dpr + R * 1.24); // clears header & leaves room for both auroras
} else {
  CX = W * 0.66;                      // shifted right on desktop so hero text stays clear
  CY = H * 0.46;
  R = Math.min(W, H) * 0.36;
}
```

### Our 3D "Unit Sphere" Coordinates

Instead of working in pixels right away, the globe lives inside an imaginary sphere of **radius `1`**:

- **`x`** goes **left to right** (`-1` = left edge, `+1` = right edge).
- **`y`** goes **top to bottom** (`-1` = **North Pole**, `+1` = **South Pole** — matching how HTML `<canvas>` puts `y = 0` at the top!).
- **`z`** goes **away from / toward your eyes** (`-1` = back of the Earth, `+1` = front facing you).

Because every surface dot sits at distance `1` from the center `(0, 0, 0)`:

$$x^2 + y^2 + z^2 = 1$$

At draw time, we just scale those tiny numbers by the pixel radius `R` and shift them to the globe's center `(CX, CY)`.

---

## 3. Evenly Spacing Dots on a Sphere (Fibonacci Sphere)

### The problem with latitude/longitude grids

If you put dots at every 10° of latitude and every 10° of longitude, they look great near the equator — but they **bunch up into a messy polka-dot blob at the North and South Poles**.

### The nature-inspired fix: the Golden Angle

Sunflowers pack seeds evenly on a spiral by turning each new seed by the **Golden Angle**:

$$\varphi = \pi\left(3 - \sqrt{5}\right) \approx 2.399963\text{ radians} \approx 137.508^\circ$$

Why that exact angle? Because it is the "most irrational" fraction of a circle — turning by it never lines up into ugly vertical spokes or stripes.

To wrap that spiral around a 3D sphere of radius `1`:

1. Space `y` evenly from `+1` (South Pole) to `-1` (North Pole).
2. At any height `y`, the horizontal slice through the sphere is a circle of radius:
   $$r(y) = \sqrt{1 - y^2}$$
3. Advance the angle around that circle by the Golden Angle for every dot `i`:
   $$\theta_i = i \cdot \varphi$$
4. Place the dot on that slice:
   $$x_i = r(y)\cos(\theta_i), \qquad z_i = r(y)\sin(\theta_i)$$

That matches lines 93–98 of `assets/globe.js` almost word for word:

```js
var goldenAngle = Math.PI * (3 - Math.sqrt(5));

for (var i = 0; i < TOTAL_SURFACE; i++) {
  var y = 1 - (i / (TOTAL_SURFACE - 1)) * 2;        // +1 down to -1
  var radAtY = Math.sqrt(Math.max(0, 1 - y * y));   // slice radius at height y
  var theta = goldenAngle * i;                      // turn by ~137.5° each step
  var x = Math.cos(theta) * radAtY;
  var z = Math.sin(theta) * radAtY;
}
```

### Three interleaved passes

To make coastlines crisper and oceans lush without adding weird grid patterns, `assets/globe.js` runs **three offset Fibonacci spirals**:

1. **Base pass** (`TOTAL_SURFACE = 11500`): covers both land and sea.
2. **Extra land pass** (`TOTAL_LAND_EXTRA = 14000`, offset `le + 0.37` and `+ 1.1 rad`): keeps only points that fall on continents (`baseSize: 1.38`).
3. **Extra sea pass** (`TOTAL_SEA_EXTRA = 11500`, offset `se + 0.61` and `+ 2.3 rad`): keeps only points that fall in oceans (`baseSize: 1.02`).

Because each pass shifts both `y` (by `+0.5`) and `theta` (by a phase offset), the new dots slip neatly *between* the old dots instead of landing on top of them.

---

## 4. Land vs. Ocean (Point-in-Polygon Ray Casting)

There is no world-map image file loaded anywhere! Instead, the Earth's continents are stored directly in `assets/globe.js` as **17 hand-coded polygons** (`CONTINENT_POLYS`) — lists of `[latitude°, longitude°]` corners covering North America, Greenland, South America, Africa, Madagascar, Europe & Eurasia, Great Britain, Ireland, Japan (Hokkaido & Honshu/Shikoku/Kyushu), Taiwan, the Philippines, Sumatra/Java, Borneo, New Guinea, Australia, and New Zealand.

### Step A: Convert a 3D dot to latitude & longitude

Given a surface dot `(x, y, z)` (with `-y` pointing north and `+z` facing `lon = 0°`):

$$\text{lat} = \arcsin(\text{clamp}(-y, -1, 1)), \qquad \text{lon} = \operatorname{atan2}(x, z)$$

```js
var lat = Math.asin(clamp(-y, -1, 1));
var lon = Math.atan2(x, z);
```

- `arcsin(-y)` turns vertical height into latitude (`-π/2` South Pole to `+π/2` North Pole).
- `atan2(x, z)` turns the horizontal `(x, z)` position into compass longitude (`-π` to `+π`), putting east on the right.

Antarctica doesn't even need a polygon — any point south of a gently wavy `-70°` line counts as land:

```js
if (latDeg < -70 + 2.5 * Math.sin(lonRad * 3.0)) return true;
```

### Step B: Is this dot inside a continent? (Ray Casting)

Imagine standing on the map at `(latDeg, lonDeg)` and shining a laser beam straight to the **right** (increasing longitude):

- If the beam crosses the continent's border an **odd** number of times (`1, 3, 5...`), you started **inside** the continent!
- If it crosses an **even** number of times (`0, 2, 4...`), you started **outside** (in the ocean).

Every time an edge between corners `(x_j, y_j)` and `(x_i, y_i)` straddles the point's latitude `latDeg`, we compute where that edge crosses `latDeg` using straight-line interpolation:

$$x_{\text{cross}} = x_i + \frac{(x_j - x_i)(\text{latDeg} - y_i)}{y_j - y_i}$$

If `lonDeg < x_cross`, the crossing is to our right, so we flip `inside = !inside`:

```js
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
```

> That `|| 1e-6` guard prevents dividing by zero if a polygon edge happens to be perfectly horizontal (`yj === yi`).

---

## 5. The 7 Layered Systems

Once every dot knows what kind of thing it is, each layer animates with its own personality inside `renderFrame()`.

### 5.1 Continents & Oceans

- **Continents** stay grounded and solid, with a barely perceptible radial "tectonic breathing" along the outward normal ($\pm 0.0018$ radius):
  ```js
  var lBreath = Math.sin(t * 0.65 + p.phase) * 0.0018;
  wx = tx + (tx / lLen) * lBreath;
  wy = ty + (ty / lLen) * lBreath;
  wz = tz + (tz / lLen) * lBreath;
  ```
- **Oceans** gently sway in all three directions using out-of-phase sine and cosine waves (`swarmAmp = 0.0045 + impulse * 0.014`). Clicking the globe boosts `impulse` to `0.85` so the sea visibly shimmers, then fades back down with exponential decay (`impulse *= Math.pow(0.18, dt)`).

### 5.2 Clouds (`TOTAL_CLOUDS = 360` candidates → 222 dots)

Clouds float on a shell just above the surface (`r = 1.02` to `1.027`). Instead of a texture map, we clump them into organic-looking weather bands with a simple two-wave trig formula:

```js
var cloudNoise = Math.sin(cLat * 4.5 + cLon * 3.0) + Math.cos(cLat * 7.0 - cLon * 5.0);
if (cloudNoise < -0.25) continue; // clear sky here!
```

They sway much more loosely than the ocean (`swarmAmp = 0.026`).

### 5.3 Drifting Atmosphere (`TOTAL_ATMO = 520`)

The atmosphere sits higher (`r = 1.048` to `1.059`) and **ignores the globe's spin**. Each particle keeps its own starting `(aLat, aLon)` and personal wind direction `driftAng` (stepped by `137.5°` so winds spread evenly around the compass):

```js
var dLon = p.aLon + t * p.driftVx;
var dLat = clamp(p.aLat + Math.sin(t * p.driftVy + p.phase) * 0.28, -1.42, 1.42);
var dCosLat = Math.cos(dLat);
tx = Math.sin(dLon) * dCosLat * p.aShell;
ty = -Math.sin(dLat) * p.aShell;
tz = Math.cos(dLon) * dCosLat * p.aShell;
```

Notice `dLat` is clamped to `[-1.42, 1.42]` radians (`≈ ±81°`) so particles glide smoothly around the poles without snapping upside down. *(Fun code detail: lines 484–489 also compute `atmoRot`/`atmoTilt` from an earlier orbital-halo version, though the current loop uses the wind-drift equations above.)*

### 5.4 Polar Auroras (3,960 dots)

Real auroras form glowing curtains hovering high above the polar ovals. Here we build **2 concentric ribbons** around **each pole** (`pole = -1` and `pole = +1`), with **9 altitude rows** (`altLayer` from `0` at the bottom edge to `1` at the feathered top, spanning shells `r = 1.028` up to `1.198`).

Each frame, layered sine/cosine waves ripple the silk curtain radially and vertically, swaying more near the top (`sway = 0.25 + altLayer * 1.05`):

```js
var fold = Math.sin(p.auLon * 4.0 - t * 1.35 + p.pole + p.auBand * 1.1) * 0.085 +
           Math.cos(p.auLon * 7.0 + t * 0.95 - p.auBand) * 0.042;
var lift = Math.sin(p.auLon * 3.0 + t * 1.55 + p.auBand) * 0.046;
var sway = 0.25 + p.altLayer * 1.05;
```

Three extra touches make them shimmer like real curtains:
- **Vertical ray striations**: `0.52 + 0.48 * Math.sin(auLon * 22.0 + t * 2.1 + auBand * 1.7)` creates bright vertical pillars drifting around the oval.
- **Altitude color gradient** (`altLayer` from `0 → 1`): bright emerald green → cyan-teal → violet → deep purple at the top.
- **Soft veil halo**: bright particles (`alpha > 0.40`) draw a second, wider translucent circle at `size * 2.15` behind the sharp dot.
- **Nightside boost**: `(0.76 + night * 0.44)` makes auroras shine brightest on the dark half of Earth.

### 5.5 Dipole Magnetic Field (260 dots)

In physics, a simple bar magnet (like Earth's core) produces field lines that follow the **dipole equation**:

$$r = L \cos^2(\text{lat})$$

Here $L$ (`MAG_L_SHELLS = [1.38, 1.56]`) is how far the loop bulges out at the equator (`lat = 0`, where $\cos(0) = 1$). As you approach either pole, $\cos^2(\text{lat})$ shrinks toward `0`, pulling the loop smoothly back into Earth's surface (we skip points inside `r < 1.02`).

Earth's real magnetosphere is squished on the sunlit side and stretched into a long tail on the night side by the solar wind. We simulate that with one dot product against the Sun direction $\vec{L}$:

```js
var sunAlign = (tx * Lx + ty * Ly + tz * Lz) / mLen; // +1 toward Sun, -1 away
var solarPush = -sunAlign * 0.075;
wx = tx * (1 + solarPush) - Lx * 0.04 + mWave;
```

- On the **sunward side** (`sunAlign ≈ +1`), `solarPush` is negative, compressing the loops inward.
- On the **night side** (`sunAlign ≈ -1`), `solarPush` is positive, stretching them outward.

### 5.6 Solar Wind (200 dots)

To send particles flowing *from the Sun past the globe*, we first build a flat 2D plane perpendicular to the Sun vector $\vec{L}$ using two perpendicular unit vectors $\vec{U}$ and $\vec{V}$ (an **orthonormal basis**):

1. Pick any vector perpendicular to $\vec{L}$: `(0, Lz, -Ly)`, then normalize it to get $\vec{U}$. (Check: $L_x \cdot 0 + L_y L_z + L_z (-L_y) = 0$ — guaranteed 90°!)
2. Take the **cross product** $\vec{V} = \vec{L} \times \vec{U}$ to get the third perpendicular axis.

Each solar-wind particle marches along the Sun line from `along = +2.05` (far sunward) to `-1.80` (far behind Earth) as `prog` cycles from `0` to `1`. As it passes `along = 0`, a **Gaussian bell curve** pushes it outward around Earth's bow shock:

$$\text{deflect} = \text{spread} + 0.72\,e^{-1.15 \cdot \text{along}^2}$$

```js
var prog = (p.swOffset + t * p.speed) % 1;
var along = 2.05 - prog * 3.85;
var deflect = p.swSpread + 0.72 * Math.exp(-along * along * 1.15);
var angSw = p.swAngle + t * 0.14;
wx = Lx * along + (Ux * Math.cos(angSw) + Vx * Math.sin(angSw)) * deflect;
```

It fades smoothly in and out at both ends of its trip using `windFade = Math.sin(prog * Math.PI)`.

### 5.7 Four Orbiting Satellites & Trail Beams (88 dots + 144 beam segments)

Each of the 4 satellites orbits in a tilted circle around Earth (`orbitR` from `1.18` to `1.30`).

**Orbit position (`getSatPos`)**: start with a flat horizontal circle of radius `orbitR`, then tilt it by two inclination angles (`incX` and `incZ`):

```js
function getSatPos(sat, ang) {
  var x0 = Math.cos(ang) * sat.orbitR;
  var z0 = Math.sin(ang) * sat.orbitR;
  var y1 = -z0 * Math.sin(sat.incX);
  var z1 =  z0 * Math.cos(sat.incX);
  var x2 = x0 * Math.cos(sat.incZ) - y1 * Math.sin(sat.incZ);
  var y2 = x0 * Math.sin(sat.incZ) + y1 * Math.cos(sat.incZ);
  return { x: x2, y: y2, z: z1 };
}
```

**Keeping each satellite pointed the right way**: each satellite is built out of 22 tiny dots (a 5-dot gold/silver bus, two 8-dot blue solar wings, and 1 blinking orange beacon). To orient them along the flight path without tumbling, we construct a local 3D coordinate frame:
- **Forward ($\vec{f}$)**: unit vector pointing from `sPos` toward a spot slightly ahead (`sAng ± 0.04`).
- **Radial ($\vec{r}$)**: unit vector pointing straight out from Earth's center (`sPos / |sPos|`).
- **Binormal ($\vec{b}$)**: cross product $\vec{f} \times \vec{r}$, pointing sideways along the solar array wings.

**Hiding behind Earth (back-side occlusion)**: if a satellite dot or trail segment is *behind* the globe (`z < 0`) AND inside the globe's circular silhouette (`x² + y² < 1.01`, or `1.005` for trails), we simply skip drawing it!

```js
if (wz < 0 && (wx * wx + wy * wy) < 1.01) continue;
```

**Fading dark-orange trail beams**: behind each satellite, we trace an arc of `TRAIL_ARC = 1.05` radians (~60°) sliced into `TRAIL_SEGS = 36` tiny line segments. Brightness drops sharply toward the tail with a power curve:

$$\text{intensity} = (1 - \text{frac})^{2.5}$$

Each segment draws two stroked lines with a linear gradient from head to tail: a wide soft outer halo (`rgba(217, 72, 15, ...)`) and a thin hot inner core (`rgba(251, 118, 36, ...)`).

---

## 6. 3D Rotation, Perspective Projection & Painter's Algorithm

### Spinning in 3D (Yaw then Pitch)

Every dot bound to the planet starts at its resting position `(bx, by, bz)`. First we rotate left/right around the vertical `Y` axis (**yaw** = `rotAngle`), then tilt toward/away around the horizontal `X` axis (**pitch** = `tiltAngle`):

```js
// 1. Yaw around Y
var rx = p.bx * cosR - p.bz * sinR;
var rz = p.bx * sinR + p.bz * cosR;
var ry = p.by;

// 2. Pitch around X
var ty = ry * cosT - rz * sinT;
var tz = ry * sinT + rz * cosT;
var tx = rx;
```

In matrix form, those are the standard 2D rotation formulas applied twice — first in the `(x, z)` plane, then in the `(y, z)` plane.

### Flattening 3D to 2D (Perspective Projection)

Things closer to the camera look bigger. Instead of setting up a full 4×4 projection matrix, a single fraction gives a natural, subtle telephoto perspective:

$$\text{persp} = \frac{1}{1 - 0.22\,w_z}$$

- At the **front** of the globe (`wz = +1`): `persp = 1 / 0.78 ≈ 1.28` (28% bigger).
- At the **center** (`wz = 0`): `persp = 1.00`.
- At the **back** (`wz = -1`): `persp = 1 / 1.22 ≈ 0.82` (18% smaller).

```js
var persp = 1 / (1 - wz * 0.22);
var px = CX + wx * R * persp;
var py = CY + wy * R * persp;
```

*(Note: because satellites orbit up to `r = 1.30`, `wz` stays well below `1 / 0.22 ≈ 4.55`, so the denominator never reaches zero.)*

### Back-face culling & Painter's Algorithm

We map `wz` into a friendly `depth = (wz + 1) * 0.5` (`0` = far back, `0.5` = equator edge, `1` = closest to you):
- Surface dots behind `depth < 0.12` are discarded (invisible behind the planet).
- Outer effects (atmosphere, auroras, magnetic field, solar wind) stay visible down to `depth = 0.03` so they peek dramatically around the limb.
- Everything left gets sorted from **back to front** (`a.wz - b.wz`) and drawn in order — just like a painter laying down the sky before the mountains before the trees:

```js
projected.sort(function (a, b) { return a.wz - b.wz; });
```

Dot size also responds to depth: `baseSize * (0.72 + depth * 0.52)`.

---

## 7. Fake-3D Lighting & Shading

A single fixed Sun vector sits off to the left and slightly above/forward:

```js
var Lx = -0.84, Ly = -0.26, Lz = 0.48;
// normalized so its length is exactly 1
```

Because our planet is centered at `(0, 0, 0)`, the surface **normal** $\vec{N}$ (the arrow pointing straight up out of the ground at any dot) is simply the dot's own normalized position `(wx, wy, wz) / length`.

With just $\vec{N}$ and $\vec{L}$, we compute **five optical effects**:

| Effect | Formula | What it looks like |
|---|---|---|
| **Core backing** | Linear gradient across the disk (`CX - 0.95R` to `CX + 0.92R`) | Gives the planet a solid dark body so background stars/dots don't bleed through |
| **Diffuse Sun (`ndotl`)** | $\max(0,\ \vec{N}\cdot\vec{L})$ | Brighter where ground faces the Sun directly; `0` on the night side |
| **Day/night terminator (`sunFactor`)** | Smoothstep of $(\vec{N}\cdot\vec{L} + 0.18)/0.50$: $s^2(3 - 2s)$ | Soft S-curve transition from bright daylight (`1`) to deep night (`0`) |
| **Twilight glow (`twilight`)** | $e^{-\left(\frac{\vec{N}\cdot\vec{L} + 0.04}{0.17}\right)^2}$ | Warm amber/rose scattering ring hugging the sunrise/sunset band |
| **Ocean specular glint (`spec`)** | $\max(0,\ \vec{N}\cdot\vec{H})^{24} \cdot \text{sunFactor}$ | Tight, shimmering white reflection of the Sun off the ocean (Blinn-Phong) |
| **Fresnel rim glow (`fresnel`)** | $(1 - \max(0,\ n_z))^{2.8}$ | Brighter atmospheric edge where your line of sight grazes the planet's rim |

Here $\vec{H}$ is the **halfway vector** between the Sun direction $\vec{L}$ and the viewer `(0, 0, 1)`, normalized:

```js
var Hx = Lx, Hy = Ly, Hz = Lz + 1.0;
var Hlen = Math.sqrt(Hx * Hx + Hy * Hy + Hz * Hz) || 1;
Hx /= Hlen; Hy /= Hlen; Hz /= Hlen;
```

Raising $\vec{N}\cdot\vec{H}$ to the `24`th power keeps the glint small and mirror-like: `0.95^24 = 0.29`, while `0.8^24 = 0.005`.

Each surface color simply blends its night color and day color using `night = 1 - sunFactor` and `sf = sunFactor`, then adds small doses of `twilight`, `fresnel`, `spec`, and interactive ripple/pulse glow.

---

## 8. Interactive Physics & Animations

### The animation loop & safe `dt`

Every frame, `requestAnimationFrame(tick)` measures how many seconds elapsed since the last frame (`dt`), clamped to at most `0.025s` (40fps step). Clamping ensures that if you switch browser tabs and come back 5 minutes later, the physics don't explode in one giant jump:

```js
var dt = clamp((now - lastTime) / 1000, 0, 0.025);
lastTime = now;
var elapsed = (now - startTime) * 0.001;
```

### Smooth mouse parallax (Damped Spring)

Moving your mouse anywhere across the window sets a gentle target offset (`targetX = nx * 8`, `targetY = ny * 6`). Rather than snapping stiffly to the cursor, a **Hooke's law spring-damper** pulls the globe smoothly toward the target:

$$F = -k\,(x - x_{\text{target}}) - c\,v$$

With stiffness $k = 120$ and damping $c = 20$:

```js
var fx = -120 * (spring.x - spring.targetX) - 20 * spring.vx;
var fy = -120 * (spring.y - spring.targetY) - 20 * spring.vy;
spring.vx = clamp(spring.vx + fx * dt, -200, 200);
spring.vy = clamp(spring.vy + fy * dt, -200, 200);
spring.x = clamp(spring.x + spring.vx * dt, -10, 10);
spring.y = clamp(spring.y + spring.vy * dt, -10, 10);
```

That smooth `spring.x` nudges the globe's yaw by `spring.x * 0.012` radians each frame (`spring.y` is tracked alongside it for parity).

### Clicking & hovering: Screen → 3D Sphere (`spawnRippleFromClient`)

How does the globe know whether your mouse touched **ocean** or **land**?

1. **Un-project the mouse onto the unit sphere**:
   $$s_x = \frac{\text{canvasX} - C_X}{R}, \qquad s_y = \frac{\text{canvasY} - C_Y}{R}, \qquad s_z = \sqrt{1 - s_x^2 - s_y^2}$$
   (If $s_x^2 + s_y^2 > 1.25$, the click missed the planet completely, so we return early.)
2. **Undo the globe's current tilt and spin** (apply pitch and yaw rotations in reverse order with opposite signs) to recover the original resting `(bx, by, bz)`.
3. **Convert `(bx, by, bz)` to `(lat, lon)`** and call `isEarthLand(lat, lon)`!
   - **Ocean hit** → push an expanding wave into `ripples` (up to 6 active, lives `2.2s`).
   - **Land hit** → push a soft localized swell into `landPulses` (up to 5 active, lives `1.4s`).

*(Hover ripples are throttled to one every `75ms` so moving the mouse quickly stays smooth.)*

### Spherical Ocean Ripples vs. Land Pulses

On a flat pond, ripple distance is just the Pythagorean theorem. On a **round planet**, waves travel along the curved surface — the **great-circle angular distance** between a dot's direction $\vec{u}$ and the ripple origin $\vec{o}$:

$$\alpha = \arccos(\text{clamp}(\vec{u}\cdot\vec{o},\ -1,\ 1))$$

- **Ocean ripples**: a traveling wave front (`waveFront = age * 2.1`) wrapped in a Gaussian ring envelope and exponential fade:
  ```js
  var band = ang - rp.age * 2.1;
  var env = Math.exp(-band * band * 14.0) * Math.exp(-rp.age * 1.35) * rp.strength;
  var disp = Math.sin(band * 12.0) * env * 0.052;
  ```
  Each ocean dot bobs in and out along $\vec{u}$ and lights up brighter (`rippleGlow`) as the ring passes through it.
- **Land pulses**: stay anchored where you clicked with a gentle sine swell (`0.026` max lift) and warm highlight (`landGlow`) instead of racing across the continent.

### Drag-to-Spin, Touch-to-Spin & Coasting Friction

- **Desktop pointer drag**: moving more than `3px` while holding the mouse button down enters spin-drag mode immediately (`cursor: grabbing`), updating `spinYaw` (`-dx * 0.0095`) and `spinPitch` (`-dy * 0.0075`, clamped to `±1.05 rad ≈ ±60°`) and storing momentum in `spinVelYaw` / `spinVelPitch`. A quick tap just spawns a ripple or pulse.
- **Mobile touch**: `touchstart` immediately enters spin mode (`isDraggingSpin = true`), spawns a ripple, and boosts `impulse` to `0.85`; `touchmove` rotates the globe directly (`-dx * 0.011`, `-dy * 0.0085`).
- When you let go, the globe coasts smoothly back to its gentle idle drift (`-0.14 rad/s`, roughly one full turn every **45 seconds**), bleeding off extra speed using **frame-rate-independent exponential friction**:
  ```js
  spinYaw += (-0.14 + spinVelYaw) * dt;
  spinVelYaw *= Math.pow(0.06, dt);   // keeps 6% of extra speed after 1 full second
  spinVelPitch *= Math.pow(0.06, dt);
  ```

### Accessibility (`prefers-reduced-motion`)

If a visitor enables "Reduce motion" in their OS settings, `assets/globe.js` draws a **single crisp static frame** centered on Japan (`spinYaw = 2.41`, `spinPitch = -0.25`) and skips the `requestAnimationFrame` loop and pointer animations completely.

---

## 9. Friendly Math Glossary

| Term | Plain-English Meaning |
|---|---|
| **Radian** | Angle unit used by JavaScript's `Math.sin`/`Math.cos`. A full circle is `2π` radians (`≈ 6.28`), so `1 radian ≈ 57.3°` (`57.2957795` in `isEarthLand`). |
| **Unit vector** | An arrow `(x, y, z)` scaled so its length is exactly `1`. Useful for representing pure *direction* (like "toward the Sun" or "straight out from the center"). |
| **Dot product** ($\vec{a}\cdot\vec{b}$) | Multiply matching parts and add: `ax*bx + ay*by + az*bz`. For two unit vectors, it gives `1` if they point the same way, `0` at 90°, and `-1` if opposite. |
| **Cross product** ($\vec{a}\times\vec{b}$) | Produces a brand-new arrow perpendicular to *both* `a` and `b`. Used to build the solar wind's 2D plane and keep satellite solar wings oriented sideways. |
| **Smoothstep** | $s^2(3 - 2s)$ for $s \in [0, 1]$. Turns a harsh linear ramp into a silky S-curve that starts and ends gently (zero slope at both ends). |
| **Gaussian bell curve** | $e^{-(d / w)^2}$. Tall `1` at the center (`d = 0`), fading gracefully to `0` as distance `d` grows. Used for the twilight band, bow shock, and ripple ring width. |
| **Exponential decay** | Multiplying velocity by `Math.pow(factor, dt)` each frame. Guarantees identical friction whether your screen runs at 60 Hz, 120 Hz, or 30 Hz. |
| **Spring-damper** | A virtual rubber band (`-stiffness * distance`) paired with a shock absorber (`-damping * speed`) so motion feels organic and never bounces forever. |
