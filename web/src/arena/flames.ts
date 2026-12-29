import { coalY, paintH, type Stage } from './projection';

type Coal = { x: number; y: number; a: number; r: number; speed: number };
type Spark = {
  x: number;
  y: number;
  vx: number;
  vy: number;
  life: number;
  max: number;
  r: number;
  phase: number;
};

// Only the two seeded starting states are shared. All drawing resources,
// live simulation buffers and animation callbacks belong to their board.
type WarmFlame = Readonly<{
  heat: ArrayLike<number>;
  sparks: readonly Readonly<Spark>[];
  randomState: number;
  t: number;
  bright: number;
  spawn: number;
}>;
let warmed: Readonly<{ west: WarmFlame; east: WarmFlame }> | undefined;

function randomStream(seed: number) {
  function random() {
    let s = random.state;
    s ^= s << 13;
    s ^= s >>> 17;
    s ^= s << 5;
    random.state = s;
    return (s >>> 0) / 4294967296;
  }
  random.state = seed | 0;
  return random;
}

// Both braziers share a fixed-step simulation clock, but have separate fuel and wind.
export function attachFlames(
  left: HTMLCanvasElement,
  right: HTMLCanvasElement,
  roomLayout: Stage,
  enabled: boolean,
) {
  const l = left.getContext('2d'),
    r = right.getContext('2d');
  if (!l || !r || typeof Path2D === 'undefined') return null;
  const clamp = (x: number, low = 0, high = 1) => Math.min(high, Math.max(low, x));
  const lerp = (x: number, y: number, t: number) => x + (y - x) * t;
  const random = randomStream(21831);
  const field = new Float32Array(65536);
  for (let i = 0; i < field.length; i++) field[i] = random() * 2 - 1;
  function noise(x: number, y: number) {
    const u = Math.floor(x),
      v = Math.floor(y);
    x -= u;
    y -= v;
    x = x * x * (3 - 2 * x);
    y = y * y * (3 - 2 * y);
    const a = (v & 255) << 8,
      b = ((v + 1) & 255) << 8,
      h = u & 255,
      j = (u + 1) & 255;
    return lerp(lerp(field[a + h], field[a + j], x), lerp(field[b + h], field[b + j], x), y);
  }
  function buffer(w: number, h: number) {
    const c = document.createElement('canvas');
    c.width = w;
    c.height = h;
    return c.getContext('2d', { alpha: true })!;
  }
  function glow(
    c: CanvasRenderingContext2D,
    x: number,
    y: number,
    w: number,
    h: number,
    color: string,
    stops = [1, 0.52, 0.19, 0.04, 0],
  ) {
    c.save();
    c.translate(x, y);
    c.scale(w, h);
    const g = c.createRadialGradient(0, 0, 0, 0, 0, 1);
    for (let i = 0; i < stops.length; i++)
      g.addColorStop(i / (stops.length - 1), 'rgba(' + color + ',' + stops[i] + ')');
    c.fillStyle = g;
    c.fillRect(-1, -1, 2, 2);
    c.restore();
  }
  // Register the glowing coals, bronze rim and shelf highlights to the
  // same world geometry as the slate. Wind still carries sparks upward.
  function registerBowl(lay: Stage) {
    const { p, chart, seatY, edge, unit, seatS } = lay;
    const px = unit * seatS;
    const point = (u: number, v: number): [number, number] => {
      const [x, y] = chart(133 + u, coalY + v);
      return [(x - edge) / px, (y - seatY) / px];
    };
    function trim(radiusX: number, radiusY: number, from: number, to: number) {
      const path = new Path2D();
      for (let j = 0; j <= 96; j++) {
        const t = lerp(from, to, j / 96);
        const q = point(radiusX * Math.cos(t), 0.65 + radiusY * Math.sin(t));
        if (j === 0) path.moveTo(...q);
        else path.lineTo(...q);
      }
      return path;
    }
    const bed = trim(45.8, 29, 0, Math.PI * 2);
    const rim = trim(48.2, 32.6, 0.04, Math.PI - 0.05);
    const shelf = new Path2D(),
      glint = new Path2D();
    shelf.moveTo(...point(-71, 62));
    shelf.lineTo(...point(-52, -3));
    shelf.lineTo(...point(66, -3));
    shelf.lineTo(...point(46, 62));
    shelf.closePath();
    glint.moveTo(...point(-67, 58));
    glint.lineTo(...point(42, 58));
    glint.lineTo(...point(61, 1));
    const c = buffer(408, 400);
    c.translate(204, 250);
    c.globalCompositeOperation = 'lighter';
    glow(c, -8, -25, 186, 174, '227,79,13', [0.72, 0.46, 0.2, 0.054, 0]);
    glow(c, -59, -77, 127, 163, '242,103,18', [0.19, 0.12, 0.054, 0.016, 0]);
    glow(c, 51, 19, 151, 102, '239,95,10', [0.43, 0.21, 0.085, 0.02, 0]);
    glow(c, 86, 43, 102, 42, '223,87,8', [0.16, 0.1, 0.04, 0.018, 0]);
    glow(c, -4, -17, 95, 104, '252,82,5', [0.82, 0.56, 0.25, 0.063, 0]);
    glow(c, 0, 1, 63, 50, '255,144,20', [0.55, 0.34, 0.2, 0.08, 0]);
    c.save();
    c.clip(shelf);
    glow(c, 6, 9, 89, 77, '255,117,22', [0.54, 0.32, 0.26, 0.22, 0]);
    c.restore();
    c.save();
    c.strokeStyle = '#ffa648';
    c.lineJoin = 'round';
    c.lineWidth = 1.35;
    c.shadowColor = '#ff780e';
    c.shadowBlur = 6;
    c.globalAlpha = 0.64;
    c.stroke(glint);
    c.restore();
    const lift = (clamp(Math.pow((0.75 * p.W) / p.H, 0.7), 0.55, 1.13) * p.H) / (paintH * px);
    return { bed, rim, point, bounce: c.canvas, lift, foot: point(0, 16.2), foreshorten: p.cos * seatS };
  }
  let bowl = registerBowl(roomLayout);
  const sparkSprite = buffer(16, 16);

  glow(sparkSprite, 8, 8, 8, 8, '255,116,19', [1, 0.72, 0.19, 0.05, 0]);
  // Low-resolution temperature transport. Height runs upwards from the fuel bed.
  const W = 124,
    H = 172,
    half = W / 2,
    dt = 1 / 42;
  const palette = new Uint8ClampedArray(1024 * 4);
  const ramp = [
    [0, 0, 0, 0, 0],
    [0.038, 112, 27, 2, 0],
    [0.118, 223, 53, 3, 54],
    [0.211, 250, 78, 3, 133],
    [0.314, 255, 93, 4, 194],
    [0.45, 255, 126, 7, 228],
    [0.54, 255, 152, 15, 243],
    [0.64, 255, 190, 37, 255],
    [0.76, 255, 216, 69, 255],
    [0.88, 255, 234, 129, 255],
    [1, 255, 250, 198, 255],
  ];
  for (let i = 0; i < 1024; i++) {
    const t = i / 1023,
      k = ramp.findIndex((p, j) => j && p[0] >= t),
      a = ramp[k - 1],
      b = ramp[k];
    for (let u = 1; u <= 4; u++) palette[i * 4 + u - 1] = lerp(a[u], b[u], (t - a[0]) / (b[0] - a[0]));
  }
  function build(c: CanvasRenderingContext2D, seed: number, mirror: number, warm?: WarmFlame) {
    const flame = buffer(W, H),
      im = flame.createImageData(W, H);
    const rng = randomStream(seed),
      coals: Coal[] = [],
      sparks: Spark[] = [],
      seedX = rng() * 131 + 9,
      seedY = rng() * 174 + 5;
    const source = new Float32Array(W);
    let heat = new Float32Array(W * H),
      next = new Float32Array(W * H),
      t = rng() * 81,
      bright = 0.96,
      spawn = 0.12;
    for (let i = 0; i < 73; i++) {
      let r = Math.sqrt(rng()),
        angle = 2 * Math.PI * rng();
      coals.push({
        x: Math.cos(angle) * r * 43.8,
        y: Math.sin(angle) * r * 27.4 + 1,
        a: rng() * 8,
        r: 1.2 + 3.4 * rng(),
        speed: 1.2 + 3 * rng(),
      });
    }
    // Recreate the seeded coals above, then resume the stream for new sparks.
    // Each board owns both heat buffers and every mutable spark.
    if (warm) {
      heat.set(warm.heat);
      for (const p of warm.sparks) sparks.push({ ...p });
      rng.state = warm.randomState;
      t = warm.t;
      bright = warm.bright;
      spawn = warm.spawn;
    }
    function snapshot(): WarmFlame {
      // The next step overwrites source and the interior of next. Borders stay zero.
      return {
        heat: heat.slice(),
        sparks: sparks.map((p) => ({ ...p })),
        randomState: rng.state,
        t,
        bright,
        spawn,
      };
    }

    function step() {
      t += dt;
      const gust = 1.3 * noise(seedX, 1.28 * t) + 0.64 * noise(seedY, t * 2.8);
      const fire = 1.02 + 0.1 * noise(seedY, t * 2.6) + 0.073 * noise(seedX, t * 7.2);
      for (let i = 0; i < W; i++) {
        const x = i - half;
        const flicker = noise(seedX + x * 0.127, t * 6.8) * 0.31 + noise(seedY + x * 0.24, t * 14) * 0.17;
        const burn =
          0.34 +
          0.85 * Math.exp((-x * x) / 124) +
          0.55 * Math.exp(-((x - 19) ** 2) / 39) +
          0.6 * Math.exp(-((x + 22) ** 2) / 34);
        source[i] = fire * (burn + flicker) * clamp((38 - Math.abs(x)) / 10);
      }
      let total = 0;
      for (let j = 1; j < H - 1; j++) {
        const y = j / H,
          b = j * W;
        const wind = 0.68 * gust + 1.25 * noise(seedX + j * 0.029, seedY + t * 3.8 - j * 0.013);
        const drift = 1.3 * noise(t * 2.6, seedY - j * 0.022),
          pos = t * 5.8 - j * 0.036,
          flow = t * 12.15 - j * 0.072;
        for (let i = 1; i < W - 1; i++) {
          const x = i - half,
            n = b + i,
            r = Math.abs(x),
            warm = heat[n];
          if (r > 47 && warm < 0.01 && j < 17) {
            next[n] = 0;
            continue;
          }
          const a = noise(seedX + i * 0.052, pos),
            broad = noise(seedY + i * 0.09, flow);
          const small = noise(seedY + i * 0.165, t * 23 - j * 0.132);
          const vy = 1.85 + 1.51 * clamp(warm) + 1.31 * (1 - r / half) + a * 0.9 + broad * 0.66;
          const vx =
            ((0.16 + y) * wind +
              (0.36 + y) * drift +
              1.19 * noise(seedY + pos * 1.32, i * 0.044) +
              1.04 * broad +
              0.57 * small) *
              (1 + 0.18 * y) -
            x * (0.014 + 0.009 * y);
          const xx = clamp(i - vx, 0.01, W - 1.01),
            yy = Math.max(0, j - vy),
            l = xx | 0,
            h = yy | 0,
            m = h * W + l,
            fx = xx - l,
            fy = yy - h;
          let fuel = lerp(lerp(heat[m], heat[m + 1], fx), lerp(heat[m + W], heat[m + W + 1], fx), fy);
          const fade = 0.024 + 0.018 * y + 0.01 * (r / half) + 0.015 * a + 0.008 * small;
          fuel = Math.max(0, fuel - fade);
          if (j < 6) fuel = Math.max(fuel, source[i] * (1 - j * 0.012));
          const value = fuel * clamp((H - j) / 14) * clamp((half - r) / 10);
          total += value;
          next[n] = value;
        }
      }
      [heat, next] = [next, heat];
      bright = lerp(bright, clamp(0.22 + total / 3380 + 0.1 * noise(seedX, t * 9), 0.59, 1.13), 0.34);
      spawn -= dt;
      if (spawn < 0) {
        const x = (rng() - 0.5) * 61;
        sparks.push({
          x,
          y: -7 - rng() * 33,
          vx: (rng() - 0.5) * 36,
          vy: -44 - rng() * 58,
          life: 0,
          max: 0.6 + rng() * 1.26,
          r: 0.46 + rng() * 1.12,
          phase: rng() * 7,
        });
        spawn = 0.062 + 0.18 * rng();
      }
      for (let i = sparks.length - 1; i >= 0; i--) {
        const p = sparks[i];
        p.life += dt;
        if (p.life >= p.max || p.y < -230) {
          sparks.splice(i, 1);
          continue;
        }
        p.vx = lerp(p.vx, Math.sin(p.phase + p.life * 5) * 28 + gust * 20, 0.085);
        p.x += p.vx * dt;
        p.y += p.vy * dt;
        p.vy *= 0.996;
      }
    }
    function draw() {
      const { bounce, bed, point, foot, foreshorten, rim, lift: yScale } = bowl;
      const a = im.data;
      for (let y = 0; y < H; y++)
        for (let i = 0; i < W; i++) {
          const j = y * W + i,
            k = ((H - 1 - y) * W + i) * 4;
          let T = heat[j];
          if (T <= 0.009) {
            a[k + 3] = 0;
            continue;
          }
          const front = Math.abs(heat[j - 1] - heat[j + 1]);
          const eddy = noise(seedX + 0.126 * i, 0.098 * y - t * 16.6);
          const rim = Math.min(0.25, front * 1.39);
          const edge = 0.06 * noise(seedY + i * 0.27, y * 0.178 - t * 26) * clamp(T * 6);
          T = clamp((T * (0.91 + 0.2 * eddy) + edge + rim) * clamp((y - 1) * 0.24 + 0.42 * eddy + 0.19));
          const p = ((T * 1023) | 0) * 4;
          a[k] = palette[p];
          a[k + 1] = palette[p + 1];
          a[k + 2] = palette[p + 2];
          a[k + 3] = palette[p + 3];
        }
      flame.putImageData(im, 0, 0);
      c.setTransform(1, 0, 0, 1, 0, 0);
      c.clearRect(0, 0, 408, 400);
      c.translate(204, 250);
      c.scale(mirror, 1);
      c.globalCompositeOperation = 'lighter';
      c.globalAlpha = clamp(bright * 0.73);
      c.drawImage(bounce, -204, -250);
      c.globalAlpha = 1;
      // Elliptical coal bed, masked just behind the front rim.
      c.save();
      c.clip(bed);
      c.fillStyle = 'rgba(255,54,9,.24)';
      c.fillRect(-58, -48, 116, 96);
      for (let e of coals) {
        const q = 0.52 + 0.46 * Math.sin(t * e.speed + e.a);
        c.fillStyle = `rgba(255,${(75 + 99 * q) | 0},8,${0.17 + 0.72 * q})`;
        c.beginPath();
        c.ellipse(...point(e.x, e.y), e.r, e.r * foreshorten, e.a * 0.11, 0, 2 * Math.PI);
        c.fill();
      }
      c.restore();
      c.save();
      c.translate(...foot);
      c.scale(1, yScale);
      glow(c, 0, -8, 39, 15, '255,120,9', [0.78, 0.55, 0.15, 0.07, 0]);
      c.globalAlpha = 0.44 * bright;
      c.filter = 'blur(8px)';
      c.drawImage(flame.canvas, -half, -H);
      c.filter = 'none';
      c.globalCompositeOperation = 'source-over';
      c.globalAlpha = 0.95;
      c.drawImage(flame.canvas, -half, -H);
      c.globalCompositeOperation = 'lighter';
      c.globalAlpha = 0.9;
      // A few small jets on the near edge mask the transition into the coals.
      for (let i = 0; i < 9; i++) {
        const x = 7.6 * (i - 4.1);
        const f = noise(seedX + 2 * i, t * 4.1);
        const h = 6 + 5.5 * f;
        const y = (3 - 8 * ((x * x) / 1100)) / yScale;
        c.beginPath();
        c.moveTo(x - 2.8, y);
        c.bezierCurveTo(x - 4, y - h * 0.7, x + 1.7, y - h * 0.56, x - 1 + f * 3, y - h * 1.75);
        c.quadraticCurveTo(x + 6, y - 0.6 * h, x + 2.2, y);
        c.closePath();
        c.fillStyle = 'rgba(255,136,24,' + (0.48 + 0.32 * f) + ')';
        c.fill();
      }
      for (const p of sparks) {
        const q = clamp(Math.min(p.life * 8, 1 - p.life / p.max) * 1.4);
        c.globalAlpha = q * 0.8;
        c.drawImage(sparkSprite.canvas, p.x - 5 * p.r, p.y - 5 * p.r, 10 * p.r, 10 * p.r);
        c.globalAlpha = q;
        c.strokeStyle = '#ffd36c';
        c.lineWidth = p.r * 1.16;
        c.lineCap = 'round';
        c.beginPath();
        c.moveTo(p.x, p.y);
        c.lineTo(p.x - p.vx * 0.015, p.y - p.vy * 0.019);
        c.stroke();
      }
      c.restore();
      c.save();
      c.globalAlpha = clamp(bright);
      c.lineWidth = 1.45;
      c.strokeStyle = 'rgba(255,145,42,.68)';
      c.shadowColor = '#ff7d23';
      c.shadowBlur = 5;
      c.stroke(rim);
      c.restore();
    }
    return { step, draw, snapshot };
  }

  const west = build(l, 294527, 1, warmed?.west),
    east = build(r, 447121, -1, warmed?.east);
  let animate = enabled,
    visible = true,
    rafID = 0,
    prev = 0,
    debt = 0;
  function active() {
    return animate && visible && !document.hidden;
  }
  function paint() {
    west.draw();
    east.draw();
  }
  function advanceFire() {
    west.step();
    east.step();
  }
  function cycle(time: number) {
    if (!active()) return;
    if (prev) debt += Math.min(0.07, (time - prev) / 1000);
    prev = time;
    if (debt >= dt) {
      while (debt >= dt) {
        advanceFire();
        debt -= dt;
      }
      paint();
    }
    rafID = requestAnimationFrame(cycle);
  }
  function start() {
    cancelAnimationFrame(rafID);
    prev = 0;
    debt = 0;
    if (active()) rafID = requestAnimationFrame(cycle);
  }

  // Build both braziers before warming them together, just as they advance
  // during animation. Warming inside build slows the first mount in WebKit.
  if (!warmed) {
    for (let i = 0; i < 56; i++) advanceFire();
    warmed = { west: west.snapshot(), east: east.snapshot() };
  }
  document.addEventListener('visibilitychange', start);
  const observer =
    typeof IntersectionObserver === 'undefined'
      ? null
      : new IntersectionObserver((entries) => {
          visible = entries[0].isIntersecting;
          start();
        });
  observer?.observe(left);
  paint();
  start();
  return {
    update(layout: Stage, run: boolean) {
      if (layout !== roomLayout) {
        roomLayout = layout;
        bowl = registerBowl(layout);
        paint();
      }
      if (animate !== run) {
        animate = run;
        start();
      }
    },
    dispose() {
      // An already queued intersection notification can still set visible.
      animate = false;
      visible = false;
      cancelAnimationFrame(rafID);
      observer?.disconnect();
      document.removeEventListener('visibilitychange', start);
    },
  };
}
