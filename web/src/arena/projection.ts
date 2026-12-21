import type { CSSProperties } from 'react';

export type ArenaStyle = CSSProperties & { [key: `--${string}`]: number | string };

// One perspective transform for the cards, inlay, stone and bases of the fires.
export function camera(W: number, H: number, px: number, angle: number) {
  const a = (angle * Math.PI) / 180;
  const x0 = 0.5 * W,
    y0 = 0.455 * H,
    d = Math.max(2.24 * H, 1.84 * W);
  return { W, H, x0, y0, px, d, angle, cos: Math.cos(a), sin: Math.sin(a), k: Math.tan(a) / d };
}
export type Camera = ReturnType<typeof camera>;

export function planeStyle({ d, x0, y0, angle, sin }: Camera): ArenaStyle {
  return {
    transformOrigin: `${x0}px ${y0}px`,
    transform: `perspective(${d}px) rotateX(${angle}deg)`,
    '--unpitch': -angle + 'deg',
    '--faceHeight': 0.08 + 0.05 * sin + 'em',
  };
}

export function rowStyle(projection: Camera, land: boolean, mine: boolean, weights: number[]): ArenaStyle {
  const { W, H, x0, y0, px, d, cos, sin, k } = projection,
    phone = W <= 515,
    small = W < 630;
  // Invert the camera projection to keep the viewing lanes clear as the angle changes.
  const dx = mine ? (phone ? 0.537 : 0.531) : land ? 0.515 : 0.508;
  const dy = mine
    ? land
      ? phone
        ? 0.779
        : 0.79
      : phone
        ? 0.633
        : 0.623
    : land
      ? phone
        ? 0.137
        : 0.142
      : phone
        ? 0.263
        : 0.277;
  const X = dx * W,
    Y = dy * H;
  const s = 1 + (Y - y0) * k;
  const base0 = phone ? (land ? 4.27 : 6.18) : land ? (mine ? 4.84 : 4.64) : 7.04;
  const factor = 1 + (1 - cos) * (land ? 0.36 : mine ? 0.49 : 0.57);
  const maxH = H * (mine ? (land ? 0.118 : 0.163) : land ? 0.097 : 0.157);
  const hLimit = maxH / (1.39344 * cos * s * s * px);
  const base = Math.min(hLimit, base0 * factor);
  const margin = mine
    ? phone
      ? 0.79
      : small
        ? 0.662
        : 0.696
    : land
      ? phone
        ? 0.786
        : 0.706
      : phone
        ? 0.701
        : 0.66;
  const nearEdge = 1 / (1 - (0.5 * 1.39344 * px * base * sin * s) / d);
  const max = (W * margin) / (px * s * nearEdge);

  const n = weights.length;
  const sum = weights.reduce((a, x) => a + x, 0);
  const spacing = land ? (mine ? 1.23 : 0.99) : mine ? 0.91 : 0.86;
  const size = sum ? Math.min(base, (max - Math.max(0, n - 1) * 0.39) / sum) : base;
  const gap = n > 1 ? Math.max(0.26, Math.min(spacing, (max - sum * Math.max(size, 2.65)) / (n - 1))) : 0;
  const actual = Math.max(size, land ? 2.46 : 3.08);
  const overlap = (sum * actual + Math.max(0, n - 1) * gap - max) / Math.max(1, n - 1);
  return {
    left: x0 + (X - x0) / s,
    top: y0 + (Y - y0) / (s * cos),
    '--scaleOnTable': s,
    '--size': actual + 'em',
    '--gap': gap + 'em',
    '--lap': Math.max(0, overlap) + 'em',
  };
}

export function handStyle({ W, px }: Camera, count: number): ArenaStyle {
  const phone = W <= 515;
  const max = (W / px) * (phone ? 0.77 : 0.62);
  const size = Math.min(phone ? 7.35 : 8.22, max * (phone ? 0.265 : 0.221));
  const step = Math.min(size * 0.76, (max - size) / Math.max(count - 1, 1));
  return { '--size': size + 'em', '--step': step + 'em' };
}
export function fanStyle(i: number, count: number): ArenaStyle {
  const q = count > 1 ? (i * 2) / (count - 1) - 1 : 0;
  return { '--r': q * 10 + 'deg', '--fan': q * q * 1.14 + 'em', '--offset': q * 0.75 + 'em', zIndex: i + 1 };
}

export const coalY = 329,
  paintH = 1086;
const paintW = 1448,
  coalDX = 590,
  rimX = 51.5,
  rimY = 35.2;
const refPitch = (39 * Math.PI) / 180;
const mixStage = (a: number, b: number, f: number) => a + (b - a) * f;
export function stageShape(p: Camera) {
  const { W, H, x0, y0, d, k, sin, cos } = p;
  const unprojectY = (y: number) => (y - y0) / (cos * (1 + k * (y - y0)));
  const depth = (y: number) => 1 / (1 - (sin * y) / d);
  // Keep the lip clear of the back row while the virtual camera moves.
  const delta = Math.cos(refPitch) - cos;
  const seatY = (0.259 + delta * 0.11) * H;
  const narrow = Math.max(0, Math.min(1, (1 - W / H) / 0.5)),
    wide = Math.max(0, W / H - 1.44);
  const seatZ = unprojectY(seatY),
    seatS = depth(seatZ);
  const edge = (0.0945 + Math.max(0, 0.82 - W / H) * 0.01) * W;
  const base = (x0 - edge) / coalDX / seatS;
  // Constrain a brazier by the shorter available dimension. A wide table
  // grows between the plinths without taking height from the stone arches.
  const basinFit = Math.min(1 + narrow * 0.035, (1.42 * H) / W);
  const unit = base * basinFit;
  const basinY = (unit * rimX) / rimY;
  // Perspective-corrected knots on the table. Interpolate their world
  // depths monotonically; the bowl openings are circular in world space.
  const heights = [
    [0, unprojectY(0)],
    [99, unprojectY((0.072 + 0.038 * delta - 0.013 * narrow + 0.011 * wide) * H)],
    [coalY - 42, seatZ - 42 * basinY, basinY],
    [coalY + 43, seatZ + 43 * basinY, basinY],
    [419, seatZ + basinY * (43 + 35) + H * 0.008],
    [577, unprojectY((0.493 - delta * 0.016) * H)],
    [762, unprojectY((0.69 - delta * 0.068 + 0.057 * narrow - 0.055 * wide) * H)],
    [941, unprojectY((0.858 - delta * 0.1 + 0.025 * narrow - 0.045 * wide) * H)],
    [1051, unprojectY(Math.min(0.991, 0.971 - delta * 0.103) * H)],
    [1086, unprojectY(H)],
  ];
  const slopes = heights.slice(1).map(([v, y], i) => (y - heights[i][1]) / (v - heights[i][0]));
  heights.forEach((a, i) => {
    if (a[2] != null) return;
    const l = slopes[i - 1] ?? slopes[0],
      r = slopes[i] ?? slopes.at(-1);
    a[2] = (2 * l * r) / (l + r);
  });
  const yAt = (v: number) => {
    let i = 0;
    while (i < heights.length - 2 && v > heights[i + 1][0]) i++;
    const [v0, a, g] = heights[i],
      [v1, b, h] = heights[i + 1],
      u = (v - v0) / (v1 - v0);
    return a + (b - a) * (3 - 2 * u) * u * u + u * (1 - u) * (v1 - v0) * ((1 - u) * g - u * h);
  };
  const line = (v: number) => {
    const world = yAt(v),
      s = depth(world),
      y = y0 + world * s * cos;
    // Correct for the perspective already painted into the architecture.
    // Preserve full perspective on the two plinths. Fill the frame with
    // the outer masonry so it needn't dictate the shape of the playfield.
    const f = Math.min(1, Math.max(0, (Math.abs(v - coalY) - 69) / 158));
    const weight = f * f * (3 - 2 * f);
    const surround = mixStage(1, v < coalY ? 0.52 : 0.39, weight);
    const growth = surround * (s / seatS - 1);
    // Reserve the last 1.2% of the frame for the bevel. Beyond the
    // visible table edge the masonry continues past the view frustum.
    const fit = mixStage(basinFit, 1, weight);
    const margin = (0.488 * W) / ((coalDX + 75 * fit) * seatS * base) - 1,
      limit = margin * 0.55;
    const increase =
      growth < limit
        ? growth
        : limit + (margin - limit) * (1 - Math.exp(-(growth - limit) / (margin - limit)));
    return { world, y, s, scale: base * seatS * (1 + increase), fit };
  };
  const columns = [0, 58, 218, 1228, 1388, paintW];
  const chart = (u: number, v: number) => {
    const { y, scale, fit } = line(v);
    const left = x0 - (coalDX + 75 * fit) * scale;
    const center = x0 - (coalDX - 85 * fit) * scale;
    let x;
    if (u <= 58) x = (left * u) / 58;
    else if (u < 218) x = left + (u - 58) * scale * fit;
    else if (u < 1228) x = center + ((u - 218) * (W - 2 * center)) / 1010;
    else if (u <= 1388) x = W - left - (1388 - u) * scale * fit;
    else x = W - (left * (1448 - u)) / 60;
    return [x, y];
  };
  const rows = new Set(heights.map((a) => a[0]));
  for (let i = 0; i < paintH; i += 5) rows.add(i);
  rows.add(coalY);

  return { p, columns, knots: [...rows].sort((a, b) => a - b), chart, seatS, unit, seatY, edge };
}
export type Stage = ReturnType<typeof stageShape>;

export function inlayStyle({ W, H, x0, y0, k, cos }: Camera): CSSProperties {
  // Use a true circle on the slab. Only zoom out when a very wide view
  // would otherwise send the inlay through the back or front masonry.
  const near = 0.932 * H - y0,
    far = 0.109 * H - y0;
  const a = far / (cos * (1 + far * k)),
    b = near / (cos * (1 + near * k));
  const radius = Math.min(W * 0.397, H * 0.512, (b - a) * 0.498);
  const cy = Math.min(Math.max(0.012 * H, a + radius), b - radius);
  const half = (radius * 600) / 585;

  return { left: x0 - half, top: y0 + cy - half, width: 2 * half, height: 2 * half };
}

export function flameStyle({ p, unit, seatS, seatY, edge }: Stage, west: boolean): CSSProperties {
  const scale = unit * seatS;
  return {
    left: (west ? edge : p.W - edge) - 204 * scale,
    top: seatY - 250 * scale,
    width: 408 * scale,
    height: 400 * scale,
  };
}

// The stone is static between camera changes. Draw each horizontal slice once,
// including on devices where a dedicated WebGL context would be too expensive.
export function drawStone(
  room: HTMLCanvasElement,
  roomTexture: HTMLImageElement,
  { p, knots, columns, chart }: Stage,
) {
  const ctx = room.getContext('2d', { alpha: false });
  if (!ctx || !roomTexture.naturalWidth) return;
  const { W, H } = p;
  const density = Math.min(2, window.devicePixelRatio || 1, 2500 / W, 2000 / H);
  const w = Math.round(W * density),
    h = Math.round(H * density);
  if (room.width !== w || room.height !== h) {
    room.width = w;
    room.height = h;
  }

  const xs = room.width / p.W,
    ys = room.height / p.H;
  const rows = knots.map((v) => {
    const points = columns.map((u) => chart(u, v));
    return { y: points[0][1] * ys, v, xs: points.map((pt) => pt[0] * xs) };
  });
  let i = 0;
  for (let y = 0; y < room.height; y++) {
    while (i < rows.length - 2 && rows[i + 1].y < y + 0.5) i++;
    const a = rows[i],
      b = rows[i + 1],
      t = (y + 0.5 - a.y) / (b.y - a.y);
    const v = mixStage(a.v, b.v, t),
      h = (b.v - a.v) / (b.y - a.y);
    let x = 0;
    for (let j = 1; j < columns.length; j++) {
      const end = Math.max(x, Math.round(mixStage(a.xs[j], b.xs[j], t)));
      if (end > x)
        ctx.drawImage(
          roomTexture,
          columns[j - 1],
          Math.max(0, v - h / 2),
          columns[j] - columns[j - 1],
          h,
          x,
          y,
          end - x,
          1,
        );
      x = end;
    }
  }
}
