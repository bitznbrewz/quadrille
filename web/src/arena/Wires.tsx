import { useLayoutEffect, useRef, useState } from 'react';
import type { Camera } from './projection';

export type Wire = [from: string, to: string, tone: 'cool' | 'hot', fallback?: string];

function curve(
  start: string,
  end: string,
  color: Wire[2],
  a: DOMRect,
  b: DOMRect,
  box: DOMRect,
  projection: Camera,
) {
  const u = box.width / 730;
  function edgeShift(rect: DOMRect, top: boolean) {
    const { x0, k } = projection;
    return (rect.x + rect.width / 2 - box.x - x0) * k * rect.height * (top ? -0.45 : 0.45);
  }
  const dx = b.left + b.width / 2 - a.left - a.width / 2,
    dy = b.top + b.height / 2 - a.top - a.height / 2;
  const side = end.startsWith('seat'),
    sgn = dy > 0 ? 1 : -1,
    lateral = dx > 0 ? 1 : -1;
  const x =
    a.left -
    box.left +
    a.width * (start !== 'spell' ? 0.5 : side ? 0.06 : dx < 0 ? 0.18 : 0.82) +
    (start !== 'spell' ? edgeShift(a, sgn < 0) : 0);
  const y =
    a.top -
    box.top +
    a.height * (start !== 'spell' ? (sgn > 0 ? 0.88 : 0.07) : side ? 0.49 : sgn > 0 ? 0.88 : 0.12);
  const x2 =
    b.left - box.left + b.width * (side ? 0.95 : 0.5) + (end.startsWith('p') ? edgeShift(b, dy > 0) : 0);
  const y2 = b.top - box.top + b.height * (side ? 0.51 : dy > 0 ? -0.01 : start === 'spell' ? 1.01 : 1.08);
  const p = box.width < 515 ? 0.72 : Math.min(1.66, u);
  let cx = x + lateral * 43 * p,
    cy = y + (side ? -26 : sgn * 39) * p;
  let qx = x2 + (side ? 36 : -lateral * 22) * p,
    qy = y2 - (side ? 12 : sgn * 42) * p;
  if (start === 'spell' && !side && Math.abs(dy) < a.height * 1.62) {
    const width = x2 - x;
    cx = x + width * 0.38;
    cy = y + sgn * Math.min(46 * p, Math.abs(y2 - y) * 0.78);
    qx = x2 - width * 0.16;
    qy = y2 - sgn * Math.min(32 * p, Math.abs(y2 - y) * 0.55);
  }
  if (start !== 'spell') {
    cx = x + (side ? -18 : Math.sign(dx || 1) * 36) * p;
    cy = y + sgn * 69 * p;
    qx = x2 + (side ? 65 : Math.sign(dx || 1) * -21) * p;
    qy = y2 - (side ? 26 : sgn * 60) * p;
  }
  if (start === 'spell' && side && box.width < 516) {
    cx = x - 20 * p;
    cy = y - 31 * p;
    qx = x2 + 24 * p;
    qy = y2 - 21 * p;
  }
  const d = `M${x},${y} C ${cx},${cy} ${qx},${qy} ${x2},${y2}`;
  const angle = (Math.atan2(y2 - qy, x2 - qx) * 180) / Math.PI;
  const glow = color === 'hot' ? '#ff7139' : '#39ccff',
    ink = color === 'hot' ? '#ffe7a0' : '#c3fffc';

  return { d, angle, glow, ink, x, y, x2, y2, p };
}

// Measure the actual projected corners, including when a card turns sideways.
export function Wires({ pairs, camera }: { pairs: Wire[]; camera: Camera }) {
  const svg = useRef<SVGSVGElement>(null);
  const [lines, setLines] = useState<ReturnType<typeof curve>[]>([]);
  useLayoutEffect(() => {
    const panel = svg.current?.parentElement;
    if (!panel) return;
    const box = panel.getBoundingClientRect();
    const lines = [];
    for (const [start, end, tone, fallback] of pairs) {
      const a = panel.querySelector('#' + start);
      const b = panel.querySelector('#' + end) ?? (fallback ? panel.querySelector('#' + fallback) : null);
      if (a && b && a !== b)
        lines.push(
          curve(start, b.id, tone, a.getBoundingClientRect(), b.getBoundingClientRect(), box, camera),
        );
    }
    setLines(lines);
  }, [camera, pairs]);
  return (
    <svg ref={svg} id="curve" aria-hidden="true">
      {lines.map(({ d, angle, glow, ink, x, y, x2, y2, p }, i) => (
        <g key={i} style={{ filter: `drop-shadow(0 1px 1px #180c04) drop-shadow(0 0 ${5 * p}px ${glow})` }}>
          <path d={d} stroke={glow} strokeWidth={5 * p} />
          <path d={d} stroke={ink} strokeWidth={2 * p} />
          <path
            d={d}
            stroke="white"
            strokeDasharray="3 28"
            opacity=".83"
            className="spark"
            strokeWidth={2.5 * p}
          />
          <circle cx={x} cy={y} r={4 * p} fill={ink} stroke={glow} strokeWidth={2 * p} />
          <path
            transform={`translate(${x2} ${y2}) rotate(${angle}) scale(${p})`}
            d="M 5 0 -12 -7 -8 0 -12 7 Z"
            fill={ink}
            stroke={glow}
            strokeWidth="2"
          />
        </g>
      ))}
    </svg>
  );
}
