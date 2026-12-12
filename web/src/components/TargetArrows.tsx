import React, { useEffect, useState } from 'react';
import { Arrow, ArrowSource, Target } from '../protocol';

interface TargetArrowsProps {
  arrows: Arrow[];
  version: number;
}

interface LineCoords {
  key: string;
  x1: number;
  y1: number;
  x2: number;
  y2: number;
  isStack: boolean;
}

function sourceSelector(source: ArrowSource): string {
  return source[0] === 'Stack_item' ? `stack:${source[1]}` : `obj:${source[1]}`;
}

function targetSelector(target: Target): string {
  return target[0] === 'Object' ? `obj:${target[1]}` : `player:${target[1]}`;
}

export const TargetArrows: React.FC<TargetArrowsProps> = ({ arrows, version }) => {
  const [lines, setLines] = useState<LineCoords[]>([]);

  useEffect(() => {
    const compute = () => {
      const next: LineCoords[] = [];
      for (const arrow of arrows) {
        const sKey = sourceSelector(arrow.source);
        const tKey = targetSelector(arrow.target);
        const sEl = document.querySelector(`[data-arrow-anchor="${sKey}"]`);
        const tEl = document.querySelector(`[data-arrow-anchor="${tKey}"]`);
        if (!sEl || !tEl) continue;
        const sr = sEl.getBoundingClientRect();
        const tr = tEl.getBoundingClientRect();
        next.push({
          key: `${sKey}->${tKey}`,
          x1: sr.left + sr.width / 2,
          y1: sr.top + sr.height / 2,
          x2: tr.left + tr.width / 2,
          y2: tr.top + tr.height / 2,
          isStack: arrow.source[0] === 'Stack_item',
        });
      }
      setLines(next);
    };
    const raf = requestAnimationFrame(compute);
    window.addEventListener('resize', compute);
    return () => {
      cancelAnimationFrame(raf);
      window.removeEventListener('resize', compute);
    };
  }, [arrows, version]);

  if (lines.length === 0) return null;

  return (
    <svg className="arrows-svg">
      <defs>
        <marker id="arrowhead-stack" markerWidth="10" markerHeight="7" refX="9" refY="3.5" orient="auto">
          <polygon points="0 0, 10 3.5, 0 7" fill="#c084fc" />
        </marker>
        <marker id="arrowhead-attack" markerWidth="10" markerHeight="7" refX="9" refY="3.5" orient="auto">
          <polygon points="0 0, 10 3.5, 0 7" fill="#f97316" />
        </marker>
      </defs>
      {lines.map((l) => {
        const mx = (l.x1 + l.x2) / 2;
        const my = (l.y1 + l.y2) / 2 - 42;
        const d = `M ${l.x1} ${l.y1} Q ${mx} ${my} ${l.x2} ${l.y2}`;
        return (
          <path
            key={l.key}
            d={d}
            fill="none"
            stroke={l.isStack ? '#c084fc' : '#f97316'}
            strokeWidth={3}
            strokeOpacity={0.85}
            markerEnd={l.isStack ? 'url(#arrowhead-stack)' : 'url(#arrowhead-attack)'}
          />
        );
      })}
    </svg>
  );
};
