import React, { useEffect, useRef } from 'react';
import { Arrow, ArrowSource, TableEvent, Target } from '../protocol';
import { tableStore } from '../store/tableStore';
import { sfx } from '../engine/sfx';

interface Particle {
  x: number;
  y: number;
  vx: number;
  vy: number;
  life: number;
  maxLife: number;
  r: number;
  color: string;
}

interface Shockwave {
  x: number;
  y: number;
  r: number;
  maxR: number;
  life: number;
  maxLife: number;
  color: string;
}

interface ResolvedArrow {
  x1: number;
  y1: number;
  x2: number;
  y2: number;
  isStack: boolean;
}

function sourceKey(source: ArrowSource): string {
  return source[0] === 'Stack_item' ? `stack:${source[1]}` : `obj:${source[1]}`;
}

function targetKey(target: Target): string {
  return target[0] === 'Object' ? `obj:${target[1]}` : `player:${target[1]}`;
}

function anchorCenter(key: string): { x: number; y: number } | null {
  const el =
    document.querySelector(`[data-arrow-anchor="drawer:${key}"]`) ??
    document.querySelector(`[data-arrow-anchor="${key}"]`);
  if (!el) return null;
  const r = el.getBoundingClientRect();
  if (r.width === 0 && r.height === 0) return null;
  return { x: r.left + r.width * 0.5, y: r.top + r.height * 0.5 };
}

// Imperative VFX stats & burst trigger for stress harness telemetry
let liveParticleCount = 0;
let liveShockwaveCount = 0;
let externalBurstTrigger: ((count?: number) => void) | null = null;

export function getVfxActiveCounts(): { particles: number; shockwaves: number } {
  return { particles: liveParticleCount, shockwaves: liveShockwaveCount };
}

export function triggerVfxChaosBurst(count = 4): void {
  externalBurstTrigger?.(count);
}

interface VfxCanvasProps {
  arrows: Arrow[];
  version: number;
  focusKey?: number | null;
}

/**
 * Single lightweight GPU-friendly <canvas> VFX overlay (pointer-events: none).
 * Renders luminous curved targeting beams + flowing energy motes, tap mana-ripples,
 * spell bursts, and priority pulse rings.
 *
 * Automatically stops its requestAnimationFrame loop when completely idle!
 */
export const VfxCanvas: React.FC<VfxCanvasProps> = React.memo(({ arrows, version, focusKey = null }) => {
  const canvasRef = useRef<HTMLCanvasElement | null>(null);
  const arrowsRef = useRef<Arrow[]>(arrows);
  const particlesRef = useRef<Particle[]>([]);
  const shockwavesRef = useRef<Shockwave[]>([]);
  const rafRef = useRef<number | null>(null);
  const lastTsRef = useRef<number>(0);
  const cachedLinesRef = useRef<ResolvedArrow[]>([]);
  const lastAnchorScanRef = useRef<number>(0);
  const ensureRunningRef = useRef<(() => void) | null>(null);

  arrowsRef.current = arrows;

  useEffect(() => {
    const canvas = canvasRef.current;
    if (!canvas) return;
    const ctx = canvas.getContext('2d');
    if (!ctx) return;

    let width = window.innerWidth;
    let height = window.innerHeight;
    let dpr = Math.min(window.devicePixelRatio || 1, 2);

    const resize = () => {
      width = window.innerWidth;
      height = window.innerHeight;
      dpr = Math.min(window.devicePixelRatio || 1, 2);
      canvas.width = Math.max(1, Math.round(width * dpr));
      canvas.height = Math.max(1, Math.round(height * dpr));
      ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
      lastAnchorScanRef.current = 0;
    };
    resize();

    const spawnBurst = (x: number, y: number, color: string, count = 16) => {
      const list = particlesRef.current;
      // Cap total particles to guarantee 60 FPS under extreme burst
      if (list.length > 260) {
        list.splice(0, list.length - 220);
      }
      for (let i = 0; i < count; i++) {
        const ang = (Math.PI * 2 * i) / count + (Math.random() - 0.5) * 0.5;
        const spd = 48 + Math.random() * 120;
        const maxLife = 0.36 + Math.random() * 0.34;
        list.push({
          x,
          y,
          vx: Math.cos(ang) * spd,
          vy: Math.sin(ang) * spd,
          life: maxLife,
          maxLife,
          r: 1.5 + Math.random() * 2.2,
          color,
        });
      }
      ensureRunning();
    };

    const spawnShockwave = (x: number, y: number, color: string, maxR = 54) => {
      const list = shockwavesRef.current;
      if (list.length > 40) list.shift();
      list.push({
        x,
        y,
        r: 8,
        maxR,
        life: 0.44,
        maxLife: 0.44,
        color,
      });
      ensureRunning();
    };

    const scanArrows = () => {
      const curArrows = arrowsRef.current;
      const resolved: ResolvedArrow[] = [];
      for (let i = 0; i < curArrows.length; i++) {
        const a = curArrows[i];
        const s = anchorCenter(sourceKey(a.source));
        const t = anchorCenter(targetKey(a.target));
        if (!s || !t) continue;
        resolved.push({
          x1: s.x,
          y1: s.y,
          x2: t.x,
          y2: t.y,
          isStack: a.source[0] === 'Stack_item',
        });
      }
      cachedLinesRef.current = resolved;
    };

    const stopLoop = () => {
      if (rafRef.current !== null) {
        cancelAnimationFrame(rafRef.current);
        rafRef.current = null;
      }
      liveParticleCount = 0;
      liveShockwaveCount = 0;
    };

    const tick = (now: number) => {
      if (document.hidden) {
        stopLoop();
        return;
      }

      const dt = Math.min(0.04, Math.max(0.001, (now - lastTsRef.current) / 1000));
      lastTsRef.current = now;

      // Refresh arrow anchor coordinates ~10x/sec (or on resize/version change) to stay cheap
      if (arrowsRef.current.length > 0 && now - lastAnchorScanRef.current > 100) {
        scanArrows();
        lastAnchorScanRef.current = now;
      } else if (arrowsRef.current.length === 0) {
        cachedLinesRef.current = [];
      }

      ctx.clearRect(0, 0, width, height);

      const tSec = now * 0.001;
      const lines = cachedLinesRef.current;

      // 1. Draw luminous curved targeting beams + flowing energy motes
      for (let i = 0; i < lines.length; i++) {
        const l = lines[i];
        const dx = l.x2 - l.x1;
        const dy = l.y2 - l.y1;
        const dist = Math.hypot(dx, dy);
        const lift = Math.min(84, Math.max(30, dist * 0.18));
        const cx = (l.x1 + l.x2) * 0.5;
        const cy = (l.y1 + l.y2) * 0.5 - lift;

        const outerColor = l.isStack ? 'rgba(139, 92, 246, 0.28)' : 'rgba(249, 115, 22, 0.28)';
        const coreColor = l.isStack ? 'rgba(125, 211, 252, 0.92)' : 'rgba(251, 191, 36, 0.92)';
        const headColor = l.isStack ? '#93c5fd' : '#fbbf24';

        // Outer soft bloom
        ctx.save();
        ctx.beginPath();
        ctx.moveTo(l.x1, l.y1);
        ctx.quadraticCurveTo(cx, cy, l.x2, l.y2);
        ctx.strokeStyle = outerColor;
        ctx.lineWidth = 8;
        ctx.lineCap = 'round';
        ctx.stroke();

        // Luminous core beam
        ctx.beginPath();
        ctx.moveTo(l.x1, l.y1);
        ctx.quadraticCurveTo(cx, cy, l.x2, l.y2);
        ctx.strokeStyle = coreColor;
        ctx.lineWidth = 2.4;
        ctx.stroke();

        // Flowing energy motes along quadratic curve
        const moteCount = Math.max(2, Math.min(5, Math.floor(dist / 130)));
        for (let m = 0; m < moteCount; m++) {
          const u = (tSec * 0.52 + m / moteCount) % 1;
          const inv = 1 - u;
          const mx = inv * inv * l.x1 + 2 * inv * u * cx + u * u * l.x2;
          const my = inv * inv * l.y1 + 2 * inv * u * cy + u * u * l.y2;
          ctx.beginPath();
          ctx.arc(mx, my, 3.2, 0, Math.PI * 2);
          ctx.fillStyle = '#ffffff';
          ctx.fill();
        }

        // Crisp arrowhead aligned to end tangent
        const tx = l.x2 - cx;
        const ty = l.y2 - cy;
        const ang = Math.atan2(ty, tx);
        const headLen = 11;
        ctx.beginPath();
        ctx.moveTo(l.x2, l.y2);
        ctx.lineTo(
          l.x2 - headLen * Math.cos(ang - 0.42),
          l.y2 - headLen * Math.sin(ang - 0.42),
        );
        ctx.lineTo(
          l.x2 - headLen * Math.cos(ang + 0.42),
          l.y2 - headLen * Math.sin(ang + 0.42),
        );
        ctx.closePath();
        ctx.fillStyle = headColor;
        ctx.fill();
        ctx.restore();
      }

      // 2. Shockwaves (tap mana-ripples, priority rings, combat pulses)
      const waves = shockwavesRef.current;
      for (let i = waves.length - 1; i >= 0; i--) {
        const w = waves[i];
        w.life -= dt;
        if (w.life <= 0) {
          waves.splice(i, 1);
          continue;
        }
        const prog = 1 - w.life / w.maxLife;
        const curR = w.r + (w.maxR - w.r) * (1 - (1 - prog) * (1 - prog));
        const alpha = (1 - prog) * 0.72;
        ctx.save();
        ctx.beginPath();
        ctx.arc(w.x, w.y, curR, 0, Math.PI * 2);
        ctx.strokeStyle = w.color;
        ctx.globalAlpha = alpha;
        ctx.lineWidth = 2.4 * (1 - prog * 0.5);
        ctx.stroke();
        ctx.restore();
      }

      // 3. Burst particles
      const parts = particlesRef.current;
      for (let i = parts.length - 1; i >= 0; i--) {
        const p = parts[i];
        p.life -= dt;
        if (p.life <= 0) {
          parts.splice(i, 1);
          continue;
        }
        p.vx *= Math.exp(-3.4 * dt);
        p.vy *= Math.exp(-3.4 * dt);
        p.x += p.vx * dt;
        p.y += p.vy * dt;
        const alpha = Math.max(0, p.life / p.maxLife);
        ctx.save();
        ctx.globalAlpha = alpha;
        ctx.beginPath();
        ctx.arc(p.x, p.y, p.r * (0.4 + 0.6 * alpha), 0, Math.PI * 2);
        ctx.fillStyle = p.color;
        ctx.fill();
        ctx.restore();
      }

      liveParticleCount = parts.length;
      liveShockwaveCount = waves.length;

      if (lines.length > 0 || parts.length > 0 || waves.length > 0) {
        rafRef.current = requestAnimationFrame(tick);
      } else {
        // Complete sleep at rest -> 0% CPU/GPU
        rafRef.current = null;
      }
    };

    const ensureRunning = () => {
      if (rafRef.current !== null || document.hidden) return;
      lastTsRef.current = performance.now();
      rafRef.current = requestAnimationFrame(tick);
    };
    ensureRunningRef.current = ensureRunning;

    // React to TableEvents from server or local stress simulation
    const unsubEvents = tableStore.onTableEvents((events: TableEvent[], _view, mySeat) => {
      for (const ev of events) {
        const kind = ev[0];
        if (kind === 'Tapped') {
          const d = ev[1];
          const pos = d.object_id !== undefined ? anchorCenter(`obj:${d.object_id}`) : null;
          if (pos) {
            spawnShockwave(pos.x, pos.y, d.tapped ? '#38bdf8' : '#5eead4', 44);
            spawnBurst(pos.x, pos.y, d.tapped ? '#7dd3fc' : '#6ee7b7', 10);
          }
          if (d.seat === undefined || d.seat !== mySeat) {
            sfx.tap(Boolean(d.tapped));
          }
        } else if (kind === 'Spell_cast') {
          const d = ev[1];
          const pos =
            anchorCenter(`stack:${d.stack_item_id}`) ??
            (d.object_id !== undefined && d.object_id !== null ? anchorCenter(`obj:${d.object_id}`) : null) ??
            { x: width * 0.5, y: height * 0.44 };
          spawnShockwave(pos.x, pos.y, '#c084fc', 68);
          spawnBurst(pos.x, pos.y, '#7dd3fc', 20);
          if (d.seat !== mySeat) {
            sfx.cast();
          }
        } else if (kind === 'Stack_resolved') {
          const d = ev[1];
          const pos =
            anchorCenter(`stack:${d.stack_item_id}`) ??
            { x: width * 0.5, y: height * 0.44 };
          spawnShockwave(pos.x, pos.y, '#fcd34d', 62);
          spawnBurst(pos.x, pos.y, '#fde68a', 16);
          sfx.resolve();
        } else if (kind === 'Stack_countered') {
          const d = ev[1];
          const pos =
            anchorCenter(`stack:${d.stack_item_id}`) ??
            { x: width * 0.5, y: height * 0.44 };
          spawnShockwave(pos.x, pos.y, '#f87171', 64);
          spawnBurst(pos.x, pos.y, '#fb7185', 22);
          sfx.counter();
        } else if (kind === 'Life_changed') {
          const d = ev[1];
          const delta = d.delta;
          if (delta !== 0) {
            const pos = anchorCenter(`player:${d.seat}`);
            if (pos) {
              spawnBurst(pos.x, pos.y, delta > 0 ? '#6ee7b7' : '#fb7185', 12);
            }
            sfx.lifeChange(delta);
          }
        } else if (kind === 'Priority_changed') {
          const prioSeat = ev[1].priority;
          if (mySeat !== null && prioSeat === mySeat) {
            const pos = anchorCenter(`player:${mySeat}`) ?? { x: width * 0.5, y: height * 0.46 };
            spawnShockwave(pos.x, pos.y, '#34d399', 82);
            sfx.priority();
          }
        } else if (kind === 'Token_created') {
          const d = ev[1];
          const firstId = d.object_ids[0];
          const pos =
            (firstId !== undefined ? anchorCenter(`obj:${firstId}`) : null) ??
            anchorCenter(`player:${d.seat}`);
          if (pos) {
            spawnBurst(pos.x, pos.y, '#facc15', 16);
          }
        } else if (kind === 'Attackers_declared') {
          const d = ev[1];
          for (const aid of d.attacker_ids ?? []) {
            const pos = anchorCenter(`obj:${aid}`);
            if (pos) {
              spawnShockwave(pos.x, pos.y, '#f97316', 54);
              spawnBurst(pos.x, pos.y, '#fb923c', 10);
            }
          }
          sfx.attack();
        } else if (kind === 'Arrow_added') {
          lastAnchorScanRef.current = 0;
          ensureRunning();
        } else if (kind === 'Moved') {
          const d = ev[1];
          if (d.from_zone?.[0] === 'Library' && d.to_zone?.[0] === 'Hand' && d.to_zone[1] === mySeat) {
            sfx.draw();
          }
        }
      }
    });

    externalBurstTrigger = (count = 5) => {
      for (let i = 0; i < count; i++) {
        const rx = width * (0.15 + Math.random() * 0.7);
        const ry = height * (0.18 + Math.random() * 0.62);
        const colors = ['#38bdf8', '#c084fc', '#fbbf24', '#34d399', '#fb7185'];
        const c = colors[i % colors.length];
        spawnShockwave(rx, ry, c, 70);
        spawnBurst(rx, ry, c, 24);
      }
    };

    const onVisibility = () => {
      if (
        !document.hidden &&
        (arrowsRef.current.length > 0 ||
          particlesRef.current.length > 0 ||
          shockwavesRef.current.length > 0)
      ) {
        lastAnchorScanRef.current = 0;
        ensureRunning();
      }
    };

    window.addEventListener('resize', resize);
    document.addEventListener('visibilitychange', onVisibility);

    // Kick off immediately if there are arrows present
    if (arrowsRef.current.length > 0) {
      scanArrows();
      ensureRunning();
    }

    return () => {
      ensureRunningRef.current = null;
      stopLoop();
      unsubEvents();
      externalBurstTrigger = null;
      window.removeEventListener('resize', resize);
      document.removeEventListener('visibilitychange', onVisibility);
    };
  }, []);

  // Re-scan anchors whenever arrows array, view version, or opponent focus drawer changes
  useEffect(() => {
    lastAnchorScanRef.current = 0;
    if (arrows.length > 0 && !document.hidden) {
      ensureRunningRef.current?.();
    }
  }, [arrows, version, focusKey]);

  return <canvas ref={canvasRef} className="vfx-canvas" />;
});

VfxCanvas.displayName = 'VfxCanvas';
