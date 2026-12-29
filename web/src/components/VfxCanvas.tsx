import React, { useEffect, useRef } from 'react';
import { Arrow, ArrowSource, TableEvent, Target } from '../protocol';
import { AtelierTheme, tableStore } from '../store/tableStore';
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
  if (target[0] === 'Stack_item') return `stack:${target[1]}`;
  return target[0] === 'Object' ? `obj:${target[1]}` : `player:${target[1]}`;
}

function indexArrowAnchors() {
  const anchors = new Map<string, Element>();
  for (const el of document.querySelectorAll('[data-arrow-anchor]')) {
    // Match [attr~=token]: split on ASCII whitespace and keep the first DOM match.
    for (const token of el.getAttribute('data-arrow-anchor')!.split(/[\t\n\f\r ]+/)) {
      if (token && !anchors.has(token)) anchors.set(token, el);
    }
  }
  return anchors;
}

// Scope both maps to one scan or event batch. Events like chat never need the index.
function createAnchorLookup() {
  let anchors: Map<string, Element> | undefined;
  const centers = new Map<Element, { x: number; y: number } | null>();
  return (key: string) => {
    anchors ??= indexArrowAnchors();
    const el = anchors.get(`drawer:${key}`) ?? anchors.get(key);
    if (!el) return null;
    const cached = centers.get(el);
    if (cached !== undefined) return cached;
    const r = el.getBoundingClientRect();
    const point = r.width === 0 && r.height === 0
      ? null
      : { x: r.left + r.width * 0.5, y: r.top + r.height * 0.5 };
    centers.set(el, point);
    return point;
  };
}

interface VfxPalette {
  stackOuter: string;
  stackCore: string;
  stackHead: string;
  boardOuter: string;
  boardCore: string;
  boardHead: string;
  moteFill: string;
  moteStroke: string | null;
  tapWave: string;
  tapBurst: string;
  untapWave: string;
  untapBurst: string;
  castWave: string;
  castBurst: string;
  resolveWave: string;
  resolveBurst: string;
  counterWave: string;
  counterBurst: string;
  healBurst: string;
  dmgBurst: string;
  priorityWave: string;
  tokenBurst: string;
  attackWave: string;
  attackBurst: string;
  chaos: string[];
}

function getVfxPalette(theme: AtelierTheme): VfxPalette {
  if (theme === 'paper') {
    return {
      stackOuter: 'rgba(29, 86, 165, 0.24)',
      stackCore: 'rgba(29, 86, 165, 0.96)',
      stackHead: '#1d56a5',
      boardOuter: 'rgba(140, 96, 15, 0.24)',
      boardCore: 'rgba(140, 96, 15, 0.96)',
      boardHead: '#8c600f',
      moteFill: '#faf8f3',
      moteStroke: '#151514',
      tapWave: '#8c600f',
      tapBurst: '#a3741c',
      untapWave: '#167958',
      untapBurst: '#1c8c68',
      castWave: '#1d56a5',
      castBurst: '#245cad',
      resolveWave: '#8c600f',
      resolveBurst: '#a3741c',
      counterWave: '#b82b1e',
      counterBurst: '#c63729',
      healBurst: '#167958',
      dmgBurst: '#b82b1e',
      priorityWave: '#b82b1e',
      tokenBurst: '#8c600f',
      attackWave: '#b82b1e',
      attackBurst: '#8c600f',
      chaos: ['#1d56a5', '#8c600f', '#167958', '#b82b1e', '#3b3833'],
    };
  }
  return {
    stackOuter: 'rgba(79, 141, 224, 0.28)',
    stackCore: 'rgba(79, 141, 224, 0.94)',
    stackHead: '#6aa3f0',
    boardOuter: 'rgba(212, 166, 78, 0.28)',
    boardCore: 'rgba(212, 166, 78, 0.94)',
    boardHead: '#e2bc6b',
    moteFill: '#ffffff',
    moteStroke: null,
    tapWave: '#d4a64e',
    tapBurst: '#e5c16c',
    untapWave: '#4ec29b',
    untapBurst: '#7ad6b6',
    castWave: '#4f8de0',
    castBurst: '#8bb8f4',
    resolveWave: '#d4a64e',
    resolveBurst: '#edd08c',
    counterWave: '#d64536',
    counterBurst: '#eb7a6e',
    healBurst: '#4ec29b',
    dmgBurst: '#d64536',
    priorityWave: '#d64536',
    tokenBurst: '#d4a64e',
    attackWave: '#d64536',
    attackBurst: '#d4a64e',
    chaos: ['#4f8de0', '#d4a64e', '#4ec29b', '#d64536', '#c6bfb1'],
  };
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
  focusKey?: number | string | null;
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
      const anchorCenter = createAnchorLookup();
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
      const pal = getVfxPalette(tableStore.getUiSnap().theme);

      // 1. Draw luminous curved targeting beams + flowing energy motes
      for (let i = 0; i < lines.length; i++) {
        const l = lines[i];
        const dx = l.x2 - l.x1;
        const dy = l.y2 - l.y1;
        const dist = Math.hypot(dx, dy);
        const lift = Math.min(84, Math.max(30, dist * 0.18));
        const cx = (l.x1 + l.x2) * 0.5;
        const cy = (l.y1 + l.y2) * 0.5 - lift;

        const outerColor = l.isStack ? pal.stackOuter : pal.boardOuter;
        const coreColor = l.isStack ? pal.stackCore : pal.boardCore;
        const headColor = l.isStack ? pal.stackHead : pal.boardHead;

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
          ctx.fillStyle = pal.moteFill;
          ctx.fill();
          if (pal.moteStroke) {
            ctx.strokeStyle = pal.moteStroke;
            ctx.lineWidth = 1.2;
            ctx.stroke();
          }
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
      const pal = getVfxPalette(tableStore.getUiSnap().theme);
      const anchorCenter = createAnchorLookup();
      for (const ev of events) {
        const kind = ev[0];
        if (kind === 'Tapped') {
          const d = ev[1];
          const pos = d.object_id !== undefined ? anchorCenter(`obj:${d.object_id}`) : null;
          if (pos) {
            spawnShockwave(pos.x, pos.y, d.tapped ? pal.tapWave : pal.untapWave, 44);
            spawnBurst(pos.x, pos.y, d.tapped ? pal.tapBurst : pal.untapBurst, 10);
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
          spawnShockwave(pos.x, pos.y, pal.castWave, 68);
          spawnBurst(pos.x, pos.y, pal.castBurst, 20);
          if (d.seat !== mySeat) {
            sfx.cast();
          }
        } else if (kind === 'Stack_resolved') {
          const d = ev[1];
          const pos =
            anchorCenter(`stack:${d.stack_item_id}`) ??
            { x: width * 0.5, y: height * 0.44 };
          spawnShockwave(pos.x, pos.y, pal.resolveWave, 62);
          spawnBurst(pos.x, pos.y, pal.resolveBurst, 16);
          sfx.resolve();
        } else if (kind === 'Stack_countered') {
          const d = ev[1];
          const pos =
            anchorCenter(`stack:${d.stack_item_id}`) ??
            { x: width * 0.5, y: height * 0.44 };
          spawnShockwave(pos.x, pos.y, pal.counterWave, 64);
          spawnBurst(pos.x, pos.y, pal.counterBurst, 22);
          sfx.counter();
        } else if (kind === 'Life_changed') {
          const d = ev[1];
          const delta = d.delta;
          if (delta !== 0) {
            const pos = anchorCenter(`player:${d.seat}`);
            if (pos) {
              spawnBurst(pos.x, pos.y, delta > 0 ? pal.healBurst : pal.dmgBurst, 12);
            }
            sfx.lifeChange(delta);
          }
        } else if (kind === 'Priority_changed') {
          const prioSeat = ev[1].priority;
          if (mySeat !== null && prioSeat === mySeat) {
            const pos = anchorCenter(`player:${mySeat}`) ?? { x: width * 0.5, y: height * 0.46 };
            spawnShockwave(pos.x, pos.y, pal.priorityWave, 82);
            sfx.priority();
          }
        } else if (kind === 'Token_created') {
          const d = ev[1];
          const firstId = d.object_ids[0];
          const pos =
            (firstId !== undefined ? anchorCenter(`obj:${firstId}`) : null) ??
            anchorCenter(`player:${d.seat}`);
          if (pos) {
            spawnBurst(pos.x, pos.y, pal.tokenBurst, 16);
          }
        } else if (kind === 'Attackers_declared') {
          const d = ev[1];
          for (const aid of d.attacker_ids ?? []) {
            const pos = anchorCenter(`obj:${aid}`);
            if (pos) {
              spawnShockwave(pos.x, pos.y, pal.attackWave, 54);
              spawnBurst(pos.x, pos.y, pal.attackBurst, 10);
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
      const pal = getVfxPalette(tableStore.getUiSnap().theme);
      for (let i = 0; i < count; i++) {
        const rx = width * (0.15 + Math.random() * 0.7);
        const ry = height * (0.18 + Math.random() * 0.62);
        const c = pal.chaos[i % pal.chaos.length];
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
