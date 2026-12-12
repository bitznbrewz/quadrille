import React, { useEffect, useRef, useState } from 'react';
import { springEngine } from '../engine/springs';
import { tableStore, useTableUi } from '../store/tableStore';
import { getVfxActiveCounts, triggerVfxChaosBurst } from './VfxCanvas';

interface StressHudProps {
  totalObjects: number;
  onMassTap: () => void;
  onExit: () => void;
}

interface FrameStats {
  fps: number;
  p95Ms: number;
  maxMs: number;
  springs: number;
  particles: number;
}

/**
 * Unclamped live requestAnimationFrame frame-time / FPS telemetry HUD
 * for benchmarking the 6-Player × 40-Permanent (240 objects) Stress Mode.
 */
export const StressHud: React.FC<StressHudProps> = ({ totalObjects, onMassTap, onExit }) => {
  const ui = useTableUi();
  const [stats, setStats] = useState<FrameStats>({
    fps: 60,
    p95Ms: 16.6,
    maxMs: 16.6,
    springs: 0,
    particles: 0,
  });
  const [autoChaos, setAutoChaos] = useState(false);
  const autoChaosRef = useRef(false);
  autoChaosRef.current = autoChaos;

  // Real unclamped live rAF frame-time measurement
  useEffect(() => {
    let rafId = 0;
    let lastTs = performance.now();
    let sampleWindowStart = lastTs;
    const deltas: number[] = [];

    const loop = (now: number) => {
      const dt = now - lastTs;
      lastTs = now;
      if (dt > 0 && dt < 500) {
        deltas.push(dt);
      }

      if (now - sampleWindowStart >= 350 && deltas.length > 0) {
        const sorted = [...deltas].sort((a, b) => a - b);
        const avg = deltas.reduce((s, v) => s + v, 0) / deltas.length;
        const p95 = sorted[Math.min(sorted.length - 1, Math.floor(sorted.length * 0.95))];
        const max = sorted[sorted.length - 1];
        const vfx = getVfxActiveCounts();

        setStats({
          fps: Math.round(1000 / Math.max(0.5, avg)),
          p95Ms: Math.round(p95 * 10) / 10,
          maxMs: Math.round(max * 10) / 10,
          springs: springEngine.getActiveCount(),
          particles: vfx.particles,
        });

        deltas.length = 0;
        sampleWindowStart = now;
      }

      rafId = requestAnimationFrame(loop);
    };

    rafId = requestAnimationFrame(loop);
    return () => cancelAnimationFrame(rafId);
  }, []);

  useEffect(() => {
    if (!autoChaos) return;
    const id = window.setInterval(() => {
      onMassTap();
      triggerVfxChaosBurst(5);
    }, 900);
    return () => clearInterval(id);
  }, [autoChaos, onMassTap]);

  const fpsColor = stats.fps >= 55 ? '#6ee7b7' : stats.fps >= 38 ? '#fde68a' : '#fca5a5';

  return (
    <div className="stress-hud">
      <div className="stress-hud-metrics">
        <span className="stress-pill-badge">6P STRESS</span>
        <span className="stress-fps" style={{ color: fpsColor }}>
          {stats.fps} FPS
        </span>
        <span className="stress-stat">p95: {stats.p95Ms.toFixed(1)}ms</span>
        <span className="stress-stat">max: {stats.maxMs.toFixed(1)}ms</span>
        <span className="stress-stat">{totalObjects} perms</span>
        <span className="stress-stat">{stats.springs} spr</span>
        <span className="stress-stat">{stats.particles} ptcl</span>
      </div>

      <div className="stress-hud-controls">
        <button
          className={ui.autoStackIdentical ? 'active-chip' : ''}
          onClick={() => tableStore.setAutoStackIdentical(!ui.autoStackIdentical)}
          title="Toggle identical token/basic-land stacking to compare stacked vs full 240 DOM cards"
        >
          {ui.autoStackIdentical ? 'Stacked (×N)' : 'Unstacked (All 240)'}
        </button>
        <button
          onClick={() => {
            onMassTap();
            triggerVfxChaosBurst(6);
          }}
        >
          Chaos Burst
        </button>
        <button
          className={autoChaos ? 'warn' : ''}
          onClick={() => setAutoChaos((v) => !v)}
        >
          {autoChaos ? 'Stop Auto-Chaos' : 'Auto-Chaos'}
        </button>
        <button onClick={onExit}>Exit Stress</button>
      </div>
    </div>
  );
};
