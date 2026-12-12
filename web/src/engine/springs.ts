/**
 * Zero-idle-CPU spring physics manager for 2.5D card transforms.
 *
 * CRITICAL PERFORMANCE INVARIANTS:
 * 1. Stops requestAnimationFrame completely when all springs are settled (0% CPU/GPU at rest).
 * 2. Applies `will-change: transform` ONLY while a spring is actively animating, then clears it to `auto`.
 * 3. Writes ONLY GPU-composited `transform` (never layout properties like width/height/top/left).
 */

export interface SpringPose {
  x: number;
  y: number;
  rot: number;
  rx: number;
  ry: number;
  scale: number;
}

export interface SpringConfig {
  stiffness?: number;
  damping?: number;
  perspective?: number;
}

interface SpringEntry {
  key: string;
  el: HTMLElement | null;
  cur: SpringPose;
  vel: SpringPose;
  target: SpringPose;
  stiffness: number;
  damping: number;
  perspective: number;
  active: boolean;
}

const POS_EPS = 0.08;
const ANGLE_EPS = 0.05;
const SCALE_EPS = 0.002;
const VEL_EPS = 0.12;

function defaultPose(init?: Partial<SpringPose>): SpringPose {
  return {
    x: init?.x ?? 0,
    y: init?.y ?? 0,
    rot: init?.rot ?? 0,
    rx: init?.rx ?? 0,
    ry: init?.ry ?? 0,
    scale: init?.scale ?? 1,
  };
}

function stepAxis(val: number, vel: number, target: number, k: number, d: number, dt: number): [number, number] {
  const force = (target - val) * k;
  const nextVel = (vel + force * dt) * Math.exp(-d * dt);
  const nextVal = val + nextVel * dt;
  return [nextVal, nextVel];
}

function formatTransform(p: SpringPose, perspective: number): string {
  const parts: string[] = [];
  if (Math.abs(p.rx) > 0.05 || Math.abs(p.ry) > 0.05) {
    parts.push(`perspective(${perspective}px)`);
  }
  if (Math.abs(p.x) > 0.02 || Math.abs(p.y) > 0.02) {
    parts.push(`translate3d(${p.x.toFixed(2)}px, ${p.y.toFixed(2)}px, 0)`);
  }
  if (Math.abs(p.rx) > 0.05) {
    parts.push(`rotateX(${p.rx.toFixed(2)}deg)`);
  }
  if (Math.abs(p.ry) > 0.05) {
    parts.push(`rotateY(${p.ry.toFixed(2)}deg)`);
  }
  if (Math.abs(p.rot) > 0.02) {
    parts.push(`rotate(${p.rot.toFixed(2)}deg)`);
  }
  if (Math.abs(p.scale - 1) > 0.001) {
    parts.push(`scale(${p.scale.toFixed(4)})`);
  }
  return parts.length > 0 ? parts.join(' ') : 'none';
}

class SpringEngine {
  private entries = new Map<string, SpringEntry>();
  private rafId: number | null = null;
  private lastTs = 0;

  getActiveCount(): number {
    let n = 0;
    this.entries.forEach((e) => {
      if (e.active) n++;
    });
    return n;
  }

  attach(key: string, el: HTMLElement | null, initial?: Partial<SpringPose>, cfg?: SpringConfig): void {
    let entry = this.entries.get(key);
    if (!entry) {
      const p = defaultPose(initial);
      entry = {
        key,
        el,
        cur: { ...p },
        vel: { x: 0, y: 0, rot: 0, rx: 0, ry: 0, scale: 0 },
        target: { ...p },
        stiffness: cfg?.stiffness ?? 340,
        damping: cfg?.damping ?? 24,
        perspective: cfg?.perspective ?? 900,
        active: false,
      };
      this.entries.set(key, entry);
      if (el) {
        el.style.transform = formatTransform(entry.cur, entry.perspective);
      }
      return;
    }
    entry.el = el;
    if (cfg?.stiffness !== undefined) entry.stiffness = cfg.stiffness;
    if (cfg?.damping !== undefined) entry.damping = cfg.damping;
    if (el) {
      el.style.transform = formatTransform(entry.cur, entry.perspective);
    }
  }

  detach(key: string, el?: HTMLElement | null): void {
    const entry = this.entries.get(key);
    if (!entry) return;
    if (el && entry.el && entry.el !== el) return;
    if (entry.el) {
      entry.el.style.willChange = 'auto';
    }
    this.entries.delete(key);
  }

  /** Immediately snap without animation (useful on initial layout or drag tracking). */
  snap(key: string, pose: Partial<SpringPose>): void {
    let entry = this.entries.get(key);
    if (!entry) {
      const p = defaultPose(pose);
      entry = {
        key,
        el: null,
        cur: { ...p },
        vel: { x: 0, y: 0, rot: 0, rx: 0, ry: 0, scale: 0 },
        target: { ...p },
        stiffness: 340,
        damping: 24,
        perspective: 900,
        active: false,
      };
      this.entries.set(key, entry);
    } else {
      Object.assign(entry.cur, pose);
      Object.assign(entry.target, pose);
      entry.vel = { x: 0, y: 0, rot: 0, rx: 0, ry: 0, scale: 0 };
      entry.active = false;
    }
    if (entry.el) {
      entry.el.style.transform = formatTransform(entry.cur, entry.perspective);
      entry.el.style.willChange = 'auto';
    }
  }

  /** Animate smoothly toward a new target pose. Starts rAF only when needed. */
  setTarget(key: string, target: Partial<SpringPose>, cfg?: SpringConfig): void {
    let entry = this.entries.get(key);
    if (!entry) {
      const p = defaultPose(target);
      entry = {
        key,
        el: null,
        cur: { ...p },
        vel: { x: 0, y: 0, rot: 0, rx: 0, ry: 0, scale: 0 },
        target: { ...p },
        stiffness: cfg?.stiffness ?? 340,
        damping: cfg?.damping ?? 24,
        perspective: cfg?.perspective ?? 900,
        active: false,
      };
      this.entries.set(key, entry);
      return;
    }
    if (cfg?.stiffness !== undefined) entry.stiffness = cfg.stiffness;
    if (cfg?.damping !== undefined) entry.damping = cfg.damping;
    if (cfg?.perspective !== undefined) entry.perspective = cfg.perspective;

    Object.assign(entry.target, target);

    if (!this.isSettled(entry)) {
      entry.active = true;
      if (entry.el) {
        entry.el.style.willChange = 'transform';
      }
      this.ensureRunning();
    }
  }

  /** Directly drive an element with velocity-induced tilt during pointer drag. */
  setDragPose(key: string, pose: Partial<SpringPose>): void {
    const entry = this.entries.get(key);
    if (!entry) return;
    Object.assign(entry.cur, pose);
    Object.assign(entry.target, pose);
    if (entry.el) {
      entry.el.style.willChange = 'transform';
      entry.el.style.transform = formatTransform(entry.cur, entry.perspective);
    }
  }

  private isSettled(e: SpringEntry): boolean {
    return (
      Math.abs(e.target.x - e.cur.x) < POS_EPS &&
      Math.abs(e.target.y - e.cur.y) < POS_EPS &&
      Math.abs(e.target.rot - e.cur.rot) < ANGLE_EPS &&
      Math.abs(e.target.rx - e.cur.rx) < ANGLE_EPS &&
      Math.abs(e.target.ry - e.cur.ry) < ANGLE_EPS &&
      Math.abs(e.target.scale - e.cur.scale) < SCALE_EPS &&
      Math.abs(e.vel.x) < VEL_EPS &&
      Math.abs(e.vel.y) < VEL_EPS &&
      Math.abs(e.vel.rot) < VEL_EPS &&
      Math.abs(e.vel.rx) < VEL_EPS &&
      Math.abs(e.vel.ry) < VEL_EPS &&
      Math.abs(e.vel.scale) < 0.01
    );
  }

  private ensureRunning(): void {
    if (this.rafId !== null) return;
    this.lastTs = performance.now();
    this.rafId = requestAnimationFrame(this.tick);
  }

  private tick = (now: number): void => {
    const dt = Math.min(0.04, Math.max(0.001, (now - this.lastTs) / 1000));
    this.lastTs = now;

    let anyActive = false;

    this.entries.forEach((e) => {
      if (!e.active) return;

      [e.cur.x, e.vel.x] = stepAxis(e.cur.x, e.vel.x, e.target.x, e.stiffness, e.damping, dt);
      [e.cur.y, e.vel.y] = stepAxis(e.cur.y, e.vel.y, e.target.y, e.stiffness, e.damping, dt);
      [e.cur.rot, e.vel.rot] = stepAxis(e.cur.rot, e.vel.rot, e.target.rot, e.stiffness, e.damping, dt);
      [e.cur.rx, e.vel.rx] = stepAxis(e.cur.rx, e.vel.rx, e.target.rx, e.stiffness, e.damping, dt);
      [e.cur.ry, e.vel.ry] = stepAxis(e.cur.ry, e.vel.ry, e.target.ry, e.stiffness, e.damping, dt);
      [e.cur.scale, e.vel.scale] = stepAxis(e.cur.scale, e.vel.scale, e.target.scale, e.stiffness, e.damping, dt);

      if (this.isSettled(e)) {
        e.cur = { ...e.target };
        e.vel = { x: 0, y: 0, rot: 0, rx: 0, ry: 0, scale: 0 };
        e.active = false;
        if (e.el) {
          e.el.style.transform = formatTransform(e.cur, e.perspective);
          e.el.style.willChange = 'auto';
        }
      } else {
        anyActive = true;
        if (e.el) {
          e.el.style.transform = formatTransform(e.cur, e.perspective);
        }
      }
    });

    if (anyActive) {
      this.rafId = requestAnimationFrame(this.tick);
    } else {
      // Stop loop completely at rest -> 0% CPU/GPU
      this.rafId = null;
    }
  };
}

export const springEngine = new SpringEngine();
