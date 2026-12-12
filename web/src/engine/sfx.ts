/**
 * Procedural Web Audio SFX Engine (zero external audio files).
 * Synthesizes crisp, subtle tabletop sounds with persistent mute toggle.
 */

const STORAGE_KEY = 'quadrille-table:sfx-enabled';

class SfxEngine {
  private ctx: AudioContext | null = null;
  private enabled: boolean;
  private lastHoverAt = 0;
  private listeners = new Set<() => void>();

  constructor() {
    try {
      const saved = localStorage.getItem(STORAGE_KEY);
      this.enabled = saved === null ? true : saved === '1';
    } catch {
      this.enabled = true;
    }
  }

  subscribe = (cb: () => void): (() => void) => {
    this.listeners.add(cb);
    return () => this.listeners.delete(cb);
  };

  isEnabled = (): boolean => this.enabled;

  setEnabled(on: boolean): void {
    this.enabled = on;
    try {
      localStorage.setItem(STORAGE_KEY, on ? '1' : '0');
    } catch {
      // ignore storage failure
    }
    this.listeners.forEach((cb) => cb());
    if (on) {
      this.playTone(540, 780, 0.085, 'triangle', 0.045);
    }
  }

  toggle(): boolean {
    this.setEnabled(!this.enabled);
    return this.enabled;
  }

  private ensureContext(): AudioContext | null {
    if (!this.enabled) return null;
    if (typeof window === 'undefined') return null;
    if (!this.ctx) {
      const AC =
        window.AudioContext ||
        (window as unknown as { webkitAudioContext?: typeof AudioContext }).webkitAudioContext;
      if (!AC) return null;
      try {
        this.ctx = new AC();
      } catch {
        return null;
      }
    }
    if (this.ctx.state === 'suspended') {
      this.ctx.resume().catch(() => {});
    }
    return this.ctx;
  }

  private playTone(
    startFreq: number,
    endFreq: number,
    duration: number,
    type: OscillatorType,
    volume: number,
    delay = 0,
  ): void {
    const c = this.ensureContext();
    if (!c) return;
    try {
      const now = c.currentTime + delay;
      const osc = c.createOscillator();
      const gain = c.createGain();
      osc.type = type;
      osc.frequency.setValueAtTime(Math.max(20, startFreq), now);
      osc.frequency.exponentialRampToValueAtTime(Math.max(20, endFreq), now + duration);
      gain.gain.setValueAtTime(0.0001, now);
      gain.gain.linearRampToValueAtTime(volume, now + 0.01);
      gain.gain.exponentialRampToValueAtTime(0.0001, now + duration);
      osc.connect(gain);
      gain.connect(c.destination);
      osc.start(now);
      osc.stop(now + duration + 0.02);
    } catch {
      // ignore audio glitch
    }
  }

  /** Soft filtered-noise card draw whisper */
  draw(): void {
    const c = this.ensureContext();
    if (!c) return;
    try {
      const dur = 0.095;
      const sampleCount = Math.floor(c.sampleRate * dur);
      const buffer = c.createBuffer(1, sampleCount, c.sampleRate);
      const data = buffer.getChannelData(0);
      for (let i = 0; i < sampleCount; i++) {
        const env = Math.sin((i / sampleCount) * Math.PI);
        data[i] = (Math.random() * 2 - 1) * env * 0.4;
      }
      const src = c.createBufferSource();
      src.buffer = buffer;

      const filter = c.createBiquadFilter();
      filter.type = 'bandpass';
      filter.frequency.setValueAtTime(1600, c.currentTime);
      filter.frequency.exponentialRampToValueAtTime(2900, c.currentTime + dur);
      filter.Q.value = 1.4;

      const gain = c.createGain();
      gain.gain.setValueAtTime(0.08, c.currentTime);
      gain.gain.exponentialRampToValueAtTime(0.001, c.currentTime + dur);

      src.connect(filter);
      filter.connect(gain);
      gain.connect(c.destination);
      src.start();
    } catch {
      // ignore
    }
  }

  /** Tactile card snap / tap click */
  tap(tapped: boolean): void {
    this.playTone(tapped ? 245 : 310, tapped ? 115 : 490, 0.085, 'triangle', 0.065);
    this.playTone(tapped ? 520 : 660, tapped ? 320 : 880, 0.055, 'sine', 0.022);
  }

  /** Subtle card lift */
  pickup(): void {
    this.playTone(300, 440, 0.055, 'sine', 0.032);
  }

  /** Card settle snap */
  drop(): void {
    this.playTone(190, 105, 0.075, 'triangle', 0.052);
  }

  /** Ultra-subtle hand fan hover tick (throttled) */
  hover(): void {
    const now = performance.now();
    if (now - this.lastHoverAt < 55) return;
    this.lastHoverAt = now;
    this.playTone(540, 700, 0.026, 'sine', 0.014);
  }

  /** Spell-cast harmonic chime */
  cast(): void {
    this.playTone(392, 523.25, 0.22, 'triangle', 0.048, 0);
    this.playTone(587.33, 783.99, 0.25, 'sine', 0.038, 0.035);
    this.playTone(880, 1174.66, 0.26, 'sine', 0.024, 0.07);
  }

  /** Stack resolution warm chord */
  resolve(): void {
    this.playTone(440, 554.37, 0.16, 'sine', 0.035, 0);
    this.playTone(659.25, 880, 0.19, 'sine', 0.025, 0.03);
  }

  /** Counter / destroy thud */
  counter(): void {
    this.playTone(210, 68, 0.19, 'sawtooth', 0.045, 0);
    this.playTone(480, 160, 0.16, 'triangle', 0.032, 0.02);
  }

  /** Life change tick */
  lifeChange(delta: number): void {
    if (delta > 0) {
      this.playTone(460, 690, 0.11, 'sine', 0.05);
    } else {
      this.playTone(195, 112, 0.12, 'triangle', 0.055);
    }
  }

  /** Gentle "Your Priority" dual-note chime */
  priority(): void {
    this.playTone(523.25, 523.25, 0.14, 'sine', 0.04, 0);
    this.playTone(659.25, 783.99, 0.2, 'sine', 0.042, 0.075);
  }

  /** Attackers declared drum pulse */
  attack(): void {
    this.playTone(150, 72, 0.14, 'triangle', 0.065, 0);
    this.playTone(220, 140, 0.11, 'sawtooth', 0.028, 0.04);
  }

  /** Undo reverse tone */
  undo(): void {
    this.playTone(500, 310, 0.1, 'sine', 0.04);
  }
}

export const sfx = new SfxEngine();
