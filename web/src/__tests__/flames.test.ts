import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { test, type TestContext } from 'node:test';
import { attachFlames } from '../arena/flames';
import { camera, stageShape } from '../arena/projection';

const desktop = stageShape(camera(1440, 900, 14, 39));
const phone = stageShape(camera(390, 844, 14, 27));

type Canvas = HTMLCanvasElement & {
  pixels?: Uint8ClampedArray;
  sparks: number[][];
  glow: number;
  coal: number[];
};

// Capture the actual ImageData and the separate spark, glow and coal overlays.
function canvas() {
  const element = { getContext: () => context } as unknown as Canvas;
  const context = {
    canvas: element,
    globalAlpha: 1,
    save() {}, restore() {}, translate() {}, scale() {}, setTransform() {},
    fillRect() {}, clip() {}, stroke() {}, beginPath() {}, fill() {}, moveTo() {},
    lineTo() {}, bezierCurveTo() {}, quadraticCurveTo() {}, closePath() {},
    createRadialGradient: () => ({ addColorStop() {} }),
    createImageData: (w: number, h: number) => ({ data: new Uint8ClampedArray(w * h * 4) }),
    putImageData(image: ImageData) { element.pixels = image.data; },
    clearRect() { element.sparks = []; },
    ellipse(...args: number[]) { element.coal = args; },
    drawImage(image: Canvas, ...args: number[]) {
      if (image.pixels) element.pixels = image.pixels;
      else if (args.length === 4) element.sparks.push([...args, this.globalAlpha]);
      else element.glow = this.globalAlpha;
    },
  };
  return element;
}

function board(run: boolean) {
  const left = canvas(), right = canvas();
  const fire = attachFlames(left, right, desktop, run);
  assert.ok(fire);
  return {
    ...fire,
    left,
    frame: () => ({
      pixels: createHash('sha256').update(left.pixels!).update(right.pixels!).digest('hex'),
      overlays: [left, right].map(({ sparks, glow, coal }) => ({ sparks, glow, coal })),
    }),
  };
}

function environment(t: TestContext) {
  const frames = new Map<number, FrameRequestCallback>();
  const listeners = new Set<() => void>();
  const observed = new Map<HTMLCanvasElement, (visible: boolean) => void>();
  let id = 0, time = 0;
  const document = {
    hidden: false,
    createElement: canvas,
    addEventListener: (_event: string, fn: () => void) => listeners.add(fn),
    removeEventListener: (_event: string, fn: () => void) => listeners.delete(fn),
  };
  const globals = {
    document,
    Path2D: class { moveTo() {} lineTo() {} closePath() {} },
    IntersectionObserver: class {
      target!: HTMLCanvasElement;
      constructor(readonly notify: (entries: { isIntersecting: boolean }[]) => void) {}
      observe(target: HTMLCanvasElement) {
        this.target = target;
        observed.set(target, (isIntersecting) => this.notify([{ isIntersecting }]));
      }
      disconnect() { observed.delete(this.target); }
    },
    requestAnimationFrame(fn: FrameRequestCallback) { frames.set(++id, fn); return id; },
    cancelAnimationFrame: (key: number) => frames.delete(key),
  };
  for (const [key, value] of Object.entries(globals)) {
    const previous = Object.getOwnPropertyDescriptor(globalThis, key);
    Object.defineProperty(globalThis, key, { value, configurable: true });
    t.after(() => {
      if (previous) Object.defineProperty(globalThis, key, previous);
      else Reflect.deleteProperty(globalThis, key);
    });
  }
  function tick(count = 1) {
    for (let i = 0; i < count; i++) {
      const pending = [...frames.values()];
      frames.clear();
      time += 24;
      for (const fn of pending) fn(time);
    }
  }
  function hide(hidden: boolean) {
    document.hidden = hidden;
    listeners.forEach((notify) => notify());
  }
  return { tick, hide, frames, listeners, observed };
}

test('remounts reproduce both flames and their future sparks while another board runs', (t) => {
  const { tick, frames } = environment(t);
  const first = board(true);
  const initial = first.frame();
  // Pixel digests from the original 56-step warm-up, in west/east order.
  assert.equal(initial.pixels, '1d01ae767ed4de44295a096d393de05e9b89fac50e1bc3d2fe97d44c71efa655');
  tick(); // establish the animation clock
  tick(84); // two seconds, longer than the lifetime of every initial spark
  const later = first.frame();
  assert.equal(later.pixels, 'e90d2bee1822505813fc5ac6148b703ea74a2e6c67d44522a42a6fb352f6cf42');
  assert.ok(later.overlays.every(({ sparks }) => sparks.length > 0));

  const second = board(false);
  assert.deepEqual(second.frame(), initial);
  assert.equal(frames.size, 1);
  second.update(desktop, true);
  assert.equal(frames.size, 2);
  tick(85);
  assert.deepEqual(second.frame(), later);
  first.dispose();
  assert.equal(frames.size, 1);
  second.dispose();

  const third = board(false);
  assert.deepEqual(third.frame(), initial);
  third.dispose();
  assert.equal(frames.size, 0);
});

test('layout and visibility changes preserve paused flames and disposal releases the board', (t) => {
  const { tick, hide, frames, listeners, observed } = environment(t);
  hide(true);
  const fire = board(true);
  const initial = fire.frame();
  assert.equal(frames.size, 0);
  fire.update(phone, false);
  assert.equal(fire.frame().pixels, initial.pixels);
  assert.notDeepEqual(fire.frame().overlays[0].coal, initial.overlays[0].coal);
  hide(false);
  assert.equal(frames.size, 0);
  fire.update(desktop, true);
  assert.deepEqual(fire.frame(), initial);
  tick(2);
  const running = fire.frame();
  assert.notEqual(running.pixels, initial.pixels);
  const intersect = observed.get(fire.left);
  assert.ok(intersect);
  intersect(false);
  assert.equal(frames.size, 0);
  tick(20);
  intersect(true);
  tick();
  assert.deepEqual(fire.frame(), running);
  hide(true);
  assert.equal(frames.size, 0);
  hide(false);
  assert.equal(frames.size, 1);
  fire.dispose();
  intersect(true); // notification queued before disconnect
  assert.equal(frames.size, 0);
  assert.equal(observed.size, 0);
  assert.equal(listeners.size, 0);
});
