import assert from 'node:assert/strict';
import { mkdtemp, readdir, readFile, realpath, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { test } from 'node:test';
import { fileURLToPath } from 'node:url';
import { brotliDecompressSync, gunzipSync } from 'node:zlib';
import { build } from 'vite';

test('Vite precompresses only hashed scripts and styles, preserving the emitted bytes', async (t) => {
  const root = await mkdtemp(join(await realpath(tmpdir()), 'quadrille-vite-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  await writeFile(join(root, 'index.html'), '<script type="module" src="/entry.js"></script>');
  await writeFile(join(root, 'entry.js'), `import './style.css'; console.log('♣');`);
  await writeFile(join(root, 'style.css'), 'body { color: navy }');
  await build({
    root,
    configFile: fileURLToPath(new URL('../../vite.config.ts', import.meta.url)),
    logLevel: 'silent',
    plugins: [{
      name: 'fixture-assets',
      generateBundle() {
        for (const fileName of ['assets/plain.js', 'assets/plain.css', 'assets/icon-12345678.svg']) {
          this.emitFile({ type: 'asset', fileName, source: 'fixture' });
        }
      },
    }],
  });

  const dist = join(root, 'dist');
  const files = await readdir(dist, { recursive: true });
  const hashed = files.filter((name) => /^assets\/index-[\w-]{8}\.(js|css)$/.test(name));
  assert.equal(hashed.length, 2);
  assert.deepEqual(
    files.filter((name) => /\.(br|gz|tmp)$/.test(name)).sort(),
    hashed.flatMap((name) => [name + '.br', name + '.gz']).sort(),
  );
  for (const name of hashed) {
    const path = join(dist, name);
    const original = await readFile(path);
    assert.deepEqual(brotliDecompressSync(await readFile(path + '.br')), original);
    assert.deepEqual(gunzipSync(await readFile(path + '.gz')), original);
  }
});
