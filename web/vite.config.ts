import { readFile, rename, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { promisify } from 'node:util';
import { brotliCompress, gzip } from 'node:zlib';
import { defineConfig } from 'vite';
import react from '@vitejs/plugin-react';

const compressBrotli = promisify(brotliCompress);
const compressGzip = promisify(gzip);

async function writeSidecar(path: string, bytes: Uint8Array) {
  // A running Table must never see a partially written representation.
  await writeFile(path + '.tmp', bytes);
  await rename(path + '.tmp', path);
}

export default defineConfig({
  plugins: [
    react(),
    {
      name: 'quadrille-precompress',
      apply: 'build',
      async writeBundle({ dir }, bundle) {
        if (!dir) return;
        // Match Table's immutable assets and read the final bytes written by Vite.
        await Promise.all(Object.keys(bundle).map(async (name) => {
          if (!/^assets\/(?!\.)[^/]+-[\w-]{8}\.(js|css)$/.test(name)) return;
          const path = join(dir, name);
          const bytes = await readFile(path);
          await Promise.all([
            compressBrotli(bytes).then((br) => writeSidecar(path + '.br', br)),
            compressGzip(bytes, { level: 9 }).then((gz) => writeSidecar(path + '.gz', gz)),
          ]);
        }));
      },
    },
  ],
  server: {
    port: 5173,
    proxy: {
      '/ws': {
        target: 'ws://127.0.0.1:8080',
        ws: true,
      },
      '/api': {
        target: 'http://127.0.0.1:8080',
      },
    },
  },
  build: {
    outDir: 'dist',
    emptyOutDir: true,
    rollupOptions: {
      output: {
        manualChunks(id) {
          if (/\/node_modules\/(react|react-dom|scheduler)\//.test(id)) {
            return 'react-vendor';
          }
        },
      },
    },
  },
});
