import tailwindcss from '@tailwindcss/vite';
import react from '@vitejs/plugin-react';
import { defineConfig } from 'vite';

// Served by GitHub Pages at https://<user>.github.io/sldcheck/.
export default defineConfig({
  base: '/sldcheck/',
  plugins: [react(), tailwindcss()],
  worker: { format: 'es' },
  // The examples are read from the repository, one level up.
  server: { fs: { allow: ['..'] } },
  // React and CodeMirror are most of the one chunk (about 600 kB, 200 kB gzipped); the page needs both at once.
  build: { outDir: 'dist', sourcemap: false, chunkSizeWarningLimit: 700 },
});
