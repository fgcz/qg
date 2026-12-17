import { resolve } from 'node:path'
import { defineConfig } from 'vite'

export default defineConfig({
  base: './',
  build: {
    outDir: resolve(import.meta.dirname, '../src/qg/web/static'),
    emptyOutDir: true,
    assetsInlineLimit: 0
  },
  server: {
    proxy: {'/api': 'http://127.0.0.1:2718'}
  }
})
