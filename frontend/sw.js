/* sw.js - Service worker de La Pala: la app y el catalogo siguen
   disponibles sin conexion. Estrategia: red primero (5 s), cache de respaldo.
   Subir a la RAIZ del sitio que sirve el frontend (para que controle todo el scope). */
const VERSION = 'lp-v1';
const TIMEOUT_MS = 5000;

self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', (e) => {
  e.waitUntil((async () => {
    const keys = await caches.keys();
    await Promise.all(keys.filter(k => k.startsWith('lp-') && k !== VERSION).map(k => caches.delete(k)));
    await self.clients.claim();
  })());
});

function conTimeout(promesa, ms) {
  return new Promise((ok, fail) => {
    const t = setTimeout(() => fail(new Error('timeout')), ms);
    promesa.then(v => { clearTimeout(t); ok(v); }, e => { clearTimeout(t); fail(e); });
  });
}

self.addEventListener('fetch', (event) => {
  const req = event.request;
  if (req.method !== 'GET') return;                       // el chat (POST) lo maneja offline.js
  const url = new URL(req.url);
  if (url.origin !== self.location.origin) return;        // solo recursos propios
  event.respondWith((async () => {
    const cache = await caches.open(VERSION);
    try {
      const resp = await conTimeout(fetch(req), TIMEOUT_MS);
      if (resp && resp.ok) cache.put(req, resp.clone());
      return resp;
    } catch (_) {
      const hit = await cache.match(req);
      if (hit) return hit;
      if (req.mode === 'navigate') {
        const home = (await cache.match('/')) || (await cache.match('/index.html'));
        if (home) return home;
      }
      return new Response('Sin conexi\u00f3n', { status: 503, headers: { 'Content-Type': 'text/plain; charset=utf-8' } });
    }
  })());
});
