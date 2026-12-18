// Service worker mínimo: guarda la "cáscara" de la app para abrirla rápido/sin conexión.
// Los datos de familias NO pasan por aquí (se guardan en localStorage del navegador).
const CACHE = 'tome-web-v12';
const SHELL = ['./', 'index.html', 'style.css', 'app.js', 'solicitudes.js', 'config.js', 'logo-bloque.png', 'logo-completo.png', 'banner.png', 'manifest.webmanifest', 'icon-192.png', 'lib/leaflet/leaflet.js', 'lib/leaflet/leaflet.css', 'lib/xlsx.full.min.js',
  'data/campamentos.json', 'data/cnc.json', 'data/sitios.json'];
self.addEventListener('install', e => { e.waitUntil(caches.open(CACHE).then(c => c.addAll(SHELL)).then(() => self.skipWaiting())); });
self.addEventListener('activate', e => { e.waitUntil(caches.keys().then(ks => Promise.all(ks.filter(k => k !== CACHE).map(k => caches.delete(k)))).then(() => self.clients.claim())); });
self.addEventListener('fetch', e => {
  const r = e.request; if (r.method !== 'GET' || new URL(r.url).origin !== location.origin) return;
  e.respondWith(fetch(r).then(res => { const cp = res.clone(); caches.open(CACHE).then(c => c.put(r, cp)); return res; }).catch(() => caches.match(r)));
});
