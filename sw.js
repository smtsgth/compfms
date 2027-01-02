// オフライン対応の Service Worker。一度開けば、回線がなくても画面と内蔵曲が使える。
// ・回線があるときは、いつもネットワークから読み (更新がすぐ届く)、写しをキャッシュに残す。
// ・回線がないとき (か、応答が遅すぎるとき) は、キャッシュの写しを返す。
const cacheName = 'compfms-v4';
const shell = [
  './', 'index.html', 'css/style.css', 'fonts/JetBrainsMono-Regular.woff2', 'dist/app.js', 'manifest.webmanifest',
  'songs/index.json', 'songs/titles.json',
  'icons/favicon.svg', 'icons/favicon-16.png', 'icons/favicon-32.png',
  'icons/apple-touch-icon.png', 'icons/icon-192.png', 'icons/icon-512.png',
];
const timeout = 5000; // キャッシュに写しがあるとき、ネットワークを待つ長さ (ミリ秒)
const parallel = 6; // 内蔵曲をまとめて保存するときに、同時に読む数

self.addEventListener('install', (e) => {
  e.waitUntil(caches.open(cacheName).then((c) => c.addAll(shell)).then(() => self.skipWaiting()));
});

self.addEventListener('activate', (e) => {
  e.waitUntil(
    caches.keys()
      .then((keys) => Promise.all(keys.filter((k) => k !== cacheName).map((k) => caches.delete(k))))
      .then(() => self.clients.claim()),
  );
});

self.addEventListener('fetch', (e) => {
  const req = e.request;
  if (req.method !== 'GET' || new URL(req.url).origin !== self.location.origin) return;
  e.respondWith((async () => {
    const cache = await caches.open(cacheName);
    const saved = await cache.match(req, { ignoreSearch: true });
    const network = fetch(req, { cache: 'no-cache' }).then(async (res) => {
      if (res.ok) await cache.put(req, res.clone()).catch(() => {});
      return res;
    });
    if (!saved) return network;
    const late = new Promise((done) => setTimeout(() => done(saved), timeout));
    return Promise.race([network.then((res) => (res.ok ? res : saved), () => saved), late]);
  })());
});

// 画面からの依頼で、まだ保存していない内蔵曲を保存し、一覧から消えた曲は捨てる。進み具合は画面へ返す。
let saving = null;
async function saveSongs(client) {
  const cache = await caches.open(cacheName);
  const res = await cache.match('songs/index.json');
  const files = (await res.json()).map((s) => new URL('songs/' + s.file, self.registration.scope).href);
  const have = new Set((await cache.keys()).map((r) => r.url));
  const wanted = new Set(files);
  for (const url of have) if (url.endsWith('.mml') && !wanted.has(url)) await cache.delete(url);
  const queue = files.filter((url) => !have.has(url));
  let done = files.length - queue.length;
  const report = () => client.postMessage({ done, total: files.length });
  report();
  await Promise.all(Array.from({ length: parallel }, async () => {
    while (queue.length) {
      try {
        await cache.add(queue.pop());
        done += 1;
        if (done % 25 === 0) report();
      } catch {
        // 読めなかった曲は、次に開いたときにもう一度読む
      }
    }
  }));
  report();
}

self.addEventListener('message', (e) => {
  if (e.data !== 'save-songs') return;
  saving ??= saveSongs(e.source).finally(() => { saving = null; });
  e.waitUntil(saving);
});
