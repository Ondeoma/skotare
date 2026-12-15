// Service Worker（PWA）: 画面のファイルのキャッシュ（オフラインでも開ける）と、プッシュ通知の表示.
// API（/api など）はキャッシュしない. 画面を更新したら CACHE の版を上げなくてよい（/assets はファイル名に版が入る. index.html は毎回取りに行き、
// そのときに前の版の /assets を消す）.
const CACHE = 'app-v1'
const SHELL = ['/', '/favicon.svg', '/icon-192.png']
const SKIP = ['/api/', '/auth/', '/mcp', '/healthz']

self.addEventListener('install', (e) => {
  e.waitUntil(caches.open(CACHE).then((c) => c.addAll(SHELL)).catch(() => {}).then(() => self.skipWaiting()))
})

self.addEventListener('activate', (e) => {
  e.waitUntil(caches.keys().then((ks) => Promise.all(ks.filter((k) => k !== CACHE).map((k) => caches.delete(k)))).then(() => self.clients.claim()))
})

self.addEventListener('fetch', (e) => {
  const req = e.request
  if (req.method !== 'GET') return
  const url = new URL(req.url)
  if (url.origin !== self.location.origin || SKIP.some((p) => url.pathname.startsWith(p))) return
  // manifest はログイン中の人の表示名で変わる（サーバーが作る）ので覚えない
  if (url.pathname === '/manifest.webmanifest') return
  // 画面の移動: まずネットワーク. つながらなければ覚えている画面（SPA なのでどのパスでも index.html）
  if (req.mode === 'navigate') {
    e.respondWith(fetch(req).then((r) => {
      if (r.ok) {
        const copy = r.clone()
        const html = r.clone().text()
        e.waitUntil(caches.open(CACHE).then((c) => c.put('/', copy)).then(() => html).then(prune).catch(() => {}))
      }
      return r
    }).catch(() => caches.match('/').then((r) => r || Response.error())))
    return
  }
  // ビルドしたファイル（名前に版が入る）: キャッシュにあればそれを使う
  if (url.pathname.startsWith('/assets/')) {
    e.respondWith(caches.match(req).then((hit) => hit || fetch(req).then((r) => {
      if (r.ok) { const copy = r.clone(); caches.open(CACHE).then((c) => c.put(req, copy)) }
      return r
    })))
    return
  }
  // アイコンなど: キャッシュを返しつつ裏で新しくする
  e.respondWith(caches.match(req).then((hit) => {
    const net = fetch(req).then((r) => {
      if (r.ok) { const copy = r.clone(); caches.open(CACHE).then((c) => c.put(req, copy)) }
      return r
    }).catch(() => hit)
    return hit || net
  }))
})

// 前の版の /assets を消す: 新しい画面（index.html）が読むファイルだけを残す（ファイル名に版が入るので、放っておくと版ごとに溜まる）.
// index.html が /assets を読んでいないとき（開発用のサーバー）は何もしない.
function prune(html) {
  const keep = new Set(html.match(/\/assets\/[^"'\s<>)]+/g) || [])
  if (keep.size === 0) return Promise.resolve()
  return caches.open(CACHE).then((c) => c.keys().then((ks) => Promise.all(ks.filter((k) => {
    const p = new URL(k.url).pathname
    return p.startsWith('/assets/') && !keep.has(p)
  }).map((k) => c.delete(k)))))
}

// プッシュ通知（サーバーが暗号化して送ったもの）: { title, body, url, tag }
self.addEventListener('push', (e) => {
  let d = {}
  try { d = e.data ? e.data.json() : {} } catch (err) { d = { title: e.data ? e.data.text() : '' } }
  const title = d.title || self.registration.scope
  e.waitUntil(Promise.all([
    self.registration.showNotification(title, {
      body: d.body || '', tag: d.tag || undefined, renotify: !!d.tag, icon: '/icon-192.png', badge: '/icon-192.png',
      data: { url: d.url || '/' }
    }),
    appBadge(d.badge)
  ]))
})

// インストールした Web アプリのアイコンに印を付ける（Badging API）. 画面が開いていれば、画面が正しい数を出すので触らない.
// ペイロードに badge（未読の数）があればその数、なければ数のない印にする
function appBadge(n) {
  if (!self.navigator.setAppBadge) return Promise.resolve()
  return self.clients.matchAll({ type: 'window', includeUncontrolled: true }).then((cs) => {
    if (cs.length > 0) return
    return typeof n === 'number' ? self.navigator.setAppBadge(n) : self.navigator.setAppBadge()
  }).catch(() => {})
}

// 通知を押したら、開いている画面をそのページにする（なければ新しく開く）
self.addEventListener('notificationclick', (e) => {
  e.notification.close()
  const url = new URL((e.notification.data && e.notification.data.url) || '/', self.location.origin)
  if (url.origin !== self.location.origin) return
  e.waitUntil(self.clients.matchAll({ type: 'window', includeUncontrolled: true }).then((cs) => {
    const c = cs.find((x) => new URL(x.url).origin === url.origin)
    if (c) return c.focus().then((w) => (w && 'navigate' in w ? w.navigate(url.href) : null)).catch(() => self.clients.openWindow(url.href))
    return self.clients.openWindow(url.href)
  }))
})
