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

// プッシュ通知（サーバーが暗号化して送ったもの）: { title, body, url, tag, badge, open }
self.addEventListener('push', (e) => {
  let d = {}
  try { d = e.data ? e.data.json() : {} } catch (err) { d = { title: e.data ? e.data.text() : '' } }
  const title = d.title || self.registration.scope
  e.waitUntil(Promise.all([
    self.registration.showNotification(title, {
      body: d.body || '', tag: d.tag || undefined, renotify: !!d.tag, icon: '/icon-192.png', badge: '/icon-192.png',
      data: { url: d.url || '/', open: d.open || 'new' }
    }),
    appBadge(d.badge)
  ]))
})

// インストールした Web アプリのアイコンに印を付ける（Badging API）. 画面が開いていれば、画面が正しい数を出すので触らない.
// ペイロードに badge（未読の数）があればその数（0 なら消す）、なければ数のない印にする
function appBadge(n) {
  if (!self.navigator.setAppBadge) return Promise.resolve()
  return self.clients.matchAll({ type: 'window', includeUncontrolled: true }).then((cs) => {
    if (cs.length > 0) return
    return typeof n === 'number' ? self.navigator.setAppBadge(n) : self.navigator.setAppBadge()
  }).catch(() => {})
}

// 通知を押したら、そのページを開く. 開き方は個人設定（ペイロードの open）:
//   new（既定）: 常に新しいタブ（ウィンドウ）で開く
//   focus: 開いている画面があれば前に出し、画面の中でそのページに切り替える（Pwa.register が受ける. 答えが無ければ読み込み直す.
//          それもできなければ新しく開く）. 無ければ新しく開く
self.addEventListener('notificationclick', (e) => {
  e.notification.close()
  const data = e.notification.data || {}
  const url = new URL(data.url || '/', self.location.origin)
  if (url.origin !== self.location.origin) return
  if (data.open !== 'focus') { e.waitUntil(self.clients.openWindow(url.href)); return }
  e.waitUntil(self.clients.matchAll({ type: 'window', includeUncontrolled: true }).then((cs) => {
    const same = cs.filter((x) => new URL(x.url).origin === url.origin)
    const c = same.find((x) => x.focused) || same.find((x) => x.visibilityState === 'visible') || same[0]
    if (!c) return self.clients.openWindow(url.href)
    return c.focus().catch(() => c).then(() => openInClient(c, url)).then((ok) => {
      if (ok) return null
      return 'navigate' in c ? c.navigate(url.href) : self.clients.openWindow(url.href)
    }).catch(() => self.clients.openWindow(url.href))
  }))
})

// 開いている画面に、画面の中で切り替えるよう頼む（1.5 秒のうちに答えが無ければ false）
function openInClient(c, url) {
  return new Promise((resolve) => {
    const ch = new MessageChannel()
    const t = setTimeout(() => resolve(false), 1500)
    ch.port1.onmessage = () => { clearTimeout(t); resolve(true) }
    try { c.postMessage({ type: 'sbirds-open', url: url.pathname + url.search + url.hash }, [ch.port2]) } catch (err) { clearTimeout(t); resolve(false) }
  })
}
