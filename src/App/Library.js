// 内蔵曲の追加・削除・曲情報の変更を、このブラウザに保存する。
// 一覧の変更 (消した曲・直した曲情報・追加した曲) は localStorage、追加した曲の MML は大きいので IndexedDB。
const KEY = 'compfms.library.v1';
const DB = 'compfms-library', STORE = 'songs';

const str = (v) => (typeof v === 'string' ? v : '');
const info = (v) => ({ name: str(v.name), composer: str(v.composer), group: str(v.group), reading: str(v.reading) });
// 保存や読み込んだ JSON の形をそろえる (壊れた要素は飛ばす)
const clean = (v) => {
  const list = (x) => (Array.isArray(x) ? x : []);
  return {
    hidden: list(v?.hidden).filter((k) => typeof k === 'string'),
    info: list(v?.info).filter((e) => e && e.key && e.name).map((e) => ({ key: str(e.key), ...info(e) })),
    added: list(v?.added).filter((e) => e && e.id && e.name).map((e) => ({ id: str(e.id), ...info(e), seconds: e.seconds | 0 })),
  };
};

export const loadLibrary = () => {
  try { return clean(JSON.parse(localStorage.getItem(KEY))); } catch { return clean(null); }
};
export const storeLibrary = (lib) => () => {
  try { localStorage.setItem(KEY, JSON.stringify(lib)); return true; } catch { return false; }
};
export const newId = () => 'u' + Date.now().toString(36) + Math.random().toString(36).slice(2, 6);

const request = (mode, run) => new Promise((ok, ng) => {
  const open = indexedDB.open(DB, 1);
  open.onupgradeneeded = () => open.result.createObjectStore(STORE);
  open.onerror = () => ng(open.error);
  open.onsuccess = () => {
    const db = open.result;
    const tx = db.transaction(STORE, mode);
    const r = run(tx.objectStore(STORE));
    tx.oncomplete = () => { db.close(); ok(r.result); };
    tx.onabort = () => { db.close(); ng(tx.error); };
  };
});
const report = (promise, ok, ng) => {
  promise.then((v) => ok(v)(), (e) => ng(String(e?.message || e))());
};
export const getText = (id) => (ok) => (ng) => () => {
  report(request('readonly', (s) => s.get(id)).then((v) => { if (typeof v !== 'string') throw new Error(id); return v; }), ok, ng);
};
export const putText = (id) => (text) => (ok) => (ng) => () => {
  report(request('readwrite', (s) => s.put(text, id)), () => ok, ng);
};
export const deleteText = (id) => () => {
  request('readwrite', (s) => s.delete(id)).catch(() => {});
};

// 変更の書き出し: 一覧の変更と、追加した曲の MML を 1 つの JSON にする
export const exportJson = (lib) => (ok) => (ng) => () => {
  const texts = {};
  const all = Promise.all(lib.added.map((e) => request('readonly', (s) => s.get(e.id)).then((t) => { texts[e.id] = t; })));
  report(all.then(() => JSON.stringify({ ...lib, texts }, null, 1)), ok, ng);
};
// 書き出した JSON を読み、今の変更 (lib) に重ねる。追加した曲の MML を保存してから、重ねた結果を渡す
export const importJson = (json) => (lib) => (ok) => (ng) => () => {
  const run = async () => {
    const data = JSON.parse(json);
    if (!data || !Array.isArray(data.added) || !Array.isArray(data.hidden)) throw new Error('compfms');
    const next = clean(data);
    next.added = next.added.filter((e) => typeof data.texts?.[e.id] === 'string');
    for (const e of next.added) await request('readwrite', (s) => s.put(data.texts[e.id], e.id));
    const over = (old, add, key) => [...old.filter((a) => !add.some((b) => b[key] === a[key])), ...add];
    return { hidden: [...new Set([...lib.hidden, ...next.hidden])], info: over(lib.info, next.info, 'key'), added: over(lib.added, next.added, 'id') };
  };
  report(run(), ok, ng);
};
