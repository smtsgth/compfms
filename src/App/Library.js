// 内蔵曲の追加・削除・曲情報の変更を、このブラウザに保存する。
// 一覧の変更 (消した曲・直した曲情報・追加した曲) は localStorage、追加した曲の MML は大きいので IndexedDB。
import { idbRequest, reason } from '../../src/Web/idb.js';
import { followReading as follow } from '../../src/Web/kana.js';

const KEY = 'compfms.library.v1';
const DB = 'compfms-library', STORE = 'songs';

// 読み込みで受け付ける上限: 重ねた後の追加曲・直した曲情報・消した曲のそれぞれの件数。
// 一覧はページを開くたびに全曲ぶん作るので、多すぎるものを保存すると、開くたびに固まる
const MAX_ENTRIES = 5000;

// 保存から読んだ値が文字列でないとき (壊れた保存や、手で直した JSON) は、空にする
const str = (v) => (typeof v === 'string' ? v : '');
// 曲の情報を、決まった項目だけの形にそろえる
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

// 追加・削除・変更の一覧を読み書きする (本文は別に、曲ごとに IndexedDB に置く)
export const loadLibrary = () => {
  try { return clean(JSON.parse(localStorage.getItem(KEY))); } catch { return clean(null); }
};
export const storeLibrary = (lib) => () => {
  try { localStorage.setItem(KEY, JSON.stringify(lib)); return true; } catch { return false; }
};
// 追加した曲の、重ならない id
export const newId = () => 'u' + Date.now().toString(36) + Math.random().toString(36).slice(2, 6);

// 曲名の欄に打った言葉の読みを、読みの欄に入れ続ける (返すのは、入力欄を開いたあとに呼ぶ操作)
export const followReading = (name) => (reading) => () => follow(name, reading);

// 追加した曲の置き場で、run(置き場) の操作をする
const request = (mode, run) => idbRequest(DB, STORE, mode, run);
// promise の結果を、PureScript の関数 (成功なら ok、失敗なら ng(理由)) に渡す
const report = (promise, ok, ng) => {
  promise.then((v) => ok(v)(), (e) => ng(reason(e))());
};
// 追加した曲の本文を、IndexedDB に読み書きする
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
    const over = (old, add, key) => { const keys = new Set(add.map((b) => b[key])); return [...old.filter((a) => !keys.has(a[key])), ...add]; };
    const merged = { hidden: [...new Set([...lib.hidden, ...next.hidden])], info: over(lib.info, next.info, 'key'), added: over(lib.added, next.added, 'id') };
    // 多すぎるときは、本文を保存する前に断る
    if (Object.values(merged).some((list) => list.length > MAX_ENTRIES)) throw new Error('compfms');
    for (const e of next.added) await request('readwrite', (s) => s.put(data.texts[e.id], e.id));
    return merged;
  };
  report(run(), ok, ng);
};
