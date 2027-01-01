// IndexedDB の共通の操作。収録曲管理 (App/Library.js) と、開いた SoundFont の保存 (SoundFont.js) が使う。
// (FFI のファイルは output-es/<モジュール>/ に写して取り込まれるので、呼ぶ側は '../../src/Web/idb.js' と書く)

// db の置き場 store (どちらもなければ作る) で、run(置き場) の操作をする。返すのは、run が返した要求の結果。
// 操作が成功しても、容量不足などで後から取り消されることがあるので、成功はトランザクションの完了で判断する
export const idbRequest = (db, store, mode, run) => new Promise((ok, ng) => {
  const open = indexedDB.open(db, 1);
  open.onupgradeneeded = () => open.result.createObjectStore(store);
  open.onerror = () => ng(open.error);
  open.onsuccess = () => {
    const base = open.result;
    try {
      const tx = base.transaction(store, mode);
      const request = run(tx.objectStore(store));
      tx.oncomplete = () => { base.close(); ok(request.result); };
      tx.onabort = () => { base.close(); ng(tx.error); };
    } catch (e) {
      base.close();
      ng(e);
    }
  };
});

// 失敗の理由を、画面に出せる文字列にする
export const reason = (e) => String(e?.message || e?.name || e);
