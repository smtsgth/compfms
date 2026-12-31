// 小さな補助関数 (文字コード・数値の書式など)
// 文字列 s の i 番目の文字コード (範囲外は -1)。MML を 1 文字ずつ数で調べるのに使う
// PureScript の FFI の約束事: 引数は 1 つずつ受け取る関数 (カリー化) にする。
// Effect (副作用のある処理) は「引数なしの関数」で表し、呼んだときに実行される。
// 副作用のない値は、そのまま値か関数にする。
export const codeAt = (i) => (s) => (i >= 0 && i < s.length ? s.charCodeAt(i) : -1);
// css/style.css の :root で定義した変数 (--name) の値を読む。canvas に描く色はここから取る。
// 一度読んだ値は覚えておく。画面の無い所 (音源のワークレットや Node) では "" にする
const cssValues = new Map();
// CSS の変数の値 (色は CSS で決めて、canvas の描画でも同じものを使う)
export const cssVar = (name) => {
  let v = cssValues.get(name);
  if (v === undefined) {
    if (typeof getComputedStyle !== 'function') return '';
    v = getComputedStyle(document.documentElement).getPropertyValue(name).trim();
    if (v) cssValues.set(name, v);
  }
  return v;
};
// 文字列 → 数 (JS の parseFloat。読めなければ NaN)
export const parseFloatImpl = (s) => parseFloat(s);
// 小数 d 桁の文字列にする
export const toFixedImpl = (d) => (x) => x.toFixed(d);
// 有限の数か (NaN と ±∞ は偽)
export const isFiniteNum = (x) => Number.isFinite(x);
// 比較関数で並べ替えた配列 (元の配列は変えない。JS の sort は安定なので、同順位は元の順を保つ)。
// もう並んでいれば元の配列をそのまま返すので、配列ごとに覚えた結果 (memoArray) も使い続けられる
export const sortWithImpl = (cmp) => (xs) => {
  for (let i = 1; i < xs.length; i++) if (cmp(xs[i - 1])(xs[i]) > 0) return xs.slice().sort((a, b) => cmp(a)(b));
  return xs;
};
// JSON の文字列にする
export const jsonStringify = (x) => JSON.stringify(x);
// JSON を 2 文字インデントで読みやすく整形する
export const jsonStringifyPretty = (x) => JSON.stringify(x, null, 2);
// 文字コードの配列 → 文字列
export const fromCharCodes = (xs) => String.fromCharCode(...xs);
// 小数の末尾の 0 と小数点を取る (1.50 → 1.5、2.0 → 2)
export const trimZ = (s) => s.replace(/\.?0+$/, '');
// 数 → 文字列 (JS の String)
export const numStr = (x) => String(x);
// 文字列 → UTF-8 のバイト列 (数の配列)
export const utf8Bytes = (s) => Array.from(new TextEncoder().encode(s));
// localStorage に保存した編集中の曲 { text, dirty } を読む。壊れている・形が違うときは ok: false (空の曲として扱う)
export const readSavedSong = (s) => {
  try {
    const o = JSON.parse(s);
    if (o && typeof o.text === 'string') return { ok: true, text: o.text, dirty: !!o.dirty };
  } catch (e) { /* 壊れたデータは無視 */ }
  return { ok: false, text: '', dirty: false };
};
// 計算の結果を覚えておき、同じ引数なら計算し直さない (PureScript の値は書き換わらないので、結果はいつも同じ)。
// memoLast 最後の 1 回だけを覚える (引数は文字列)
export const memoLast = (f) => {
  let key, value, known = false;
  return (x) => {
    if (!known || x !== key) { value = f(x); key = x; known = true; }
    return value;
  };
};
// memoArray 配列そのもの (中身ではなく、同じ配列か) を目印に覚える。配列が使われなくなれば、結果も一緒に消える
export const memoArray = (f) => {
  const known = new WeakMap();
  return (xs) => {
    if (!known.has(xs)) known.set(xs, f(xs));
    return known.get(xs);
  };
};
