// MusicXML ファイルのバイト列を、PureScript 側が読む木 ({ name, attrs, text, kids }) にする。
// ここにはブラウザの機能 (ZIP の伸長・XML の解析) だけを置き、音楽としての解釈は MusicXml.purs で行う

// 楽譜の見た目だけの要素など、変換に使わないもの (木に入れないで、メモリと時間を節約する)
const SKIP = new Set(['beam', 'stem', 'accidental', 'print', 'defaults', 'credit', 'lyric', 'harmony', 'figured-bass', 'listening']);

// DOM の要素を、PureScript のレコードと同じ形の値に写す (名前は接頭辞を除いたもの)。
// 子の要素があるとき、間の空白は文字として扱わない
const toTree = (el) => {
  const kids = [];
  for (const c of el.children) if (!SKIP.has(c.localName)) kids.push(toTree(c));
  const attrs = [];
  for (const a of el.attributes) attrs.push({ k: a.localName, v: a.value });
  return { name: el.localName, attrs, text: el.children.length ? '' : el.textContent.trim(), kids };
};

// 文字コード: 先頭に BOM があれば UTF-16、なければ XML 宣言の encoding (省略時は UTF-8)
const decodeXml = (u8) => {
  if (u8[0] === 0xff && u8[1] === 0xfe) return new TextDecoder('utf-16le').decode(u8);
  if (u8[0] === 0xfe && u8[1] === 0xff) return new TextDecoder('utf-16be').decode(u8);
  const m = /^\s*<\?xml[^>]*encoding\s*=\s*["']([\w-]+)["']/.exec(String.fromCharCode(...u8.subarray(0, 200)));
  let dec;
  try { dec = new TextDecoder(m ? m[1] : 'utf-8'); } catch { dec = new TextDecoder(); }
  return dec.decode(u8);
};

// 開いた後の大きさの上限 (壊れたファイルや、極端に膨らむ圧縮ファイルで止まらないように)
const MAX_BYTES = 100 * 1024 * 1024;

// deflate で圧縮されたデータを、上限までの大きさで伸長する
const inflate = async (u8) => {
  // 少しずつ受け取り、合計が上限を超えたら途中でやめる (全部を伸長してから調べると、その前にメモリが足りなくなる)
  const reader = new Blob([u8]).stream().pipeThrough(new DecompressionStream('deflate-raw')).getReader();
  const chunks = [];
  let size = 0;
  for (;;) {
    const { done, value } = await reader.read();
    if (done) break;
    size += value.length;
    if (size > MAX_BYTES) { reader.cancel(); throw new Error('too large'); }
    chunks.push(value);
  }
  return new Uint8Array(await new Blob(chunks).arrayBuffer());
};

// ZIP の目次 (ファイルの末尾にある) を読み、名前 → 中身を取り出す関数 の Map にする。
// 数はすべてリトルエンディアン。0x06054b50 は目次の終わり、0x02014b50 は目次の 1 項目の印で、
// 項目の中の位置は +10 圧縮の方式、+20 圧縮後の大きさ、+28 名前の長さ、+30 と +32 付加情報の長さ、+42 本体の位置
const unzip = (u8) => {
  const dv = new DataView(u8.buffer, u8.byteOffset, u8.byteLength);
  let e = u8.length - 22; // 目次の終わりの印。後ろにコメントが付くことがあるので、末尾から探す
  while (e >= 0 && dv.getUint32(e, true) !== 0x06054b50) e--;
  if (e < 0) throw new Error('zip');
  const files = new Map();
  let p = dv.getUint32(e + 16, true);
  for (let i = dv.getUint16(e + 10, true); i > 0; i--) {
    if (dv.getUint32(p, true) !== 0x02014b50) throw new Error('zip');
    const method = dv.getUint16(p + 10, true), size = dv.getUint32(p + 20, true), nameLen = dv.getUint16(p + 28, true);
    const local = dv.getUint32(p + 42, true);
    const name = new TextDecoder().decode(u8.subarray(p + 46, p + 46 + nameLen));
    files.set(name, async () => {
      // 本体の前にも名前と付加情報があり、その長さは目次とは違うことがあるので、読み直す
      const from = local + 30 + dv.getUint16(local + 26, true) + dv.getUint16(local + 28, true);
      const body = u8.subarray(from, from + size);
      if (method === 0) return body; // 無圧縮
      if (method === 8) return inflate(body);
      throw new Error('zip');
    });
    p += 46 + nameLen + dv.getUint16(p + 30, true) + dv.getUint16(p + 32, true);
  }
  return files;
};

// XML を解析する。DOMParser は失敗しても例外にせず、parsererror という要素を返す
const parseXml = (u8) => {
  const doc = new DOMParser().parseFromString(decodeXml(u8), 'application/xml');
  if (doc.getElementsByTagName('parsererror').length) throw new Error('xml');
  return doc.documentElement;
};

// .mxl (ZIP) の中の楽譜。META-INF/container.xml に書かれた最初のファイル (なければ、最初の XML ファイル)
const scoreInZip = async (u8) => {
  const files = unzip(u8);
  const container = files.get('META-INF/container.xml');
  const path = container && parseXml(await container()).getElementsByTagNameNS('*', 'rootfile')[0]?.getAttribute('full-path');
  const get = files.get(path) ?? files.get([...files.keys()].find((n) => !n.startsWith('META-INF/') && /\.(musicxml|xml)$/i.test(n)));
  if (!get) throw new Error('zip');
  return get();
};

// バイト列を読んで、木 (ok) か失敗 (fail) を渡す。圧縮の伸長が非同期なので、結果は後から届く
export const readTreeImpl = (bytes) => (fail) => (ok) => () => {
  const u8 = new Uint8Array(bytes);
  const zipped = u8[0] === 0x50 && u8[1] === 0x4b; // "PK"
  (async () => toTree(parseXml(zipped ? await scoreInZip(u8) : u8)))().then((t) => ok(t)(), () => fail());
};

// 先頭の部分が MusicXML に見えるか (拡張子が付いていないファイルの判定用)
export const looksLikeXml = (bytes) => /<\?xml|<score-(partwise|timewise)/.test(decodeXml(new Uint8Array(bytes.slice(0, 1000))));
