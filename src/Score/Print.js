import texTemplate from '../tex-template.js';
import layoutData from '../print-layout.js';
import glyphData from '../glyphs.txt';

// PDF を書く描画先 (Canvas 2D の代わりに使う) と、ZIP の組み立て。
// 割り付けと「何を描くか」は Print.purs が決め、ここはファイルの形式だけを扱う

// 紙面の設定 (src/Score/layout.json。tools/gen_data.mjs が確かめたもの)
export const layout = layoutData;

// ================================================================== 共通
const latin1 = (s) => Uint8Array.from(s, (c) => c.charCodeAt(0)); // 文字コードが 255 までの文字列 → バイト列
// バイト列を、圧縮などの変換 (stream) に通して受け取る
const pipe = async (data, stream) => new Uint8Array(await new Response(new Blob([data]).stream().pipeThrough(stream)).arrayBuffer());

// ================================================================== PDF
// 数は小数第 2 位まで (1/100 pt = 0.004 mm なので十分細かい)
const n2 = (x) => String(+x.toFixed(2));

// 記号用フォント (WOFF) から CFF 形式の字形データを取り出す。PDF にはこの部分だけを入れる。
// WOFF は、44 バイトのヘッダーの後に、表 1 つにつき 20 バイトの目次 (名前・位置・圧縮後と元の大きさ・検査値) が並ぶ
const glyphFont = async () => {
  const u8 = Uint8Array.from(atob(glyphData.trim()), (c) => c.charCodeAt(0)), dv = new DataView(u8.buffer);
  for (let i = 0, p = 44; i < dv.getUint16(12); i++, p += 20) {
    if (String.fromCharCode(...u8.subarray(p, p + 4)) !== 'CFF ') continue;
    const from = dv.getUint32(p + 4), size = dv.getUint32(p + 8);
    const body = u8.subarray(from, from + size);
    return size < dv.getUint32(p + 12) ? pipe(body, new DecompressionStream('deflate')) : body;
  }
  throw new Error('font');
};

// "bold 11px system-ui" のような指定から、太さ・大きさ・書体を読む
const parseFont = (font) => {
  const m = /^(.*?)([\d.]+)px\s*(.*)$/.exec(font) || ['', '', '10', ''];
  return { bold: /bold/.test(m[1]), italic: /italic/.test(m[1]), size: +m[2], serif: /serif/.test(m[3]) && !/sans/.test(m[3]) };
};

// PDF のどの閲覧ソフトにもある書体 (埋め込まなくてよい)。順に F1, F2, … の名前で使う
const BASE_FONTS = ['Helvetica', 'Helvetica-Bold', 'Times-Roman', 'Times-Bold', 'Times-Italic'];
// 書体の指定を、PDF の基本の書体の番号にする (下で定義する並びの順)
const baseFont = (f) => (f.serif ? (f.italic ? 5 : f.bold ? 4 : 3) : f.bold ? 2 : 1);

// 文字の幅を測るための、画面に出さない canvas
let measurer;
// 文字列の幅を、ブラウザの描画と同じ方法で測る
const measure = (css, s) => {
  measurer ??= document.createElement('canvas').getContext('2d');
  measurer.font = css;
  return measurer.measureText(s).width;
};
const cssOf = (f, size) => `${f.italic ? 'italic ' : ''}${f.bold ? 'bold ' : ''}${size}px ${f.serif ? '"Times New Roman", Times, serif' : 'Helvetica, Arial, sans-serif'}`;

// 記号の書体の文字 (私用領域) だけでできているか
const isGlyph = (s) => s !== '' && [...s].every((c) => c >= '\ue000' && c <= '\uf8ff');
// WinAnsi (PDF の基本の書体の文字コード) で、Unicode と番号が違う文字。引用符・ダッシュなど、曲の原題に出てくるものだけ
const WIN_ANSI = { '„': '\x84', '…': '\x85', 'Œ': '\x8c', '‘': '\x91', '’': '\x92', '“': '\x93', '”': '\x94', '–': '\x96', 'œ': '\x9c' };
const toWinAnsi = (s) => s.replace(/[„…Œ‘’“”–œ]/g, (c) => WIN_ANSI[c]);
const isPlain = (s) => /^[\x20-\x7e\xa0-\xff]*$/.test(s.replace(/[„…Œ‘’“”–œ]/g, '')); // 上の書体にある文字だけか

// 日本語など、上の書体にない文字は、ブラウザで大きく描いた白黒の絵にして貼る (フォントを埋め込むと何 MB にもなるため)。
// IMAGE_SCALE は 1px あたりの画素の数で、10px の文字が 0.72 倍で印刷されるとき約 800 dpi になる
const IMAGE_SCALE = 8;
const textImage = (css, s, width, size) => {
  const w = Math.ceil((width + 2) * IMAGE_SCALE), h = Math.ceil(size * 1.5 * IMAGE_SCALE);
  const cv = document.createElement('canvas');
  cv.width = w; cv.height = h;
  const c = cv.getContext('2d');
  c.scale(IMAGE_SCALE, IMAGE_SCALE);
  c.font = css;
  c.fillText(s, 1, size * 1.1);
  const px = c.getImageData(0, 0, w, h).data, row = Math.ceil(w / 8), bits = new Uint8Array(row * h).fill(255);
  // 1 画素 1 ビット。0 の所に色が塗られる
  for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) if (px[(y * w + x) * 4 + 3] > 127) bits[y * row + (x >> 3)] &= ~(128 >> (x & 7));
  return { w, h, bits };
};

// Canvas 2D と同じ名前の操作を、PDF の描画命令に書き直す描画先。使うのは Draw.purs が呼ぶ操作だけ。
// 色は使わず、すべて黒で描く (画面では薄い色の五線や休符も、印刷では黒にするため)
class PdfContext {
  constructor(height) {
    this.height = height;
    this.pages = [];
    this.images = new Map(); // 書体と文字列 → 絵
    this.glyphs = new Set(); // 使った音楽記号
    this.font = '10px sans-serif';
    this.textAlign = 'left';
    this.textBaseline = 'alphabetic';
    this.lineWidth = 1;
  }
  // 新しいページ。PDF は左下が原点なので、Canvas と同じ左上の原点・下向きの y に直しておく
  newPage() { this.pages.push([`1 0 0 -1 0 ${n2(this.height)} cm`]); }
  put(s) { this.pages[this.pages.length - 1].push(s); }
  save() { this.put('q'); }
  restore() { this.put('Q'); }
  translate(x, y) { this.put(`1 0 0 1 ${n2(x)} ${n2(y)} cm`); }
  scale(x, y) { this.put(`${x} 0 0 ${y} 0 0 cm`); }
  beginPath() {}
  moveTo(x, y) { this.at = [x, y]; this.put(`${n2(x)} ${n2(y)} m`); }
  lineTo(x, y) { this.at = [x, y]; this.put(`${n2(x)} ${n2(y)} l`); }
  closePath() { this.put('h'); }
  // 2 次のベジェ曲線 → PDF にある 3 次の曲線
  quadraticCurveTo(cx, cy, x, y) {
    const [x0, y0] = this.at;
    this.put(`${n2(x0 + (cx - x0) * 2 / 3)} ${n2(y0 + (cy - y0) * 2 / 3)} ${n2(x + (cx - x) * 2 / 3)} ${n2(y + (cy - y) * 2 / 3)} ${n2(x)} ${n2(y)} c`);
    this.at = [x, y];
  }
  // 円 (楽譜では、付点などの全周の円にしか使わない)。4 つの曲線でつなぐ。0.5523 は円に最も近くなる制御点の位置
  arc(x, y, r) {
    const k = r * 0.5523, p = (...a) => a.map(n2).join(' ');
    this.put(`${p(x + r, y)} m ${p(x + r, y + k, x + k, y + r, x, y + r)} c ${p(x - k, y + r, x - r, y + k, x - r, y)} c ${p(x - r, y - k, x - k, y - r, x, y - r)} c ${p(x + k, y - r, x + r, y - k, x + r, y)} c h`);
  }
  fill() { this.put('f'); }
  stroke() { this.put(`${n2(this.lineWidth)} w S`); }
  fillRect(x, y, w, h) { this.put(`${n2(x)} ${n2(y)} ${n2(w)} ${n2(h)} re f`); }
  // 音楽記号・英数字・そのほかで、測り方と書き方が違う
  style(s) {
    const f = parseFont(this.font);
    if (isGlyph(s)) return { f, css: this.font, name: 'FG' };
    return { f, css: cssOf(f, f.size), name: isPlain(s) ? `F${baseFont(f)}` : '' };
  }
  measureText(s) { return { width: measure(this.style(s).css, s) }; }
  fillText(s, x0, y0) {
    if (s === '') return;
    const { f, css, name } = this.style(s), width = measure(css, s);
    const x = x0 - (this.textAlign === 'right' ? width : this.textAlign === 'center' ? width / 2 : 0);
    const y = this.textBaseline === 'middle' ? y0 + f.size * 0.36 : y0; // 0.36 は大文字の高さの半分
    if (name === '') {
      const key = css + s;
      if (!this.images.has(key)) this.images.set(key, { id: `I${this.images.size + 1}`, ...textImage(css, s, width, f.size) });
      const im = this.images.get(key), w = im.w / IMAGE_SCALE, h = im.h / IMAGE_SCALE;
      this.put(`q ${n2(w)} 0 0 ${n2(-h)} ${n2(x - 1)} ${n2(y - f.size * 1.1 + h)} cm /${im.id} Do Q`);
      return;
    }
    if (name === 'FG') for (const c of s) this.glyphs.add(c);
    // y を下向きにしてあるので、文字だけ上下を戻す (4 つ目の -1)
    const text = name === 'FG' ? s : toWinAnsi(s).replace(/[\\()]/g, '\\$&');
    this.put({ font: `/${name} ${n2(f.size)} Tf`, at: `1 0 0 -1 ${n2(x)} ${n2(y)} Tm`, text, glyph: name === 'FG' });
  }
}
// 次のページを始める
export const newPage = (c) => () => c.newPage();

// 日本語も入る、文書情報の文字列 (UTF-16)
const infoString = (s) => '<FEFF' + Array.from({ length: s.length }, (_, i) => s.charCodeAt(i).toString(16).padStart(4, '0')).join('') + '>';

// PDF ファイルを組み立てる。PDF は、番号の付いた部品 (オブジェクト) を並べ、最後に各部品の位置の表 (xref) を付けたもの
const buildPdf = async (meta, ctx) => {
  // chunks 書いたバイト列、offsets 部品の番号 → ファイルの先頭からの位置、size ここまでの大きさ
  const chunks = [], offsets = [];
  let size = 0;
  const write = (data) => { const u8 = typeof data === 'string' ? latin1(data) : data; chunks.push(u8); size += u8.length; };
  // object は辞書だけの部品、stream は中身 (描く命令・画像・フォント) を圧縮して持つ部品
  const object = (id, body) => { offsets[id] = size; write(`${id} 0 obj\n${body}\nendobj\n`); };
  const stream = async (id, dict, data) => {
    const packed = await pipe(data, new CompressionStream('deflate'));
    offsets[id] = size;
    write(`${id} 0 obj\n<< ${dict} /Filter /FlateDecode /Length ${packed.length} >>\nstream\n`);
    write(packed);
    write('\nendstream\nendobj\n');
  };
  let next = 1;
  const id = () => next++;
  write('%PDF-1.5\n%\xe2\xe3\xcf\xd3\n'); // 2 行目は、バイナリを含むファイルだと分かるようにする決まりの印
  // まだ書いていない部品も番号で指せるので、全体の目次 (catalog) やページの一覧 (pages) の番号は先に決め、中身は最後に書く
  const catalog = id(), pages = id(), info = id(), resources = id();
  const fonts = BASE_FONTS.map((name, i) => {
    const n = id();
    object(n, `<< /Type /Font /Subtype /Type1 /BaseFont /${name} /Encoding /WinAnsiEncoding >>`);
    return `/F${i + 1} ${n} 0 R`;
  });
  // 音楽記号: 使った記号に 33 から順に番号を付け、フォントの中の字形の名前 (uniE050 など) と結び付ける
  const glyphs = [...ctx.glyphs].sort(), codes = new Map(glyphs.map((c, i) => [c, 33 + i]));
  if (glyphs.length) {
    // フォントは 3 つの部品からなる: 字形のデータ (file)、書体の寸法 (desc)、文字の番号・幅・字形の対応 (font)
    const file = id(), desc = id(), font = id();
    await stream(file, '/Subtype /Type1C', await glyphFont());
    object(desc, `<< /Type /FontDescriptor /FontName /FMGLYP+ScoreGlyphs /Flags 4 /FontBBox [-1000 -2000 3000 3000] /ItalicAngle 0 /Ascent 2000 /Descent -2000 /CapHeight 1000 /StemV 80 /FontFile3 ${file} 0 R >>`);
    object(font, `<< /Type /Font /Subtype /Type1 /BaseFont /FMGLYP+ScoreGlyphs /FirstChar 33 /LastChar ${32 + glyphs.length}`
      + ` /Widths [${glyphs.map((c) => n2(measure('1000px ScoreGlyphs', c))).join(' ')}] /FontDescriptor ${desc} 0 R`
      + ` /Encoding << /Type /Encoding /Differences [33 ${glyphs.map((c) => '/uni' + c.charCodeAt(0).toString(16).toUpperCase()).join(' ')}] >> >>`);
    fonts.push(`/FG ${font} 0 R`);
  }
  // 基本の書体で書けない文字の絵。白黒 1 ビットの型紙 (ImageMask) として入れ、描くときの塗りの色で刷る
  const images = [];
  for (const im of ctx.images.values()) {
    const n = id();
    await stream(n, `/Type /XObject /Subtype /Image /ImageMask true /Width ${im.w} /Height ${im.h} /BitsPerComponent 1`, im.bits);
    images.push(`/${im.id} ${n} 0 R`);
  }
  object(resources, `<< /Font << ${fonts.join(' ')} >> /XObject << ${images.join(' ')} >> >>`);
  // ページ。描く命令のうち、文字は {font, at, glyph, text} で持っていて、音楽記号の番号が決まった今、命令に直す。
  // 音楽記号は番号の 16 進 <…>、ふつうの文字は (…) で書く
  const kids = [];
  for (const page of ctx.pages) {
    const body = page.map((c) => typeof c === 'string' ? c
      : `BT ${c.font} ${c.at} ${c.glyph ? '<' + [...c.text].map((g) => codes.get(g).toString(16)).join('') + '>' : '(' + c.text + ')'} Tj ET`).join('\n');
    const content = id(), n = id();
    await stream(content, '', latin1(body));
    object(n, `<< /Type /Page /Parent ${pages} 0 R /MediaBox [0 0 ${n2(meta.width)} ${n2(meta.height)}] /Resources ${resources} 0 R /Contents ${content} 0 R >>`);
    kids.push(`${n} 0 R`);
  }
  object(pages, `<< /Type /Pages /Count ${kids.length} /Kids [${kids.join(' ')}] >>`);
  object(catalog, `<< /Type /Catalog /Pages ${pages} 0 R >>`);
  object(info, `<< /Title ${infoString(meta.title)} /Author ${infoString(meta.composer)} /Producer (compfms) >>`);
  // 部品の位置の表。1 行はちょうど 20 バイトと決まっている。最後の startxref は、この表の位置
  const xref = size;
  write(`xref\n0 ${next}\n0000000000 65535 f \n`);
  for (let i = 1; i < next; i++) write(`${String(offsets[i]).padStart(10, '0')} 00000 n \n`);
  write(`trailer\n<< /Size ${next} /Root ${catalog} 0 R /Info ${info} 0 R >>\nstartxref\n${xref}\n%%EOF\n`);
  return new Blob(chunks, { type: 'application/pdf' });
};

// PDF を作る。draw がページを描き、できた Blob を onDone に渡す
export const makePdfImpl = (meta) => (draw) => (onDone) => (onError) => () => {
  (async () => {
    // 記号の幅を測るので、フォントの読み込みを待つ (Base.js が登録する)
    for (let i = 0; i < 100 && !document.fonts.check('10px ScoreGlyphs', '\ue050'); i++) await new Promise((r) => setTimeout(r, 50));
    const ctx = new PdfContext(meta.height);
    draw(ctx)();
    return buildPdf(meta, ctx);
  })().then((b) => onDone(b)(), (e) => onError(String(e?.message ?? e))());
};

// ================================================================== ZIP
// 検査値 (CRC-32) の表
const CRC = Uint32Array.from({ length: 256 }, (_, i) => { for (let k = 0; k < 8; k++) i = i & 1 ? 0xedb88320 ^ (i >>> 1) : i >>> 1; return i; });
// ZIP に書く CRC-32 (CRC は 256 通りを先に計算した表)
const crc32 = (u8) => { let c = -1; for (let i = 0; i < u8.length; i++) c = CRC[(c ^ u8[i]) & 255] ^ (c >>> 8); return ~c >>> 0; };

// ZIP の中のファイル名 (拡張子を除く) の長さの上限 (UTF-8 のバイト数)
const ENTRY_NAME_BYTES = 200;
// 曲名を ZIP の中のファイル名にする。名前の長さは ZIP では 16 ビットで書くので、読み込んだ曲の長すぎる名前をそのまま使うと、
// 長さが切り詰められて、拡張子を含む後ろの部分がファイルの中身として扱われる (名前を作った人が拡張子を決められてしまう)。
// 文字の途中で切らないように、1 文字ずつ数える。NUL は、そこで名前が終わるとみなす展開の道具があるので置き換える
export const entryName = (name) => {
  const encoder = new TextEncoder();
  let out = '', bytes = 0;
  for (const c of name) {
    const ch = c === '\0' ? '_' : c;
    bytes += encoder.encode(ch).length;
    if (bytes > ENTRY_NAME_BYTES) break;
    out += ch;
  }
  return out.trim();
};

// ふつうの ZIP で扱える大きさの上限 (4 GB。位置と大きさを 32 ビットで書くため)
const ZIP_LIMIT = 0xffffffff;

// ZIP は、ファイルごとに「見出し + 中身」を並べ、最後に目次を付けたもの。数はリトルエンディアン。
// 見出しと目次には同じ項目が並ぶ: 版、印 (0x800 = 名前が UTF-8)、圧縮の方式 (0 なし、8 deflate)、日時、検査値、圧縮後と元の大きさ、名前の長さ
const zip = async (files, compress) => {
  const words = (...pairs) => { // [値, バイト数] の並び → バイト列
    const out = [];
    for (const [v, n] of pairs) for (let i = 0; i < n; i++) out.push(Math.floor(v / 256 ** i) & 255);
    return new Uint8Array(out);
  };
  // 日時は MS-DOS の形 (秒は 2 秒単位、年は 1980 年から) で、2 バイトずつに詰める
  const now = new Date();
  const time = now.getHours() << 11 | now.getMinutes() << 5 | now.getSeconds() >> 1;
  const date = now.getFullYear() - 1980 << 9 | now.getMonth() + 1 << 5 | now.getDate();
  const body = [], index = [];
  let at = 0, indexSize = 0;
  for (const { name, blob } of files) {
    const raw = new Uint8Array(await blob.arrayBuffer());
    const data = compress ? await pipe(raw, new CompressionStream('deflate-raw')) : blob;
    const size = compress ? data.length : blob.size, path = new TextEncoder().encode(name);
    if (path.length > 0xffff) throw new Error('64 KB');
    // 見出し (0x04034b50) と目次 (0x02014b50) に共通の項目。圧縮しないときは Blob のまま並べ、メモリに写しを増やさない
    const common = [[20, 2], [0x800, 2], [compress ? 8 : 0, 2], [time, 2], [date, 2], [crc32(raw), 4], [size, 4], [raw.length, 4], [path.length, 2], [0, 2]];
    const entry = words([0x02014b50, 4], [20, 2], ...common, [0, 2], [0, 2], [0, 2], [0, 4], [at, 4]);
    body.push(words([0x04034b50, 4], ...common), path, data);
    index.push(entry, path);
    // 30 は見出しの決まった部分の長さ。at は次のファイルの見出しの位置で、目次に書く
    at += 30 + path.length + size;
    indexSize += entry.length + path.length;
    if (at + indexSize > ZIP_LIMIT) throw new Error('4 GB');
  }
  return new Blob([...body, ...index, words([0x06054b50, 4], [0, 4], [files.length, 2], [files.length, 2], [indexSize, 4], [at, 4], [0, 2])], { type: 'application/zip' });
};
// files をまとめて ZIP にする (compress が真なら圧縮する)
export const zipImpl = (files) => (compress) => (onDone) => (onError) => () => {
  zip(files, compress).then((b) => onDone(b)(), (e) => onError(String(e?.message ?? e))());
};

// ================================================================== TeX
// ひな形 (src/Score/sheet.tex) に値を入れる。1 回でまとめて置き換えるので、曲名などに {{…}} があっても、もう一度置き換わることはない
export const texDocument = (values) => (russian) => texTemplate
  // ロシア語の題があるときだけ要る行 ({{#russian}} 〜 {{/russian}}) を、残すか消す
  .replace(/\{\{#russian\}\}\n([\s\S]*?)\{\{\/russian\}\}\n/, (_, lines) => (russian ? lines : ''))
  .replace(/\{\{(\w+)\}\}/g, (_, name) => values[name]);
