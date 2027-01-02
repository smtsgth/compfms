// =====================================================================================================================
// 分けて置いたデータ (内蔵曲・アイコン・プリセット音色・アルゴリズム・音色の値の範囲・PC キーの割り当て・楽器の対応表・TeX のひな形・表示文字列) を、アプリに取り込める形にまとめるスクリプト
// =====================================================================================================================
//
// 【何をするか】 npm run build の最初 (spago build の前) に実行し、次の 11 個を書き出す。
//   output-es/builtin-songs.js  src/Songs/index.json と src/Songs/*.mml をまとめたもの (src/Songs.js が取り込む)
//   output-es/icons-data.js     src/Icons.json に、絵の範囲を計算して付けたもの (src/Icons.js が取り込む)
//   output-es/presets-data.js   src/Presets.json をまとめたもの (src/Presets.js が取り込む)
//   output-es/algorithms-data.js src/Algorithms.json をまとめたもの (src/Presets.js が取り込む)
//   output-es/params-data.js     src/Params.json (音色の値の範囲) をまとめたもの (src/Presets.js が取り込む)
//   output-es/keys-data.js       src/Keys.json (PC キーの割り当て) をまとめたもの (src/Presets.js が取り込む)
//   output-es/instruments-data.js  src/Instruments.json をまとめたもの (src/Presets.js が取り込む)
//   output-es/tex-template.js   src/Score/sheet.tex から説明の行を除いたもの (src/Score/Print.js が取り込む)
//   output-es/print-layout.js   src/Score/layout.json をまとめたもの (src/Score/Print.js が取り込む)
//   output-es/renamed-songs.js  src/Songs/renamed.json をまとめたもの (src/Songs.js が取り込む)
//   src/UiText.purs             src/UiText.json の表示文字列を PureScript のモジュールにしたもの (コミットしない)
// どれも dist/app.js の中に入るので、実行時にファイルを読みに行くことはない (index.html を直接開いても動く)。
//
// 曲のファイルが無い・曲名が重複している・アイコン名を取り違えた・音色の値が範囲の外・名前の表の数が合わない、
// などの書き間違いは、ここで止めて知らせる (データはコンパイラが調べてくれないため)。表示文字列のキーや差し込み箇所の間違いは、
// 次の spago build の型の確認で止まる。
// =====================================================================================================================
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';

const root = new URL('../', import.meta.url);
// リポジトリの根からの道筋 p の URL
const file = (p) => new URL(p, root);
// 改行は LF にそろえる (Windows で編集すると CR+LF になることがある)
const readText = (p) => readFileSync(file(p), 'utf8').replace(/\r\n?/g, '\n');
// 書き間違いの知らせ方はどれも同じ: 場所と直し方を出して、ビルドを止める
const fail = (message) => {
  console.error('gen_data: ' + message);
  process.exit(1);
};
// JSON を読む。カンマの過不足などで読めなければ、ファイル名を付けて知らせる
const readJson = (p) => {
  try {
    return JSON.parse(readText(p));
  } catch (e) {
    return fail(`${p} を読めません: ${e.message}`);
  }
};
// 値を、import できる 1 行の JS のファイルにして書き出す
const write = (p, value) => writeFileSync(file(p), `export default ${JSON.stringify(value)};\n`);
mkdirSync(file('output-es/'), { recursive: true });

// ---- 内蔵曲
// src/Songs.purs がその場で組み立てる曲 (一覧では "file" の代わりに "make" で指定する)
const MAKERS = ['allPatchesTour', 'extPatchesTour'];
// names 出てきた曲名 (重複を見つける)、used 一覧に載っている .mml (載せ忘れを見つける)
const names = new Set();
const used = new Set();
const songs = readJson('src/Songs/index.json').map((s, i) => {
  const where = `src/Songs/index.json の ${i + 1} 曲目 (${s.name})`;
  for (const key of ['group', 'name', 'reading', 'composer']) {
    if (typeof s[key] !== 'string') fail(`${where}: "${key}" がありません`);
  }
  if (names.has(s.name)) fail(`${where}: 曲名が重複しています`);
  names.add(s.name);
  // 曲の長さ (秒)。npm run test:update が書く。まだ書かれていない曲は 0 で、画面には長さを出さない
  const { group, name, reading, composer, seconds = 0 } = s;
  if (!Number.isInteger(seconds) || seconds < 0) fail(`${where}: "seconds" は 0 以上の整数です`);
  // 組み立てる曲は MML を空にしておき、make の名前だけを渡す。ほかの曲は .mml を読み込んで中に入れる
  if (s.make !== undefined) {
    if (!MAKERS.includes(s.make)) fail(`${where}: "make" は ${MAKERS.join(' か ')} です`);
    return { group, name, mml: '', make: s.make, reading, composer, seconds };
  }
  if (typeof s.file !== 'string') fail(`${where}: "file" がありません`);
  used.add(s.file);
  let mml = '';
  try {
    mml = readText('src/Songs/' + s.file);
  } catch {
    fail(`${where}: src/Songs/${s.file} がありません`);
  }
  return { group, name, mml, make: '', reading, composer, seconds };
});
// 逆向きの確認: 置いてあるのに一覧に載っていない .mml
for (const f of readdirSync(file('src/Songs/'))) {
  if (f.endsWith('.mml') && !used.has(f)) fail(`src/Songs/${f} が index.json に載っていません`);
}
write('output-es/builtin-songs.js', songs);
// 曲名を直した曲。今の名前の曲がなければ、書き間違いとみなす
const allNames = [...songs, ...readJson('songs/index.json')].map((s) => s.name);
const renamed = readJson('src/Songs/renamed.json');
// 名前を 2 回直した曲は、途中の名前 (後の行の old) へ読み替えてよい
allNames.push(...renamed.map((r) => r.old));
write('output-es/renamed-songs.js', renamed.map((r) => {
  if (!r.old || !r.new || !allNames.some((name) => name.startsWith(r.new))) fail(`src/Songs/renamed.json: "${r.new}" で始まる曲がありません`);
  return { old: r.old, new: r.new };
}));

// ---- アイコン
const data = readJson('src/Icons.json');
// 層 1 つの形: d SVG のパス、fill 塗りの色、stroke 線の色 ("" なら塗らない・引かない)、w 線の太さの倍率
const isLayer = (l) => typeof l.d === 'string' && typeof l.fill === 'string' && typeof l.stroke === 'string' && typeof l.w === 'number';
const FRAME = 48; // 図形を描いた枠の一辺
const LINE = 3.6; // 線の太さの倍率 w が 1 のときの太さ
const MARGIN = 0.8; // 絵のまわりの余白 (両側の合計)
// SVG のパス d を囲む長方形。使える命令は M L H V C S Q A Z (小文字も)。曲線は端が一番外に出る点を計算で求める
const pathBounds = (d) => {
  // b は今までに見つけた範囲。add で点を 1 つ加えて広げる
  const b = { x0: Infinity, y0: Infinity, x1: -Infinity, y1: -Infinity };
  const add = (x, y) => { b.x0 = Math.min(b.x0, x); b.y0 = Math.min(b.y0, y); b.x1 = Math.max(b.x1, x); b.y1 = Math.max(b.y1, y); };
  // 3 次のベジェ曲線。座標ごとに、傾きが 0 になる所 (2 次方程式の解) と両端を加える
  const cubic = (...p) => {
    // p は 4 つの点を x, y の順に並べた 8 個の数。a は 0 なら x、1 なら y で、at は曲線の上の t (0〜1) の位置の座標
    const at = (a, t) => (1 - t) ** 3 * p[a] + 3 * (1 - t) ** 2 * t * p[a + 2] + 3 * (1 - t) * t * t * p[a + 4] + t ** 3 * p[a + 6];
    const ts = [0, 1];
    for (const a of [0, 1]) {
      // 傾き A t² + B t + C = 0 を解く (係数は 1/3 にしてある)。A がほぼ 0 のときは 1 次方程式になる
      const A = -p[a] + 3 * p[a + 2] - 3 * p[a + 4] + p[a + 6], B = 2 * (p[a] - 2 * p[a + 2] + p[a + 4]), C = p[a + 2] - p[a];
      if (Math.abs(A) < 1e-9) { if (Math.abs(B) > 1e-9) ts.push(-C / B); } else {
        const D = B * B - 4 * A * C;
        if (D >= 0) ts.push((-B + Math.sqrt(D)) / (2 * A), (-B - Math.sqrt(D)) / (2 * A));
      }
    }
    // 曲線の上にある (t が 0〜1 の) 点だけを加える
    for (const t of ts) if (t >= 0 && t <= 1) add(at(0, t), at(1, t));
  };
  // 円弧 (傾きなしの楕円)。中心と始まり・終わりの角度を求め、間に入る上下左右の端を加える (SVG の仕様の付録 B.2.4)
  const arc = (x0, y0, rx, ry, large, sweep, x, y) => {
    add(x0, y0); add(x, y);
    if (!rx || !ry || (x0 === x && y0 === y)) return;
    // 両端の真ん中を原点にして考える。半分の差 (dx, dy) が始まりの点になる
    const dx = (x0 - x) / 2, dy = (y0 - y) / 2;
    const k = Math.max(1, Math.sqrt((dx / rx) ** 2 + (dy / ry) ** 2)); // 届かない半径は広げる
    rx *= k; ry *= k;
    // 楕円の中心 (cx1, cy1)。両端を通る楕円は 2 つあるので、large と sweep の組み合わせで符号 (f) を選ぶ
    const q = (rx * dy) ** 2 + (ry * dx) ** 2;
    const f = (large === sweep ? -1 : 1) * Math.sqrt(Math.max(0, ((rx * ry) ** 2 - q) / q));
    const cx1 = (f * rx * dy) / ry, cy1 = (-f * ry * dx) / rx;
    const cx = cx1 + (x0 + x) / 2, cy = cy1 + (y0 + y) / 2, turn = 2 * Math.PI;
    // 始まりと終わりの角度と、その間の角度の幅 (span)。sweep が 1 なら、角度の増える向きに進む
    const from = Math.atan2((dy - cy1) / ry, (dx - cx1) / rx), to = Math.atan2((-dy - cy1) / ry, (-dx - cx1) / rx);
    const norm = (a) => ((a % turn) + turn) % turn;
    const span = sweep ? norm(to - from) : norm(from - to);
    // 楕円の右・下・左・上の端のうち、弧が通るものだけを加える
    for (const [a, px, py] of [[0, cx + rx, cy], [Math.PI / 2, cx, cy + ry], [Math.PI, cx - rx, cy], [-Math.PI / 2, cx, cy - ry]]) {
      if ((sweep ? norm(a - from) : norm(from - a)) < span) add(px, py);
    }
  };
  // パスを先頭から読む。(x, y) 今の位置、(sx, sy) 図形の始まり (Z で戻る所)、(hx, hy) 直前の曲線の 2 つ目の制御点、prev 直前の命令
  let x = 0, y = 0, sx = 0, sy = 0, hx = 0, hy = 0, prev = '';
  for (const [, c, rest] of d.matchAll(/([a-zA-Z])([^a-zA-Z]*)/g)) {
    // v 命令に続く数、rel 小文字の命令か (座標が今の位置からの差になる)、size 1 回分の数の個数。
    // 数が 2 回分以上あれば、同じ命令の繰り返しとして読む
    const v = (rest.match(/[-+]?(?:\d*\.\d+|\d+\.?)/g) ?? []).map(Number), C = c.toUpperCase(), rel = c !== C;
    const size = { M: 2, L: 2, H: 1, V: 1, C: 6, S: 4, Q: 4, A: 7, Z: 0 }[C];
    if (size === undefined || (size ? v.length === 0 || v.length % size !== 0 : v.length !== 0)) fail(`src/Icons.json のパスを読めません: ${d}`);
    for (let i = 0; i < Math.max(1, v.length); i += size || 1) {
      // n(k) は k 番目の数を座標にしたもの (偶数番目が x、奇数番目が y)。(ex, ey) はこの命令の終わりの位置
      const ox = rel ? x : 0, oy = rel ? y : 0, n = (k) => v[i + k] + (k % 2 ? oy : ox);
      let ex = x, ey = y;
      if (C === 'M' || C === 'L') { ex = n(0); ey = n(1); if (C === 'M' && i === 0) { sx = ex; sy = ey; } add(ex, ey); }
      else if (C === 'H') { ex = v[i] + ox; add(ex, ey); }
      else if (C === 'V') { ey = v[i] + oy; add(ex, ey); }
      else if (C === 'C') { ex = n(4); ey = n(5); hx = n(2); hy = n(3); cubic(x, y, n(0), n(1), hx, hy, ex, ey); }
      else if (C === 'S') { // 1 つ目の制御点は、前の曲線の制御点を折り返した所
        const smooth = 'CS'.includes(prev) && prev;
        ex = n(2); ey = n(3);
        cubic(x, y, smooth ? 2 * x - hx : x, smooth ? 2 * y - hy : y, n(0), n(1), ex, ey);
        hx = n(0); hy = n(1);
      }
      // 2 次の曲線は、同じ形の 3 次の曲線に直して調べる
      else if (C === 'Q') { ex = n(2); ey = n(3); cubic(x, y, x + (2 / 3) * (n(0) - x), y + (2 / 3) * (n(1) - y), ex + (2 / 3) * (n(0) - ex), ey + (2 / 3) * (n(1) - ey), ex, ey); }
      else if (C === 'A') { ex = v[i + 5] + ox; ey = v[i + 6] + oy; arc(x, y, v[i], v[i + 1], v[i + 3], v[i + 4], ex, ey); }
      else { ex = sx; ey = sy; }
      x = ex; y = ey; prev = C;
    }
  }
  return b;
};
// 全部の層 (線の太さ込み) を囲む正方形に、余白を足したもの。アプリはこの範囲を、アイコンの大きさいっぱいに広げて描く
const iconBox = (layers) => {
  const bs = layers.map((l) => ({ ...pathBounds(l.d), half: l.stroke ? (LINE * l.w) / 2 : 0 }));
  const x0 = Math.min(...bs.map((b) => b.x0 - b.half)), y0 = Math.min(...bs.map((b) => b.y0 - b.half));
  const x1 = Math.max(...bs.map((b) => b.x1 + b.half)), y1 = Math.max(...bs.map((b) => b.y1 + b.half));
  const size = Math.max(x1 - x0, y1 - y0) + MARGIN;
  return { x: (x0 + x1 - size) / 2, y: (y0 + y1 - size) / 2, size };
};
// 楽器のアイコン: 層の形を確かめ、絵の範囲を付ける
const icons = Object.entries(data.icons).map(([name, layers]) => {
  if (!layers.every(isLayer)) fail(`src/Icons.json の "${name}": 層には "d" "fill" "stroke" (文字列) と "w" (数) が必要です`);
  return { name, layers, box: iconBox(layers) };
});
for (const key of ['family', 'gm', 'drums', 'programs']) { // 対応表に書いた名前の図形があるか
  for (const name of data[key]) if (!data.icons[name]) fail(`src/Icons.json の "${key}" にある "${name}" の図形がありません`);
}
// 操作のアイコン (index.html の <svg data-icon="名前"> と、Icons.uiIcon "名前")。中身の図形は HTML にそのまま入る
const uiIcons = Object.entries(data.ui).map(([name, { size, svg }]) => {
  if (!Number.isInteger(size) || typeof svg !== 'string') fail(`src/Icons.json の "ui" の "${name}": "size" (整数) と "svg" (文字列) が必要です`);
  return { name, size, svg };
});
// index.html で使っている名前が、すべて "ui" にあるか
for (const [, name] of readText('index.html').matchAll(/data-icon="([^"]*)"/g)) {
  if (!data.ui[name]) fail(`index.html の data-icon="${name}" が、src/Icons.json の "ui" にありません`);
}
write('output-es/icons-data.js', { icons, lineScale: LINE / FRAME, family: data.family, gm: data.gm, drums: data.drums, programs: data.programs, ui: uiIcons });

// ---- 楽器の対応表
// "drums" は並び順がドラム番号 (プリセット音色の @160〜 と同じ順)。ほかは MusicXML を読むときに使う
const table = readJson('src/Instruments.json');
// MIDI の番号 (0〜127) を確かめて、そのまま返す
const midi = (where, n) => (Number.isInteger(n) && n >= 0 && n <= 127 ? n : fail(`${where}: ${JSON.stringify(n)} は 0〜127 の整数にします`));
const HEADS = ['n', 'x', 'xo', 'd', 't']; // 符頭の形 (Score.Editor.Draw の drumHead が描けるもの)
const claimed = new Map(); // GM のドラム番号 → 読み込む打楽器
const letters = new Set();
const drums = table.drums.map(({ key, gm, from, line, head }) => {
  const where = `src/Instruments.json の "drums" の ${key}`;
  // key MML の文字、gm 書き出す番号、from 読み込む番号の並び、line 五線の上の位置、head 符頭の形
  if (!/^[A-Z]$/.test(key) || letters.has(key)) fail(`${where}: "key" は重ならない英大文字 1 文字にします`);
  letters.add(key);
  if (!Number.isInteger(line) || !HEADS.includes(head)) fail(`${where}: "line" は整数、"head" は ${HEADS.join('・')} のどれかにします`);
  for (const n of from) {
    if (claimed.has(midi(where, n))) fail(`${where}: "from" の ${n} は ${claimed.get(n)} にもあります`);
    claimed.set(n, key);
  }
  if (claimed.get(midi(where, gm)) !== key) fail(`${where}: "gm" の ${gm} が "from" にありません (書き出した MIDI を読み戻せません)`);
  return { key, gm, from, line, head };
});
// [名前の正規表現, 番号] の並び。上から順に調べて最初に合ったものを使うので、長い名前 (bass guitar) を短い名前 (guit) より前に置く
const patterns = (key, check = midi) => table[key].map(([pattern, number]) => {
  try {
    new RegExp(pattern);
  } catch {
    fail(`src/Instruments.json の "${key}": "${pattern}" は正規表現として読めません`);
  }
  return { pattern, number: check(`src/Instruments.json の "${key}" の "${pattern}"`, number) };
});
write('output-es/instruments-data.js', {
  drums,
  programsByName: patterns('programsByName'),
  drumsByName: patterns('drumsByName'),
  // SFZ・EXS のファイル名用。128 はドラム、129〜131 は金管・木管・弦の全体 (src/SoundFont.purs の groups)
  soundFontByName: patterns('soundFontByName', (where, n) => (n >= 128 && n <= 131 ? n : midi(where, n))),
  // "C5": [ふつうの符頭のときの番号, × の符頭のときの番号]。null (決めない) は -1 にする
  drumsByPosition: Object.entries(table.drumsByPosition).map(([at, [normal, cross]]) => ({ at, normal: normal ?? -1, cross: cross ?? -1 })),
  dynamics: Object.entries(table.dynamics).map(([mark, velocity]) => ({ mark, velocity: midi(`src/Instruments.json の "dynamics" の ${mark}`, velocity) })),
});

// ---- TeX のひな形 (%%% で始まる行は説明なので除く)
write('output-es/tex-template.js', readText('src/Score/sheet.tex').split('\n').filter((l) => !l.startsWith('%%%')).join('\n'));

// ---- 楽譜の PDF・TeX の紙面の設定 (項目の意味は src/Score/Print.purs の Layout)
const layout = readJson('src/Score/layout.json');
// 必要な項目の名前。1 つでも無いか、数でなければ止める
const LAYOUT_KEYS = {
  page: ['width', 'height', 'margin', 'titleHeight'], title: ['size', 'y'], composer: ['size', 'y'], pageNumber: ['size'],
  partName: ['first', 'rest'], note: ['width', 'minWidth', 'growth'], system: ['head', 'gap', 'maxSpread', 'partGap', 'maxStretch'],
  tex: ['a4Parts', 'normalSizeParts'],
};
// 0 以上の数か
const positive = (where, n) => (typeof n === 'number' && n >= 0 ? n : fail(`src/Score/layout.json の ${where}: 0 以上の数にします`));
for (const [section, keys] of Object.entries(LAYOUT_KEYS)) for (const key of keys) positive(`${section}.${key}`, layout[section]?.[key]);
// 大きい順に、重ならずに並んでいるか (空の並びも認めない)
const descending = (list) => list.length > 0 && list.every((n, i) => i === 0 || n < list[i - 1]);
if (!descending(layout.scales) || layout.scales.some((n) => !(n > 0))) fail('src/Score/layout.json の scales: 0 より大きい数を、大きい順に並べます');
if (!descending(layout.startScales.map((s) => s.parts)) || layout.startScales.at(-1).parts !== 0) fail('src/Score/layout.json の startScales: parts の多い順に並べ、最後を 0 にします');
// 始める倍率は、順に下げていく倍率 (scales) のどれかでなければならない
for (const s of layout.startScales) if (!layout.scales.includes(s.scale)) fail(`src/Score/layout.json の startScales: ${s.scale} が scales にありません`);
write('output-es/print-layout.js', layout);

// ---- プリセット音色
// 並び順が音色番号になる (@0〜@127 メロディ、@128〜@159 拡張、@160〜@177 ドラム)。形式は音色エディタの「JSON 書き出し」と同じ。
// 項目の範囲も音色エディタと同じにする (src/App/Bank.purs の opParams など)
const EXT_FIRST = 128, DRUM_FIRST = 160, BANK_SIZE = DRUM_FIRST + drums.length; // Presets.extFirst・drumFirst・bankSize
const MAX_NAME = 24; // App.Bank.maxNameLen
const OP_KEYS = ['ar', 'dr', 'sr', 'rr', 'sl', 'tl', 'ks', 'mul', 'dt', 'wave'];
// o が、ちょうど keys の項目だけを持つことを確かめる
const checkKeys = (where, o, keys) => {
  if (typeof o !== 'object' || o === null || Array.isArray(o)) fail(`${where}: { … } の形にします`);
  for (const key of keys) if (!(key in o)) fail(`${where}: "${key}" がありません`);
  for (const key of Object.keys(o)) if (!keys.includes(key)) fail(`${where}: "${key}" は使えません (書けるのは ${keys.join('・')})`);
};
// o の項目 key を、min〜max の数として読む (decimal でなければ整数だけ)
const number = (where, o, key, [min, max], decimal = false) => {
  const v = o[key];
  if (typeof v !== 'number' || v < min || v > max || !(decimal || Number.isInteger(v))) {
    fail(`${where}: "${key}" は ${min}〜${max} の${decimal ? '数' : '整数'}にします (いまは ${JSON.stringify(v)})`);
  }
  return v;
};
// 音色の値の範囲 (src/Params.json)。App.Bank のつまみと読み込みの検査も、同じ表を使う
const PARAM_KEYS = ['ar', 'dr', 'sl', 'sr', 'rr', 'tl', 'ks', 'mul', 'dt', 'wave', 'alg', 'fb', 'lfo.freq', 'lfo.pmd', 'lfo.amd', 'pitch.start', 'pitch.time', 'note', 'pan'];
const params = readJson('src/Params.json');
checkKeys('src/Params.json', params, PARAM_KEYS);
// どの項目にも、最小・最大・刻みがそろっているか
for (const [key, r] of Object.entries(params)) {
  checkKeys(`src/Params.json の "${key}"`, r, ['min', 'max', 'step']);
  if (!Object.values(r).every(Number.isFinite) || r.min >= r.max || r.step <= 0) fail(`src/Params.json の "${key}": min < max、step > 0 の数にします`);
}
write('output-es/params-data.js', params);
// o の項目 key を、表の範囲で読む (prefix は、表での名前の頭。"lfo." など)。刻みが整数の項目は整数だけ
const param = (where, o, key, prefix = '') => {
  const { min, max, step } = params[prefix + key];
  return number(where, o, key, [min, max], !Number.isInteger(step));
};
const patches = readJson('src/Presets.json');
if (!Array.isArray(patches) || patches.length !== BANK_SIZE) fail(`src/Presets.json: 音色を ${BANK_SIZE} 個並べます (いまは ${patches.length} 個)`);
// src/Presets.purs の Patch と同じ形にする。gm (MIDI 書き出しの楽器番号) は拡張音色だけ、note・pan はドラムだけに書くので、ほかは既定値を入れる
write('output-es/presets-data.js', patches.map((p, id) => {
  const where = `src/Presets.json の @${id} (${p?.name})`;
  const drum = id >= DRUM_FIRST, ext = id >= EXT_FIRST && !drum;
  // 音色 → LFO・ピッチエンベロープ → オペレータの順に、項目の過不足と範囲を確かめる
  checkKeys(where, p, ['name', 'alg', 'fb', 'lfo', 'pitch', 'ops', ...(ext ? ['gm'] : []), ...(drum ? ['note', 'pan'] : [])]);
  checkKeys(`${where} の lfo`, p.lfo, ['freq', 'pmd', 'amd']);
  checkKeys(`${where} の pitch`, p.pitch, ['start', 'time']);
  if (typeof p.name !== 'string' || !p.name || p.name.length > MAX_NAME) fail(`${where}: "name" は 1〜${MAX_NAME} 文字にします`);
  if (!Array.isArray(p.ops) || p.ops.length !== 4) fail(`${where}: "ops" にはオペレータを 4 つ並べます`);
  return {
    name: p.name,
    alg: param(where, p, 'alg'),
    fb: param(where, p, 'fb'),
    lfo: { freq: param(where, p.lfo, 'freq', 'lfo.'), pmd: number(where, p.lfo, 'pmd', [params['lfo.pmd'].min, params['lfo.pmd'].max], true), amd: param(where, p.lfo, 'amd', 'lfo.') },
    pitch: { start: param(where, p.pitch, 'start', 'pitch.'), time: param(where, p.pitch, 'time', 'pitch.') },
    ops: p.ops.map((op, i) => {
      const at = `${where} の OP${i + 1}`;
      checkKeys(at, op, [...OP_KEYS, 'am']);
      if (typeof op.am !== 'boolean') fail(`${at}: "am" は true か false にします`);
      // 項目の順番は、どの音色でも同じにそろえる (JS エンジンが同じ形の物として速く扱える)
      const v = Object.fromEntries(OP_KEYS.map((key) => [key, param(at, op, key)]));
      return { ar: v.ar, dr: v.dr, sr: v.sr, rr: v.rr, sl: v.sl, tl: v.tl, ks: v.ks, mul: v.mul, dt: v.dt, am: op.am, wave: v.wave };
    }),
    gm: ext ? number(where, p, 'gm', [0, 127]) : -1,
    note: drum ? param(where, p, 'note') : 60, // 中央のド (Presets.middleC)
    pan: drum ? param(where, p, 'pan') : 64, // 中央 (Presets.centerPan)
  };
}));

// ---- アルゴリズム (オペレータのつなぎ方)。ファイルの中のオペレータの番号は 1〜4 で、アプリの中では 0〜3 にする
const OPS = 4;
const algorithms = readJson('src/Algorithms.json').map(({ edges, carriers, positions }, i) => {
  const where = `src/Algorithms.json の ${i} 番`;
  const isOp = (n) => Number.isInteger(n) && n >= 1 && n <= OPS;
  if (!Array.isArray(edges) || !edges.every(([from, to]) => isOp(from) && isOp(to) && from < to)) {
    fail(`${where}: "edges" は [変調する側, 変調される側] の並びで、変調する側を小さい番号にします`);
  }
  if (!Array.isArray(carriers) || carriers.length === 0 || !carriers.every(isOp)) fail(`${where}: "carriers" はオペレータの番号 (1〜${OPS}) の並びです`);
  if (!Array.isArray(positions) || positions.length !== OPS || !positions.flat().every(Number.isFinite)) fail(`${where}: "positions" は [列, 行] を ${OPS} つ並べます`);
  // 番号を 1 つずつ減らして、アプリの中の数え方 (0 から) にする
  return {
    edges: edges.map(([from, to]) => ({ from: from - 1, to: to - 1 })),
    carriers: carriers.map((n) => n - 1),
    positions: positions.map(([x, y]) => ({ x, y })),
  };
});
// 音源は番号を (個数 - 1) でマスクする
if (algorithms.length === 0 || (algorithms.length & (algorithms.length - 1)) !== 0) fail('src/Algorithms.json の数は 2 の累乗にします');
write('output-es/algorithms-data.js', algorithms);
if (algorithms.length !== params.alg.max + 1) fail('src/Algorithms.json の数が、src/Params.json の "alg" の範囲と合いません');

// ---- PC キーの割り当て (KeyboardEvent.code。同じ画面で使うキーが重なっていないか)
const keys = readJson('src/Keys.json');
checkKeys('src/Keys.json', keys, ['lower', 'upper', 'noteNames']);
for (const [name, list] of Object.entries({ '鍵盤 (lower と upper)': [...keys.lower, ...keys.upper], noteNames: keys.noteNames })) {
  if (!list.every((k) => typeof k === 'string' && k) || new Set(list).size !== list.length) fail(`src/Keys.json の ${name}: キーの名前が空か、重複しています`);
}
if (keys.noteNames.length !== 7) fail('src/Keys.json の "noteNames": ドからシまでの 7 つにします');
write('output-es/keys-data.js', keys);

// ---- 表示文字列
// { "画面名": { "キー": "文字列" か ["文字列", …] } } を、画面名ごとのレコードにする。
// {名前} を含む文字列は、その名前のフィールド (文字列) を持つレコードを受け取る関数になる。
const ui = readJson('src/UiText.json');
// 数と順番が、コード側の表と合っている必要があるもの
const LENGTHS = {
  'names.waves': 6, // Synth.Engine の波形
  'names.patchFamilies': 20, // 160 音色 ÷ 8 (Presets.familySize)
  'names.drums': drums.length, // src/Instruments.json の "drums" の順
  'names.keysJa': 15, // ♭7 〜 ♯7
  'names.keysEn': 15,
  'names.keysDe': 15,
};
// PureScript の項目名にできる綴りか
const isName = (k) => /^[a-z][A-Za-z0-9]*$/.test(k);
// PureScript の文字列の書き方 (\\ \" \n)。HTML に入れる所があるので < と & は使えない
const literal = (where, text) => {
  if (typeof text !== 'string') fail(`${where}: 文字列ではありません`);
  if (/[<&"]/.test(text)) fail(`${where}: 半角の < & " は使えません (画面の HTML にそのまま入れる所があるため)`);
  if (/[\u0000-\u0009\u000b-\u001f]/.test(text)) fail(`${where}: 制御文字 (タブなど) は使えません`);
  return '"' + text.replace(/\\/g, '\\\\').replace(/"/g, '\\"').replace(/\n/g, '\\n') + '"';
};
// 書き出すモジュールの行。画面名ごとに、型の宣言と値を 1 組ずつ足していく
const moduleLines = [
  '-- 自動生成: tools/gen_data.mjs が src/UiText.json から作る。直接編集しない (作り直すと消える)',
  '-- | 画面に出す文字列。差し込み ({名前}) のある文字列は、レコードを受け取る関数になる',
  'module UiText where',
  '',
  'import Prelude',
];
for (const [section, entries] of Object.entries(ui)) {
  if (!isName(section)) fail(`src/UiText.json の "${section}": 名前は小文字で始まる英数字にします`);
  // types 型の宣言の項目、values 値の項目 (同じ順に並ぶ)
  const types = [], values = [];
  for (const [key, value] of Object.entries(entries)) {
    const where = `src/UiText.json の ${section}.${key}`;
    if (!isName(key)) fail(`${where}: 名前は小文字で始まる英数字にします`);
    const length = LENGTHS[`${section}.${key}`];
    // 並びの文字列。数の決まっているものは、個数も確かめる
    if (Array.isArray(value)) {
      if (length !== undefined && value.length !== length) fail(`${where}: ${length} 個にします (いまは ${value.length} 個)`);
      types.push(`${key} :: Array String`);
      values.push(`${key}:\n      [ ${value.map((v, i) => literal(`${where} の ${i + 1} 個目`, v)).join('\n      , ')}\n      ]`);
      continue;
    }
    if (length !== undefined) fail(`${where}: ${length} 個の文字列の配列にします`);
    // "{a} と {b}" → [地の文, a, 地の文, b, 地の文] (奇数番目が差し込みの名前)
    const parts = literal(where, value).slice(1, -1).split(/\{([a-z][A-Za-z0-9]*)\}/);
    // 差し込みがなければ、ただの文字列
    if (parts.length === 1) {
      types.push(`${key} :: String`);
      values.push(`${key}: "${parts[0]}"`);
      continue;
    }
    // 差し込みがあれば、\p -> "地の文" <> p.名前 <> … の関数にする。同じ名前が 2 度出てきても、項目は 1 つ
    const names = [...new Set(parts.filter((_, i) => i % 2))];
    types.push(`${key} :: { ${names.map((n) => `${n} :: String`).join(', ')} } -> String`);
    const expr = parts.map((t, i) => (i % 2 ? `p.${t}` : t && `"${t}"`)).filter(Boolean).join(' <> ');
    values.push(`${key}: \\p -> ${expr}`);
  }
  moduleLines.push('', `${section} ::`, `  { ${types.join('\n  , ')}`, '  }', `${section} =`, `  { ${values.join('\n  , ')}`, '  }');
}
// 数の決まっている項目が、名前ごと無くなっていないか
for (const key of Object.keys(LENGTHS)) {
  const [section, name] = key.split('.');
  if (!ui[section]?.[name]) fail(`src/UiText.json に ${key} がありません`);
}
writeFileSync(file('src/UiText.purs'), moduleLines.join('\n') + '\n');
