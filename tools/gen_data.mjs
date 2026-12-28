// =====================================================================================================================
// 分けて置いたデータ (内蔵曲・アイコン・プリセット音色・アルゴリズム・楽器の対応表・TeX のひな形・表示文字列) を、アプリに取り込める形にまとめるスクリプト
// =====================================================================================================================
//
// 【何をするか】 npm run build の最初 (spago build の前) に実行し、次の 9 つを書き出す。
//   output-es/builtin-songs.js  src/Songs/index.json と src/Songs/*.mml をまとめたもの (src/Songs.js が取り込む)
//   output-es/icons-data.js     src/Icons.json をまとめたもの (src/Icons.js が取り込む)
//   output-es/presets-data.js   src/Presets.json をまとめたもの (src/Presets.js が取り込む)
//   output-es/algorithms-data.js src/Algorithms.json をまとめたもの (src/Presets.js が取り込む)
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
const file = (p) => new URL(p, root);
// 改行は LF にそろえる (Windows で編集すると CR+LF になることがある)
const readText = (p) => readFileSync(file(p), 'utf8').replace(/\r\n?/g, '\n');
const fail = (message) => {
  console.error('gen_data: ' + message);
  process.exit(1);
};
const readJson = (p) => {
  try {
    return JSON.parse(readText(p));
  } catch (e) {
    return fail(`${p} を読めません: ${e.message}`);
  }
};
const write = (p, value) => writeFileSync(file(p), `export default ${JSON.stringify(value)};\n`);
mkdirSync(file('output-es/'), { recursive: true });

// ---- 内蔵曲
// src/Songs.purs がその場で組み立てる曲 (一覧では "file" の代わりに "make" で指定する)
const MAKERS = ['allPatchesTour', 'extPatchesTour'];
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
for (const f of readdirSync(file('src/Songs/'))) {
  if (f.endsWith('.mml') && !used.has(f)) fail(`src/Songs/${f} が index.json に載っていません`);
}
write('output-es/builtin-songs.js', songs);
// 曲名を直した曲。今の名前の曲がなければ、書き間違いとみなす
const allNames = [...songs, ...readJson('songs/index.json')].map((s) => s.name);
write('output-es/renamed-songs.js', readJson('src/Songs/renamed.json').map((r) => {
  if (!r.old || !r.new || !allNames.some((name) => name.startsWith(r.new))) fail(`src/Songs/renamed.json: "${r.new}" で始まる曲がありません`);
  return { old: r.old, new: r.new };
}));

// ---- アイコン
const data = readJson('src/Icons.json');
const isLayer = (l) => typeof l.d === 'string' && typeof l.fill === 'string' && typeof l.stroke === 'string' && typeof l.w === 'number';
const icons = Object.entries(data.icons).map(([name, layers]) => {
  if (!layers.every(isLayer)) fail(`src/Icons.json の "${name}": 層には "d" "fill" "stroke" (文字列) と "w" (数) が必要です`);
  return { name, layers };
});
for (const key of ['family', 'gm', 'drums']) { // 対応表に書いた名前の図形があるか
  for (const name of data[key]) if (!data.icons[name]) fail(`src/Icons.json の "${key}" にある "${name}" の図形がありません`);
}
// 操作のアイコン (index.html の <svg data-icon="名前"> と、Icons.uiIcon "名前")。中身の図形は HTML にそのまま入る
const uiIcons = Object.entries(data.ui).map(([name, { size, svg }]) => {
  if (!Number.isInteger(size) || typeof svg !== 'string') fail(`src/Icons.json の "ui" の "${name}": "size" (整数) と "svg" (文字列) が必要です`);
  return { name, size, svg };
});
for (const [, name] of readText('index.html').matchAll(/data-icon="([^"]*)"/g)) {
  if (!data.ui[name]) fail(`index.html の data-icon="${name}" が、src/Icons.json の "ui" にありません`);
}
write('output-es/icons-data.js', { icons, family: data.family, gm: data.gm, drums: data.drums, ui: uiIcons });

// ---- 楽器の対応表
// "drums" は並び順がドラム番号 (プリセット音色の @160〜 と同じ順)。ほかは MusicXML を読むときに使う
const table = readJson('src/Instruments.json');
const midi = (where, n) => (Number.isInteger(n) && n >= 0 && n <= 127 ? n : fail(`${where}: ${JSON.stringify(n)} は 0〜127 の整数にします`));
const HEADS = ['n', 'x', 'xo', 'd', 't']; // 符頭の形 (Score.Editor.Draw の drumHead が描けるもの)
const claimed = new Map(); // GM のドラム番号 → 読み込む打楽器
const letters = new Set();
const drums = table.drums.map(({ key, gm, from, line, head }) => {
  const where = `src/Instruments.json の "drums" の ${key}`;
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
const patterns = (key) => table[key].map(([pattern, number]) => {
  try {
    new RegExp(pattern);
  } catch {
    fail(`src/Instruments.json の "${key}": "${pattern}" は正規表現として読めません`);
  }
  return { pattern, number: midi(`src/Instruments.json の "${key}" の "${pattern}"`, number) };
});
write('output-es/instruments-data.js', {
  drums,
  programsByName: patterns('programsByName'),
  drumsByName: patterns('drumsByName'),
  // "C5": [ふつうの符頭のときの番号, × の符頭のときの番号]。null (決めない) は -1 にする
  drumsByPosition: Object.entries(table.drumsByPosition).map(([at, [normal, cross]]) => ({ at, normal: normal ?? -1, cross: cross ?? -1 })),
  dynamics: Object.entries(table.dynamics).map(([mark, velocity]) => ({ mark, velocity: midi(`src/Instruments.json の "dynamics" の ${mark}`, velocity) })),
});

// ---- TeX のひな形 (%%% で始まる行は説明なので除く)
write('output-es/tex-template.js', readText('src/Score/sheet.tex').split('\n').filter((l) => !l.startsWith('%%%')).join('\n'));

// ---- 楽譜の PDF・TeX の紙面の設定 (項目の意味は src/Score/Print.purs の Layout)
const layout = readJson('src/Score/layout.json');
const LAYOUT_KEYS = {
  page: ['width', 'height', 'margin', 'titleHeight'], title: ['size', 'y'], composer: ['size', 'y'], pageNumber: ['size'],
  partName: ['first', 'rest'], note: ['width', 'minWidth', 'growth'], system: ['head', 'gap', 'maxSpread', 'partGap', 'maxStretch'],
  tex: ['a4Parts', 'normalSizeParts'],
};
const positive = (where, n) => (typeof n === 'number' && n >= 0 ? n : fail(`src/Score/layout.json の ${where}: 0 以上の数にします`));
for (const [section, keys] of Object.entries(LAYOUT_KEYS)) for (const key of keys) positive(`${section}.${key}`, layout[section]?.[key]);
const descending = (list) => list.length > 0 && list.every((n, i) => i === 0 || n < list[i - 1]);
if (!descending(layout.scales) || layout.scales.some((n) => !(n > 0))) fail('src/Score/layout.json の scales: 0 より大きい数を、大きい順に並べます');
if (!descending(layout.startScales.map((s) => s.parts)) || layout.startScales.at(-1).parts !== 0) fail('src/Score/layout.json の startScales: parts の多い順に並べ、最後を 0 にします');
for (const s of layout.startScales) if (!layout.scales.includes(s.scale)) fail(`src/Score/layout.json の startScales: ${s.scale} が scales にありません`);
write('output-es/print-layout.js', layout);

// ---- プリセット音色
// 並び順が音色番号になる (@0〜@127 メロディ、@128〜@159 拡張、@160〜@177 ドラム)。形式は音色エディタの「JSON 書き出し」と同じ。
// 項目の範囲も音色エディタと同じにする (src/App/Bank.purs の opParams など)
const EXT_FIRST = 128, DRUM_FIRST = 160, BANK_SIZE = DRUM_FIRST + drums.length; // Presets.extFirst・drumFirst・bankSize
const MAX_NAME = 24; // App.Bank.maxNameLen
const OP_RANGES = { ar: [0, 31], dr: [0, 31], sr: [0, 31], rr: [0, 15], sl: [0, 15], tl: [0, 127], ks: [0, 3], mul: [0, 15], dt: [-7, 7], wave: [0, 5] };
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
const patches = readJson('src/Presets.json');
if (!Array.isArray(patches) || patches.length !== BANK_SIZE) fail(`src/Presets.json: 音色を ${BANK_SIZE} 個並べます (いまは ${patches.length} 個)`);
// src/Presets.purs の Patch と同じ形にする。gm (MIDI 書き出しの楽器番号) は拡張音色だけ、note・pan はドラムだけに書くので、ほかは既定値を入れる
write('output-es/presets-data.js', patches.map((p, id) => {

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
  return {
    edges: edges.map(([from, to]) => ({ from: from - 1, to: to - 1 })),
    carriers: carriers.map((n) => n - 1),
    positions: positions.map(([x, y]) => ({ x, y })),
  };
});
// 音源は番号を (個数 - 1) でマスクする
if (algorithms.length === 0 || (algorithms.length & (algorithms.length - 1)) !== 0) fail('src/Algorithms.json の数は 2 の累乗にします');
write('output-es/algorithms-data.js', algorithms);
  const where = `src/Presets.json の @${id} (${p?.name})`;
  const drum = id >= DRUM_FIRST, ext = id >= EXT_FIRST && !drum;
  checkKeys(where, p, ['name', 'alg', 'fb', 'lfo', 'pitch', 'ops', ...(ext ? ['gm'] : []), ...(drum ? ['note', 'pan'] : [])]);
  checkKeys(`${where} の lfo`, p.lfo, ['freq', 'pmd', 'amd']);
  checkKeys(`${where} の pitch`, p.pitch, ['start', 'time']);
  if (typeof p.name !== 'string' || !p.name || p.name.length > MAX_NAME) fail(`${where}: "name" は 1〜${MAX_NAME} 文字にします`);
  if (!Array.isArray(p.ops) || p.ops.length !== 4) fail(`${where}: "ops" にはオペレータを 4 つ並べます`);
  return {
    name: p.name,
    alg: number(where, p, 'alg', [0, 7]),
    fb: number(where, p, 'fb', [0, 7]),
    lfo: { freq: number(where, p.lfo, 'freq', [0, 20], true), pmd: number(where, p.lfo, 'pmd', [0, 100], true), amd: number(where, p.lfo, 'amd', [0, 24], true) },
    pitch: { start: number(where, p.pitch, 'start', [-48, 48]), time: number(where, p.pitch, 'time', [0.005, 1], true) },
    ops: p.ops.map((op, i) => {
      const at = `${where} の OP${i + 1}`;
      checkKeys(at, op, [...Object.keys(OP_RANGES), 'am']);
      if (typeof op.am !== 'boolean') fail(`${at}: "am" は true か false にします`);
      const v = Object.fromEntries(Object.entries(OP_RANGES).map(([key, range]) => [key, number(at, op, key, range)]));
      return { ar: v.ar, dr: v.dr, sr: v.sr, rr: v.rr, sl: v.sl, tl: v.tl, ks: v.ks, mul: v.mul, dt: v.dt, am: op.am, wave: v.wave };
    }),
    gm: ext ? number(where, p, 'gm', [0, 127]) : -1,
    note: drum ? number(where, p, 'note', [0, 127]) : 60, // 中央のド (Presets.middleC)
    pan: drum ? number(where, p, 'pan', [0, 127]) : 64, // 中央 (Presets.centerPan)
  };
}));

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
const isName = (k) => /^[a-z][A-Za-z0-9]*$/.test(k);
// PureScript の文字列の書き方 (\\ \" \n)。HTML に入れる所があるので < と & は使えない
const literal = (where, text) => {
  if (typeof text !== 'string') fail(`${where}: 文字列ではありません`);
  if (/[<&"]/.test(text)) fail(`${where}: 半角の < & " は使えません (画面の HTML にそのまま入れる所があるため)`);
  if (/[\u0000-\u0009\u000b-\u001f]/.test(text)) fail(`${where}: 制御文字 (タブなど) は使えません`);
  return '"' + text.replace(/\\/g, '\\\\').replace(/"/g, '\\"').replace(/\n/g, '\\n') + '"';
};
const moduleLines = [
  '-- 自動生成: tools/gen_data.mjs が src/UiText.json から作る。直接編集しない (作り直すと消える)',
  '-- | 画面に出す文字列。差し込み ({名前}) のある文字列は、レコードを受け取る関数になる',
  'module UiText where',
  '',
  'import Prelude',
];
for (const [section, entries] of Object.entries(ui)) {
  if (!isName(section)) fail(`src/UiText.json の "${section}": 名前は小文字で始まる英数字にします`);
  const types = [], values = [];
  for (const [key, value] of Object.entries(entries)) {
    const where = `src/UiText.json の ${section}.${key}`;
    if (!isName(key)) fail(`${where}: 名前は小文字で始まる英数字にします`);
    const length = LENGTHS[`${section}.${key}`];
    if (Array.isArray(value)) {
      if (length !== undefined && value.length !== length) fail(`${where}: ${length} 個にします (いまは ${value.length} 個)`);
      types.push(`${key} :: Array String`);
      values.push(`${key}:\n      [ ${value.map((v, i) => literal(`${where} の ${i + 1} 個目`, v)).join('\n      , ')}\n      ]`);
      continue;
    }
    if (length !== undefined) fail(`${where}: ${length} 個の文字列の配列にします`);
    // "{a} と {b}" → [地の文, a, 地の文, b, 地の文] (奇数番目が差し込みの名前)
    const parts = literal(where, value).slice(1, -1).split(/\{([a-z][A-Za-z0-9]*)\}/);
    if (parts.length === 1) {
      types.push(`${key} :: String`);
      values.push(`${key}: "${parts[0]}"`);
      continue;
    }
    const names = [...new Set(parts.filter((_, i) => i % 2))];
    types.push(`${key} :: { ${names.map((n) => `${n} :: String`).join(', ')} } -> String`);
    const expr = parts.map((t, i) => (i % 2 ? `p.${t}` : t && `"${t}"`)).filter(Boolean).join(' <> ');
    values.push(`${key}: \\p -> ${expr}`);
  }
  moduleLines.push('', `${section} ::`, `  { ${types.join('\n  , ')}`, '  }', `${section} =`, `  { ${values.join('\n  , ')}`, '  }');
}
for (const key of Object.keys(LENGTHS)) {
  const [section, name] = key.split('.');
  if (!ui[section]?.[name]) fail(`src/UiText.json に ${key} がありません`);
}
writeFileSync(file('src/UiText.purs'), moduleLines.join('\n') + '\n');
