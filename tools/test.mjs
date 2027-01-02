// =====================================================================================================================
// アプリの計算部分のテスト: MML・楽譜・MIDI・MusicXML・SoundFont の動作が、直した後も変わっていないか確かめる。
// =====================================================================================================================
//   npm run build && npm test          (= node tools/test.mjs。全部合えば 0、違いがあれば 1 で終わる)
//   npm run test:update                (= node tools/test.mjs --update。内蔵曲の記録と、曲の一覧に載せる長さを、いまの出力で書き直す)
//
// 【確かめる内容】
//   1. MML の決まり … 短い MML と、期待する音符 (下の cases)。どの決まりが壊れたかが、名前で分かる
//   2. SoundFont   … その場で作った小さな .sf2 を読み、Web Audio の代わりの記録係に鳴らして、つまみの値を見る
//                    端末のファイルを直接読む選び方と、次に来たときの開き直しも、ブラウザの代わりの部品で確かめる
//   3. 内蔵曲      … 全曲を、演奏データ・楽譜を通した MML・MIDI (と、その読み直し)・MusicXML に変え、その要約値 (ハッシュ) を
//                    tools/data/test_songs.json の記録と比べる。思いがけない違いを、広く浅く見つけるためのもの
//   4. 曲の長さ    … 曲選択画面に出す長さ (songs/index.json と src/Songs/index.json の "seconds") が、演奏の長さと合っているか
//
// 【内蔵曲の記録が違ったとき】
//   意図して動作を変えたのなら、違いが思ったとおりか確かめてから test:update で記録を書き直す。
//   曲の中身を変えたり曲を足したりしただけなら、失敗にはせず「記録のない曲」として数だけ知らせる (これも test:update で記録する)。
//
// 画面の動作と、出てくる音そのものは見ていない (音源の計算は test_wasm.mjs)。
import { createHash } from 'node:crypto';
import { readFileSync, writeFileSync } from 'node:fs';
import { availableParallelism } from 'node:os';
import { fileURLToPath } from 'node:url';
import { Worker, isMainThread, parentPort, workerData } from 'node:worker_threads';

const root = fileURLToPath(new URL('../', import.meta.url));
// リポジトリの中のファイルを読む
const read = (file) => readFileSync(root + file, 'utf8');
const RECORD = 'tools/data/test_songs.json'; // 内蔵曲の記録: ファイル名 → [曲の中身, 演奏データ, MML, MIDI, MIDI の読み直し, MusicXML] の要約値
const BUNDLE = root + 'output-es/test-bundle.mjs';

if (isMainThread) await main();
else await runSongs(workerData);

// 出力のモジュールをまとめて読み込み、4 種類の比較を順に行う
async function main() {
  // output-es のモジュールは .txt (字形データ) も読むので、アプリと同じ esbuild で 1 つにまとめてから読み込む
  const { build } = await import('esbuild');
  const names = { Mml: 'Mml', SM: 'Score.Model', Midi: 'Midi', MX: 'MusicXml', SF: 'SoundFont', P: 'Presets', Songs: 'Songs', Util: 'Util' };
  // names の短い名前で各モジュールを export する入り口を作り、1 つのファイル (BUNDLE) にまとめる
  await build({
    stdin: { contents: Object.entries(names).map(([k, m]) => `export * as ${k} from './output-es/${m}/index.js';`).join('\n'), resolveDir: root },
    bundle: true, format: 'esm', loader: { '.txt': 'text', '.wasm': 'binary' }, outfile: BUNDLE, logLevel: 'error',
  });
  const app = await import(BUNDLE);
  // テストは 4 つ: MML の決まり、SoundFont、開いたファイルの覚え方、全曲。--update を付けると、全曲の記録を今の結果で書き直す
  const failures = [...testMml(app), ...await testSoundFont(app), ...await testStoredFiles(app), ...await testSongs(app, process.argv.includes('--update'))];
  for (const f of failures) console.log('NG  ' + f);
  console.log(failures.length ? `NG: ${failures.length} 件が違います` : 'OK: すべて一致');
  process.exit(failures.length ? 1 : 0);
}

// 名前付きの比較をまとめて行い、違ったものの説明を返す
function check(title, results) {
  // results は [名前, 結果, 期待する値] の並び。配列も比べられるように、JSON の文字列にして比べる
  const bad = results.filter(([, actual, expected]) => JSON.stringify(actual) !== JSON.stringify(expected));
  console.log(`${title}: ${results.length - bad.length} / ${results.length}`);
  return bad.map(([name, actual, expected]) => `${title}「${name}」\n      期待 ${JSON.stringify(expected)}\n      結果 ${JSON.stringify(actual)}`);
}

// ---------------------------------------------------------------------------------------------------- 1. MML の決まり
function testMml({ Mml, SM, Util }) {
  // 音符 1 つを「高さ@始まり+鳴る長さ」と書く。時刻と長さは 4 分音符を 1 とし、高さは MIDI の番号 (o4 c = 60)、ドラムは D と番号。
  // 普通の音は音長の q/8 だけ鳴る。計算しやすいように、q を書かない例では先頭に q8 を付けて、音長いっぱい鳴らす
  const beats = (ticks) => Number((ticks / Mml.tpq).toFixed(3));
  const notes = (song) => song.tracks.flatMap((t) => t.notes)
    .map((n) => `${n.drum >= 0 ? 'D' + n.drum : n.note}@${beats(n.tick)}+${beats(n.gate)}`).join(' ');
  // 例を足すときは、期待する音符を手で考えて書く (いまの出力を写すと、間違っていても気付けない)。
  // [説明, MML, 期待する音符, エラーの数 (省くと 0)]
  const cases = [
    ['音階とオクターブ', 'A q8 o4 l4 c d+ e- > c < b', '60@0+1 63@1+1 63@2+1 72@3+1 71@4+1'],
    ['音長と付点', 'A q8 o4 c8 c4. c2.. c1', '60@0+0.5 60@0.5+1.5 60@2+3.5 60@5.5+4'],
    ['休符と休符を伸ばす', 'A q8 o4 l4 c r8 c r4&8 c', '60@0+1 60@1.5+1 60@4+1'],
    ['q は鳴らす割合', 'A q4 o4 c4 c2', '60@0+0.5 60@1+1'],
    ['音長でつなぐタイ', 'A q8 o4 c4&8 d4^16', '60@0+1.5 62@1.5+1.25'],
    ['同じ高さのタイは小節線もまたぐ', 'A q8 o4 c4 & | c8 d8', '60@0+1.5 62@1.5+0.5'],
    ['違う高さはスラー (音長いっぱい鳴る)', 'A q4 o4 c4&d4 e4', '60@0+1 62@1+0.5 64@2+0.5'],
    ['和音は同じ時刻に低い順', "A q8 o4 'gce'4 d4", '60@0+1 64@0+1 67@0+1 62@1+1'],
    ['和音のタイ', "A q8 o4 'ce'4&'ec'4&8 c4", '60@0+2.5 64@0+2.5 60@2.5+1'],
    ['違う和音はつながない', "A q8 o4 'ce'4&'cf'4", '60@0+1 64@0+1 60@1+1 65@1+1'],
    ['音量 0 は時間だけ進む', "A q8 o4 v0 c4 'ce'4 v8 d4", '62@2+1'],
    ['移調', 'A q8 o4 k2 c4 k-1 c4', '62@0+1 59@1+1'],
    ['ループは省くと 2 回', 'A q8 o4 l4 [c]', '60@0+1 60@1+1'],
    ['ループの回数と、最後の回で抜ける :', 'A q8 o4 l4 [c:d]3 e', '60@0+1 62@1+1 60@2+1 62@3+1 60@4+1 64@5+1'],
    ['入れ子のループ', 'A q8 o4 l4 [[c]2 d]2', '60@0+1 60@1+1 62@2+1 60@3+1 60@4+1 62@5+1'],
    ['ループの 0 回と 1 回', 'A q8 o4 l4 [c]0 [d]1 e', '62@0+1 64@1+1'],
    ['閉じていないループは終わりで閉じる', 'A q8 o4 l4 [c d', '60@0+1 62@1+1 60@2+1 62@3+1', 1],
    ['余分な ] は読み飛ばす', 'A q8 o4 l4 c ] d', '60@0+1 62@1+1', 1],
    ['大きすぎるループ (閉じてあるので、閉じ忘れのエラーは出さない)', 'A [[[[c]999]999]999]999', '', 1],
    ['ドラムは続けて書くと同時', 'R BH4 S8 r8 H4', 'D0@0+1 D2@0+1 D1@1+0.5 D2@2+1'],
    ['音域の外は知らせて除く', "A q8 o8 k60 c4 'ce'4 o1 d4", '86@2+1', 3],
    ['音量 0 でも音域は調べる', "A o8 k60 v0 c4 'ce'4", '', 3],
    ['知らない文字は飛ばして続ける', 'A q8 o4 c4 z d4', '60@0+1 62@1+1', 1],
    ['閉じていない和音', "A q8 o4 d4 'ce", '62@0+1', 1],
  ].map(([name, mml, expected, errors = 0]) => {
    const song = Mml.compile(mml);
    return [name, [notes(song), song.errors.length], [expected, errors]];
  });

  // 演奏のイベント: 「時刻 (秒) と、+ 鳴らす / - 離す、ボイスの番号」
  const events = (mml) => Mml.compile(mml).events.map((e) => `${Number(e.time.toFixed(4))}${e.on ? '+' : '-'}${e.v}`).join(' ');
  const drums = Mml.compile('R B4').events[0].v; // ドラムのボイスは、メロディの後ろの決まった番号
  // 同時に 9 音の和音を、n 個のトラック (A, B, C …) に 1 つずつ置いた曲
  const chords = (n) => Array.from({ length: n }, (_, i) => String.fromCharCode(65 + i) + " 'cdefgab>cd'4").join('\n'); // 9 音ずつ
  const voices = Mml.compile(chords(26)); // R はリズムなので 25 トラック。25 × 9 音は、ボイスの数より多い
  const used = voices.events.filter((e) => e.on).map((e) => e.v);
  cases.push(
    ['テンポ 120 では 4 分音符が 0.5 秒、同じ時刻は離すのが先', events('A t120 q8 c4 d4'), '0+0 0.5-0 0.5+0 1-0'],
    ['途中のテンポは、ほかのトラックにも効く', events('A t120 q8 c4 t60 d4\nB q8 r4 e4'), '0+0 0.5-0 0.5+0 0.5+1 1.5-0 1.5-1'],
    ['和音の分だけボイスを割り当てる', events("A t120 q8 'ce'4\nB q8 g4"), '0+0 0+1 0+2 0.5-0 0.5-1 0.5-2'],
    ['ドラムは打楽器ごとに決まったボイス', events('A t120 q8 c4\nR B8 S8'), `0+0 0+${drums} 0.25-${drums} 0.25+${drums + 1} 0.5-0 0.5-${drums + 1}`],
    ['ボイスが足りなければ上の音から省く (同じボイスは重ならない)', [new Set(used).size, used.length, voices.errors.length > 0], [drums, drums, true]],
    ['長さの表示 (秒 → 分:秒)', [0, 5, 60, 695, 3599, 3600, 3725].map(Util.fmtLength), ['', '0:05', '1:00', '11:35', '59:59', '1:00:00', '1:02:05']],
    ['休符で終わる曲の長さ', Mml.compile('A t120 c4 r2.').duration, 2],
  );

  // 楽譜 → MML → 楽譜 で変わらないか (書き出した MML を、もう一度読んで書き出す)
  const again = (mml) => SM.exportMML(SM.importMML(mml).score)('題');
  // 音色・音量・ゲート・テンポの変化、スラー、和音、リズムを一通り含む曲。1 回書き出した形をもう一度読み書きして比べる
  const long = "#meter 3/4\n#key -2\nA @5 v12 q6 l8 [c d e4 r8 c8&d8]3 'ceg'2. t90 v9 f2.\nR [B4 H8 H8 S4]4 t70 B2.";
  cases.push(['書き出した MML を読み直しても同じ', again(again(long)), again(long)]);
  cases.push(['書き出しても音符は同じ', notes(Mml.compile(again(long))), notes(Mml.compile(long))]);
  return check('MML の決まり', cases);
}

// ---------------------------------------------------------------------------------------------------- 2. SoundFont
async function testSoundFont({ SF }) {
  // Web Audio の代わり: つまみに入れた値を、節の種類ごとに記録する
  globalThis.AudioBuffer = class {
    constructor(o) { Object.assign(this, o); this.duration = o.length / o.sampleRate; this.data = new Float32Array(o.length); }
    getChannelData() { return this.data; }
  };
  const round = (x) => (typeof x === 'number' ? Number(x.toPrecision(6)) : x);
  // つまみ (AudioParam) の代わり。value に入れた値と、時刻を決めて変える操作の [種類, 値, 時刻] を覚える
  const param = () => {
    const calls = [];
    const p = { value: null, calls };
    for (const m of ['setValueAtTime', 'linearRampToValueAtTime', 'exponentialRampToValueAtTime', 'cancelScheduledValues'])
      p[m] = (...a) => calls.push([m.replace(/(Value)?(AtTime|ToValueAtTime)$|ScheduledValues$/g, ''), ...a.map(round)]);
    return p;
  };
  // AudioContext の代わり。作った節を順に覚える。音は出さず、つなぎ方も記録しない
  const makeContext = () => {
    const made = [];
    const node = (kind) => () => {
      const n = { kind, calls: [], connect() {}, disconnect() {}, start: (t) => n.calls.push(['start', round(t)]), stop: (t) => n.calls.push(['stop', round(t)]) };
      for (const k of ['gain', 'pan', 'playbackRate', 'detune', 'frequency', 'Q']) n[k] = param();
      made.push(n);
      return n;
    };
    const ctx = { sampleRate: 48000, made };
    for (const k of ['BufferSource', 'Gain', 'StereoPanner', 'Oscillator', 'BiquadFilter', 'WaveShaper']) ctx['create' + k] = node(k);
    return ctx;
  };
  // ファイルを開き、SoundFont か、開けない理由の名前を返す。
  // Either の中身は、purs-backend-es では _1、標準のコンパイラでは value0 に入る
  const open = (file) => new Promise((k) => SF.parse(file)(() => {})((r) => () => k(r._1 ?? r.value0))());
  // 楽器の指定 gens ([番号, 値] の並び。番号は SoundFont.purs の param) で 1 音鳴らし、できた節の並びを返す。
  // 音色 0 番、強さ 1、時刻 2 秒。波形は 48000 Hz・1000 サンプル・元の高さ 60 で、100〜900 がループ
  const play = async (gens, { note = 60, modDepth = 0, off } = {}) => {
    const font = await open(new Blob([tinySf2(gens)]));
    if (!font?.presets) return null;
    const ctx = makeContext();
    const player = SF.newPlayer(font)(false)();
    // off を渡すと、その時刻 (秒) に離す
    const ev = { t: 2, on: true, v: 0, note, drum: -1, gain: 1, pan: 64, patch: 0, modDepth };
    const events = off ? [ev, { ...ev, t: off, on: false }] : [ev];
    await new Promise((k) => SF.prepare(font)(events)(k)()); // 波形を読み終えるのを待つ
    SF.playNow(player)(ctx)({})(0)((e) => e.t)(events)();
    const all = (kind) => ctx.made.filter((n) => n.kind === kind);
    return { source: all('BufferSource')[0], gains: all('Gain'), pan: all('StereoPanner')[0], filter: all('BiquadFilter')[0], lfos: all('Oscillator'), count: ctx.made.length };
  };
  // 番号の意味: 0・1 始まりと終わりのずらし、54 ループの種類、33〜38 音量のエンベロープ (待つ・立ち上がり・保つ・減衰・
  // サステイン・消音)、39 鍵で変わる保つ時間、8・9 フィルタの高さと共振、11 と 25〜29 フィルタのエンベロープ、
  // 23・24・6 ビブラート (始まり・速さ・深さ)、21・22・13 音量の揺れ (同じ順)。時間は 0 が 1 秒、1200 で 2 秒
  const plain = await play([]);
  const loop = await play([[54, 1]]), offset = await play([[0, 10], [1, -100], [54, 1]]);
  const env = await play([[33, 0], [34, 1200], [35, 0], [36, 0], [37, 200]]);
  const high = await play([[35, 0], [39, 100]], { note: 72 });
  const filter = await play([[8, 6000], [9, 100], [11, 2400], [25, 0], [26, 0], [27, 0], [28, 0], [29, 500]]);
  const vibrato = await play([[23, 0], [24, 0], [6, 25]], { modDepth: 127 });
  const tremolo = await play([[21, 0], [22, 1200], [13, 60]]);
  const released = await play([[54, 1], [38, 0]], { off: 3 });
  // ファイルを少しずつ読むことの確認: 読んだ範囲を記録するファイルで、読む前に鳴らした音が、順番を保って後から鳴るか
  const lazy = async (whileWaiting) => {
    const data = tinySf2([[54, 1]]), reads = [];
    const file = { size: data.byteLength, slice: (from, to) => ({ arrayBuffer: async () => (reads.push(to - from), data.slice(from, to)) }) };
    const font = await open(file), opened = reads.splice(0);
    const ctx = makeContext(), player = SF.newPlayer(font)(true)();
    const note = (on, t) => SF.play(player)(ctx)({})(() => 0)((e) => e.t)([{ t, on, v: 0, note: 60, drum: -1, gain: 1, pan: 64, patch: 0, modDepth: 0 }])();
    note(true, 1);
    note(false, 2);
    const before = ctx.made.length;
    whileWaiting?.(player);
    await new Promise((k) => setTimeout(k, 20));
    const started = ctx.made.filter((n) => n.kind === 'BufferSource');
    if (!whileWaiting) note(true, 3); // 読んだ波形は、待たずに鳴り、読み直さない
    return { opened: Math.max(...opened) < 1000, reads, before, calls: started.map((n) => n.calls.map((c) => c[0])), after: ctx.made.filter((n) => n.kind === 'BufferSource').length };
  };
  const waited = await lazy(), stopped = await lazy((player) => SF.stopVoices(player)(0)(() => true)()), panicked = await lazy((player) => SF.panic(player)());
  const rate = (s) => round(s.source.playbackRate.value);
  return check('SoundFont', [
    ['.sf2 でないファイル', await open(new Blob([new ArrayBuffer(100)])), 'notSf2'],
    ['元の高さなら速さ 1、1 オクターブ上は 2', [rate(plain), rate(await play([], { note: 72 }))], [1, 2]],
    ['高さの指定 (半音・セント・元の鍵・鍵の間隔)', [rate(await play([[51, 12]])), rate(await play([[52, -1200]])), rate(await play([[58, 48]])), rate(await play([[56, 0]], { note: 72 }))], [2, 0.5, 2, 1]],
    ['使わない効果の節は作らない (波形・エンベロープ・消音・定位だけ)', plain.count, 4],
    ['ループの位置 (秒)', [loop.source.loop, round(loop.source.loopStart), round(loop.source.loopEnd)], [true, round(100 / 48000), round(900 / 48000)]],
    ['波形の始まりをずらすと、ループの位置も合わせる', [offset.source.buffer.length, round(offset.source.loopStart)], [890, round(90 / 48000)]],
    ['音量を 0.1 dB 単位で下げる (係数 0.4)', round((await play([[48, 500]])).gains[0].gain.calls[2][1] / plain.gains[0].gain.calls[2][1]), 0.1],
    // 1 秒待ち、2 秒で立ち上がり、1 秒保ち、100 dB あたり 1 秒の速さで 20 dB 下がる
    ['音量のエンベロープ', env.gains[0].gain.calls, [['set', 0, 2], ['set', 0, 3], ['linearRamp', 1, 5], ['set', 1, 6], ['exponentialRamp', 0.1, 6.2]]],
    ['高い鍵ほど保つ時間が短い', round(high.gains[0].gain.calls[3][2] - high.gains[0].gain.calls[2][2]), 0.5],
    ['定位', [plain.pan.pan.value, (await play([[17, 500]])).pan.pan.value, (await play([[17, -250]])).pan.pan.value], [0, 1, -0.5]],
    ['フィルタの高さと共振', [round(filter.filter.frequency.value), round(filter.filter.Q.value)], [round(8.176 * 32), 6.99]],
    // 1 秒待ち、1 秒で開き、1 秒保ち、0.5 秒で半分の深さへ
    ['フィルタのエンベロープ', filter.filter.detune.calls, [['set', 0, 2], ['set', 0, 3], ['linearRamp', 2400, 4], ['set', 2400, 5], ['linearRamp', 1200, 5.5]]],
    ['ビブラート (音色の 25 セント + MML の m127 の 50 セント)', [round(vibrato.lfos[0].frequency.value), vibrato.lfos[0].calls[0], vibrato.gains.at(-1).gain.value], [8.176, ['start', 3], 75]],
    ['音量の揺れ', [round(tremolo.lfos[0].frequency.value), tremolo.count], [16.352, 7]],
    ['開くときは波形を読まず、鳴らすときに 1 回だけ読む', [waited.opened, waited.reads], [true, [2000]]],
    ['波形を読み終えてから、鳴らす・離すの順に行い、次はすぐ鳴る', [waited.before, waited.calls, waited.after], [0, [['start', 'stop']], 2]],
    ['読み終える前に止めた音は鳴らない', [stopped.after, panicked.after], [0, 0]],
    ['離したら、指定の時間で消す', [released.gains[1].gain.calls.at(-1), released.source.calls.at(-1)], [['exponentialRamp', 0.001, 4], ['stop', 4]]],
  ]);
}

// 開いたファイルを、写さずに「取っ手」だけで覚えて、次に来たときに元のファイルを読めるか (SoundFont.js の選ぶ所と保存の所)
async function testStoredFiles({ SF }) {
  // IndexedDB の代わり。置いたものを Map に入れ、要求とトランザクションが終わったことを後から知らせる
  const saved = new Map();
  const later = (f) => setTimeout(f, 0);
  globalThis.indexedDB = {
    open: () => {
      const open = { result: { close() {}, transaction: () => {
        const tx = { objectStore: () => ({
          put: (v, k) => { saved.set(k, v); return {}; },
          delete: (k) => { saved.delete(k); return {}; },
          getAll: () => ({ result: [...saved.values()] }),
          getAllKeys: () => ({ result: [...saved.keys()] }),
        }) };
        later(() => tx.oncomplete());
        return tx;
      } } };
      later(() => open.onsuccess());
      return open;
    },
  };
  // 端末のファイルとフォルダを指す取っ手の代わり。granted は読む許可、asked は利用者に聞いた回数 (フォルダの中は許可を共有する)
  const permission = { granted: true, asked: 0, answer: 'granted' };
  const file = (name, text) => ({
    kind: 'file', name, gone: false,
    async getFile() { if (this.gone) throw new DOMException('', 'NotFoundError'); return new Blob([text]); },
    queryPermission: async () => (permission.granted ? 'granted' : 'prompt'),
    requestPermission: async () => { permission.asked += 1; permission.granted = permission.answer === 'granted'; return permission.answer; },
  });
  const folder = (name, children) => ({ kind: 'directory', name, async* values() { yield* children; } });
  // 選択欄の代わり。press で押し、渡ったファイルの一覧を返す (何も渡らなければ null)。plain は、ふつうの選択欄を開こうとした回数
  const pick = async (webkitdirectory, pickers) => {
    globalThis.window = pickers;
    const on = {};
    const got = { files: null, plain: 0 };
    const press = () => { let stopped = false; on.click({ preventDefault() { stopped = true; } }); if (!stopped) got.plain += 1; };
    const input = { webkitdirectory, accept: '.sf2,.sfz', files: [], addEventListener: (k, f) => { on[k] = f; }, click: () => press() };
    SF.onPickFiles(input)(() => {})((files) => () => { got.files = files; })();
    press();
    await new Promise((k) => setTimeout(k, 20));
    return got;
  };
  const fail = (name) => async () => { throw new DOMException('', name); };
  const wav = file('c4.wav', 'wav'), sfz = file('piano.sfz', 'sfz');
  const two = await pick(false, { showOpenFilePicker: async () => [file('a.sf2', 'a'), file('b.sf2', 'b')] });
  const tree = await pick(true, { showDirectoryPicker: async () => folder('Piano', [sfz, folder('samples', [wav])]) });
  const cancelled = await pick(false, { showOpenFilePicker: fail('AbortError') });
  const refused = await pick(false, { showOpenFilePicker: fail('SecurityError') });
  const old = await pick(false, {});
  const files = tree.files.sort((a, b) => (a.path < b.path ? -1 : 1)); // .sfz が先頭
  // 保存と読み戻し。結果は [できたか, ファイルの道筋か理由]
  const save = (entry, withData = true) => new Promise((ok, ng) => SF.saveEntry(withData)(entry)(ok)((e) => () => ng(new Error(e)))());
  const load = () => new Promise((k) => SF.loadEntries((list) => () => k(list))());
  const open = (ask, entry) => new Promise((k) => SF.openEntry(ask)(entry)((e) => () => k([true, e.files.map((f) => f.path)]))((why) => () => k([false, why]))());
  await save({ id: 'f1', name: 'Piano/piano.sfz', program: 0, order: 1, files });
  await save({ id: 'f2', name: 'copy.sf2', program: 0, order: 0, files: [{ path: 'copy.sf2', data: new Blob(['x']), handle: null }] });
  saved.set('current', { name: 'older.sf2', data: new ArrayBuffer(4) }); // いちばん古い版の保存の形
  const kept = saved.get('f1').files, copied = saved.get('f2').files;
  const entries = await load();
  const entry = entries.find((e) => e.id === 'f1');
  const granted = await open(false, entry);
  permission.granted = false;
  const silent = await open(false, entry), askedSilently = permission.asked;
  permission.answer = 'denied';
  const denied = await open(true, entry);
  permission.answer = 'granted';
  permission.asked = 0;
  const allowed = await open(true, entry), asked = permission.asked;
  wav.gone = true;
  const partly = await open(false, entry);
  sfz.gone = true;
  const gone = await open(false, entry);
  const copies = [await open(false, entries.find((e) => e.id === 'f2')), await open(false, entries.find((e) => e.id === 'current'))];
  await save({ id: 'f3', name: 'names.sf2', program: 0, order: 2, files: [{ path: 'names.sf2', data: new Blob(['x']), handle: null }] }, false);
  const named = (await load()).find((e) => e.id === 'f3');
  const pathOnly = [saved.get('f3').files, SF.pathsOnly(named), await open(false, named)];
  delete globalThis.window;
  delete globalThis.indexedDB;
  const all = ['Piano/piano.sfz', 'Piano/samples/c4.wav'];
  return check('開いたファイルの覚え方', [
    ['ファイルは直接読む選び方で選ぶ', [two.files.map((f) => f.path), two.plain], [['a.sf2', 'b.sf2'], 0]],
    ['フォルダは中のフォルダまで調べる', [files.map((f) => f.path), tree.plain], [all, 0]],
    ['選ばずに閉じたら何もしない', [cancelled.files, cancelled.plain], [null, 0]],
    ['直接読めないブラウザと、断られたときは、ふつうの選択欄', [old.plain, refused.plain], [1, 1]],
    ['取っ手があれば中身を写さない', kept.map((f) => [f.data === undefined, f.handle !== undefined]), [[true, true], [true, true]]],
    ['取っ手がなければ中身を写す', copied.map((f) => [f.data instanceof Blob, f.handle === undefined]), [[true, true]]],
    ['許可があれば、そのまま開く', granted, [true, all]],
    ['許可が切れていたら、勝手に聞かない', [silent, askedSilently], [[false, 'permission'], 0]],
    ['断られたら開かない', denied, [false, 'permission']],
    ['ボタンを押したら 1 回だけ聞いて開く', [allowed, asked], [[true, all], 1]],
    ['音声ファイルが一部なくても開く', partly, [true, ['Piano/piano.sfz']]],
    ['元のファイルがなければ知らせる', gone, [false, 'missing']],
    ['写さないものは道筋だけを覚える', pathOnly, [[{ path: 'names.sf2' }], true, [false, 'reselect']]],
    ['写して保存したものも、前の版の保存も、これまでどおり開く', copies, [[true, ['copy.sf2']], [true, ['older.sf2']]]],
  ]);
}

// テスト用の最小の .sf2 (波形 1 つ・楽器 1 つ・音色 1 つ)。表の並びは SoundFont.purs の build の説明を参照
function tinySf2(gens) {
  const text = (s, n) => { const b = Buffer.alloc(n); b.write(s); return b; };
  const u16 = (...xs) => { const b = Buffer.alloc(xs.length * 2); xs.forEach((x, i) => b.writeUInt16LE(x & 0xffff, i * 2)); return b; };
  const u32 = (...xs) => { const b = Buffer.alloc(xs.length * 4); xs.forEach((x, i) => b.writeUInt32LE(x, i * 4)); return b; };
  // チャンク: 4 文字の名札、中身の大きさ、中身 (奇数なら 1 バイト足して偶数にそろえる)
  const chunk = (id, ...body) => { const b = Buffer.concat(body); return Buffer.concat([text(id, 4), u32(b.length), b, Buffer.alloc(b.length % 2)]); };
  const FRAMES = 1000;
  const file = chunk('RIFF', text('sfbk', 4),
    chunk('LIST', text('sdta', 4), chunk('smpl', Buffer.alloc(FRAMES * 2))),
    // どの表も、最後に終わりの目印を 1 項目置く (次の番号を持つ)
    chunk('LIST', text('pdta', 4),
      chunk('phdr', text('P', 20), u16(0, 0, 0), Buffer.alloc(12), text('EOP', 20), u16(0, 0, 1), Buffer.alloc(12)),
      chunk('pbag', u16(0, 0, 1, 0)),
      chunk('pgen', u16(41, 0, 0, 0)), // 41 = 使う楽器の番号
      chunk('inst', text('I', 20), u16(0), text('EOI', 20), u16(1)),
      chunk('ibag', u16(0, 0, gens.length + 1, 0)),
      chunk('igen', u16(...gens.flat(), 53, 0, 0, 0)), // 53 = 使う波形の番号 (最後に書く決まり)
      chunk('shdr', text('S', 20), u32(0, FRAMES, 100, 900, 48000), Buffer.from([60, 0]), u16(0, 1), Buffer.alloc(46))));
  return file.buffer.slice(file.byteOffset, file.byteOffset + file.length);
}

// ---------------------------------------------------------------------------------------------------- 3. 内蔵曲
// 曲を CPU の数 (最大 4) に分けて、別々のスレッドで同時に調べる
async function testSongs({ Mml, Songs }, update) {
  const lists = ['songs/', 'src/Songs/'].map((dir) => ({ dir, songs: JSON.parse(read(dir + 'index.json')) }));
  const files = lists.flatMap(({ dir, songs }) => songs.filter((s) => s.file).map((s) => dir + s.file));
  const count = Math.min(4, availableParallelism());
  const parts = await Promise.all(Array.from({ length: count }, (_, i) => new Promise((ok, ng) => {
    const w = new Worker(fileURLToPath(import.meta.url), { workerData: files.filter((_, k) => k % count === i) });
    w.once('message', ok);
    w.once('error', ng);
  })));
  const results = Object.assign({}, ...parts);
  const now = Object.fromEntries(files.map((f) => [f, results[f].hashes]));
  // 一覧に載せる長さ (秒)。曲の要約値と一緒に求めてあるので、読み直さずに済む。
  // ファイルのない曲 ("make" の曲) は、アプリが組み立てた MML から求める
  const secondsOf = (dir, s) => (s.file ? results[dir + s.file].seconds : lengthOf(Mml.compile(Songs.sampleSongs.find((x) => x.name === s.name).mml)));
  if (update) {
    // 1 曲 1 行にして、どの曲の記録が変わったかを差分で見やすくする
    writeFileSync(root + RECORD, '{\n' + files.sort().map((f) => `${JSON.stringify(f)}: ${JSON.stringify(now[f])}`).join(',\n') + '\n}\n');
    // 長さは一覧そのものに書き足す。ほかの項目と並び順は変えない
    for (const { songs, dir } of lists) for (const s of songs) s.seconds = secondsOf(dir, s);
    // 全曲版の一覧は読み込みが速いように詰めて、内蔵曲の一覧は手で直すので 1 曲 1 行で書く
    const line = (s) => '  {' + Object.entries(s).map(([k, v]) => `${JSON.stringify(k)}: ${JSON.stringify(v)}`).join(', ') + '}';
    writeFileSync(root + 'songs/index.json', JSON.stringify(lists[0].songs));
    writeFileSync(root + 'src/Songs/index.json', '[\n' + lists[1].songs.map(line).join(',\n') + '\n]\n');
    console.log(`内蔵曲: ${files.length} 曲を記録しました (曲の長さも書きました。src/Songs/ の分は npm run build で画面に反映します)`);
    return [];
  }
  const saved = JSON.parse(read(RECORD));
  // 曲の中身が記録したときと同じものだけを比べる (中身が変われば、結果が変わるのは当たり前なので)
  const known = files.filter((f) => saved[f]?.[0] === now[f][0]);
  if (known.length < files.length) console.log(`記録のない曲: ${files.length - known.length} (npm run test:update で記録できます)`);
  // どの出力が違ったかを名前で出す (期待は「違いなし」= 空の配列)
  const labels = ['曲の中身', '演奏データ', '楽譜を通した MML', 'MIDI', 'MIDI の読み直し', 'MusicXML'];
  return [
    ...check('内蔵曲', known.map((f) => [f, labels.filter((_, i) => saved[f][i] !== now[f][i]), []])),
    // 違うときは、曲を足したか中身を変えた後に test:update をしていない
    ...check('曲の長さ (違えば npm run test:update で書き直す)', lists.flatMap(({ dir, songs }) => songs.map((s) => [s.name, s.seconds, secondsOf(dir, s)]))),
  ];
}

// 曲の長さ (秒。四捨五入)。最後の音符や休符の終わりまでで、音が消えていく余韻は含まない (再生位置の表示と同じ数え方)。
// 一覧に書くときと、別のスレッドで曲を調べるときの両方で使い、丸め方をそろえる
function lengthOf(song) {
  return Math.round(song.duration);
}

// 割り当てられた曲の、出力の要約値と長さを求める (別のスレッドで動く)
async function runSongs(files) {
  const { Mml, SM, Midi, MX, P } = await import(BUNDLE);
  // 先頭の 10 文字 (40 ビット) だけ残す。変わったことに気付くには十分で、記録のファイルが小さくなる
  const hash = (x) => createHash('sha256').update(x).digest('hex').slice(0, 10);
  // 小数は、計算の順番で変わる最後の桁を丸めておく
  const json = (x) => JSON.stringify(x, (_, v) => (typeof v === 'number' ? Number(v.toPrecision(12)) : v));
  // 音色番号 → MIDI の楽器番号 (アプリと同じく、音色の gm の値を使う)
  const gmOf = (i) => P.presetBank[i]?.gm ?? 0;
  const out = {};
  for (const f of files) {
    const mml = read(f);
    // エラーは数だけを見る (文を直しても、記録を作り直さずに済む)
    const midi = Uint8Array.from(Midi.fromMML(mml)(gmOf).bytes);
    const song = Mml.compile(mml);
    const { tracks, events, duration, tempos, endTick, errors } = song;
    const hashes = [
      hash(mml),
      hash(json([tracks, events, duration, tempos, endTick, errors.length])),
      hash(SM.exportMML(SM.importMML(mml).score)('題')),
      hash(midi),
      // 書き出した MIDI をもう一度読んで、楽譜にした結果 (ファイルを開くときの処理)
      hash(json(Midi.toScore(midi)({ maxParts: 26, keepLeadingRest: false }))),
      hash(MX.fromMML(mml)({ title: '題', gmOf, patchName: (i) => String(i) }).text),
    ];
    out[f] = { hashes, seconds: lengthOf(song) };
  }
  parentPort.postMessage(out);
}
