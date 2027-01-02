// SoundFont 再生で使う、ブラウザの機能への薄い接続。どの波形をどう鳴らすかは SoundFont.purs が決める
import { idbRequest, reason } from '../../src/Web/idb.js';

// DataView からの読み取り。SF2 の数値はすべて下の桁が先 (リトルエンディアン) なので、第 2 引数は true
export const byteLength = (view) => view.byteLength;
export const u8 = (view) => (i) => view.getUint8(i);
export const i8 = (view) => (i) => view.getInt8(i);
export const u16 = (view) => (i) => view.getUint16(i, true);
export const i16 = (view) => (i) => view.getInt16(i, true);
export const u32 = (view) => (i) => view.getUint32(i, true);
// 4 文字の名札 (チャンク名) と、0 で終わる名前
export const tag = (view) => (i) => String.fromCharCode(view.getUint8(i), view.getUint8(i + 1), view.getUint8(i + 2), view.getUint8(i + 3));

// ---- ファイルからの読み込み
// SoundFont は 1GB 近いものもあるので、全体はメモリに載せない。開くときに読むのは、一覧表 (pdta。多くても数 MB) だけ。
// 波形は、鳴らすものだけを、そのつどファイルの必要な範囲から読む (file.slice は、範囲を決めるだけで、中身はまだ読まない)。
//
// 読み方の流れ (SoundFont.purs から呼ぶ順):
//   1. readLayout       … 開いたとき。波形データの場所を調べ、一覧表をメモリに読む
//   2. loadSamples      … 音を鳴らす前。要る波形がそろうのを待つ (ほとんどは 3 で読んであるので、待たない)
//   3. prefetchSamples  … 曲を再生したとき。残りの波形を裏で読んでおく
//   4. findSample       … 音を鳴らすとき。読んである波形を取り出す
// SF2 の中の並び: 'RIFF' 大きさ 'sfbk'、続けて LIST が 3 つ (INFO 名前など、sdta 波形、pdta 一覧表)。
// 位置はすべてバイト数で、JavaScript の数値のまま扱う (32 ビットの整数にすると、2GB を超えるファイルで桁があふれるため)

// ファイルの at バイト目から size バイトを読む
const readPart = async (file, at, size) => new DataView(await file.slice(at, at + size).arrayBuffer());
// at から end までに並ぶチャンク { id, at 中身の位置, size } を、見出し (8 バイト) だけを読みながら調べる。途中で切れたチャンクから先は捨てる
const listChunks = async (file, at, end) => {
  const found = [];
  for (let p = at; p + 8 <= end;) {
    const head = await readPart(file, p, 8);
    const size = head.getUint32(4, true);
    if (p + 8 + size > end) break;
    found.push({ id: tag(head)(0), at: p + 8, size });
    p += 8 + size + (size % 2); // 大きさが奇数のときは、偶数にそろえるための 1 バイトが後ろに入っている
  }
  return found;
};
// 波形データ (smpl) の位置と、一覧表 (pdta) の中身を調べて ok に渡す。だめなら ng(理由の名前)。
// 中の関数は「次に行う操作」を返し、最後の then で 1 回だけ実行する。先に ok を呼んでしまうと、
// ok の中で起きた別のエラーまで「ファイルを読めない」と表示してしまうため
export const readLayout = (file) => (ok) => (ng) => () => {
  (async () => {
    const head = file.size >= 12 ? await readPart(file, 0, 12) : null;
    if (!head || tag(head)(0) !== 'RIFF' || tag(head)(8) !== 'sfbk') return ng('notSf2');
    // 同じ種類の LIST が 2 つ以上あれば、最初のものを使う (??=)
    let smpl, pdta;
    for (const list of await listChunks(file, 12, file.size)) {
      if (list.id !== 'LIST' || list.size < 4) continue;
      // LIST の中身の先頭 4 文字が種類で、その後ろにチャンクが並ぶ
      const kind = tag(await readPart(file, list.at, 4))(0);
      if (kind === 'sdta') smpl ??= (await listChunks(file, list.at + 4, list.at + list.size)).find((c) => c.id === 'smpl');
      if (kind === 'pdta') pdta ??= await readPart(file, list.at + 4, list.size - 4);
    }
    // 16 ビットの波形なので、サンプル数はバイト数の半分
    return smpl && pdta ? ok({ pdta, smplAt: smpl.at, smplFrames: Math.floor(smpl.size / 2) }) : ng('broken');
  })().then((run) => run(), () => ng('unreadable')());
};

// ---- 読んだ波形の置き場
// 同じ波形は 1 回だけ読み、AudioBuffer にして置いておく。合計がこの大きさ (バイト) を超えたら、長く使っていないものから捨てる
// (捨てた波形も、鳴っている音は最後まで鳴る。次に使うときに読み直す)。
// 384MB は、44100 Hz の波形で約 38 分ぶん。普通の曲なら、使う波形がすべて収まる。大きくしすぎると、スマートフォンでページが落ちる
const CACHE_BYTES = 384 * 1024 * 1024;
const FRAME_BYTES = 4; // AudioBuffer の 1 サンプル (32 ビットの小数)
// ready 読んだ波形 (使った順に並べておく)、loading 読んでいる途中のもの、bytes 合計の大きさ、turn 先読みの番号、
// onError 読めなかったときに 1 回だけ呼ぶ処理
export const newCache = (onError) => () => ({ ready: new Map(), loading: new Map(), bytes: 0, turn: 0, onError });
// 置いてある波形 (なければ null)。使ったものは、並びの最後 (= 一番新しい) に移す。
// Map は入れた順を覚えているので、消して入れ直すだけで「最後に使った順」になる
export const findSample = (cache) => (key) => () => {
  const buffer = cache.ready.get(key);
  if (!buffer) return null;
  cache.ready.delete(key);
  cache.ready.set(key, buffer);
  return buffer;
};
// 読んだ波形を置き、合計が上限を超えた分だけ、先頭 (= 一番長く使っていないもの) から捨てる。
// いま置いたもの (key) は、1 つで上限を超えていても捨てない
const bytesOf = (buffer) => buffer.length * (buffer.numberOfChannels || 1) * FRAME_BYTES;
const keep = (cache, key, buffer) => {
  cache.ready.set(key, buffer);
  cache.bytes += bytesOf(buffer);
  for (const [k, old] of cache.ready) {
    if (cache.bytes <= CACHE_BYTES || k === key) break;
    cache.ready.delete(k);
    cache.bytes -= bytesOf(old);
  }
};
// 波形 1 つを読んで置く。もう読み始めていれば、それが終わるのを待つ
// (先読みと、鳴らす直前の読み込みが重なっても、同じ所を 2 回読まない)。
// sample は { key, file, at 波形データの位置 (バイト), start そこからのサンプル数, frames, rate, whole }。
// whole は SFZ の波形で、ファイル全体が 1 つの音声ファイル (WAV・FLAC・OGG など)
const readPcm = async ({ file, at, start, frames, rate }) => {
  const view = await readPart(file, at + start * 2, frames * 2);
  const buffer = new AudioBuffer({ length: frames, numberOfChannels: 1, sampleRate: rate });
  const out = buffer.getChannelData(0);
  // 16 ビットの整数 (-32768〜32767) を、Web Audio の -1〜1 に直す
  for (let i = 0; i < frames; i++) out[i] = view.getInt16(i * 2, true) / 32768;
  return buffer;
};
// 音声ファイルは、元のサンプルレートのまま読み解いて (位置の指定がずれないように)、使う範囲を切り出す
// 非圧縮の WAV (整数 8・16・24・32 ビット、小数 32 ビット) は、使う範囲だけを読んで自分で変換する。pcm は audioInfo が調べた並び
const readWavPart = async ({ file, start, frames, rate }, { at, size, channels, bytes, float, big = false, signed = false }) => {
  const little = !big;
  const align = channels * bytes;
  const length = Math.max(1, Math.min(frames, Math.floor(size / align) - start));
  const view = await readPart(file, at + start * align, length * align);
  const buffer = new AudioBuffer({ length, numberOfChannels: channels, sampleRate: rate });
  // 16 ビットは数が多いので、まとめて読む (1 つずつ DataView で読むと、再生中の先読みで音が途切れる)。WAV の並びは下の桁が先
  const words = little && !float && bytes === 2 ? new Int16Array(view.buffer, 0, view.byteLength >> 1) : null;
  if (words) {
    for (let c = 0; c < channels; c++) {
      const out = buffer.getChannelData(c);
      for (let i = 0, p = c, n = Math.floor(view.byteLength / align); i < n; i++, p += channels) out[i] = words[p] / 32768;
    }
    return buffer;
  }
  // 8 ビットは、WAV は 0〜255、AIFF と CAF は符号付き
  const value = float ? (p) => view.getFloat32(p, little)
    : bytes === 1 ? (signed ? (p) => view.getInt8(p) / 128 : (p) => (view.getUint8(p) - 128) / 128)
    : bytes === 2 ? (p) => view.getInt16(p, little) / 32768
    : bytes === 3 ? (little ? (p) => ((view.getInt8(p + 2) << 16) | view.getUint16(p, true)) / 8388608
      : (p) => ((view.getInt8(p) << 16) | view.getUint16(p + 1, false)) / 8388608)
    : (p) => view.getInt32(p, little) / 2147483648;
  for (let c = 0; c < channels; c++) {
    const out = buffer.getChannelData(c);
    for (let i = 0, p = c * bytes, n = Math.floor(view.byteLength / align); i < n; i++, p += align) out[i] = value(p);
  }
  return buffer;
};
// AIFF・CAF (Logic の波形に多い) の見出し。非圧縮なら pcm を調べて、自分で読めるようにする (ブラウザは読めないことがある)
const appleInfo = async (file, id, info) => {
  const usable = (channels, bits, float) => (channels === 1 || channels === 2) && (float ? bits === 32 : [8, 16, 24, 32].includes(bits));
  if (id === 'FORM') {
    let format = null, sound = null;
    for (let at = 12; at + 8 <= file.size;) {
      const h = await readPart(file, at, 8);
      const name = tag(h)(0), size = h.getUint32(4);
      if (name === 'COMM') {
        const d = await readPart(file, at + 8, Math.min(size, 22));
        // サンプルレートは 80 ビットの小数
        const rate = d.getUint32(10) * 2 ** (d.getUint16(8) - 16383 - 31);
        format = { channels: d.getUint16(0), frames: d.getUint32(2), bits: d.getUint16(6), rate, kind: d.byteLength >= 22 ? tag(d)(18) : 'NONE' };
      }
      if (name === 'SSND') {
        const d = await readPart(file, at + 8, 4);
        sound = { at: at + 16 + d.getUint32(0), size: size - 8 - d.getUint32(0) };
      }
      at += 8 + size + (size & 1);
    }
    if (!format) return;
    info.rate = Math.round(format.rate);
    info.frames = format.frames;
    const float = /^fl32$/i.test(format.kind);
    if (sound && ['NONE', 'twos', 'sowt', 'fl32', 'FL32', 'in24', 'in32'].includes(format.kind) && usable(format.channels, format.bits, float)) {
      info.pcm = { ...sound, channels: format.channels, bytes: format.bits / 8, float, big: format.kind !== 'sowt', signed: true };
    }
    return;
  }
  let format = null;
  for (let at = 8; at + 12 <= file.size;) {
    const h = await readPart(file, at, 12);
    const name = tag(h)(0), size = Number(h.getBigInt64(4));
    const length = size < 0 ? file.size - at - 12 : size;
    if (name === 'desc') {
      const d = await readPart(file, at + 12, 32);
      format = { rate: d.getFloat64(0), id: tag(d)(8), flags: d.getUint32(12), channels: d.getUint32(24), bits: d.getUint32(28) };
    }
    if (name === 'data' && format) {
      info.rate = Math.round(format.rate);
      const float = (format.flags & 1) !== 0;
      if (format.id === 'lpcm' && usable(format.channels, format.bits, float)) {
        const bytes = format.bits / 8;
        info.frames = Math.floor((length - 4) / (format.channels * bytes));
        info.pcm = { at: at + 16, size: length - 4, channels: format.channels, bytes, float, big: (format.flags & 2) === 0, signed: true };
      }
    }
    at += 12 + length;
  }
};
const readAudio = async (sample) => {
  const { file, start, frames, rate } = sample;
  const pcm = headers.get(file)?.pcm;
  if (pcm && start * pcm.channels * pcm.bytes < pcm.size) return readWavPart(sample, pcm);
  const whole = await new OfflineAudioContext(1, 1, rate).decodeAudioData(await file.arrayBuffer());
  const length = Math.max(1, Math.min(frames, whole.length - start));
  if (start === 0 && length === whole.length) return whole;
  const buffer = new AudioBuffer({ length, numberOfChannels: whole.numberOfChannels, sampleRate: rate });
  for (let c = 0; c < whole.numberOfChannels; c++) buffer.getChannelData(c).set(whole.getChannelData(c).subarray(start, start + length));
  return buffer;
};
// 読み解きは同時に READ_LIMIT 本まで。和音や打楽器で要る波形が一度に何十もあると、全部を同時に読み解くと
// メモリが足りなくなり、ブラウザ (特に Firefox) が応答しなくなる
const READ_LIMIT = 4;
const limiter = (limit) => {
  let running = 0;
  const queue = [];
  const next = () => {
    if (running >= limit || !queue.length) return;
    running += 1;
    const { task, done, fail } = queue.shift();
    task().then(done, fail).finally(() => { running -= 1; next(); });
  };
  return (task) => new Promise((done, fail) => { queue.push({ task, done, fail }); next(); });
};
const decoding = limiter(READ_LIMIT);
const loadSample = (cache, sample) => { // 返すのは、読み終わりを待てる Promise
  const { key } = sample;
  let job = cache.loading.get(key);
  if (!job) {
    job = decoding(() => (sample.whole ? readAudio(sample) : readPcm(sample))).then((buffer) => {
      keep(cache, key, buffer);
    }).catch(() => {
      // 元のファイルが消された・書き換えられたときなど。その音は鳴らさずに続ける。
      // 失敗も「終わった」ことにするので、待っている側は止まらない。知らせるのは 1 回だけ (音のたびに出さない)
      cache.onError?.();
      cache.onError = null;
    }).finally(() => cache.loading.delete(key));
    cache.loading.set(key, job);
  }
  return job;
};
// samples がすべて置き場にそろってから k を呼ぶ。もうそろっていれば、待たずにその場で呼ぶ
// (いつも次の順番まで待つと、鍵盤を押してから鳴るまでが遅れるため)。findSample で確かめるので、使う波形は新しい扱いになり、
// 足りない分を読む間に捨てられにくい
export const loadSamples = (cache) => (samples) => (k) => () => {
  const missing = samples.filter((s) => !findSample(cache)(s.key)());
  if (missing.length === 0) k();
  else Promise.all(missing.map((s) => loadSample(cache, s))).then(() => k());
};
// 曲で使う波形を、使う順に 1 つずつ先に読んでおく。置き場に入りきる分まで。別の曲で呼ばれたら、そこでやめる
// (turn が変わったことで分かる)。同時に読むと、鳴らす直前の読み込みが後回しになるので、1 つずつ読む
export const prefetchSamples = (cache) => (samples) => () => {
  const turn = ++cache.turn;
  (async () => {
    let bytes = 0;
    for (const s of samples) {
      bytes += Math.min(s.frames, s.rate * 600) * FRAME_BYTES;
      // 長さが分からない (見出しから読めない形式の) 波形で打ち切らないように、上の式は 1 つ 10 分ぶんまでで数える
      if (cache.turn !== turn || bytes > CACHE_BYTES) return;
      if (!findSample(cache)(s.key)()) await loadSample(cache, s);
    }
  })();
};

// 音量の揺れの曲線 (深さ db ごとに作り置き)。入力 -1〜1 (三角波) を、-db〜+db の音量にあたる「掛ける大きさ - 1」に変える
const curves = new Map();
const tremoloCurve = (db) => {
  let curve = curves.get(db);
  if (!curve) {
    curve = Float32Array.from({ length: 257 }, (_, i) => Math.pow(10, ((i / 128 - 1) * db) / 20) - 1);
    curves.set(db, curve);
  }
  return curve;
};

// 時刻 t に 1 つの波形を鳴らし始める。つなぎ方は、波形 → (ローパス) → エンベロープ → (音量の揺れ) → 消音 → 定位 → out。
// LFO は三角波の発振器で、深さを決める GainNode を通して、音程・フィルタ・音量のつまみに足し込む。
// 消音を別のノードにするので、アタックや減衰の途中で離しても、そのときの大きさから消えていく
// 打楽器の音は、出力先に打楽器の通り道 (Audio.js の addDrumBus) があれば、そちらへつなぐ
export const busOf = (out) => (drum) => (drum && out.drums) || out;
// 定位の節は音ごとに作らず、同じ向き (100 分の 1 刻み) の音でまとめて使う (節が多いと音の処理が間に合わずに途切れる)。
// モノラルとステレオは定位のかかり方が違うので分ける
const panners = new WeakMap();
const pannerFor = (ctx, out, pan, channels) => {
  let map = panners.get(out);
  if (!map) panners.set(out, map = new Map());
  const value = Math.round(pan * 100) / 100, key = `${value}:${channels}`;
  let panner = map.get(key);
  if (!panner) {
    panner = ctx.createStereoPanner();
    panner.pan.value = value;
    panner.connect(out);
    map.set(key, panner);
  }
  return panner;
};
export const startVoice = (ctx) => (out) => (buffer) => (p) => (t) => () => {
  const source = ctx.createBufferSource();
  source.buffer = buffer;
  source.playbackRate.value = p.speed;
  if (p.loop) {
    source.loop = true;
    source.loopStart = p.loopStart;
    source.loopEnd = p.loopEnd;
  }
  // 音量のエンベロープ: 待つ → 直線で立ち上がる → 保つ → 指数で (dB では直線に) サステインの大きさまで下がる。
  // 離した後の消え方は、途中で離しても計算し直さずに済むように、別の音量の節 (release) を重ねる
  const env = ctx.createGain();
  const g = env.gain;
  // 各段階の始まりの時刻。最後の指数の変化は 0 までは下げられないので、サステインの大きさは、渡す側で 0 より大きくしてある
  const attackStart = t + p.delay;
  const holdStart = attackStart + p.attack;
  const decayStart = holdStart + p.hold;
  g.setValueAtTime(0, t);
  g.setValueAtTime(0, attackStart);
  g.linearRampToValueAtTime(p.gain, holdStart);
  g.setValueAtTime(p.gain, decayStart);
  g.exponentialRampToValueAtTime(p.gain * p.sustain, decayStart + p.decay);
  const release = ctx.createGain();
  // head は、いまつなぎ終わっている最後の節。使わない効果の節は作らずに飛ばす (音の数が多いと負荷になるため)
  let head = source;
  const lfos = [];
  const lfo = (freq, delay) => {
    const osc = ctx.createOscillator();
    osc.type = 'triangle';
    osc.frequency.value = freq;
    osc.start(t + delay);
    lfos.push(osc);
    return osc;
  };
  // LFO の波 (-1〜1) を depth 倍して、param (音程やカットオフのずれ。セント) に足す
  const send = (osc, depth, param) => {
    if (depth === 0) return;
    const amount = ctx.createGain();
    amount.gain.value = depth;
    osc.connect(amount);
    amount.connect(param);
  };
  // SoundFont の LFO は 2 つ: 音程だけを揺らすビブラート用と、音程・明るさ・音量に使える mod。使う揺れがあるときだけ作る
  if (p.vibPitch !== 0) send(lfo(p.vibFreq, p.vibDelay), p.vibPitch, source.detune);
  const mod = p.lfoPitch !== 0 || p.lfoCutoff !== 0 || p.lfoVolume !== 0 ? lfo(p.lfoFreq, p.lfoDelay) : null;
  if (mod) send(mod, p.lfoPitch, source.detune);
  // ローパスフィルタ (cutoff が 0 なら使わない)。カットオフの上限は、サンプリング周波数の半分
  if (p.cutoff > 0) {
    const filter = ctx.createBiquadFilter();
    filter.type = 'lowpass';
    filter.frequency.value = Math.min(p.cutoff, ctx.sampleRate / 2);
    filter.Q.value = p.q;
    // フィルタのエンベロープ: 開ききる時刻 (open) まで直線で動かし、保ってから、落ち着く位置へ戻す
    if (p.envCents !== 0) {
      const d = filter.detune;
      const open = t + p.envDelay + p.envAttack;
      d.setValueAtTime(0, t);
      d.setValueAtTime(0, t + p.envDelay);
      d.linearRampToValueAtTime(p.envCents, open);
      d.setValueAtTime(p.envCents, open + p.envHold);
      d.linearRampToValueAtTime(p.envSustain, open + p.envHold + p.envDecay);
    }
    if (mod) send(mod, p.lfoCutoff, filter.detune);
    head.connect(filter);
    head = filter;
  }
  head.connect(env);
  if (p.lfoVolume !== 0) {
    // dB で揺らすので、三角波 (-1〜1) を「掛ける大きさ - 1」に変えてから、大きさ 1 のつまみに足す
    const tremolo = ctx.createGain();
    const shaper = ctx.createWaveShaper();
    shaper.curve = tremoloCurve(p.lfoVolume);
    mod.connect(shaper);
    shaper.connect(tremolo.gain);
    env.connect(tremolo);
    tremolo.connect(release);
  } else env.connect(release);
  release.connect(pannerFor(ctx, out, p.pan, buffer.numberOfChannels));
  // 鳴り終わったら、つないだままの節が残らないように外す
  source.onended = () => {
    stopAll(lfos);
    release.disconnect();
  };
  source.start(t);
  // 繰り返さない波形は、最後まで鳴ったら終わる
  const end = p.loop ? Infinity : t + buffer.duration / p.speed;
  if (!p.loop) stopAll(lfos, end);
  return { source, lfos, tail: release, release: release.gain, releaseAt: Infinity, start: t, end };
};
// 発振器を時刻 at (省くと今) に止める
const stopAll = (lfos, at) => {
  for (const osc of lfos) try { osc.stop(at); } catch (e) { /* もう止まっている */ }
};

// 時刻 t から seconds 秒で小さくして止める (60 dB 下がるまで)
export const releaseVoice = (voice) => (t) => (seconds) => () => {
  const at = Math.max(t, voice.start);
  // 指定より早く消える音は、そのままにする
  if (at >= voice.end || (at >= voice.releaseAt && voice.end <= at + seconds)) return;
  // もう消え始めている音 (余韻) は、at の時点の大きさから続けて下げる
  const level = at > voice.releaseAt ? Math.pow(0.001, (at - voice.releaseAt) / (voice.end - voice.releaseAt)) : 1;
  // まだ先の消音は、取り消して早い方にする。at から seconds 秒で 1/1000 (-60 dB) まで下げる
  voice.release.cancelScheduledValues(0);
  voice.release.setValueAtTime(level, at);
  voice.release.exponentialRampToValueAtTime(0.001, at + seconds);
  voice.releaseAt = at;
  voice.end = at + seconds;
  voice.source.stop(voice.end);
  stopAll(voice.lfos, voice.end);
};
// 余韻なしで、今すぐ止める。onended を外しておくのは、止めた後の片付けがもう一度走らないようにするため
export const killVoice = (voice) => () => {
  voice.end = 0;
  voice.source.onended = null;
  try { voice.source.stop(); } catch (e) { /* もう止まっている */ }
  voice.source.disconnect();
  voice.tail?.disconnect();
  stopAll(voice.lfos);
};
// 鳴り始めと鳴り終わりの時刻 (終わりは消音で変わるので、読むたびに調べる)
export const voiceStart = (voice) => voice.start;
export const voiceEnd = (voice) => () => voice.end;

// オフラインの書き出しを step 秒ごとに一時停止して、そのたびに k(区間の番号)(続ける処理) を呼ぶ (startRendering の前に呼んでおく)。
// 波形の読み込みを待てるように、続けるかどうかは k に任せる
// (続ける処理を呼ぶまで、書き出しの中の時計は止まったまま。そのため、読み込みに時間がかかっても音はずれない)
export const onEachStep = (ctx) => (step) => (count) => (k) => () => {
  for (let i = 1; i < count; i++) ctx.suspend(i * step).then(() => k(i)(() => { ctx.resume(); })());
};

// ---- 開いた SoundFont / SFZ の保存 (IndexedDB。開いたもの 1 つが 1 件)
// 次に来たときに開き直せるように覚えておく。覚え方は 2 通りで、ファイルごとに決まる:
//   handle があるとき (パソコンと Android の Chrome・Edge など) … 端末のファイルを指す「取っ手」(FileSystemFileHandle) だけを覚える。
//     中身は写さず、次に来たときも元のファイルを読む。読む許可は来るたびに切れることがあり、そのときは openEntry で聞き直す
//   handle がないとき (Firefox・Safari など)                  … ファイルの中身を、ブラウザの保存場所に写しておく
// どちらでもないもの (写しを保存しないもの) は、道筋だけを覚える。次に来たときは、同じファイルを選び直してもらう
// DB の名前は、アプリの名前が変わっても変えない (変えると、前に保存した SoundFont が見つからなくなる)
const DB = 'fm-synth-player', STORE = 'soundfont';
// run(置き場) の操作をして、書き込みが終わったら ok(結果)。失敗は ng(理由)
const withStore = (mode, run, ok, ng) => {
  idbRequest(DB, STORE, mode, run).then(ok, (e) => ng(reason(e)));
};
// entry は { id, name, program 割り当てる音色 (SFZ のみ。128 はドラム), order 優先順, files: [{ path, data, handle }] }。
// 取っ手があれば data は渡さない (渡すと、ブラウザが中身をディスクへ写してしまう)。
// 取っ手がなければファイル (Blob) のまま渡す。ブラウザが中身をディスクへ直接写すので、大きくてもメモリを使わない
// withData が偽なら、取っ手のないファイルは道筋だけを覚える
export const saveEntry = (withData) => (entry) => (ok) => (ng) => () => {
  const files = entry.files.map(({ path, data, handle }) => (handle ? { path, handle } : withData ? { path, data } : { path }));
  withStore('readwrite', (s) => s.put({ ...entry, files }, entry.id), () => ok(), (e) => ng(e)());
};
// 保存したものを優先順に渡す (中身はまだ読まない)。読めないときは、何もしない
export const loadEntries = (ok) => () => {
  let keys;
  withStore('readonly', (s) => { keys = s.getAllKeys(); return s.getAll(); }, (values) => {
    const list = values.map((v, i) => {
      if (v.files) return v;
      // 前の版は SoundFont を 1 つだけ { name, data } の形で保存していた (中身が ArrayBuffer のこともある)
      return { id: String(keys.result[i]), name: v.name, program: 0, order: 0, files: [{ path: v.name, data: v.data instanceof Blob ? v.data : new Blob([v.data]) }] };
    });
    ok(list.sort((a, b) => a.order - b.order))();
  }, () => {});
};
// 道筋だけを覚えているものか
export const pathsOnly = (entry) => entry.files.every(({ data, handle }) => !data && !handle);
// 取っ手の指すファイルを読む許可があるか。ask なら、なければ利用者に聞く (聞けるのは、ボタンを押した直後だけ)
const permitted = async (handle, ask) => {
  const mode = { mode: 'read' };
  if (await handle.queryPermission?.(mode) === 'granted') return true;
  return ask && await handle.requestPermission?.(mode) === 'granted';
};
// 保存した 1 件のファイルを、読める形にして ok に渡す。だめなら ng(理由の名前): permission 許可がない、missing 元のファイルがない、
// reselect 道筋しか覚えていない (選び直しが要る)。
// SFZ の音声ファイルは、一部がなくても残りで開く (足りない数は readSfz が数える)
export const openEntry = (ask) => (entry) => (ok) => (ng) => () => {
  if (pathsOnly(entry)) { ng('reselect')(); return; }
  (async () => {
    // 許可は 1 つずつ確かめる (同時に聞くと、確認の画面がいくつも出るため。フォルダごと選んだものは、1 回の許可で全部読める)
    for (const { handle } of entry.files) {
      if (handle && !await permitted(handle, ask).catch(() => false)) return ng('permission');
    }
    const files = await Promise.all(entry.files.map(async ({ path, data, handle }) => (
      { path, data: handle ? await handle.getFile().catch(() => null) : data, handle: handle ?? null })));
    return files[0]?.data ? ok({ ...entry, files: files.filter((f) => f.data) }) : ng('missing');
  })().then((run) => run(), () => ng('missing')());
};
// 保存を 1 件消す
export const removeEntry = (id) => (ok) => (ng) => () => {
  withStore('readwrite', (s) => s.delete(id), () => ok(), (e) => ng(e)());
};
// 保存の鍵にする、重ならない id (時刻と乱数)
export const newEntryId = () => 'f' + Date.now().toString(36) + Math.random().toString(36).slice(2, 6);

// ---- SFZ (テキストで書いた鳴らし方と、別々の音声ファイル)
// 道筋の最後の名前 (ファイル名)
const baseName = (path) => path.slice(path.lastIndexOf('/') + 1);
// ファイルの道筋を比べられる形にする (区切りを / にそろえ、小文字にする。SFZ は Windows で作られることが多い)
const normalizePath = (path) => path.replace(/\\/g, '/').replace(/^\.\//, '').replace(/\/+/g, '/').toLowerCase();
// 音名 (c4 = 60、c#3、db3) か数字を、鍵の番号にする
const keyNumber = (v) => {
  const m = /^([a-g])([#b]?)(-?\d+)$/i.exec(v);
  if (!m) return Number(v);
  return { c: 0, d: 2, e: 4, f: 5, g: 7, a: 9, b: 11 }[m[1].toLowerCase()] + (m[2] === '#' ? 1 : m[2] ? -1 : 0) + (Number(m[3]) + 1) * 12;
};
// 選んだファイルの索引 (道筋 → ファイル、ファイル名 → ファイルの並び)。SFZ が何百もあるフォルダでは、
// SFZ のたびに作り直すと画面が固まるので、選んだファイルの並びごとに 1 回だけ作る
const indexes = new WeakMap();
const indexOf = (files) => {
  let index = indexes.get(files);
  if (!index) {
    index = { exact: new Map(), names: new Map() };
    for (const file of files) {
      const path = '/' + normalizePath(file.path), name = baseName(path);
      if (!index.exact.has(path)) index.exact.set(path, file);
      if (!index.names.has(name)) index.names.set(name, []);
      index.names.get(name).push({ path, file });
    }
    indexes.set(files, index);
  }
  return index;
};
// 選んだファイルから、SFZ が指す path のファイルを探す。home はその SFZ のあるフォルダ。見つけたファイルは used に足す。
// 1. home からの道筋がぴったり合うもの 2. 末尾が合うもの 3. ファイル名だけが合うもの (フォルダごと選んでいないとき) の順。
// 2 と 3 では home の中のものを先にする (複数の SFZ に同じ名前の波形があっても、取り違えないように)
const finder = (files, home, used) => {
  const root = '/' + home;
  const { exact, names } = indexOf(files);
  // 「..」は、手前のフォルダと打ち消し合う
  const collapse = (path) => {
    while (path.includes('/../')) path = path.replace(/\/[^/]*\/\.\.\//, '/');
    return path;
  };
  return (path) => {
    let found = exact.get(collapse(root + normalizePath(path)));
    if (!found) {
      const want = collapse('/' + normalizePath(path));
      // 末尾が合うものは、必ずファイル名も同じなので、同じ名前のものだけを調べればよい
      const same = names.get(baseName(want)) ?? [];
      const inside = (s) => s.path.startsWith(root);
      found = (same.find((s) => inside(s) && s.path.endsWith(want)) ?? same.find((s) => s.path.endsWith(want))
        ?? same.find(inside) ?? same[0])?.file;
    }
    if (found) used.add(found);
    return found?.data;
  };
};
// #include と #define を展開し、コメントを除く
const expand = async (text, find, defines, depth) => {
  const out = [];
  for (let line of text.replace(/\/\*[\s\S]*?\*\//g, ' ').split(/\r?\n/)) {
    line = line.replace(/\/\/.*$/, '');
    const def = /^\s*#define\s+(\$\w+)\s+(\S+)/.exec(line);
    if (def) { defines.set(def[1], def[2]); continue; }
    for (const [k, v] of [...defines].sort((a, b) => b[0].length - a[0].length)) line = line.split(k).join(v);
    const inc = /#include\s+"([^"]+)"/.exec(line);
    if (inc) {
      const file = find(inc[1]);
      if (file && depth < 8) out.push(await expand(await file.text(), find, defines, depth + 1));
      continue;
    }
    out.push(line);
  }
  return out.join('\n');
};
// 見出し (<region> など) と「名前=値」を順に読み、<region> ごとに、上の段の指定を重ねた指定の表にする。
// 値には空白が入ることがある (ファイル名) ので、次の「名前=」か見出しの手前までを値とする
const parseRegions = (text) => {
  const regions = [];
  let control = {}, global = {}, master = {}, group = {}, current = null;
  const token = /<(\w+)>|([A-Za-z_]\w*)=([^<\n]*?)(?=\s+[A-Za-z_]\w*=|\s*<|\s*$)/gm;
  for (const m of text.matchAll(token)) {
    if (m[1]) {
      const head = m[1].toLowerCase();
      if (head === 'region') { current = { ...global, ...master, ...group }; regions.push(current); }
      else if (head === 'group') current = group = {};
      else if (head === 'master') { current = master = {}; group = {}; }
      else if (head === 'global') { current = global = {}; master = {}; group = {}; }
      else if (head === 'control') current = control;
      else current = null;
    } else if (current) current[m[2].toLowerCase()] = m[3].trim();
  }
  return { control, regions };
};
// 音声ファイルの見出しから、サンプルレート・長さ (サンプル数)・ループを読む。分からないものは既定値
const audioInfo = async (file) => {
  const info = { rate: 44100, frames: 1 << 28, loopStart: -1, loopEnd: -1 };
  const head = await readPart(file, 0, Math.min(file.size, 128));
  if (head.byteLength < 44) return info;
  const id = tag(head)(0);
  if (id === 'RIFF') {
    let align = 2, format = null;
    for (const c of await listChunks(file, 12, file.size)) {
      if (c.id === 'fmt ') {
        const d = await readPart(file, c.at, Math.min(c.size, 26));
        info.rate = d.getUint32(4, true);
        align = d.getUint16(12, true) || 2;
        // 0xfffe は拡張形式で、実際の種類は後ろ (24 バイト目) にある
        const kind = d.getUint16(0, true) === 0xfffe && d.byteLength >= 26 ? d.getUint16(24, true) : d.getUint16(0, true);
        format = { kind, channels: d.getUint16(2, true), bits: d.getUint16(14, true) };
      }
      if (c.id === 'data') {
        info.frames = Math.floor(c.size / align);
        if (format && format.channels >= 1 && format.channels <= 2 && align === format.channels * format.bits / 8
          && ((format.kind === 1 && [8, 16, 24, 32].includes(format.bits)) || (format.kind === 3 && format.bits === 32))) {
          info.pcm = { at: c.at, size: c.size, channels: format.channels, bytes: format.bits / 8, float: format.kind === 3 };
        }
      }
      if (c.id === 'smpl' && c.size >= 60) {
        const d = await readPart(file, c.at, 60);
        if (d.getUint32(28, true)) { info.loopStart = d.getUint32(44, true); info.loopEnd = d.getUint32(48, true) + 1; }
      }
    }
  } else if (id === 'FORM' || id === 'caff') {
    await appleInfo(file, id, info);
  } else if (id === 'fLaC') {
    info.rate = head.getUint32(18) >>> 12;
    info.frames = head.getUint32(22) || info.frames;
  } else if (id === 'OggS') {
    const bytes = new Uint8Array(head.buffer);
    const at = 27 + bytes[26];
    if (bytes[at] === 1) info.rate = head.getUint32(at + 12, true);
  }
  return info;
};
// 読んだ見出し (ファイル → audioInfo の値)。同じファイルを別の鳴らし方や SFZ が使っても、読むのは 1 回
const headers = new WeakMap();
// 読んである見出し (まだなら null)
export const headerOf = (file) => () => headers.get(file) ?? null;
const reading = limiter(8);
// blobs の見出しがすべてそろってから k を呼ぶ。そろっていれば、その場で呼ぶ
export const readHeaders = (blobs) => (k) => () => {
  const missing = [...new Set(blobs)].filter((b) => !headers.has(b));
  if (missing.length === 0) return k();
  // 読めないファイルは既定値にして先へ進む (その波形は、読み解くときに失敗して知らせが出る)
  const one = (b) => reading(() => audioInfo(b)).catch(() => ({ rate: 44100, frames: 1 << 28, loopStart: -1, loopEnd: -1 }))
    .then((info) => { headers.set(b, info); });
  Promise.all(missing.map(one)).then(() => k());
};
export const blobSize = (blob) => blob.size;
// コントローラー (CC) の初めの値。このアプリは CC を動かさないので、鳴らし方の条件はこの値で判断する。
// 指定がなければ、音量 (7) は 100、定位 (10) は中央、表情 (11) は最大、ほかは 0
const controllers = (control) => {
  const values = new Map([[7, 100], [10, 64], [11, 127]]);
  for (const [name, v] of Object.entries(control)) {
    const m = /^set_(hd)?cc(\d+)$/.exec(name);
    if (m) values.set(Number(m[2]), Number(v) * (m[1] ? 127 : 1));
  }
  return (n) => values.get(n) ?? 0;
};
// 初めの CC の値で鳴る鳴らし方か。CC を動かしたときに鳴るもの (on_locc) は鳴らさない。
// 条件を無視すると、CC で切り替えて使う層 (強さ違い・マイク違いなど) が全部重なって、音が割れる
const audible = (r, cc) => Object.entries(r).every(([name, v]) => {
  const m = /^(on_locc|on_hicc|start_locc|start_hicc|locc|hicc|xfin_locc|xfout_hicc)(\d+)$/.exec(name);
  if (!m) return true;
  const value = cc(Number(m[2]));
  if (m[1] === 'locc') return value >= Number(v);
  if (m[1] === 'hicc') return value <= Number(v);
  if (m[1] === 'xfin_locc') return value > Number(v); // ここから大きくなる層は、この値以下では無音
  if (m[1] === 'xfout_hicc') return value < Number(v); // ここで消えきる層は、この値以上では無音
  return false;
});
// 使わない鳴らし方を除く: 鍵を離したときの音、順番やでたらめで取り替える音の 2 つ目以降、選んでいないキースイッチの音
const usable = (regions, control) => {
  const cc = controllers(control);
  const switches = regions.map((r) => r.sw_last).filter((v) => v !== undefined).map(keyNumber);
  const preset = regions.find((r) => r.sw_default !== undefined)?.sw_default;
  const chosen = preset !== undefined ? keyNumber(preset) : Math.min(...switches);
  return regions.filter((r) => r.sample && !r.sample.startsWith('*')
    && (r.trigger ?? 'attack') === 'attack'
    && audible(r, cc)
    && Number(r.seq_position ?? 1) === 1 && Number(r.lorand ?? 0) === 0
    && (r.sw_last === undefined || keyNumber(r.sw_last) === chosen));
};
// <region> の指定 r (名前と値の表) と波形 data を、SoundFont.purs が受け取る形にする。
// 波形ファイルはここでは読まない。ファイルの見出しで決まる値 (サンプルレート・長さ・ループの位置) は、指定がなければ
// end は 0、loopStart・loopEnd は -1 にしておき、鳴らすときに見出しから補う (SoundFont.purs の withHeader)。
// 長さの単位は秒、音量は dB、位置はサンプル数で、SF2 の単位への変換は SoundFont.purs が行う
const toRegion = (r, data) => {
  const num = (name, fallback) => (r[name] !== undefined && Number.isFinite(Number(r[name])) ? Number(r[name]) : fallback);
  const key = (name, fallback) => (r[name] !== undefined ? keyNumber(r[name]) : fallback);
  const fixed = r.key !== undefined ? keyNumber(r.key) : undefined;
  const loopStart = num('loop_start', num('loopstart', -1));
  const loopEnd = r.loop_end !== undefined || r.loopend !== undefined ? num('loop_end', num('loopend', 0)) + 1 : -1;
  const mode = r.loop_mode ?? r.loopmode;
  return {
    data, end: r.end !== undefined ? num('end', -1) + 1 : 0,
    offset: num('offset', 0), loopStart, loopEnd,
    // autoLoop は、ループの指定がなく「波形ファイルにループがあれば繰り返す」もの
    loop: mode === undefined || mode.startsWith('loop'), autoLoop: mode === undefined, oneShot: mode === 'one_shot',
    keyLo: key('lokey', fixed ?? 0), keyHi: key('hikey', fixed ?? 127),
    // 強さで混ぜ合わせる層 (xfin・xfout) は混ぜずに、重なりの真ん中で切り替える (両方を全開で鳴らすと大きすぎる)
    velLo: Math.max(num('lovel', 0), r.xfin_hivel !== undefined ? Math.floor((num('xfin_lovel', 0) + num('xfin_hivel', 0)) / 2) + 1 : 0),
    velHi: Math.min(num('hivel', 127), r.xfout_lovel !== undefined ? Math.floor((num('xfout_lovel', 127) + num('xfout_hivel', 127)) / 2) : 127),
    root: key('pitch_keycenter', fixed ?? 60),
    tune: num('tune', num('pitch', 0)), transpose: num('transpose', 0), keytrack: num('pitch_keytrack', 100),
    // amplitude は % (100 でそのまま)
    volume: num('volume', 0) + num('group_volume', 0) + num('master_volume', 0) + num('global_volume', 0)
      + 20 * Math.log10(Math.max(0.001, num('amplitude', 100)) / 100),
    pan: num('pan', 0),
    delay: num('ampeg_delay', 0), attack: num('ampeg_attack', 0), hold: num('ampeg_hold', 0),
    decay: num('ampeg_decay', 0), sustain: num('ampeg_sustain', 100), release: num('ampeg_release', 0),
    cutoff: num('cutoff', 0), resonance: num('resonance', 0),
    // 同じ組の音どうしを止める指定 (off_by) は、SoundFont の排他クラスにする
    exclusive: r.off_by !== undefined && r.off_by === r.group ? num('group', 0) : 0,
  };
};
// ---- Logic Pro の EXS24 (.exs)
// .exs は「84 バイトの見出し + 中身」の塊の並び。見出しは、[0] 0 ならビッグエンディアン、[3] の下位 4 ビットが種類
// (1 ゾーン、2 グループ、3 サンプル)、[4] 中身の長さ、[16] 印 (TBOS など)、[20] 名前 (64 バイト)。
// 読んだ内容は SFZ の <region> と同じ表にして、後は SFZ と同じ道を通す。エンベロープやフィルタ (全体の設定) は読まない
const text = (bytes, at, length) => {
  if (at >= bytes.length) return '';
  const part = bytes.subarray(at, Math.min(bytes.length, at + length));
  const end = part.indexOf(0);
  return new TextDecoder().decode(end < 0 ? part : part.subarray(0, end));
};
const parseExs = (buffer) => {
  const zones = [], groups = [], samples = [];
  for (let at = 0; at + 84 <= buffer.byteLength;) {
    const head = new DataView(buffer, at, 84);
    const big = head.getUint8(0) === 0;
    let size = head.getUint32(4, !big);
    if (head.getUint8(3) & 0x80) size &= 0x7fff;
    if (!['TBOS', 'JBOS', 'SOBT', 'SOBJ'].includes(tag(head)(16))) break;
    const bytes = new Uint8Array(buffer, at + 84, Math.min(size, buffer.byteLength - at - 84));
    const data = new DataView(buffer, at + 84, bytes.length);
    const byte = (i) => (i < bytes.length ? bytes[i] : 0);
    const signed = (i) => (byte(i) << 24) >> 24;
    const long = (i) => (i + 4 <= bytes.length ? data.getInt32(i, !big) : 0);
    const name = text(new Uint8Array(buffer, at + 20, 64), 0, 64);
    const kind = head.getUint8(3) & 0x0f;
    if (kind === 1 && bytes.length >= 96) {
      zones.push({ options: byte(0), root: byte(1), fine: signed(2), pan: signed(3), volume: signed(4), lokey: byte(6), hikey: byte(7),
        lovel: byte(9), hivel: byte(10), start: long(12), end: long(16), loopStart: long(20), loopEnd: long(24), loop: (byte(33) & 1) !== 0,
        coarse: signed(80), group: long(88), sample: long(92) });
    } else if (kind === 2) {
      groups.push({ volume: signed(0), pan: signed(1), mute: (byte(3) & 16) !== 0, exclusive: byte(4), lovel: byte(5), hivel: byte(6),
        release: byte(73) > 0, by: byte(84), byNote: byte(75), roundRobin: long(80), ccLow: byte(86), lokey: byte(88), hikey: byte(89) });
    } else if (kind === 3) {
      samples.push(text(bytes, 336, 256) || name);
    }
    at += 84 + size;
  }
  // 鍵で切り替えるグループは、いちばん低い鍵のものだけを鳴らす
  const firstSwitch = Math.min(...groups.filter((g) => g.by === 1).map((g) => g.byNote));
  const regions = [];
  for (const z of zones) {
    const g = groups[z.group];
    // 鳴らさないもの: ミュート、鍵を離したときの音、切り替えて使うほう、順番に鳴らすものの 2 番目以降
    if (g && (g.mute || g.release || (g.by === 1 && g.byNote !== firstSwitch) || (g.by === 2 && g.roundRobin >= 0) || (g.by === 3 && g.ccLow > 0))) continue;
    const ranged = (z.options & 8) !== 0;
    const lokey = Math.max(z.lokey, g?.lokey ?? 0), hikey = Math.min(z.hikey, g?.hikey || 127);
    const lovel = Math.max(ranged ? z.lovel : 0, g?.lovel ?? 0), hivel = Math.min(ranged ? z.hivel : 127, g?.hivel || 127);
    if (lokey > hikey || lovel > hivel || !samples[z.sample]) continue;
    const r = {
      sample: samples[z.sample], lokey, hikey, lovel, hivel, pitch_keycenter: z.root,
      volume: z.volume + (g?.volume ?? 0), pan: Math.max(-100, Math.min(100, (z.pan + (g?.pan ?? 0)) * 2)),
      offset: Math.max(0, z.start), ampeg_release: 0.3,
      loop_mode: (z.options & 1) !== 0 ? 'one_shot' : z.loop ? 'loop_continuous' : 'no_loop',
    };
    if ((z.options & 2) === 0) r.tune = z.coarse * 100 + z.fine;
    else r.pitch_keytrack = 0;
    if (z.end > z.start) r.end = z.end - 1;
    if (z.loop && z.loopEnd > z.loopStart) { r.loop_start = z.loopStart; r.loop_end = z.loopEnd - 1; }
    if (g?.exclusive) { r.group = g.exclusive; r.off_by = g.exclusive; }
    regions.push(r);
  }
  return { control: {}, regions };
};
// files ([{ path, data }]) を使って SFZ の main を読み、鳴らし方の一覧を ok に渡す。だめなら ng(理由の名前)
export const readSfz = (files) => (main) => (ok) => (ng) => () => {
  (async () => {
    const used = new Set([main]);
    const path = normalizePath(main.path);
    const find = finder(files, path.slice(0, path.lastIndexOf('/') + 1), used);
    const { control, regions } = /\.exs$/i.test(path) ? parseExs(await main.data.arrayBuffer())
      : parseRegions(await expand(await main.data.text(), find, new Map(), 0));
    const base = control.default_path ?? '';
    const out = [];
    let missing = 0;
    for (const r of usable(regions, control)) {
      const data = find(base + r.sample);
      if (!data) { missing += 1; continue; }
      out.push(toRegion(r, data));
    }
    if (out.length === 0) return () => ng(missing ? 'noSamples' : 'broken')();
    // used はこの SFZ が使ったファイル (main が先頭)。保存するのはこれだけ
    return () => ok({ regions: out, missing, used: [...used] })();
  })().then((run) => run(), () => ng('unreadable')());
};

// 選んだ中の SFZ のうち、ほかの SFZ に #include されていないもの (それぞれを 1 件として開く)
export const mainSfz = (files) => (ok) => () => {
  (async () => {
    const all = files.filter((f) => /\.sfz$/i.test(f.path));
    const exs = files.filter((f) => /\.exs$/i.test(f.path));
    const included = new Set();
    for (const f of all) for (const m of (await f.data.text()).matchAll(/#include\s+"([^"]+)"/g)) included.add(baseName(normalizePath(m[1])));
    return [...all.filter((f) => !included.has(baseName(normalizePath(f.path)))), ...exs];
  })().then((list) => ok(list)(), () => ok([])());
};
// ---- ファイルとフォルダを選ぶ
// フォルダ dir の中 (下のフォルダも) のファイルを files に足す。path はフォルダからの道筋。読めないものは飛ばす
const listFolder = async (dir, path, files) => {
  const jobs = [];
  for await (const handle of dir.values()) {
    const at = path + '/' + handle.name;
    jobs.push(handle.kind === 'directory' ? listFolder(handle, at, files)
      : handle.getFile().then((data) => { files.push({ path: at, data, handle }); }));
  }
  await Promise.allSettled(jobs);
};
// 端末のファイルを直接読む選び方 (File System Access API)。選んだ後に start を行い、取っ手付きのファイルの一覧を返す。
// 拡張子でのしぼり込みは Android では使わない (.sf2 や .sfz の種類を知らず、選べなくなることがあるため)
const pickFolder = async (start) => {
  const dir = await window.showDirectoryPicker({ id: 'soundfont', mode: 'read' });
  start();
  const files = [];
  await listFolder(dir, dir.name, files).catch(() => {});
  return files;
};
const pickFiles = async (start, extensions) => {
  const types = [{ description: 'SoundFont / SFZ', accept: { 'application/octet-stream': extensions } }];
  const handles = await window.showOpenFilePicker({ id: 'soundfont', multiple: true, ...(/Android/i.test(navigator.userAgent) ? {} : { types }) });
  start();
  const files = [];
  await Promise.allSettled(handles.map(async (handle) => files.push({ path: handle.name, data: await handle.getFile(), handle })));
  return files;
};
// 端末のファイルを直接読めるブラウザか (読めれば、写しを保存する必要がない)
export const readsDirectly = () => typeof window.showOpenFilePicker === 'function' && typeof window.showDirectoryPicker === 'function';
// 選択欄 input を押したら、ファイル (webkitdirectory の欄ならフォルダ) を選んでもらう。選んだら start、読む用意ができたら k(ファイルの一覧)。
// 端末のファイルを直接読めるブラウザでは、選択欄のかわりにその選び方を使う (選択欄のフォルダ選びは、送信しないのに
// 「アップロードしますか」と聞くブラウザがあり、次に来たときのために中身を写しておく必要もある)
export const onPickFiles = (input) => (start) => (k) => () => {
  const folder = input.webkitdirectory;
  let direct = typeof window[folder ? 'showDirectoryPicker' : 'showOpenFilePicker'] === 'function';
  let picking = false;
  input.addEventListener('click', (e) => {
    if (!direct) return;
    e.preventDefault();
    if (picking) return;
    picking = true;
    (folder ? pickFolder(start) : pickFiles(start, input.accept.split(','))).then((files) => () => k(files)(), (error) => () => {
      if (error?.name === 'AbortError') return; // 選ばずに閉じた
      // 管理者の設定などで使えないときは、ふつうの選択欄に戻す
      direct = false;
      input.click();
    }).then((run) => { picking = false; run(); });
  });
  input.addEventListener('change', () => {
    // フォルダごと選んだときは、フォルダからの道筋を path にする
    const files = [...input.files].map((f) => ({ path: f.webkitRelativePath || f.name, data: f, handle: null }));
    input.value = '';
    if (!files.length) return;
    start();
    k(files)();
  });
};

// 楽器を推し量るために、ファイル名・フォルダ名を語に分ける (拡張子を除き、記号と大文字の切れ目で区切って小文字にする)
export const nameWords = (name) => name
  .replace(/\.(sfz|exs)$/i, '')
  .replace(/([a-z])([A-Z])/g, '$1 $2')
  .replace(/[_\-.,+()[\]]+/g, ' ')
  .toLowerCase()
  .trim();
export const matches = (pattern) => (text) => new RegExp(pattern).test(text);
