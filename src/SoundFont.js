// SoundFont 再生で使う、ブラウザの機能への薄い接続。どの波形をどう鳴らすかは SoundFont.purs が決める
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
const keep = (cache, key, buffer) => {
  cache.ready.set(key, buffer);
  cache.bytes += buffer.length * FRAME_BYTES;
  for (const [k, old] of cache.ready) {
    if (cache.bytes <= CACHE_BYTES || k === key) break;
    cache.ready.delete(k);
    cache.bytes -= old.length * FRAME_BYTES;
  }
};
// 波形 1 つを読んで置く。もう読み始めていれば、それが終わるのを待つ
// (先読みと、鳴らす直前の読み込みが重なっても、同じ所を 2 回読まない)。
// sample は { key, start 波形データの先頭からのサンプル数, frames, rate }、smplAt は波形データの位置 (バイト)
const loadSample = (file, smplAt, cache, { key, start, frames, rate }) => {
  let job = cache.loading.get(key);
  if (!job) {
    job = readPart(file, smplAt + start * 2, frames * 2).then((view) => {
      const buffer = new AudioBuffer({ length: frames, numberOfChannels: 1, sampleRate: rate });
      const out = buffer.getChannelData(0);
      // 16 ビットの整数 (-32768〜32767) を、Web Audio の -1〜1 に直す
      for (let i = 0; i < frames; i++) out[i] = view.getInt16(i * 2, true) / 32768;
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
export const loadSamples = (file) => (smplAt) => (cache) => (samples) => (k) => () => {
  const missing = samples.filter((s) => !findSample(cache)(s.key)());
  if (missing.length === 0) k();
  else Promise.all(missing.map((s) => loadSample(file, smplAt, cache, s))).then(() => k());
};
// 曲で使う波形を、使う順に 1 つずつ先に読んでおく。置き場に入りきる分まで。別の曲で呼ばれたら、そこでやめる
// (turn が変わったことで分かる)。同時に読むと、鳴らす直前の読み込みが後回しになるので、1 つずつ読む
export const prefetchSamples = (file) => (smplAt) => (cache) => (samples) => () => {
  const turn = ++cache.turn;
  (async () => {
    let bytes = 0;
    for (const s of samples) {
      bytes += s.frames * FRAME_BYTES;
      if (cache.turn !== turn || bytes > CACHE_BYTES) return;
      if (!findSample(cache)(s.key)()) await loadSample(file, smplAt, cache, s);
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
  const panner = ctx.createStereoPanner();
  panner.pan.value = p.pan;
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
  release.connect(panner);
  panner.connect(out);
  // 鳴り終わったら、つないだままの節が残らないように外す
  source.onended = () => {
    stopAll(lfos);
    panner.disconnect();
  };
  source.start(t);
  // 繰り返さない波形は、最後まで鳴ったら終わる
  const end = p.loop ? Infinity : t + buffer.duration / p.speed;
  if (!p.loop) stopAll(lfos, end);
  return { source, lfos, release: release.gain, releaseAt: Infinity, start: t, end };
};
// 発振器を時刻 at (省くと今) に止める
const stopAll = (lfos, at) => {
  for (const osc of lfos) try { osc.stop(at); } catch (e) { /* もう止まっている */ }
};

// 時刻 t から seconds 秒で小さくして止める (60 dB 下がるまで)
export const releaseVoice = (voice) => (t) => (seconds) => () => {
  const at = Math.max(t, voice.start);
  // もう消え始めている音は、そのままにする。まだ先の消音は、取り消して早い方にする
  if (at >= voice.end || at >= voice.releaseAt) return;
  // 予定していた消音を取り消し、at から seconds 秒で 1/1000 (-60 dB) まで下げる
  voice.release.cancelScheduledValues(0);
  voice.release.setValueAtTime(1, at);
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

// ---- 開いた SoundFont の保存 (IndexedDB。1 つだけ保存し、次に開いたファイルで置き換える)
// DB の名前は、アプリの名前が変わっても変えない (変えると、前に保存した SoundFont が見つからなくなる)
const DB = 'fm-synth-player', STORE = 'soundfont', KEY = 'current';
// run(store) の操作を 1 つして、書き込みが終わったら ok(結果)。失敗は ng(理由)
const withStore = (mode, run, ok, ng) => {
  const failed = (e) => ng(String((e && (e.message || e.name)) || e));
  try {
    // DB を開く → 置き場所がなければ作る (初めてのとき) → 操作を 1 つ頼む → 書き込みまで終わったら閉じて知らせる。
    // 操作が成功しても、容量不足などで後から取り消されることがあるので、成功は oncomplete で判断する
    const open = indexedDB.open(DB, 1);
    open.onupgradeneeded = () => open.result.createObjectStore(STORE);
    open.onerror = () => failed(open.error);
    open.onsuccess = () => {
      const db = open.result;
      try {
        const tx = db.transaction(STORE, mode);
        const request = run(tx.objectStore(STORE));
        tx.oncomplete = () => { db.close(); ok(request.result); };
        tx.onabort = () => { db.close(); failed(tx.error); };
      } catch (e) { db.close(); failed(e); }
    };
  } catch (e) { failed(e); }
};
// ファイル (Blob) のまま渡すと、ブラウザが中身をディスクへ直接写すので、大きくてもメモリを使わない
export const storeSaved = (name) => (data) => (ok) => (ng) => () => {
  withStore('readwrite', (s) => s.put({ name, data }, KEY), () => ok(), (e) => ng(e)());
};
// 保存が無いとき・読めないときは、何もしない。渡すのは Blob (ディスクの上の中身を指すだけで、まだ読んでいない)
export const loadSaved = (ok) => () => {
  withStore('readonly', (s) => s.get(KEY), (v) => {
    if (!v) return;
    if (v.data instanceof Blob) return ok(v.name)(v.data)();
    // 前の版は中身を ArrayBuffer で保存していた。次からメモリに読み込まずに済むように、Blob で保存し直す
    const data = new Blob([v.data]);
    storeSaved(v.name)(data)(() => {})(() => () => {})();
    ok(v.name)(data)();
  }, () => {});
};
export const removeSaved = (ok) => (ng) => () => {
  withStore('readwrite', (s) => s.delete(KEY), () => ok(), (e) => ng(e)());
};
