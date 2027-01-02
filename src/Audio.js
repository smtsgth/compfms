// 別に束ねた音源ワークレット (output-es/fm-worklet.txt) をビルド時に文字列として埋め込む
import source from '../fm-worklet.txt';
export const workletSource = source;
// WebAssembly の音源 (wasm/ を npm run build:wasm でビルドしたもの) を、バイト列 (Uint8Array) として埋め込む。
// esbuild の --loader:.wasm=binary (package.json の bundle:app) が、.wasm ファイルをアプリの JS の中に base64 で埋め込み、
// 起動時にバイト列へ戻して渡す。別のファイルを配信・取得しないので、file:// で開いても動き、配信するファイルも増えない。
//   wasmSimd   … SIMD を使う版 (既定)
//   wasmScalar … SIMD を使わない版 (SIMD に対応していない古いブラウザ向け。ワークレット側が、SIMD 版を読み込めないときに使う)
// どちらもワークレットへ渡し、読み込み (コンパイル) と選択はワークレット側 (Synth/Worklet.js の loadWasm) が行う
import wasmSimd from '../engine-simd.wasm';
import wasmScalar from '../engine.wasm';

// Web Audio API への薄い接続 (1 つの API を呼ぶだけ。判断や計算は PureScript 側)
// AudioContext を作る。latencyHint を interactive にして、鍵盤を押してから鳴るまでの遅れを小さくする
// Firefox は interactive だと音の多い曲で出力が間に合わず、プツプツ途切れることがあるので、余裕 (秒) を持たせる
export const newAudioContext = () => new AudioContext({ latencyHint: /Firefox/.test(navigator.userAgent) ? 0.25 : 'interactive' });
// オフライン (WAV 書き出し用) のコンテキスト。チャンネル数・長さ (サンプル)・サンプルレート。実時間ではなく、できるだけ速く計算する
export const newOfflineContext = (channels) => (length) => (rate) => () => new OfflineAudioContext(channels, length, rate);
// AudioContext の状態・現在の時刻・サンプリング周波数と、出力先
export const ctxState = (ctx) => () => ctx.state;
// 音声を始める (ブラウザはユーザー操作の後でないと音を出せないので、操作の中で呼ぶ)
export const resume = (ctx) => () => { ctx.resume(); };
// コンテキストの状態 (running / suspended など) が変わったときに呼ぶ関数を登録する
export const onStateChange = (ctx) => (f) => () => { ctx.onstatechange = () => f(); };
export const ctxTime = (ctx) => () => ctx.currentTime;
export const ctxSampleRate = (ctx) => ctx.sampleRate;
export const destination = (ctx) => ctx.destination;
export const connect = (from) => (to) => () => { from.connect(to); };
// 音源ワークレットのコードを読み込む。Aff (非同期処理) にするため、(失敗の関数, 成功の関数) を受け取る形で書く。
// 戻り値はキャンセル用の関数 (何もしない)
export const addModuleImpl = (ctx) => (url) => (onError, onSuccess) => {
  ctx.audioWorklet.addModule(url).then(() => onSuccess(), (e) => onError(e instanceof Error ? e : new Error(String(e))));
  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess();
};
// WebAssembly の音源を使うか。ページの URL に ?wasm=0 が付いていれば使わない (JS の音源だけで動く。聞き比べや負荷の比較用)。
// URL を読めない環境 (例外になるとき) は、使う
const wasmEnabled = () => { try { return new URLSearchParams(location.search).get('wasm') !== '0'; } catch (e) { return true; } };
// 音源ワークレットのノードを作る。入力なし・出力 1 つ。
//   processorOptions … 音色などの初期値 ({ patches, events })。ワークレットへ構造化複製でコピーされる
//   WebAssembly の音源のバイト列 (SIMD 版・SIMD なし版) も、processorOptions の wasm に入れて一緒に渡す (合わせて約 19 KB。ノードごとにコピーされる)。
//   読み込めなければ、ワークレットが JS の音源にする。?wasm=0 のときは wasm を渡さない (= JS の音源)
// WAV 書き出し用の OfflineAudioContext のノードにも同じように渡す。書き出しも WebAssembly の音源で計算するので速くなり
// (「運命」で約 2.8 倍)、出力ファイルは JS の音源だけで計算したときとビット単位で一致する。
// ワークレットが作った直後に知らせてくる音源の種類 ({ engine: 'wasm-simd' | 'wasm' | 'js' }) は、画面の再生用のノードだけ、
// <html> の data-engine と、画面上部の「音声」の表示 (#audioState) の title に出す (WAV 書き出し用は、画面に関係ないので出さない)。
// title の文章は、engineTitle (音源の名前 → 文章) で作る。
// port.onmessage は、AudioWorkletNode を作った直後 (ワークレット側のクラスが作られる前) に登録する。
// ワークレットが先に送ってしまっても、メッセージは登録まで保持されるので、取りこぼさない
export const newWorkletNode = (ctx) => (name) => (channels) => (engineTitle) => (processorOptions) => () => {
  const opts = wasmEnabled() ? Object.assign({}, processorOptions, { wasm: { simd: wasmSimd, scalar: wasmScalar } }) : processorOptions;
  const node = new AudioWorkletNode(ctx, name, { numberOfInputs: 0, numberOfOutputs: 1, outputChannelCount: [channels], processorOptions: opts });
  if (!(ctx instanceof OfflineAudioContext)) {
    node.port.onmessage = (e) => {
      // 音源の種類の知らせだけを扱う (ほかのメッセージは無視する)
      if (!e.data || !e.data.engine) return;
      // <html> の data-engine に置く (テストなど、画面の外から確かめられるように)
      document.documentElement.dataset.engine = e.data.engine;
      // 「音声」の表示にカーソルを合わせたときの説明 (title)。名前の表に無い値は、そのまま出す
      const badge = document.getElementById('audioState');
      if (badge) badge.title = engineTitle({ 'wasm-simd': 'WebAssembly (SIMD)', wasm: 'WebAssembly', js: 'JavaScript' }[e.data.engine] || e.data.engine);
    };
  }
  return node;
};
// ワークレットへメッセージを送る (構造化複製でコピーされる)
export const postMessage = (node) => (msg) => () => { node.port.postMessage(msg); };
// 音量のノード
export const newGain = (ctx) => () => ctx.createGain();
// 節の接続と、値の読み出し (どれもブラウザの API をそのまま呼ぶ)
export const gainParam = (node) => node.gain;
// 打楽器の通り道: master.drums (音量) → drumComp → 出口の調整 → sum。ほかの音は master → comp → sum。
// 打楽器の音量はほかの楽器より大きく聞こえやすいので下げる。足した後は、はみ出す分だけを抑える (limiter)
const DRUM_LEVEL = 0.35;
// イコライザー: 帯の中心の周波数 (index.html の欄と同じ並び) と、今の上げ下げ (dB)。
// 値はここに持ち、後から作る経路 (WAV の書き出し) にも使う。liveEq は鳴らしている経路のフィルタ
const EQ_FREQS = [31, 62, 125, 250, 500, 1000, 2000, 4000, 8000, 16000];
const eqGains = EQ_FREQS.map(() => 0);
let liveEq = null;
export const setEqGain = (band) => (db) => () => {
  if (!(band >= 0 && band < eqGains.length)) return;
  eqGains[band] = db;
  liveEq?.[band].gain.setTargetAtTime(db, liveEq[band].context.currentTime, 0.02);
};
// 音量が 100% を超える分は、コンプレッサーの後で大きくする (前で大きくしても、抑えられて大きく聞こえないため)
let outputBoost = 1, liveBoost = null;
export const setOutputBoost = (value) => () => {
  outputBoost = value;
  liveBoost?.gain.setTargetAtTime(value, liveBoost.context.currentTime, 0.02);
};
const equalizer = (ctx, input, output) => {
  const filters = EQ_FREQS.map((freq, i) => {
    const f = ctx.createBiquadFilter();
    f.type = 'peaking';
    f.frequency.value = Math.min(freq, ctx.sampleRate * 0.45);
    f.Q.value = 1.41; // 帯の幅は約 1 オクターブ
    f.gain.value = eqGains[i];
    return f;
  });
  const boost = ctx.createGain();
  boost.gain.value = outputBoost;
  filters.reduce((from, to) => (from.connect(to), to), input).connect(boost);
  boost.connect(output);
  if (typeof OfflineAudioContext === 'undefined' || !(ctx instanceof OfflineAudioContext)) { liveEq = filters; liveBoost = boost; }
};
export const addDrumBus = (ctx) => (master) => (comp) => (drumComp) => (gain) => () => {
  const drums = ctx.createGain(), level = ctx.createGain(), sum = ctx.createGain();
  drums.gain.value = gain;
  level.gain.value = DRUM_LEVEL;
  drums.connect(drumComp);
  drumComp.connect(level);
  level.connect(sum);
  comp.connect(sum);
  const limiter = ctx.createDynamicsCompressor();
  limiter.threshold.value = -3;
  limiter.knee.value = 0;
  limiter.ratio.value = 20;
  limiter.attack.value = 0.002;
  limiter.release.value = 0.1;
  // 上げすぎて音が割れないように、イコライザーはリミッターの前に置く
  equalizer(ctx, sum, limiter);
  // 音量を大きくしても割れないように、最後に上限をなだらかに抑える (0.8 まではそのまま、超える分は 0.98 に近づける)
  const clip = ctx.createWaveShaper();
  clip.curve = Float32Array.from({ length: 2001 }, (_, i) => {
    const x = (i - 1000) / 1000, a = Math.abs(x);
    return a <= 0.8 ? x : Math.sign(x) * (0.8 + 0.18 * Math.tanh((a - 0.8) / 0.18));
  });
  limiter.connect(clip);
  master.drums = drums;
  return clip;
};
export const setDrumGain = (master) => (gain) => (time) => (smoothing) => () => {
  master.drums?.gain.setTargetAtTime(gain, time, smoothing);
};
// コンプレッサー (音が大きすぎて割れるのを抑える) のノード
export const newCompressor = (ctx) => () => ctx.createDynamicsCompressor();
// コンプレッサーの設定項目 (threshold・ratio など) を名前で取り出す
export const compressorParam = (node) => (name) => node[name];
// パラメータの値をすぐに変える
export const setValue = (param) => (v) => () => { param.value = v; };
// パラメータを目標値へ滑らかに近づける (tc は時定数。急に変えるとプチッと鳴るのを避ける)
export const setTargetAtTime = (param) => (v) => (t) => (tc) => () => { param.setTargetAtTime(v, t, tc); };
// 波形を読み出すためのノード (オシロスコープ用)
export const newAnalyser = (ctx) => (fftSize) => () => { const a = ctx.createAnalyser(); a.fftSize = fftSize; return a; };
// いまの波形 (時間軸の値) を buf に書き込む
export const getFloatTimeDomainData = (node) => (buf) => () => { node.getFloatTimeDomainData(buf); };
// オフラインの計算を始め、終わったら音のバッファを返す (Aff 用の形)
export const startRenderingImpl = (ctx) => (onError, onSuccess) => {
  ctx.startRendering().then(onSuccess, (e) => onError(e instanceof Error ? e : new Error(String(e))));
  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess();
};
export const numberOfChannels = (buf) => buf.numberOfChannels;
export const bufferLength = (buf) => buf.length;
export const bufferSampleRate = (buf) => buf.sampleRate;
export const getChannelData = (buf) => (ch) => () => buf.getChannelData(ch);
