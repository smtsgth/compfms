// 鍵盤の上を落ちてくるピアノロール (Canvas 2D)
// 音符を「1 秒ごとの箱」に分けて持つ。buckets[i] は、i 秒〜i+1 秒のあいだに鳴っている音符の一覧。
// 描くときは見えている範囲の箱だけを見ればよく、曲が長くても重くならない。
const UNKNOWN_LEN = 0.1; // 消音がまだ分からない音の長さ (秒)
const FRAME_SLACK_MS = 4; // 画面の更新の間隔のゆらぎで、1 回飛ばしてしまわないための余裕
// 強弱を濃さで表す: 音量 v15 がいちばん濃く、SHADE_RANGE_DB 以上小さい音は SHADE_MIN の濃さ
const SHADE_RANGE_DB = 28, SHADE_MIN = 0.22;
// ピアノロールの音の色を、強さに応じた濃さにする
const shadeOf = (gain) => SHADE_MIN + (1 - SHADE_MIN) * Math.max(0, Math.min(1, 1 + 20 * Math.log10(gain || 1e-6) / SHADE_RANGE_DB));
const JUMP_SEC = 0.2; // これ以上進んでいたら、間引かずにすぐ描く
const MIDI_NOTES = 128; // ノート番号の数
// 標準の高さ (px)。この高さのときに baseWin 秒ぶんを表示する。css/style.css の .kbd-fall の height と合わせる (narrow はスマートフォンの幅)
const ROLL_HEIGHT = { wide: 150, narrow: 110 };
const narrow = window.matchMedia('(max-width: 700px)');

let buckets = [];
let dur = 0; // 曲の長さ (最後のイベントの時刻)

// events: Mml.Event の配列 (時刻順)。colorOf: トラック名 → 色
export const setRollNotes = (events) => (colorOf) => () => {
  // open 鳴っている途中の音符 (ボイスの番号 → 音符)、cache トラック名 → 色 (同じトラックで何度も colorOf を呼ばないため)
  const open = new Map();
  const notes = [];
  const cache = new Map();
  for (const e of events) {
    if (e.drum >= 0) continue;
    if (e.on) {
      // 同じボイスの前の音がまだ消えていなければ、ここで終わったことにする
      const old = open.get(e.v);
      if (old) { old.t1 = e.time; }
      let c = cache.get(e.track);
      if (c === undefined) { c = colorOf(e.track); cache.set(e.track, c); }
      const n = { t0: e.time, t1: e.time + UNKNOWN_LEN, note: e.note, color: c, shade: shadeOf(e.gain) };
      open.set(e.v, n);
      notes.push(n);
    } else {
      // 消音。音の高さが違うものは、もう次の音に替わった後の古い消音なので使わない
      const o = open.get(e.v);
      if (o && o.note === e.note) { o.t1 = e.time; open.delete(e.v); }
    }
  }
  dur = events.length ? events[events.length - 1].time : 0;
  buckets = [];
  // 鳴っている間にかかる箱のすべてに入れる (秒の変わり目をまたぐ音は、両方の箱に入る)。ちょうど i 秒で終わる音を i 番の箱に入れないよう、わずかに引く
  for (const n of notes) {
    const a = Math.floor(n.t0), b = Math.floor(Math.max(n.t0, n.t1 - 1e-6));
    for (let i = a; i <= b; i++) (buckets[i] || (buckets[i] = [])).push(n);
  }
};

// 描画の状態。キャンバスと設定欄の要素は最初に 1 回だけ探す。
// lastEl 前回描いた再生位置、lastT 前回描いた時刻 (間引き用)、visible 画面に見えているか、
// frameId 重複描画を避ける番号、xs/ws/blk 音ごとの x 位置・幅・黒鍵 (幅が変わったときだけ作り直す)
let cvEl = null, onEl = null, ctx = null;
let visible = true, io = null;
let sizeW = 0, sizeH = 0, ro = null, lastT = 0;
let frameMs = 1000 / 15; // 描き直す間隔 (setRollFps で変える)
let lastEl = -1, lastW = 0, lastH = 0, lastKey = '', frameId = 0, skip = 0;
let xs = null, ws = null, blk = null;
let redraw = () => {}; // 直前と同じ内容で描き直す (大きさが変わったとき・画面に戻ってきたとき)

// ピアノロールを 1 秒に描き直す回数を変える
export const setRollFps = (fps) => () => { frameMs = 1000 / fps; };

// ピアノロールを 1 回描く。style は鍵の形 (黒鍵かの判定と、黒鍵の位置・幅の比) と色 (bg・octaveLine)、low〜high は鍵盤の範囲 (ノート番号)。
// el: 再生位置 (秒)、baseWin: 高さが baseHeight のときに表示する秒数 (高くすると、そのぶん先まで見える)、total: 曲の長さ (ループ時は先頭も続けて描く)
// 毎フレーム呼ばれるが、停止中・画面外・非表示・間引き (setRollFps の間隔) のときは何も描かない。
export const drawRollImpl = (style) => (low) => (high) => (el) => (baseWin) => (loop) => (total) => () => {
  redraw = drawRollImpl(style)(low)(high)(el)(baseWin)(loop)(total);
  if (!cvEl) {
    cvEl = document.getElementById('kbdFall'); onEl = document.getElementById('kbdFallOn');
    // 大きさは変わったときだけ測る (毎フレーム測るとレイアウト計算が走る)
    if (cvEl && window.ResizeObserver) {
      ro = new ResizeObserver(() => { sizeW = cvEl.clientWidth; sizeH = cvEl.clientHeight; lastEl = -1; redraw(); });
      ro.observe(cvEl);
    }
    // 画面に見えていないとき (スクロールで外れた・別タブ) は描かない
    if (cvEl && window.IntersectionObserver) {
      io = new IntersectionObserver((es) => { visible = es[es.length - 1].isIntersecting; lastEl = -1; redraw(); });
      io.observe(cvEl);
    }
  }
  const cv = cvEl;
  if (!cv) return;
  const show = !onEl || onEl.checked;
  if (cv.hidden === show) cv.hidden = !show;
  if (!show || !visible || document.hidden) return;
  // 位置が変わっていなければ描き直さない (停止中)。演奏中は指定の fps に間引く
  if (el === lastEl && cv.width === lastW && cv.height === lastH) return;
  const nowT = performance.now();
  if (el > lastEl && el - lastEl < JUMP_SEC && nowT - lastT < frameMs - FRAME_SLACK_MS) return;
  lastT = nowT;
  lastEl = el;
  const cw = sizeW || cv.clientWidth, ch = sizeH || cv.clientHeight;
  if (!cw || !ch) return;
  const win = baseWin * ch / (narrow.matches ? ROLL_HEIGHT.narrow : ROLL_HEIGHT.wide);
  // 解像度は 1 倍までにして塗りつぶし量を抑える
  const pw = cw, ph = ch;
  if (cv.width !== pw) cv.width = pw;
  if (cv.height !== ph) cv.height = ph;
  lastW = pw; lastH = ph;
  if (!ctx) ctx = cv.getContext('2d', { alpha: false });
  const g = ctx;
  // 鍵ごとの x 位置と幅。鍵盤の範囲か幅が変わったときだけ計算し直す。
  // 白鍵 (whites 個) で幅を等分し、黒鍵は、次の白鍵の左端から白鍵の幅の blackShift 倍だけ左へずらして重ねる
  const key = low + ',' + high + ',' + cw;
  if (key !== lastKey) {
    lastKey = key;
    xs = new Float32Array(MIDI_NOTES); ws = new Float32Array(MIDI_NOTES); blk = new Uint8Array(MIDI_NOTES);
    let whites = 0;
    for (let n = low; n <= high; n++) if (!style.isBlack(n)) whites++;
    const ww = cw / whites;
    let wi = 0;
    for (let n = low; n <= high; n++) {
      if (style.isBlack(n)) { blk[n] = 1; xs[n] = wi * ww - ww * style.blackShift + 0.5; ws[n] = Math.max(1, ww * style.blackWidth - 1); }
      else { xs[n] = wi * ww + 1; ws[n] = Math.max(1, ww - 2); wi++; }
    }
  }
  // 地の色で塗りつぶし、ド (12 の倍数) の左に、オクターブの区切りの線を引く
  g.fillStyle = style.bg;
  g.fillRect(0, 0, cw, ch);
  g.fillStyle = style.octaveLine;
  for (let n = low; n <= high; n++) if (n % 12 === 0) g.fillRect(xs[n] - 1, 0, 1, ch);
  // 時刻 t を画面の下端、t + win を上端として、その間に鳴る音符を描く。
  // 同じ音符が隣の箱にも入っているので、描いた音符には番号 (frameId) を付けて、2 度描かないようにする
  const pass = (t) => {
    frameId++;
    const a = Math.floor(Math.max(0, t)), b = Math.floor(t + win);
    const k = ch / win;
    let cur = '';
    for (let i = a; i <= b; i++) {
      const bk = buckets[i];
      if (!bk) continue;
      for (let j = 0; j < bk.length; j++) {
        const n = bk[j];
        if (n.f === frameId) continue;
        const note = n.note;
        if (note < low || note > high || n.t1 < t || n.t0 > t + win) continue;
        n.f = frameId;
        // k は 1 秒あたりの高さ (px)。上端が音の終わり、下端が音の始まり。画面の外へ出る分は切る
        const top = Math.max(0, ch - (n.t1 - t) * k), bot = Math.min(ch, ch - (n.t0 - t) * k);
        if (bot <= top) continue;
        // 塗りの色を替えるのは重いので、色が変わったときだけ替える
        if (n.color !== cur) { cur = n.color; g.fillStyle = cur; }
        g.globalAlpha = n.shade;
        // 続けて鳴る同じ高さの音が 1 本につながって見えないように、1px 短くする (短い音も 2px は残す)
        g.fillRect(xs[note], top, ws[note], Math.max(2, bot - top - 1));
      }
    }
  };
  pass(el);
  // ループ再生で曲の終わりが見えているときは、その上に曲の先頭を続けて描く
  if (loop && total > 0 && el + win > total) pass(el - total);
  g.globalAlpha = 1;
};

// スペクトラムアナライザー: 出力の周波数ごとの大きさを棒で描く (横は 20Hz〜20kHz の対数、縦は -90〜-10 dB)。
// 欄を開いている間だけ描く。getNode は音声の波形を読む部品 (音声を始める前は null)。返すのは開閉を伝える操作
const SPEC_LOW = 20, SPEC_HIGH = 20000, SPEC_MIN_DB = -90, SPEC_MAX_DB = -10, SPEC_BARS = 96;
export const spectrum = (canvas) => (getNode) => () => {
  let running = false, analyser = null, source = null, data = null, last = 0;
  const draw = (time) => {
    if (!running) return;
    requestAnimationFrame(draw);
    if (time - last < 33) return; // 1 秒に 30 回まで
    last = time;
    const node = getNode();
    if (node && node !== source) {
      source = node;
      analyser = node.context.createAnalyser();
      analyser.fftSize = 8192; // 低い音も分かれて見える細かさ
      analyser.smoothingTimeConstant = 0.7;
      node.connect(analyser);
      data = new Float32Array(analyser.frequencyBinCount);
    }
    const dpr = window.devicePixelRatio || 1;
    const w = Math.max(1, Math.round(canvas.clientWidth * dpr)), h = Math.max(1, Math.round(canvas.clientHeight * dpr));
    if (canvas.width !== w || canvas.height !== h) { canvas.width = w; canvas.height = h; }
    const g = canvas.getContext('2d');
    const style = getComputedStyle(canvas);
    g.clearRect(0, 0, w, h);
    const label = 16 * dpr, floor = h - label;
    const x = (freq) => Math.log(freq / SPEC_LOW) / Math.log(SPEC_HIGH / SPEC_LOW) * w;
    g.fillStyle = style.color;
    g.font = `${11 * dpr}px sans-serif`;
    g.textAlign = 'center';
    for (const [f, text] of [[50, '50'], [100, '100'], [200, '200'], [500, '500'], [1000, '1k'], [2000, '2k'], [5000, '5k'], [10000, '10k']]) {
      g.globalAlpha = 0.25;
      g.fillRect(x(f), 0, 1, floor);
      g.globalAlpha = 1;
      g.fillText(text, x(f), h - 4 * dpr);
    }
    if (!analyser) return;
    analyser.getFloatFrequencyData(data);
    g.fillStyle = style.borderTopColor;
    const hz = analyser.context.sampleRate / analyser.fftSize;
    for (let i = 0; i < SPEC_BARS; i++) {
      const lo = SPEC_LOW * (SPEC_HIGH / SPEC_LOW) ** (i / SPEC_BARS), hi = SPEC_LOW * (SPEC_HIGH / SPEC_LOW) ** ((i + 1) / SPEC_BARS);
      const first = Math.min(data.length - 1, Math.round(lo / hz));
      let db = data[first];
      for (let k = first + 1; k < Math.min(data.length, Math.round(hi / hz)); k++) db = Math.max(db, data[k]);
      const level = Math.min(1, Math.max(0, (db - SPEC_MIN_DB) / (SPEC_MAX_DB - SPEC_MIN_DB)));
      g.fillRect(i * w / SPEC_BARS, floor - level * floor, Math.max(1, w / SPEC_BARS - dpr), level * floor);
    }
  };
  return (open) => () => {
    if (open && !running) { running = true; requestAnimationFrame(draw); } else if (!open) running = false;
  };
};
