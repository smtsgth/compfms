// ラヴェル「クープランの墓」の管弦楽版を、収録済みのピアノ版 (songs/ravel-tombeau-*.mml) から作る。
//   npm run build のあとで: node tools/orchestrate_tombeau.mjs
// ラヴェル自身の管弦楽版と同じ 4 曲・似た編成にするが、楽器の割り振りはこのプロジェクトで決めたもの
// (ラヴェルの総譜を写したものではない)。音の高さと時刻はピアノ版のまま。
import { readFileSync, writeFileSync } from 'node:fs';
const root = new URL('..', import.meta.url);
const Mml = await import(new URL('output-es/Mml/index.js', root));
const SM = await import(new URL('output-es/Score.Model/index.js', root));

// 編成の表 (tools/data/tombeau.json)。
//   instruments  楽器ごとの、音色番号 (GM)、定位、ビブラートの深さ、音量の加減、つなげて吹く (弾く) か、
//                重なる音を分けるパートの数の上限 (lanes。合わせて 25 以下にする)。並び順がパートの並び順になる
//   pieces       曲ごとの割り振り。src はピアノ版の番号、no は管弦楽版の番号。区間 (sections) は、始まる秒と、
//                旋律・内声・低音の楽器。旋律と低音は、並べた楽器が同じ音を重ねる
const { instruments: I, pieces: PIECES } = JSON.parse(readFileSync(new URL('tools/data/tombeau.json', root), 'utf8'));
for (const { name, sections } of PIECES) for (const s of sections) for (const key of [...s.melody, s.inner, ...s.bass]) {
  if (!I[key]) throw new Error(`tools/data/tombeau.json の「${name}」の ${s.from} 秒: 楽器 ${key} がありません`);
}

const ONSET = 2; // このティック差までは、同時に鳴り始めた音とみなす
const LEGATO_GAP = 24; // 次の音までこれより短いすきまは、つなげる
const HARP_FROM = 86; // これより高い内声は、ハープも重ねる
const BASS_BELOW = 55; // いちばん低い音がこれより低ければ低音、そうでなければ内声
// パート名に使う文字 (R はリズムのトラックなので使わない)
const LETTERS = 'ABCDEFGHIJKLMNOPQSTUVWXYZ';

for (const piece of PIECES) {
  const text = readFileSync(new URL(`songs/ravel-tombeau-${piece.src}.mml`, root), 'utf8');
  const song = Mml.compile(text);
  if (song.errors.length || song.tempos.length !== 1) throw new Error('ピアノ版が想定と違う: ' + piece.src);
  const base = SM.importMML(text).score;
  const secPerTick = Mml.secPerTick(song.tempos[0].bpm);
  const notes = song.tracks.flatMap((t) => t.notes).sort((a, b) => a.tick - b.tick || a.note - b.note);

  // 同時に鳴り始めた音ごとに、いちばん上を旋律、低いいちばん下の音を低音、残りを内声にする
  const groups = [];
  for (const n of notes) {
    const g = groups[groups.length - 1];
    if (g && n.tick - g[0].tick <= ONSET) g.push(n); else groups.push([n]);
  }
  const played = new Map(); // 楽器名 → 音の列
  // 楽器 name に音 n を割り当てる。level はその場での音量の加減 (旋律を少し強く、内声を少し弱くする)
  const give = (name, n, level) => {
    if (!played.has(name)) played.set(name, []);
    const vol = Math.max(1, Math.min(15, n.vol + I[name].gain + level));
    played.get(name).push({ tick: n.tick, len: Math.max(1, Math.round(n.gate)), note: n.note, vol });
  };
  // 同時に鳴り始めた音ごとに、その時刻の区間の編成に従って割り振る。全部が低い音なら、旋律も低音の楽器に任せる
  for (const g of groups) {
    // この時刻に当てはまる区間は、始まり (from) がこの時刻以前のもののうち最後のもの
    const sec = g[0].tick * secPerTick;
    const { melody, inner, bass: low } = piece.sections.findLast((s) => s.from <= sec);
    // 低い順に並べ、上端を旋律 (top)、低い下端を低音 (bottom) にする。1 音だけのときは旋律とみなす
    const sorted = [...g].sort((a, b) => a.note - b.note);
    const top = sorted[sorted.length - 1];
    const bottom = sorted[0];
    const hasBass = bottom.note < BASS_BELOW && bottom !== top;
    if (top.note < BASS_BELOW) for (const name of low) give(name, top, 0);
    else for (const name of melody) give(name, top, 1);
    // 旋律以外: 低音は低音の楽器に、内声は inner に割り当て、高い内声にはハープも重ねる
    for (const n of sorted.slice(0, -1)) {
      if (hasBass && n === bottom) { for (const name of low) give(name, n, name === 'bass' ? -1 : 0); }
      else { give(inner, n, inner === 'horn' ? -2 : -1); if (n.note >= HARP_FROM) give('harp', n, -1); }
    }
  }

  // 楽器ごとに、同じ時刻の音は和音にまとめ、重なる音は別のパート (A, B, …) に分ける
  const parts = [];
  for (const [name, list] of [...played].sort((a, b) => Object.keys(I).indexOf(a[0]) - Object.keys(I).indexOf(b[0]))) {
    const it = I[name];
    list.sort((a, b) => a.tick - b.tick || a.note - b.note);
    // 同じ時刻の音を 1 つの和音にまとめる (同じ高さの音は 1 つでよい)
    const chords = [];
    for (const n of list) {
      const c = chords[chords.length - 1];
      if (c && c.tick === n.tick) { if (!c.notes.some((m) => m.note === n.note)) c.notes.push(n); }
      else chords.push({ tick: n.tick, notes: [n] });
    }
    // 和音を順に、前の和音が鳴り終わっているパート (lane) へ置く。和音の長さは、一番長い音に合わせる
    const lanes = [];
    for (const c of chords) {
      c.len = Math.max(...c.notes.map((n) => n.len));
      let lane = lanes.find((l) => l.end <= c.tick);
      if (!lane) {
        // 空きがなければ 上限 (lanes) の本数まで増やし、それ以上は、いちばん早く終わるパートの前の音を切る
        if (lanes.length < it.lanes) lanes.push((lane = { end: 0, chords: [] }));
        else {
          lane = lanes.reduce((x, y) => (x.end <= y.end ? x : y));
          const prev = lane.chords[lane.chords.length - 1];
          prev.len = c.tick - prev.tick;
        }
      }
      const prev = lane.chords[lane.chords.length - 1];
      // つなげて吹く楽器は、前の音を次の音の頭まで伸ばして、短いすきまを埋める
      if (it.legato && prev && c.tick - (prev.tick + prev.len) < LEGATO_GAP) prev.len = c.tick - prev.tick;
      lane.chords.push(c);
      lane.end = c.tick + c.len;
    }
    // 楽譜のパートの形 (Score.Model の Part) にする。-1 は「パートの設定のまま」の意味
    for (const lane of lanes) {
      const partName = LETTERS[parts.length];
      if (!partName) throw new Error('パートが多すぎる');
      // いちばん多い辺りの音量 (中央値) をパートの音量にし、違う音にだけ個別に付ける
      const vols = lane.chords.map((c) => c.notes[0].vol).sort((a, b) => a - b);
      const vol = vols[vols.length >> 1];
      parts.push({
        name: partName, rhythm: false, patch: it.patch, vol, pan: it.pan, modDepth: it.mod, q: 8, clef: 'auto', label: name,
        notes: lane.chords.filter((c) => c.len > 0).flatMap((c) => c.notes.map((n) => ({
          id: 0, tick: c.tick, len: c.len, note: n.note, drum: -1, vol: n.vol === vol ? -1 : n.vol, patch: -1, pan: -1, modDepth: -1, q: -1, slur: false,
        }))),
      });
    }
  }
  // 拍子と調はピアノ版の楽譜から、テンポと長さは演奏の解析結果から取る
  const score = { meter: base.meter, key: base.key, tempos: song.tempos, endTick: song.endTick, parts };
  const title = `クープランの墓 管弦楽版 第 ${piece.no} 曲 ${piece.name} (chiptune.app の MIDI より)`;
  const header = `; ピアノ版 (ravel-tombeau-${piece.src}.mml) から tools/orchestrate_tombeau.mjs で編成した。ラヴェルの総譜の写しではない\n` +
    parts.map((p) => `; ${p.name}: ${p.label}`).join('\n') + '\n';
  const out = SM.exportMML(score)(title).replace(/^A /m, header + 'A ');
  writeFileSync(new URL(`songs/ravel-tombeau-orch-${piece.no}.mml`, root), out);

  // 確かめる: 書き出した MML がエラーなく読めて、ピアノ版の音の高さと時刻がすべて含まれること
  const made = Mml.compile(out);
  const have = new Set(made.tracks.flatMap((t) => t.notes).map((n) => n.tick + ':' + n.note));
  const lost = notes.filter((n) => !have.has(n.tick + ':' + n.note)).length;
  console.log(piece.name, 'パート', parts.length, '音', have.size, '欠けた音', lost, '/', notes.length, 'エラー', made.errors.length, made.errors.slice(0, 3), '長さ', made.duration.toFixed(0), '秒 (ピアノ版', song.duration.toFixed(0), ')', Math.round(out.length / 1024), 'KB');
}

// 曲一覧に、ピアノ版の後ろへ登録する
const indexUrl = new URL('songs/index.json', root);
const index = JSON.parse(readFileSync(indexUrl, 'utf8')).filter((e) => !e.file.startsWith('ravel-tombeau-orch-'));
const at = index.findLastIndex((e) => e.file.startsWith('ravel-tombeau-')) + 1;
index.splice(at, 0, ...PIECES.map((p) => ({
  group: 'ラヴェル 名曲', name: `クープランの墓 管弦楽版 第 ${p.no} 曲 ${p.name}`, file: `ravel-tombeau-orch-${p.no}.mml`,
  reading: `くーぷらんのはか かんげんがくばん だい ${p.no} きょく ${p.name} らべる`.replace(/[ァ-ン]/g, (c) => String.fromCharCode(c.charCodeAt(0) - 0x60)),
  composer: 'ラヴェル',
})));
writeFileSync(indexUrl, JSON.stringify(index));
