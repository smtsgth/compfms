// 楽章ごとに分かれた内蔵曲を 1 曲につなぎ、楽章の頭に区切り (#section) を付ける。
// 使い方: node tools/merge_movements.mjs <一覧.json>   (先に npm run build。リポジトリの songs/ を書き換える)
//   一覧.json: [{ id, name, group, parts: [{ file, title }] }]  (parts は楽章の順。title は区切りの名前)
// 楽章ごとの拍子と調は区切りに持たせ、テンポは位置をずらして引き継ぐ。
// パートは、楽器 (リズムか、音色) が同じものを順に同じパートへつなぐ。
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

const root = path.join(path.dirname(fileURLToPath(import.meta.url)), '..');
const SM = await import(root + '/output-es/Score.Model/index.js');
const maxMelodic = 64;
const tpq = 48;
const songs = path.join(root, 'songs');

// 音符の、実際に鳴る値 (-1 はパートの設定に従う)
const effective = (p, n) => ({
  vol: n.vol < 0 ? p.vol : n.vol,
  patch: n.patch < 0 ? p.patch : n.patch,
  pan: n.pan < 0 ? p.pan : n.pan,
  modDepth: n.modDepth < 0 ? p.modDepth : n.modDepth,
  q: n.q < 0 ? p.q : n.q,
});

// 楽章の楽譜 s の音を、位置を at だけ後ろへずらして parts に足し、足した音の終わりの位置を返す。
// パートは、楽器が同じものを順に使う。足りなければ新しく作る (parts を書き換える)
function appendParts(parts, s, at, id) {
  const used = new Set();
  let end = s.endTick;
  for (const p of s.parts) {
    if (!p.notes.length) continue;
    const same = (q) => q.rhythm === p.rhythm && (p.rhythm || q.patch === p.patch);
    let k = parts.findIndex((q, i) => !used.has(i) && same(q));
    if (k < 0) {
      const room = p.rhythm || parts.filter((q) => !q.rhythm).length < maxMelodic;
      // パートがいっぱいのときは、空いているメロディのパートを借りる (音色は音符ごとに書かれる)
      k = room ? -1 : parts.findIndex((q, i) => !used.has(i) && !q.rhythm);
      if (!room && k < 0) throw new Error(`${id}: パートが足りない`);
    }
    if (k < 0) { k = parts.length; parts.push({ ...p, notes: [] }); }
    used.add(k);
    const to = parts[k];
    if (to.clef !== p.clef) to.clef = 'auto';
    for (const n of p.notes) {
      const v = effective(p, n);
      const note = { ...n, tick: n.tick + at, vol: SM.override(to.vol)(v.vol) };
      if (!p.rhythm) {
        Object.assign(note, {
          patch: SM.override(to.patch)(v.patch),
          pan: SM.override(to.pan)(v.pan),
          modDepth: SM.override(to.modDepth)(v.modDepth),
          q: !n.slur && v.q !== to.q ? v.q : -1,
        });
      }
      to.notes.push(note);
      end = Math.max(end, n.tick + n.len);
    }
  }
  return end;
}

// 一覧の 1 件 (楽章の並び) を、区切り付きの 1 曲にして songs/ に書く
function merge(item) {
  const movements = item.parts.map((m) => {
    const text = fs.readFileSync(path.join(songs, m.file), 'utf8');
    const r = SM.importMML(text);
    if (r.errors.length) throw new Error(`${m.file}: ${r.errors[0]}`);
    return { ...m, score: r.score, comments: text.split('\n').filter((l) => l.startsWith(';')) };
  });
  const first = movements[0].score; // 曲の始めの拍子と調
  const parts = [];
  const tempos = [];
  const sections = [];
  let at = 0;
  movements.forEach((m, mi) => {
    const s = m.score;
    const bar = SM.barTicksOf(s.meter);
    if (mi > 0) sections.push({ tick: at, num: s.meter.num, den: s.meter.den, key: s.key._1 ?? 0, name: m.title });
    for (const t of s.tempos) tempos.push({ tick: t.tick + at, bpm: t.bpm });
    const end = appendParts(parts, s, at, item.id);
    // 次の楽章は小節の頭から。終わりとの間が 1 拍より短いときは、1 小節あける
    let len = Math.ceil(end / bar) * bar;
    if (len - end < tpq) len += bar;
    // 切れ目なく続く所 (len に長さを指定した部分) は、間をあけない
    if (m.len) len = m.len * tpq;
    at += mi === movements.length - 1 ? end : len;
  });
  // パートは、メロディ (出てきた順)、リズムの順に並べる。名前は付け直す
  const names = [...Array(26).keys()].map((i) => String.fromCharCode(65 + i)).filter((c) => c !== 'R');
  const all = [...names, ...[2, 3, 4].flatMap((k) => names.map((c) => c + k))];
  const ordered = [...parts.filter((p) => !p.rhythm), ...parts.filter((p) => p.rhythm)];
  let i = 0;
  const score = {
    meter: first.meter,
    key: first.key,
    tempos,
    endTick: at,
    sections,
    parts: ordered.map((p) => ({ ...p, name: p.rhythm ? 'R' : all[i++] })),
  };
  let mml = SM.exportMML(SM.renumber(score))(item.name);
  // 元のファイルの注記 (出典やライセンス) は、重ならないように 1 回ずつ残す (曲名の行は新しい名前にする)
  const head = movements[0].comments[0];
  const credit = head.match(/\s\((?:[^()]|\([^()]*\))*より\)$/);
  const notes = [...new Set(movements.flatMap((m) => m.comments.slice(1)))];
  mml = mml.replace(/^; .*$/m, ['; ' + item.name + (credit ? credit[0] : ''), ...notes].join('\n'));
  fs.writeFileSync(path.join(songs, item.id + '.mml'), mml);
  const count = (s) => s.parts.reduce((a, p) => a + p.notes.length, 0);
  console.log(item.id, 'parts', score.parts.length, 'notes', count(score), '/', movements.reduce((a, m) => a + count(m.score), 0), 'bytes', mml.length);
}

for (const item of JSON.parse(fs.readFileSync(process.argv[2], 'utf8'))) merge(item);
