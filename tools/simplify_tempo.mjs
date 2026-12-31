// 細かく刻まれたテンポ変更をまとめる (音符・音量・音色には触れない)
//
//   node tools/simplify_tempo.mjs [--tolerance 秒] songs/a.mml songs/b.mml …
//
// 演奏を記録した MIDI から作った曲は、1 拍ごとやそれより細かくテンポが変わることがある。
// 近いテンポをまとめて回数を減らす。どの音の時刻も、元から tolerance 秒 (既定 0.03) より大きくはずれない。
// 曲の長さと、大きな緩急 (終わりの減速やフェルマータなど) は残る。先に npm run build しておくこと。
// 掛けるたびにずれが重なるので、1 曲に 1 回だけ使う。
//
// 考え方: 「拍の位置 → 時刻」は、テンポが変わる点で折れる折れ線になる。その折れ点のうち、残すものを選ぶ。
// 残した点どうしを直線で結んでも、途中の折れ点の時刻が tolerance 秒以上ずれない範囲で、なるべく遠くまで進む。
import { readFileSync, writeFileSync } from 'node:fs';
import { compile, tpq } from '../output-es/Mml/index.js';

// --tolerance とその値を取り除いた残りが、直す曲のファイル
const args = process.argv.slice(2);
const at = args.indexOf('--tolerance');
const tolerance = at >= 0 ? Number(args.splice(at, 2)[1]) : 0.03;
if (!(tolerance > 0) || !args.length) {
  console.error('使い方: node tools/simplify_tempo.mjs [--tolerance 秒] <MML>…');
  process.exit(1);
}

// テンポの指定 (t120.5 など)。コメントと # の行は対象にしない
const tempoCommand = /(?<![A-Za-z0-9_.+-])t(\d+(?:\.\d+)?) ?/g;
// 曲の本文の行か (見出し・コメント・空行でない)
const isBody = (line) => !/^\s*[;#]/.test(line);

/** 残す折れ点の番号。points は [{ tick, time }] (位置の順) */
function keptPoints(points) {
  // i から、引ける所まで遠くへ直線を引き、着いた点を残して、そこからまた引く
  const kept = [0];
  for (let i = 0; i < points.length - 1; ) {
    let best = i + 1;
    let low = -Infinity; // i から引いてよい直線の傾き (1 tick あたりの秒) の範囲。進むほど狭まる
    let high = Infinity;
    for (let j = i + 1; j < points.length && low <= high; j++) {
      // 点 j へまっすぐ引ける (傾きが範囲に入る) なら候補にし、j から許すずれの分だけ、次の点への傾きの範囲を狭める
      const ticks = points[j].tick - points[i].tick;
      const slope = (points[j].time - points[i].time) / ticks;
      if (slope >= low && slope <= high) best = j;
      low = Math.max(low, slope - tolerance / ticks);
      high = Math.min(high, slope + tolerance / ticks);
    }
    kept.push(best);
    i = best;
  }
  return kept;
}

/** テンポの指定を、書いてある順に f(番号) の値に書き換える。undefined なら消す */
function rewriteTempos(text, f) {
  let i = 0;
  return text.split('\n').map((line) => !isBody(line) ? line : line.replace(tempoCommand, () => {
    const bpm = f(i++);
    return bpm === undefined ? '' : `t${bpm} `;
  }).trimEnd()).join('\n');
}

/** 曲の中の位置の順に並べた、テンポの指定の番号 (書いてある順の番号)。
 *  音の途中で変わるテンポはほかのパートの行に書いてあるので、書いてある順と位置の順は違う。
 *  1 つずつ違う値を入れて解析し、どの指定がどの位置になるかを調べる */
function commandOrder(text, count) {
  const mark = (i) => Math.round(3000 + i * 5) / 100; // 30.00、30.05、30.10 …
  return compile(rewriteTempos(text, mark)).tempos.map((t) => Math.round((t.bpm * 100 - 3000) / 5))
    .filter((i) => i >= 0 && i < count);
}

// 曲 1 つのテンポを整理した MML を返す (直す所がなければ同じもの)
function simplify(text) {
  const song = compile(text);
  const commands = text.split('\n').filter(isBody).join('\n').match(tempoCommand)?.length ?? 0;
  const tempos = song.tempos;
  // 同じ位置に 2 つ無い曲だけを扱う (指定と折れ点を 1 対 1 で対応させるため)
  if (commands !== tempos.length) throw new Error(`テンポの指定 ${commands} 個と解析結果 ${tempos.length} 個が合いません`);
  if (tempos.length < 2) return text;
  const order = commandOrder(text, commands);
  if (tempos[0].tick !== 0 || new Set(order).size !== commands) throw new Error('テンポの指定の位置を決められません');

  // テンポが変わる点の時刻 (秒) を、前の点から順に求める
  const points = [{ tick: 0, time: 0 }];
  const secondsAt = (i, tick) => points[i].time + (tick - tempos[i].tick) * 60 / (tpq * tempos[i].bpm);
  for (let i = 1; i < tempos.length; i++) points.push({ tick: tempos[i].tick, time: secondsAt(i - 1, tempos[i].tick) });
  // 最後のテンポが、曲の最後の音までどう続くかも見る
  const end = Math.max(points.at(-1).tick + 1, song.endTick);
  points.push({ tick: end, time: secondsAt(tempos.length - 1, end) });

  const kept = keptPoints(points);
  const bpmOf = new Map(); // 書いてある順の番号 → 新しいテンポ (無いものは消す)
  let now = 0; // 小数 2 桁に丸めたずれがたまらないように、実際の時刻から次の点までのテンポを決める
  let last = null;
  for (let k = 0; k + 1 < kept.length; k++) {
    // 残した点から次の点までを、1 つのテンポで進む。前と同じ値になったら、指定は書かない
    const ticks = points[kept[k + 1]].tick - points[kept[k]].tick;
    const bpm = Math.round(ticks * 60 / (tpq * (points[kept[k + 1]].time - now)) * 100) / 100;
    if (bpm !== last) bpmOf.set(order[kept[k]], bpm);
    last = bpm;
    now += ticks * 60 / (tpq * bpm);
  }
  return rewriteTempos(text, (i) => bpmOf.get(i));
}

// 1 曲ずつ書き換える。直せない曲は、理由を出して元のまま残す
for (const file of args) {
  const before = readFileSync(file, 'utf8');
  try {
    const after = simplify(before);
    const count = (s) => compile(s).tempos.length;
    if (after !== before) writeFileSync(file, after);
    console.log(`${file}: テンポの指定 ${count(before)} → ${count(after)}`);
  } catch (e) {
    console.error(`${file}: ${e.message} (変更していません)`);
    process.exitCode = 1;
  }
}
