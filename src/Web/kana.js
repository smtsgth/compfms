// 曲名の入力から、読み (ひらがな) を作る。「曲情報を変更」の入力欄 (App/Library.js) が使う。
// ブラウザは漢字の読みを教えてくれないので、日本語入力で変換する前のかなを覚えておき、変換後の言葉と結び付ける。
// 変換を通らない漢字 (貼り付け、手書き、音声) の読みは分からない。予測変換で途中から選んだ言葉は、打った所までのかなになる。

const HAN = /\p{Script=Han}/u;

// かたかなをひらがなにする。ヴ は、検索で打ちやすいように ば行にする (tools/make_readings.py の hira と同じ)
const VU = { 'ゔぁ': 'ば', 'ゔぃ': 'び', 'ゔぇ': 'べ', 'ゔぉ': 'ぼ', 'ゔ': 'ぶ' };
export const hira = (s) => s
  .replace(/[ァ-ヶ]/g, (c) => String.fromCharCode(c.charCodeAt(0) - 0x60))
  .replace(/ゔ[ぁぃぇぉ]?/g, (v) => VU[v]);

// 変換前のかな。変換後の文字や、ローマ字の途中 (「こうk」) なら空。最後の n は、変換すると「ん」になる
export const kanaOf = (text) => {
  const t = hira(text).replace(/[nｎ]$/, 'ん');
  return /^[ぁ-ゖー・、。「」()（） 　0-9０-９]+$/.test(t) && /[ぁ-ゖ]/.test(t) ? t : '';
};

// 曲名の読み。words (言葉 → 読み) を長い言葉から順に当てはめ、残ったかたかなをひらがなにする。
// 読みの分からない漢字が残るときは null
export const readingOf = (name, words) => {
  const known = [...words].sort((a, b) => b[0].length - a[0].length);
  const r = known.reduce((s, [word, kana]) => s.replaceAll(word, () => kana), name);
  return HAN.test(r) ? null : hira(r).replace(/[「」『』・、 　]+/g, ' ').trim();
};

// 曲名の欄 (name) に入れた文字の読みを、読みの欄 (reading) に入れ続ける。
// 読みの欄を手で直したら、そこから先は書き換えない (空にすると、また自動で入る)。
// 返すのは、入力欄を開いて値を入れたあとに呼ぶ関数 (覚えた読みを捨て、もとの曲名の読みだけを覚える)
export const followReading = (name, reading) => {
  let words = new Map();
  let manual = false;
  let typed = ''; // いま変換している言葉の、変換前のかな
  const update = () => {
    if (manual) return;
    const r = readingOf(name.value, words);
    if (r !== null) reading.value = r;
  };
  name.addEventListener('compositionstart', () => { typed = ''; });
  name.addEventListener('compositionupdate', (e) => { typed = kanaOf(e.data) || typed; });
  name.addEventListener('compositionend', (e) => {
    // かなが漢字の数より少ないときは、予測変換で途中から選んでいるので、読みとして使わない
    const kanji = (e.data.match(/\p{Script=Han}/gu) || []).length;
    if (kanji > 0 && typed.length >= kanji) words.set(e.data, typed);
    typed = '';
    update();
  });
  name.addEventListener('input', (e) => { if (!e.isComposing) update(); });
  reading.addEventListener('input', () => { manual = reading.value !== ''; });
  return () => {
    words = new Map(name.value && reading.value ? [[name.value, reading.value]] : []);
    manual = false;
    typed = '';
  };
};
