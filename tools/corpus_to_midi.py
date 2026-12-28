"""music21 のコーパス (パブリックドメインの楽譜データ) から曲を選び、MIDI にして書き出す。

使い方: python3 tools/corpus_to_midi.py <出力ディレクトリ>
  出力ディレクトリに <id>.mid と manifest.json (id, group, name) を作る。
  この MIDI を tools/midi_to_mml.mjs で MML にして songs/ に置く。
選ぶ曲は tools/data/corpus.json に書いてある (chorales コラールの BWV 番号の範囲、quartets 楽章ごとに取り出す作曲家、works 1 曲ずつ)。
"""
import json, os, re, sys, glob
from music21 import converter, instrument, stream, corpus as c21

out = sys.argv[1]
os.makedirs(out, exist_ok=True)
root = os.path.join(os.path.dirname(c21.__file__))


with open(os.path.join(os.path.dirname(os.path.abspath(__file__)), 'data', 'corpus.json'), encoding='utf-8') as fp:
    TABLE = json.load(fp)


# コーパスの中のファイルの場所
def f(*parts):
    return os.path.join(root, *parts)


# 変換する曲。mode は楽器の決め方: organ・piano 全パートをその楽器に、strings 4 パートなら弦楽四重奏に、keep 楽譜の指定のまま
jobs = []  # (id, group, name, path, mode)

# バッハの 4 声のコラール
for p in sorted(glob.glob(f('bach', 'bwv[2-4][0-9][0-9].mxl'))):
    n = int(re.search(r'bwv(\d+)', p).group(1))
    if TABLE['chorales']['from'] <= n <= TABLE['chorales']['to']:
        jobs.append((f'bach-bwv{n}', 'バッハ 4 声のコラール', f'コラール BWV {n}', p, 'organ'))

# 弦楽四重奏曲: 曲ごとのフォルダの中の楽章と、フォルダに入っていない曲
def quartets(comp, group, label):
    for d in sorted(glob.glob(f(comp, '*', ''))):
        base = os.path.basename(os.path.dirname(d))
        for p in sorted(glob.glob(os.path.join(d, 'movement*.*'))):
            m = re.search(r'movement(\d+)', os.path.basename(p))
            jobs.append((f'{comp}-{base}-m{m.group(1)}', group, f'{label} {base} 第 {m.group(1)} 楽章', p, 'strings'))
    for p in sorted(glob.glob(f(comp, '*.mxl'))):
        base = os.path.splitext(os.path.basename(p))[0]
        jobs.append((f'{comp}-{base}', group, f'{label} {base}', p, 'strings'))

for q in TABLE['quartets']:
    quartets(q['dir'], q['group'], q['label'])

# そのほかの曲 (全曲)。コーパスの版によっては無いファイルがあるので、あるものだけ
for w in TABLE['works']:
    if os.path.exists(f(*w['path'].split('/'))):
        jobs.append((w['id'], w['group'], w['name'], f(*w['path'].split('/')), w['mode']))

strings = [instrument.Violin, instrument.Violin, instrument.Viola, instrument.Violoncello]

# 1 曲ずつ変換する。読めない曲があっても止めずに、NG と出して次へ進む
manifest = []  # midi_to_mml.mjs に渡す一覧 (書き出せた曲だけ)
for id_, group, name, path, mode in jobs:
    try:
        # パートに分かれていない楽譜は、全体を 1 つのパートとみなす
        s = converter.parse(path)
        parts = list(s.parts) if hasattr(s, 'parts') and len(s.parts) else [s]
        # 楽譜の先頭に楽器を入れると、MIDI の音色番号として書き出される
        if mode == 'organ':
            for p in parts:
                p.insert(0, instrument.Organ())
        elif mode == 'piano':
            for p in parts:
                p.insert(0, instrument.Piano())
        # 弦楽四重奏は上から順に割り当てる。4 パートでない曲と keep は、楽譜に書かれた楽器のまま
        elif mode == 'strings':
            if len(parts) == 4:
                for p, I in zip(parts, strings):
                    p.insert(0, I())
        s.write('midi', fp=os.path.join(out, id_ + '.mid'))
        # 書き出しまで終わった曲だけを、一覧に載せる
        manifest.append({'id': id_, 'group': group, 'name': name})
        print('ok', id_, len(parts), flush=True)
    except Exception as e:
        print('NG', id_, type(e).__name__, str(e)[:100], flush=True)

with open(os.path.join(out, 'manifest.json'), 'w', encoding='utf-8') as fp:
    json.dump(manifest, fp, ensure_ascii=False, indent=0)
print('total', len(manifest))
