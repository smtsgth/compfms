#!/usr/bin/env python3
"""クラシック曲の題名と作曲者名の、原題 (原名) と英語表記の表 songs/titles.json を作る。
楽譜の PDF / TeX 出力で「題名」「作曲者」の表記を選ぶときに使う (読み込むのは src/App.purs の namesOf)。

使い方: python3 tools/make_titles.py   (リポジトリのルートで。クラシック曲を足したら、題名を書き足して実行し直す)
        題名を決められない曲が残ると、その一覧を出して失敗する (オリジナル曲は表に入れない)。

出力の形: { "composers": { 日本語の作曲者名: [原名, 英語] }, "songs": { 曲名: [原題, 英語] } }
原題は、作曲者が付けた題・初版の題を、その言葉の書き方で書く (ドイツ語・フランス語・イタリア語・ロシア語など)。
後の人が付けた通称 (無言歌集の「甘い思い出」など) は、原題には入れず、英語の題にだけ書く。
カンタータなどのドイツ語のコラールは、英語圏の楽譜でもドイツ語の題で呼ぶので、英語の題でもドイツ語のまま引用する。"""
import json, os, re

DATA = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'data')
# tools/data/ の表を読む
def table(name): return json.load(open(os.path.join(DATA, name), encoding='utf8'))
COMPOSERS = {c: (v['original'], v['english']) for c, v in table('composers.json').items()}
TITLES = table('titles.json')

# ---- 調の名前。日本語の音名 (ハニホヘトイロ) と嬰・変から、ドイツ語・フランス語・英語の名前を作る
DE = {'ハ': 'C', 'ニ': 'D', 'ホ': 'E', 'ヘ': 'F', 'ト': 'G', 'イ': 'A', 'ロ': 'H'}
FR = {'ハ': 'ut', 'ニ': 'ré', 'ホ': 'mi', 'ヘ': 'fa', 'ト': 'sol', 'イ': 'la', 'ロ': 'si'}
EN = {'ハ': 'C', 'ニ': 'D', 'ホ': 'E', 'ヘ': 'F', 'ト': 'G', 'イ': 'A', 'ロ': 'B'}
KEY = re.compile('([変嬰]?)([ハニホヘトイロ])([長短])調')

def key(text, lang):
    """文字列の中の最初の調を、lang ('de' 'fr' 'en') の書き方にする。無ければ空"""
    m = KEY.search(text)
    if not m: return ''
    acc, note, mode = m.groups()
    # acc 変・嬰 (なければ空)、note 音名、major 長調か
    major = mode == '長'
    if lang == 'de':
        # ドイツ語: 変は -es (ロ・ホ・イは B・Es・As と不規則)、嬰は -is。長調は大文字、短調は小文字で書く
        k = DE[note]
        if acc == '変': k = {'H': 'B', 'E': 'Es', 'A': 'As'}.get(k, k + 'es')
        if acc == '嬰': k += 'is'
        return k + '-Dur' if major else k.lower() + '-Moll'
    if lang == 'fr':
        return 'en ' + FR[note] + {'変': ' bémol', '嬰': ' dièse', '': ''}[acc] + (' majeur' if major else ' mineur')
    return 'in ' + EN[note] + {'変': '-flat', '嬰': '-sharp', '': ''}[acc] + (' major' if major else ' minor')

# 英語の序数 (1st・2nd・3rd・4th。11〜13 は th)
def ordinal(n): return f"{n}{'th' if n in (11, 12, 13) else {1: 'st', 2: 'nd', 3: 'rd'}.get(n % 10, 'th')}"
def movement(n, lang):
    """楽章の番号 (de: 1. Satz、fr: 1er mouvement、en: 1st movement)"""
    return {'de': f'{n}. Satz', 'fr': f"{n}{'er' if n == 1 else 'e'} mouvement", 'en': f'{ordinal(n)} movement'}[lang]
# 空の部分を除いて、「, 」か空白でつなぐ
def join(*xs): return ', '.join(x for x in xs if x)
# 空の部分を除いて、空白でつなぐ
def spaced(*xs): return ' '.join(x for x in xs if x)
def after(text, word):
    """「第 3 楽章」のような番号を取り出す (word は「楽章」など)"""
    m = re.search(r'第\s*(\d+)\s*' + word, text)
    return int(m.group(1)) if m else None

# ---- バッハ
# 4 声のコラール (BWV 250–438) の題 (英語版 Wikipedia の List of chorale harmonisations by Johann Sebastian Bach などによる)
CHORALES = TITLES['bachChorales']
# インヴェンション (1〜15 番) と平均律 (1〜24 番) の調
WTC_KEYS, INVENTION_KEYS = (TITLES['bachKeys'][k].split() for k in ('wtc', 'invention'))

# バッハの曲の (原題, 英語)。id の形で、コラール・インヴェンションとシンフォニア / 平均律 / ゴルトベルク / オルガン曲 に分ける
def bach(id, name):
    if m := re.match(r'bach-bwv(\d+)(-pan)?$', id):
        n = int(m[1])
        if n < 500: return (f'{CHORALES[str(n)]}, BWV {n}', f'Chorale “{CHORALES[str(n)]}”, BWV {n}')
        # インヴェンションは BWV 772〜786、シンフォニアは BWV 787〜801 で、どちらも 1〜15 番
        i, word = (n - 771, 'Inventio') if n <= 786 else (n - 786, 'Sinfonia')
        k = INVENTION_KEYS[i - 1] + '調'
        return (f'{word} {i} {key(k, "de")}, BWV {n}', f'{"Invention" if n <= 786 else "Sinfonia"} No. {i} {key(k, "en")}, BWV {n}')
    if m := re.match(r'bach-wtc(\d)-(\d+)-(prelude|fugue)', id):
        # i 番号、k 調 (番号から決まる)、bwv 曲名に書かれた作品番号
        i, k, bwv = int(m[2]), WTC_KEYS[int(m[2]) - 1] + '調', re.search(r'BWV \d+', name)[0]
        de, en = ('Präludium', 'Prelude') if m[3] == 'prelude' else ('Fuge', 'Fugue')
        roman = 'I' * int(m[1])
        return (f'Das Wohltemperierte Klavier {roman}: {de} Nr. {i} {key(k, "de")}, {bwv}', f'The Well-Tempered Clavier, Book {roman}: {en} No. {i} {key(k, "en")}, {bwv}')
    if m := re.match(r'bach-goldberg-(\d+)', id):
        i = int(m[1])
        return ('Goldberg-Variationen, BWV 988: ' + (f'Variatio {i}' if i else 'Aria'), 'Goldberg Variations, BWV 988: ' + (f'Variation {i}' if i else 'Aria'))
    if id.startswith('bach-org-'):
        # オルガンのコラール前奏曲は、曲名がそのまま原題 (「曲名 BWV 番号 (第2稿)」)
        title, bwv, second = re.match(r'(.*?) (BWV \d+)( \(第2稿\))?$', name).groups()
        title = title.rstrip(' ?.')
        return (f'{title}, {bwv}' + (' (2. Fassung)' if second else ''), f'Chorale Prelude “{title}”, {bwv}' + (' (2nd version)' if second else ''))

# ---- 表にある題 (tools/data/titles.json)
# series・seriesFrench 楽章に分かれた作品 (id の先頭: [原題, 英語])。曲名に「第 n 楽章」があれば、後ろに「1. Satz」などを付ける
# pieces      曲ごとの題 (id: [原題, 英語])。builtin はアプリに組み込んだ民謡・賛美歌 (曲名: [原題, 英語])
# cycles      曲集 (id の先頭: 原題と英語の前半、各曲の題。{n} は番号。songs/ にない番号は null)
SERIES = (('de', TITLES['series']), ('fr', TITLES['seriesFrench']))
PIECES = {id: tuple(t) for id, t in TITLES['pieces'].items()}
CYCLES = TITLES['cycles']
# 無言歌集: books 各巻の作品番号、nicknames 英語の通称 (第 1 巻から 6 曲ずつ)、ownTitles 作曲者が付けた題
SONGS_WITHOUT_WORDS = TITLES['songsWithoutWords']
# ショパンのワルツ (1 番から。作品番号と、あれば題・通称) と、練習曲の英語の通称
WALTZES, ETUDES = TITLES['chopinWaltzes'], TITLES['chopinEtudeNicknames']
# フランス語の作品番号の書き方を、英語の書き方にする
def fr_to_en(op): return op.replace('œuvre posthume', 'posthumous').replace('op.', 'Op.').replace('n°', 'No.')

def title(id, name):
    """曲の id (ファイル名) と日本語の曲名から (原題, 英語) を決める。決められなければ None"""
    # 表にある曲はそのまま。ほかは id の形を上から順に調べ、番号・調・楽章を当てはめて題を作る
    if id in PIECES: return PIECES[id]
    if m := re.match(r'mozart-k331-1-var(\d)', id):
        return (f'Klaviersonate Nr. 11 A-Dur KV 331, 1. Satz: Variation {m[1]}', f'Piano Sonata No. 11 in A major, K. 331, 1st movement: Variation {m[1]}')
    if id.startswith('bach-'): return bach(id, name)
    # モーツァルトのピアノソナタ。K. 525 は id の形が同じだがソナタではないので、下の series の表で決める
    if m := re.match(r'mozart-k(\d+)(-s\d|-sonata)?$', id):
        if m[1] != '525' and 'ピアノソナタ' in name:
            n, mv = after(name, '番'), after(name, '楽章')
            more = ': Alla Turca' if id == 'mozart-k331-s3' else ''
            return (join(f'Klaviersonate Nr. {n} {key(name, "de")} KV {m[1]}', mv and movement(mv, 'de')) + more, join(f'Piano Sonata No. {n} {key(name, "en")}, K. {m[1]}', mv and movement(mv, 'en')) + (': Turkish March' if more else ''))
    if m := re.match(r'schubert-d(899|935)-(\d)', id):
        # 即興曲集は、D 番号のほかに作品番号でも知られているので、両方を書く
        op = {'899': 90, '935': 142}[m[1]]
        return (f'Impromptu {key(name, "de")} D {m[1]} Nr. {m[2]} (op. {op} Nr. {m[2]})', f'Impromptu {key(name, "en")}, D {m[1]} No. {m[2]} (Op. {op} No. {m[2]})')
    if m := re.match(r'mendelssohn-(op(\d+)-(\d))$', id):
        # book 何巻目か (0 から)、own 作曲者の題 (ない曲が多い)、nick 英語の通称
        book = SONGS_WITHOUT_WORDS['books'].index(int(m[2]))
        own = SONGS_WITHOUT_WORDS['ownTitles'].get(m[1])
        nick = SONGS_WITHOUT_WORDS['nicknames'][book * 6 + int(m[3]) - 1]
        return (spaced(f'Lieder ohne Worte op. {m[2]} Nr. {m[3]} {key(name, "de")}', own and f'„{own}“'), f'Songs Without Words, Op. {m[2]} No. {m[3]} {key(name, "en")} “{nick}”')
    if m := re.match(r'chopin-waltz-(\d+)', id):
        # own は「Grande valse」などの元の題。なければ、ただの「ワルツ」にする
        waltz = WALTZES[int(m[1]) - 1]
        op, own, nick = waltz['opus'], waltz.get('title'), waltz.get('nickname')
        return (join(f'{own or "Valse"} {key(name, "fr")}', op), spaced(join(f'{own or "Waltz"} {key(name, "en")}', fr_to_en(op)), nick and f'“{nick}”'))
    if m := re.match(r'chopin-op(\d+)-(\d+)', id):
        n = int(m[2]); nick = ETUDES.get(f'op{m[1]}-{n}')
        return (f'Étude {key(name, "fr")}, op. {m[1]} n° {n}', spaced(f'Étude {key(name, "en")}, Op. {m[1]} No. {n}', nick and f'“{nick}”'))
    if m := re.match(r'chopin-3ne-(\d)', id):
        return (f'Trois nouvelles études : n° {m[1]} {key(name, "fr")}', f'Three New Études: No. {m[1]} {key(name, "en")}')
    # 曲集: 「前半の題 + その番号の曲の題」。null の曲は None が返る
    for k, cycle in CYCLES.items():
        if (m := re.match(re.escape(k) + r'(\d+)$', id)):
            piece = cycle['pieces'][int(m[1]) - 1]
            return piece and tuple((head.replace('{n}', m[1].lstrip('0')) + t).strip() for head, t in zip((cycle['original'], cycle['english']), piece))
    # 楽章に分かれた作品: 作品の題の後ろに、曲名から読んだ楽章の番号を付ける
    for lang, works in SERIES:
        for k, (a, b) in works.items():
            # 楽章をつないだ曲の id は、楽章ごとの id の「-」より前 (beethoven-vc など)
            if (id + '-').startswith(k):
                # 「第九」の第 4 楽章は、表の題にもう楽章が入っている
                n = None if ', 4. Satz' in a else after(name, '楽章')
                return (join(a, n and movement(n, lang)), join(b, n and movement(n, 'en')))
    return None

if __name__ == '__main__':
    songs, missing = {}, []
    for e in json.load(open('songs/index.json', encoding='utf8')):
        if e['composer'] == 'オリジナル・テスト': continue
        t = title(e['file'][:-4], e['name'])
        if not t or not all(t) or e['composer'] not in COMPOSERS: missing.append(e['file'] + ' ' + e['name']); continue
        songs[e['name']] = t
    songs.update(TITLES['builtin'])
    if missing: raise SystemExit('題名を決められない曲:\n' + '\n'.join(missing))
    # 1 曲 1 行にして、直したときに差が見やすいようにする
    line = lambda d: ',\n'.join(json.dumps(k, ensure_ascii=False) + ':' + json.dumps(list(v), ensure_ascii=False, separators=(',', ':')) for k, v in d.items())
    open('songs/titles.json', 'w', encoding='utf8').write('{"composers":{\n' + line(COMPOSERS) + '\n},"songs":{\n' + line(songs) + '\n}}\n')
    print(len(songs), '曲')
