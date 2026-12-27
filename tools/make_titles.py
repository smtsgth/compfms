#!/usr/bin/env python3
"""クラシック曲の題名と作曲者名の、原題 (原名) と英語表記の表 songs/titles.json を作る。
楽譜の PDF / TeX 出力で「題名」「作曲者」の表記を選ぶときに使う (読み込むのは src/App.purs の namesOf)。

使い方: python3 tools/make_titles.py   (リポジトリのルートで。クラシック曲を足したら、題名を書き足して実行し直す)
        題名を決められない曲が残ると、その一覧を出して失敗する (オリジナル曲は表に入れない)。

出力の形: { "composers": { 日本語の作曲者名: [原名, 英語] }, "songs": { 曲名: [原題, 英語] } }
原題は、作曲者が付けた題・初版の題を、その言葉の書き方で書く (ドイツ語・フランス語・イタリア語・ロシア語など)。
後の人が付けた通称 (無言歌集の「甘い思い出」など) は、原題には入れず、英語の題にだけ書く。
カンタータなどのドイツ語のコラールは、英語圏の楽譜でもドイツ語の題で呼ぶので、英語の題でもドイツ語のまま引用する。"""
import json, re

COMPOSERS = {
    'バッハ': ('Johann Sebastian Bach', 'Johann Sebastian Bach'), 'ベートーヴェン': ('Ludwig van Beethoven', 'Ludwig van Beethoven'),
    'モーツァルト': ('Wolfgang Amadeus Mozart', 'Wolfgang Amadeus Mozart'), 'ハイドン': ('Joseph Haydn', 'Joseph Haydn'),
    'シューベルト': ('Franz Schubert', 'Franz Schubert'), 'ヴェルディ': ('Giuseppe Verdi', 'Giuseppe Verdi'), 'ジョプリン': ('Scott Joplin', 'Scott Joplin'),
    'ウェーバー': ('Carl Maria von Weber', 'Carl Maria von Weber'), 'シューマン': ('Robert Schumann', 'Robert Schumann'),
    'クララ・シューマン': ('Clara Schumann', 'Clara Schumann'), 'ヘンデル': ('Georg Friedrich Händel', 'George Frideric Handel'),
    'ショパン': ('Frédéric Chopin', 'Frédéric Chopin'), 'ブラームス': ('Johannes Brahms', 'Johannes Brahms'), 'ドビュッシー': ('Claude Debussy', 'Claude Debussy'),
    'サティ': ('Erik Satie', 'Erik Satie'), 'ムソルグスキー': ('Модест Мусоргский', 'Modest Mussorgsky'), 'J. シュトラウス II': ('Johann Strauss (Sohn)', 'Johann Strauss II'),
    'J. シュトラウス I': ('Johann Strauss (Vater)', 'Johann Strauss I'), 'ボッケリーニ': ('Luigi Boccherini', 'Luigi Boccherini'),
    'オッフェンバック': ('Jacques Offenbach', 'Jacques Offenbach'), 'メンデルスゾーン': ('Felix Mendelssohn Bartholdy', 'Felix Mendelssohn'),
    'エルガー': ('Edward Elgar', 'Edward Elgar'), 'ワーグナー': ('Richard Wagner', 'Richard Wagner'), 'ロッシーニ': ('Gioachino Rossini', 'Gioachino Rossini'),
    'プッチーニ': ('Giacomo Puccini', 'Giacomo Puccini'), 'ラヴェル': ('Maurice Ravel', 'Maurice Ravel'), 'ガストルディ': ('Giovanni Giacomo Gastoldi', 'Giovanni Giacomo Gastoldi'),
    'シベリウス': ('Jean Sibelius', 'Jean Sibelius'), 'スメタナ': ('Bedřich Smetana', 'Bedřich Smetana'), 'ボロディン': ('Александр Бородин', 'Alexander Borodin'),
    'リムスキー=コルサコフ': ('Николай Римский-Корсаков', 'Nikolai Rimsky-Korsakov'), 'サン=サーンス': ('Camille Saint-Saëns', 'Camille Saint-Saëns'),
    'ビゼー': ('Georges Bizet', 'Georges Bizet'), 'ドヴォルザーク': ('Antonín Dvořák', 'Antonín Dvořák'), 'チャイコフスキー': ('Пётр Ильич Чайковский', 'Pyotr Ilyich Tchaikovsky'),
    'リスト': ('Franz Liszt', 'Franz Liszt'), 'グリーグ': ('Edvard Grieg', 'Edvard Grieg'), 'ヴィヴァルディ': ('Antonio Vivaldi', 'Antonio Vivaldi'),
    '宮城道雄': ('宮城道雄', 'Michio Miyagi'), '民謡・賛美歌': ('', 'Traditional'), 'パッヘルベル': ('Johann Pachelbel', 'Johann Pachelbel'),
    'ペツォールト': ('Christian Petzold', 'Christian Petzold'), 'ピアポント': ('James Lord Pierpont', 'James Lord Pierpont'), 'グルーバー': ('Franz Xaver Gruber', 'Franz Xaver Gruber'),
}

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
    major = mode == '長'
    if lang == 'de':
        k = DE[note]
        if acc == '変': k = {'H': 'B', 'E': 'Es', 'A': 'As'}.get(k, k + 'es')
        if acc == '嬰': k += 'is'
        return k + '-Dur' if major else k.lower() + '-Moll'
    if lang == 'fr':
        return 'en ' + FR[note] + {'変': ' bémol', '嬰': ' dièse', '': ''}[acc] + (' majeur' if major else ' mineur')
    return 'in ' + EN[note] + {'変': '-flat', '嬰': '-sharp', '': ''}[acc] + (' major' if major else ' minor')

def ordinal(n): return f"{n}{'th' if n in (11, 12, 13) else {1: 'st', 2: 'nd', 3: 'rd'}.get(n % 10, 'th')}"
def movement(n, lang):
    """楽章の番号 (de: 1. Satz、fr: 1er mouvement、en: 1st movement)"""
    return {'de': f'{n}. Satz', 'fr': f"{n}{'er' if n == 1 else 'e'} mouvement", 'en': f'{ordinal(n)} movement'}[lang]
def join(*xs): return ', '.join(x for x in xs if x)
def spaced(*xs): return ' '.join(x for x in xs if x)
def after(text, word):
    """「第 3 楽章」のような番号を取り出す (word は「楽章」など)"""
    m = re.search(r'第\s*(\d+)\s*' + word, text)
    return int(m.group(1)) if m else None

# ---- バッハ
# 4 声のコラール (BWV 250–438) の題 (英語版 Wikipedia の List of chorale harmonisations by Johann Sebastian Bach などによる)
CHORALES = json.loads(r'''{
    "250": "Was Gott tut, das ist wohlgetan", "251": "Sei Lob und Ehr dem höchsten Gut", "252": "Nun danket alle Gott", "253": "Ach bleib bei uns, Herr Jesu Christ",
    "254": "Ach Gott, erhör mein Seufzen", "255": "Ach Gott und Herr", "256": "Ach lieben Christen, seid getrost", "257": "Wär Gott nicht mit uns diese Zeit",
    "258": "Wo Gott der Herr nicht bei uns hält", "259": "Ach, was soll ich Sünder machen", "260": "Allein Gott in der Höh sei Ehr", "261": "Allein zu dir, Herr Jesu Christ",
    "262": "Alle Menschen müssen sterben", "263": "Alles ist an Gottes Segen", "264": "Als der gütige Gott", "265": "Als Jesus Christus in der Nacht",
    "266": "Als vierzig Tag nach Ostern warn", "267": "An Wasserflüssen Babylon", "268": "Auf, auf, mein Herz, und du, mein ganzer Sinn", "269": "Aus meines Herzens Grunde",
    "270": "Befiehl du deine Wege", "271": "Befiehl du deine Wege", "272": "Befiehl du deine Wege", "273": "Christ, der du bist der helle Tag",
    "274": "Christe, der du bist Tag und Licht", "275": "Christe, du Beistand deiner Kreuzgemeine", "276": "Christ ist erstanden", "277": "Christ lag in Todesbanden",
    "278": "Christ lag in Todesbanden", "279": "Christ lag in Todesbanden", "280": "Christ unser Herr zum Jordan kam", "281": "Christus, der ist mein Leben",
    "282": "Christus, der ist mein Leben", "283": "Christus, der uns selig macht", "284": "Christus ist erstanden, hat überwunden", "285": "Da der Herr Christ zu Tische saß",
    "286": "Danket dem Herren, denn er ist sehr freundlich", "287": "Dank sei Gott in der Höhe", "288": "Das alte Jahr vergangen ist", "289": "Das alte Jahr vergangen ist",
    "290": "Das walt Gott Vater und Gott Sohn", "291": "Das walt mein Gott", "292": "Den Vater dort oben", "293": "Der du bist drei in Einigkeit",
    "294": "Der Tag, der ist so freudenreich", "295": "Des Heilgen Geistes reiche Gnad", "296": "Die Nacht ist kommen", "297": "Die Sonn hat sich mit ihrem Glanz",
    "298": "Dies sind die heilgen zehn Gebot", "299": "Dir, dir, Jehova, will ich singen", "300": "Du großer Schmerzensmann", "301": "Du, o schönes Weltgebäude",
    "302": "Ein feste Burg ist unser Gott", "303": "Ein feste Burg ist unser Gott", "304": "Eins ist not, ach Herr, dies Eine", "305": "Erbarm dich mein, o Herre Gott",
    "306": "Erstanden ist der heilge Christ", "307": "Es ist gewißlich an der Zeit", "308": "Es spricht der Unweisen Mund wohl", "309": "Es stehn vor Gottes Throne",
    "310": "Es wird schier der letzte Tag herkommen", "311": "Es woll uns Gott genädig sein", "312": "Es woll uns Gott genädig sein", "313": "Für Freuden lasst uns springen",
    "314": "Gelobet seist du, Jesu Christ", "315": "Gib dich zufrieden und sei stille", "316": "Gott, der du selber bist das Licht", "317": "Gott der Vater wohn uns bei",
    "318": "Gottes Sohn ist kommen", "319": "Gott hat das Evangelium", "320": "Gott lebet noch", "321": "Gottlob, es geht nunmehr zu Ende",
    "322": "Gott sei gelobet und gebenedeiet", "323": "Gott sei uns gnädig und barmherzig", "324": "Meine Seele erhebet den Herren", "325": "Heilig, heilig",
    "326": "Herr Gott, dich loben alle wir", "327": "Vor deinen Thron tret ich hiermit", "328": "Herr Gott, dich loben wir", "329": "Herr, ich denk an jene Zeit",
    "330": "Herr, ich habe mißgehandelt", "331": "Herr, ich habe mißgehandelt", "332": "Herr Jesu Christ, dich zu uns wend", "333": "Herr Jesu Christ, du hast bereit't",
    "334": "Herr Jesu Christ, du höchstes Gut", "335": "Herr Jesu Christ, meins Lebens Licht", "336": "Herr Jesu Christ, wahr Mensch und Gott", "337": "Herr, nun laß in Friede",
    "338": "Herr, straf mich nicht in deinem Zorn", "339": "Herr, wie du willt, so schicks mit mir", "340": "Herzlich lieb hab ich dich, o Herr", "341": "Heut ist, o Mensch, ein großer Trauertag",
    "342": "Heut triumphieret Gottes Sohn", "343": "Hilf, Gott, lass mirs gelingen", "344": "Hilf, Herr Jesu, laß gelingen", "345": "Ich bin ja, Herr, in deiner Macht",
    "346": "Ich dank dir, Gott, für all Wohltat", "347": "Ich dank dir, lieber Herre", "348": "Ich dank dir, lieber Herre", "349": "Ich dank dir schon durch deinen Sohn",
    "350": "Ich danke dir, o Gott, in deinem Throne", "351": "Ich hab mein Sach Gott heimgestellt", "352": "Jesu, der du meine Seele", "353": "Jesu, der du meine Seele",
    "354": "Jesu, der du meine Seele", "355": "Jesu, der du selbsten wohl", "356": "Jesu, du mein liebstes Leben", "357": "Jesu, Jesu, du bist mein",
    "358": "Jesu, meine Freude", "359": "Jesu meiner Seelen Wonne", "360": "Jesu, meiner Seelen Wonne", "361": "Jesu, meines Herzens Freud",
    "362": "Jesu, nun sei gepreiset", "363": "Jesus Christus, unser Heiland, der von uns den Gotteszorn wandt", "364": "Jesus Christus, unser Heiland, der den Tod überwand", "365": "Jesus, meine Zuversicht",
    "366": "Ihr Gestirn, ihr hohlen Lüfte", "367": "In allen meinen Taten", "368": "In dulci jubilo", "369": "Keinen hat Gott verlassen",
    "370": "Komm, Gott Schöpfer, Heiliger Geist", "371": "Kyrie, Gott Vater in Ewigkeit", "372": "Lass, o Herr, dein Ohr sich neigen", "373": "Liebster Jesu, wir sind hier",
    "374": "Lobet den Herren, denn er ist sehr freundlich", "375": "Lobt Gott, ihr Christen, allzugleich", "376": "Lobt Gott, ihr Christen, allzugleich", "377": "Machs mit mir, Gott, nach deiner Güt",
    "378": "Mein Augen schließ ich jetzt", "379": "Meinen Jesum lass ich nicht, Jesus wird mich auch nicht lassen", "380": "Meinen Jesum lass ich nicht, weil er sich für mich gegeben", "381": "Meines Lebens letzte Zeit",
    "382": "Mit Fried und Freud ich fahr dahin", "383": "Mitten wir im Leben sind", "384": "Nicht so traurig, nicht so sehr", "385": "Nun bitten wir den Heiligen Geist",
    "386": "Nun danket alle Gott", "387": "Nun freut euch, Gottes Kinder all", "388": "Nun freut euch, lieben Christen g'mein", "389": "Nun lob, mein Seel, den Herren",
    "390": "Nun lob, mein Seel, den Herren", "391": "Nun preiset alle Gottes Barmherzigkeit", "392": "Nun ruhen alle Wälder", "393": "O Welt, sieh hier dein Leben",
    "394": "O Welt, sieh hier dein Leben", "395": "O Welt, sieh hier dein Leben", "396": "Nun sich der Tag geendet hat", "397": "O Ewigkeit, du Donnerwort",
    "398": "O Gott, du frommer Gott", "399": "O Gott, du frommer Gott", "400": "O Herzensangst, o Bangigkeit", "401": "O Lamm Gottes, unschuldig",
    "402": "O Mensch, bewein dein Sünde groß", "403": "O Mensch, schau Jesum Christum an", "404": "O Traurigkeit, o Herzeleid", "405": "O wie selig seid ihr doch, ihr Frommen",
    "406": "O wie selig seid ihr doch, ihr Frommen", "407": "O wir armen Sünder", "408": "Schaut, ihr Sünder", "409": "Seelenbräutigam",
    "410": "Sei gegrüßet, Jesu gütig", "411": "Singt dem Herrn ein neues Lied", "412": "So gibst du nun, mein Jesu, gute Nacht", "413": "Sollt ich meinem Gott nicht singen",
    "414": "Uns ist ein Kindlein heut geborn", "415": "Valet will ich dir geben", "416": "Vater unser im Himmelreich", "417": "Von Gott will ich nicht lassen",
    "418": "Von Gott will ich nicht lassen", "419": "Von Gott will ich nicht lassen", "420": "Warum betrübst du dich, mein Herz", "421": "Warum betrübst du dich, mein Herz",
    "422": "Warum sollt ich mich denn grämen", "423": "Was betrübst du dich, mein Herze", "424": "Was bist du doch, o Seele, so betrübet", "425": "Was willst du dich, o meine Seele, kränken",
    "426": "Weltlich Ehr und zeitlich Gut", "427": "Wenn ich in Angst und Not", "428": "Wenn mein Stündlein vorhanden ist", "429": "Wenn mein Stündlein vorhanden ist",
    "430": "Wenn mein Stündlein vorhanden ist", "431": "Wenn wir in höchsten Nöten sein", "432": "Wenn wir in höchsten Nöten sein", "433": "Wer Gott vertraut, hat wohl gebaut",
    "434": "Wer nur den lieben Gott läßt walten", "435": "Wie bist du, Seele, in mir so gar betrübt", "436": "Wie schön leuchtet der Morgenstern", "437": "Wir glauben all an einen Gott, Schöpfer Himmels und der Erden",
    "438": "Wo Gott zum Haus nicht gibt sein Gunst"
}''')
WTC_KEYS = 'ハ長 ハ短 嬰ハ長 嬰ハ短 ニ長 ニ短 変ホ長 変ホ短 ホ長 ホ短 ヘ長 ヘ短 嬰ヘ長 嬰ヘ短 ト長 ト短 変イ長 嬰ト短 イ長 イ短 変ロ長 変ロ短 ロ長 ロ短'.split()
INVENTION_KEYS = 'ハ長 ハ短 ニ長 ニ短 変ホ長 ホ長 ホ短 ヘ長 ヘ短 ト長 ト短 イ長 イ短 変ロ長 ロ短'.split()

def bach(id, name):
    if m := re.match(r'bach-bwv(\d+)(-pan)?$', id):
        n = int(m[1])
        if n < 500: return (f'{CHORALES[str(n)]}, BWV {n}', f'Chorale “{CHORALES[str(n)]}”, BWV {n}')
        i, word = (n - 771, 'Inventio') if n <= 786 else (n - 786, 'Sinfonia')
        k = INVENTION_KEYS[i - 1] + '調'
        return (f'{word} {i} {key(k, "de")}, BWV {n}', f'{"Invention" if n <= 786 else "Sinfonia"} No. {i} {key(k, "en")}, BWV {n}')
    if m := re.match(r'bach-wtc(\d)-(\d+)-(prelude|fugue)', id):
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

# ---- 楽章に分かれた作品。(id の先頭, 原題, 英語の題)。曲名に「第 n 楽章」があれば、後ろに「1. Satz」などを付ける
SERIES = [
    ('beethoven-opus18no1', 'Streichquartett Nr. 1 F-Dur op. 18 Nr. 1', 'String Quartet No. 1 in F major, Op. 18 No. 1'),
    ('beethoven-opus59no1', 'Streichquartett Nr. 7 F-Dur op. 59 Nr. 1', 'String Quartet No. 7 in F major, Op. 59 No. 1'),
    ('beethoven-opus59no2', 'Streichquartett Nr. 8 e-Moll op. 59 Nr. 2', 'String Quartet No. 8 in E minor, Op. 59 No. 2'),
    ('beethoven-opus59no3', 'Streichquartett Nr. 9 C-Dur op. 59 Nr. 3', 'String Quartet No. 9 in C major, Op. 59 No. 3'),
    ('beethoven-opus74', 'Streichquartett Nr. 10 Es-Dur op. 74', 'String Quartet No. 10 in E-flat major, Op. 74 “Harp”'),
    ('beethoven-opus133', 'Große Fuge B-Dur op. 133', 'Grosse Fuge in B-flat major, Op. 133'),
    ('haydn-opus1no1', 'Streichquartett B-Dur op. 1 Nr. 1', 'String Quartet in B-flat major, Op. 1 No. 1'),
    ('haydn-opus74no1', 'Streichquartett C-Dur op. 74 Nr. 1', 'String Quartet in C major, Op. 74 No. 1'),
    ('mozart-k155', 'Streichquartett Nr. 2 D-Dur KV 155', 'String Quartet No. 2 in D major, K. 155'),
    ('mozart-k156', 'Streichquartett Nr. 3 G-Dur KV 156', 'String Quartet No. 3 in G major, K. 156'),
    ('mozart-k458', 'Streichquartett Nr. 17 B-Dur KV 458', 'String Quartet No. 17 in B-flat major, K. 458 “The Hunt”'),
    ('mozart-k80-', 'Streichquartett Nr. 1 G-Dur KV 80', 'String Quartet No. 1 in G major, K. 80'),
    ('mozart-k545-m', 'Klaviersonate Nr. 15 C-Dur KV 545', 'Piano Sonata No. 15 in C major, K. 545'),
    ('mozart-k525', 'Eine kleine Nachtmusik (Serenade G-Dur) KV 525', 'Eine kleine Nachtmusik (Serenade in G major), K. 525'),
    ('mozart-sym25', 'Sinfonie Nr. 25 g-Moll KV 183', 'Symphony No. 25 in G minor, K. 183'),
    ('mozart-k488', 'Klavierkonzert Nr. 23 A-Dur KV 488', 'Piano Concerto No. 23 in A major, K. 488'),
    ('mozart-k622', 'Klarinettenkonzert A-Dur KV 622', 'Clarinet Concerto in A major, K. 622'),
    ('mozart-k299', 'Konzert für Flöte und Harfe C-Dur KV 299', 'Concerto for Flute and Harp in C major, K. 299'),
    ('mozart-k581', 'Klarinettenquintett A-Dur KV 581', 'Clarinet Quintet in A major, K. 581'),
    ('beethoven-sym9-4', 'Sinfonie Nr. 9 d-Moll op. 125, 4. Satz: Ode „An die Freude“', 'Symphony No. 9 in D minor, Op. 125 “Choral”, 4th movement: Ode to Joy'),
    ('beethoven-sym9', 'Sinfonie Nr. 9 d-Moll op. 125', 'Symphony No. 9 in D minor, Op. 125 “Choral”'),
    ('beethoven-sym3', 'Sinfonie Nr. 3 Es-Dur op. 55 „Sinfonia eroica“', 'Symphony No. 3 in E-flat major, Op. 55 “Eroica”'),
    ('beethoven-sym5', 'Sinfonie Nr. 5 c-Moll op. 67', 'Symphony No. 5 in C minor, Op. 67'),
    ('beethoven-sym7', 'Sinfonie Nr. 7 A-Dur op. 92', 'Symphony No. 7 in A major, Op. 92'),
    ('beethoven-vs9', 'Violinsonate Nr. 9 A-Dur op. 47 „Kreutzer-Sonate“', 'Violin Sonata No. 9 in A major, Op. 47 “Kreutzer”'),
    ('beethoven-cs3', 'Cellosonate Nr. 3 A-Dur op. 69', 'Cello Sonata No. 3 in A major, Op. 69'),
    ('beethoven-vc-', 'Violinkonzert D-Dur op. 61', 'Violin Concerto in D major, Op. 61'),
    ('beethoven-pc3', 'Klavierkonzert Nr. 3 c-Moll op. 37', 'Piano Concerto No. 3 in C minor, Op. 37'),
    ('beethoven-ps08', 'Grande Sonate pathétique c-Moll op. 13', 'Piano Sonata No. 8 in C minor, Op. 13 “Pathétique”'),
    ('beethoven-ps14', 'Sonata quasi una Fantasia cis-Moll op. 27 Nr. 2', 'Piano Sonata No. 14 in C-sharp minor, Op. 27 No. 2 “Moonlight”'),
    ('beethoven-ps17', 'Klaviersonate Nr. 17 d-Moll op. 31 Nr. 2', 'Piano Sonata No. 17 in D minor, Op. 31 No. 2 “Tempest”'),
    ('beethoven-ps18', 'Klaviersonate Nr. 18 Es-Dur op. 31 Nr. 3', 'Piano Sonata No. 18 in E-flat major, Op. 31 No. 3 “The Hunt”'),
    ('beethoven-ps20', 'Klaviersonate Nr. 20 G-Dur op. 49 Nr. 2', 'Piano Sonata No. 20 in G major, Op. 49 No. 2'),
    ('beethoven-ps21', 'Klaviersonate Nr. 21 C-Dur op. 53', 'Piano Sonata No. 21 in C major, Op. 53 “Waldstein”'),
    ('beethoven-ps23', 'Klaviersonate Nr. 23 f-Moll op. 57', 'Piano Sonata No. 23 in F minor, Op. 57 “Appassionata”'),
    ('beethoven-ps24', 'Klaviersonate Nr. 24 Fis-Dur op. 78', 'Piano Sonata No. 24 in F-sharp major, Op. 78 “À Thérèse”'),
    ('beethoven-ps26', 'Klaviersonate Nr. 26 Es-Dur op. 81a „Das Lebewohl“', 'Piano Sonata No. 26 in E-flat major, Op. 81a “Les Adieux”'),
    ('beethoven-ps30', 'Klaviersonate Nr. 30 E-Dur op. 109', 'Piano Sonata No. 30 in E major, Op. 109'),
    ('beethoven-ps31', 'Klaviersonate Nr. 31 As-Dur op. 110', 'Piano Sonata No. 31 in A-flat major, Op. 110'),
    ('beethoven-ps32', 'Klaviersonate Nr. 32 c-Moll op. 111', 'Piano Sonata No. 32 in C minor, Op. 111'),
    ('schubert-d664', 'Klaviersonate Nr. 13 A-Dur D 664', 'Piano Sonata No. 13 in A major, D 664'),
    ('schubert-unfinished', 'Sinfonie h-Moll D 759 „Unvollendete“', 'Symphony in B minor, D 759 “Unfinished”'),
    ('schumann-pc-', 'Klavierkonzert a-Moll op. 54', 'Piano Concerto in A minor, Op. 54'),
    ('mendelssohn-pc1', 'Klavierkonzert Nr. 1 g-Moll op. 25', 'Piano Concerto No. 1 in G minor, Op. 25'),
    ('mendelssohn-v', 'Violinkonzert e-Moll op. 64', 'Violin Concerto in E minor, Op. 64'),
    ('mendelssohn-octet', 'Streichoktett Es-Dur op. 20', 'String Octet in E-flat major, Op. 20'),
]
SERIES_FR = [
    ('ravel-pc', 'Concerto pour piano en sol majeur, M. 83', 'Piano Concerto in G major, M. 83'),
]

# ---- 曲ごとの題 (id: 原題 | 英語)
ONE = '''
schubert-lindenbaum: Winterreise, D 911: 5. Der Lindenbaum | Winter Journey, D 911: No. 5 The Linden Tree
verdi-donna: Rigoletto: La donna è mobile | Rigoletto: La donna è mobile (Woman Is Fickle)
joplin-maple: Maple Leaf Rag | Maple Leaf Rag
weber-concertino: Concertino für Klarinette Es-Dur op. 26 | Clarinet Concertino in E-flat major, Op. 26
schumann-dichterliebe2: Dichterliebe op. 48: 2. Aus meinen Tränen sprießen | Dichterliebe (A Poet's Love), Op. 48: No. 2 From My Tears Spring
schumann-op48no2: Dichterliebe op. 48: 2. Aus meinen Tränen sprießen | Dichterliebe (A Poet's Love), Op. 48: No. 2 From My Tears Spring
clara-polonaise1: Quatre Polonaises, op. 1 n° 1 | Four Polonaises, Op. 1 No. 1
clara-polonaise2: Quatre Polonaises, op. 1 n° 2 | Four Polonaises, Op. 1 No. 2
clara-polonaise3: Quatre Polonaises, op. 1 n° 3 | Four Polonaises, Op. 1 No. 3
clara-polonaise4: Quatre Polonaises, op. 1 n° 4 | Four Polonaises, Op. 1 No. 4
bach-org-bwv533: Praeludium e-Moll, BWV 533 | Prelude in E minor, BWV 533
bach-org-bwv549prelude: Praeludium c-Moll, BWV 549 | Prelude in C minor, BWV 549
bach-org-toccatafugue: Toccata con Fuga d-Moll, BWV 565 | Toccata and Fugue in D minor, BWV 565
bach-org-bwv-568: Praeludium G-Dur, BWV 568 | Prelude in G major, BWV 568
bach-org-bwv582: Passacaglia c-Moll, BWV 582 | Passacaglia in C minor, BWV 582
bach-org-bwv578: Fuge g-Moll, BWV 578 | Fugue in G minor, BWV 578 “Little”
bach-org-bwv651: Fantasia super „Komm, Heiliger Geist, Herre Gott“, BWV 651 | Fantasia on “Komm, Heiliger Geist, Herre Gott”, BWV 651
handel-org-royal-fireworks: Music for the Royal Fireworks, HWV 351 | Music for the Royal Fireworks, HWV 351
beethoven-op67-piano: Sinfonie Nr. 5 c-Moll op. 67 | Symphony No. 5 in C minor, Op. 67
beethoven-moonlight-1: Sonata quasi una Fantasia cis-Moll op. 27 Nr. 2, 1. Satz | Piano Sonata No. 14 in C-sharp minor, Op. 27 No. 2 “Moonlight”, 1st movement
beethoven-pathetique-2: Grande Sonate pathétique c-Moll op. 13, 2. Satz | Piano Sonata No. 8 in C minor, Op. 13 “Pathétique”, 2nd movement
beethoven-minuet-g: Menuett G-Dur WoO 10 Nr. 2 | Minuet in G major, WoO 10 No. 2
beethoven-fur-elise: Für Elise WoO 59 | Für Elise (For Elise), WoO 59
beethoven-op129: Rondo a capriccio G-Dur op. 129 „Die Wut über den verlorenen Groschen“ | Rondo a capriccio in G major, Op. 129 “Rage over a Lost Penny”
beethoven-woo82: Menuett Es-Dur WoO 82 | Minuet in E-flat major, WoO 82
beethoven-op66: 12 Variationen über „Ein Mädchen oder Weibchen“ op. 66 | 12 Variations on “Ein Mädchen oder Weibchen” from The Magic Flute, Op. 66
beethoven-op40: Romanze Nr. 1 G-Dur op. 40 | Romance No. 1 in G major, Op. 40
beethoven-op50: Romanze Nr. 2 F-Dur op. 50 | Romance No. 2 in F major, Op. 50
beethoven-egmont: Ouvertüre zu „Egmont“ op. 84 | Egmont Overture, Op. 84
beethoven-coriolan: Ouvertüre zu „Coriolan“ op. 62 | Coriolan Overture, Op. 62
beethoven-fidelio: Ouvertüre zu „Fidelio“ op. 72 | Fidelio Overture, Op. 72
mozart-k331-3: Klaviersonate Nr. 11 A-Dur KV 331, 3. Satz: Alla Turca | Piano Sonata No. 11 in A major, K. 331, 3rd movement: Turkish March
mozart-k331-1-tema: Klaviersonate Nr. 11 A-Dur KV 331, 1. Satz: Thema | Piano Sonata No. 11 in A major, K. 331, 1st movement: Theme
mozart-papageno: Die Zauberflöte KV 620: „Der Vogelfänger bin ich ja“ | The Magic Flute, K. 620: “The Birdcatcher, That's Me”
mozart-k397: Fantasie d-Moll KV 397 | Fantasia in D minor, K. 397
mozart-horn3: Hornkonzert Nr. 3 Es-Dur KV 447 | Horn Concerto No. 3 in E-flat major, K. 447
mozart-horn4: Hornkonzert Nr. 4 Es-Dur KV 495 | Horn Concerto No. 4 in E-flat major, K. 495
mozart-k315: Andante für Flöte und Orchester C-Dur KV 315 | Andante for Flute and Orchestra in C major, K. 315
mozart-zauberfloete-ov: Die Zauberflöte KV 620: Ouvertüre | The Magic Flute, K. 620: Overture
mozart-queen-of-night: Die Zauberflöte KV 620: „Der Hölle Rache kocht in meinem Herzen“ | The Magic Flute, K. 620: Queen of the Night Aria “Hell's Vengeance Boils in My Heart”
mozart-bei-maennern: Die Zauberflöte KV 620: „Bei Männern, welche Liebe fühlen“ | The Magic Flute, K. 620: “In Men Who Feel Love”
mozart-canzonetta: Don Giovanni KV 527: „Deh, vieni alla finestra“ | Don Giovanni, K. 527: “O Come to the Window”
mozart-dies-irae: Requiem d-Moll KV 626: Dies irae | Requiem in D minor, K. 626: Dies irae
mozart-ave-verum: Ave verum corpus KV 618 | Ave verum corpus, K. 618
haydn-kaiserhymne: Gott! erhalte Franz den Kaiser, Hob. XXVIa:43 | God Save Emperor Francis, Hob. XXVIa:43
haydn-surprise-2: Sinfonie Nr. 94 G-Dur Hob. I:94, 2. Satz | Symphony No. 94 in G major, Hob. I:94 “Surprise”, 2nd movement
haydn-serenade: Streichquartett F-Dur Hob. III:17: Serenade | String Quartet in F major, Hob. III:17: Serenade
schubert-ave-maria: Ellens Gesang III „Ave Maria“ D 839 | Ave Maria (Ellen's Third Song), D 839
schubert-marche-militaire: Marche militaire n° 1, D 733 (op. 51) | Marche militaire No. 1, D 733 (Op. 51)
schubert-d733-2: Marche militaire n° 2, D 733 (op. 51) | Marche militaire No. 2, D 733 (Op. 51)
schubert-d733-3: Marche militaire n° 3, D 733 (op. 51) | Marche militaire No. 3, D 733 (Op. 51)
schubert-moment-musical-3: Moments musicaux, D 780 (op. 94): n° 3 | Moments musicaux, D 780 (Op. 94): No. 3
schubert-d780-1: Moments musicaux, D 780 (op. 94): n° 1 | Moments musicaux, D 780 (Op. 94): No. 1
schubert-heidenroeslein: Heidenröslein D 257 | Heidenröslein (Little Rose on the Heath), D 257
schubert-serenade: Schwanengesang D 957: 4. Ständchen | Swan Song, D 957: No. 4 Serenade
schubert-d703: Quartettsatz c-Moll D 703 | Quartettsatz (Quartet Movement) in C minor, D 703
schubert-d760: Fantasie C-Dur D 760 (op. 15) „Wandererfantasie“ | Fantasy in C major, D 760 (Op. 15) “Wanderer Fantasy”
schubert-d817: Ungarische Melodie h-Moll D 817 | Hungarian Melody in B minor, D 817
schubert-erlkoenig: Erlkönig D 328 (op. 1) | Erlkönig (The Erlking), D 328 (Op. 1)
schubert-forelle: Die Forelle D 550 (op. 32) | Die Forelle (The Trout), D 550 (Op. 32)
schubert-gretchen: Gretchen am Spinnrade D 118 (op. 2) | Gretchen at the Spinning Wheel, D 118 (Op. 2)
schubert-wiegenlied: Wiegenlied D 498 (op. 98 Nr. 2) | Cradle Song, D 498 (Op. 98 No. 2)
schubert-an-die-musik: An die Musik D 547 (op. 88 Nr. 4) | To Music, D 547 (Op. 88 No. 4)
schubert-tod-maedchen: Der Tod und das Mädchen D 531 (op. 7 Nr. 3) | Death and the Maiden, D 531 (Op. 7 No. 3)
schubert-fruehlingsglaube: Frühlingsglaube D 686 (op. 20 Nr. 2) | Faith in Spring, D 686 (Op. 20 No. 2)
schubert-musensohn: Der Musensohn D 764 (op. 92 Nr. 1) | The Son of the Muses, D 764 (Op. 92 No. 1)
schubert-auf-dem-wasser: Auf dem Wasser zu singen D 774 (op. 72) | To Be Sung on the Water, D 774 (Op. 72)
schubert-du-bist-die-ruh: Du bist die Ruh D 776 (op. 59 Nr. 3) | You Are Peace, D 776 (Op. 59 No. 3)
schubert-nacht-und-traeume: Nacht und Träume D 827 (op. 43 Nr. 2) | Night and Dreams, D 827 (Op. 43 No. 2)
schubert-im-fruehling: Im Frühling D 882 | In Spring, D 882
schubert-sylvia: An Sylvia D 891 (op. 106 Nr. 4) | To Sylvia, D 891 (Op. 106 No. 4)
schubert-hirt: Der Hirt auf dem Felsen D 965 (op. 129) | The Shepherd on the Rock, D 965 (Op. 129)
schumann-traumerei: Kinderszenen op. 15: 7. Träumerei | Scenes from Childhood, Op. 15: No. 7 Träumerei (Dreaming)
schumann-fremde-laender: Kinderszenen op. 15: 1. Von fremden Ländern und Menschen | Scenes from Childhood, Op. 15: No. 1 Of Foreign Lands and Peoples
schumann-op68-10: Album für die Jugend op. 68: 10. Fröhlicher Landmann, von der Arbeit zurückkehrend | Album for the Young, Op. 68: No. 10 The Happy Farmer, Returning from Work
schumann-op18: Arabeske C-Dur op. 18 | Arabeske in C major, Op. 18
schumann-op7: Toccata C-Dur op. 7 | Toccata in C major, Op. 7
schumann-op28-2: Romanze Fis-Dur op. 28 Nr. 2 | Romance in F-sharp major, Op. 28 No. 2
schumann-widmung: Myrthen op. 25: 1. Widmung | Myrtles, Op. 25: No. 1 Dedication
schumann-freisinn: Myrthen op. 25: 2. Freisinn | Myrtles, Op. 25: No. 2 Free Spirit
schumann-blume: Myrthen op. 25: 24. Du bist wie eine Blume | Myrtles, Op. 25: No. 24 You Are Like a Flower
schumann-grolle-nicht: Dichterliebe op. 48: 7. Ich grolle nicht | Dichterliebe (A Poet's Love), Op. 48: No. 7 I Bear No Grudge
schumann-op39-1: Liederkreis op. 39: 1. In der Fremde | Liederkreis, Op. 39: No. 1 In a Foreign Land
schumann-op39-5: Liederkreis op. 39: 5. Mondnacht | Liederkreis, Op. 39: No. 5 Moonlit Night
schumann-op39-12: Liederkreis op. 39: 12. Frühlingsnacht | Liederkreis, Op. 39: No. 12 Spring Night
chopin-valse-op64-1: Valse en ré bémol majeur, op. 64 n° 1 | Waltz in D-flat major, Op. 64 No. 1 “Minute Waltz”
chopin-nocturne-op9-2: Nocturne en mi bémol majeur, op. 9 n° 2 | Nocturne in E-flat major, Op. 9 No. 2
chopin-fantaisie-impromptu: Fantaisie-Impromptu en ut dièse mineur, op. posth. 66 | Fantaisie-Impromptu in C-sharp minor, Op. posth. 66
chopin-prelude-15: Prélude en ré bémol majeur, op. 28 n° 15 | Prelude in D-flat major, Op. 28 No. 15 “Raindrop”
chopin-prelude-7: Prélude en la majeur, op. 28 n° 7 | Prelude in A major, Op. 28 No. 7
chopin-etude-10-3: Étude en mi majeur, op. 10 n° 3 | Étude in E major, Op. 10 No. 3 “Tristesse”
chopin-funeral-march: Sonate pour piano n° 2 en si bémol mineur, op. 35, 3e mouvement : Marche funèbre | Piano Sonata No. 2 in B-flat minor, Op. 35, 3rd movement: Funeral March
brahms-lullaby: Wiegenlied op. 49 Nr. 4 | Lullaby (Cradle Song), Op. 49 No. 4
brahms-waltz-15: Walzer op. 39 Nr. 15 | Waltz, Op. 39 No. 15
brahms-hungarian-5: Ungarischer Tanz Nr. 5 WoO 1 | Hungarian Dance No. 5, WoO 1
brahms-sym1: Sinfonie Nr. 1 c-Moll op. 68 | Symphony No. 1 in C minor, Op. 68
brahms-sym3-3: Sinfonie Nr. 3 F-Dur op. 90, 3. Satz | Symphony No. 3 in F major, Op. 90, 3rd movement
debussy-clair-de-lune: Suite bergamasque, L. 75 : III. Clair de lune | Suite bergamasque, L. 75: III. Clair de lune (Moonlight)
debussy-arabesque-1: Première Arabesque, L. 66 | Arabesque No. 1, L. 66
debussy-arabesque-2: Deuxième Arabesque, L. 66 | Arabesque No. 2, L. 66
debussy-fille: La fille aux cheveux de lin, L. 117 | The Girl with the Flaxen Hair, L. 117
debussy-reverie: Rêverie, L. 68 | Rêverie (Dream), L. 68
debussy-isle-joyeuse: L'isle joyeuse, L. 106 | L'isle joyeuse (The Joyful Island), L. 106
debussy-danse: Danse (Tarentelle styrienne), L. 69 | Danse (Styrian Tarantella), L. 69
debussy-ballade: Ballade, L. 70 | Ballade, L. 70
debussy-valse-romantique: Valse romantique, L. 71 | Romantic Waltz, L. 71
debussy-nocturne: Nocturne, L. 82 | Nocturne, L. 82
debussy-masques: Masques, L. 105 | Masques (Masks), L. 105
debussy-petit-negre: The Little Nigar (Le petit nègre), L. 114 | The Little Nigar (Le petit nègre), L. 114
debussy-hommage-haydn: Hommage à Haydn, L. 115 | Homage to Haydn, L. 115
debussy-plus-que-lente: La plus que lente, L. 121 | La plus que lente (The More than Slow), L. 121
debussy-cahier: D'un cahier d'esquisses, L. 99 | From a Sketchbook, L. 99
satie-gymnopedie-1: Première Gymnopédie | Gymnopédie No. 1
satie-gnossienne-1: Première Gnossienne | Gnossienne No. 1
mussorgsky-bald-mountain: Ночь на лысой горе | Night on Bald Mountain
mussorgsky-promenade: Картинки с выставки: Прогулка | Pictures at an Exhibition: Promenade
verdi-traviata-brindisi: La traviata: Libiamo ne' lieti calici (Brindisi) | La traviata: Drinking Song
verdi-triumphal: Aida: Marcia trionfale | Aida: Triumphal March
strauss-blue-danube: An der schönen blauen Donau op. 314 | The Blue Danube, Op. 314
bach-air-g-string: Orchestersuite Nr. 3 D-Dur, BWV 1068: Air | Orchestral Suite No. 3 in D major, BWV 1068: Air (Air on the G String)
bach-badinerie: Orchestersuite Nr. 2 h-Moll, BWV 1067: Badinerie | Orchestral Suite No. 2 in B minor, BWV 1067: Badinerie
bach-cello-prelude: Suite Nr. 1 G-Dur für Violoncello solo, BWV 1007: Prélude | Cello Suite No. 1 in G major, BWV 1007: Prelude
bach-jesu-joy: Herz und Mund und Tat und Leben, BWV 147: „Jesus bleibet meine Freude“ | Cantata BWV 147: “Jesu, Joy of Man's Desiring”
boccherini-minuet: Quintetto per archi in mi maggiore, op. 11 n. 5, G 275: Minuetto | String Quintet in E major, Op. 11 No. 5, G 275: Minuet
offenbach-barcarolle: Les contes d'Hoffmann : Barcarolle | The Tales of Hoffmann: Barcarolle
offenbach-orphee: Orphée aux enfers : Ouverture | Orpheus in the Underworld: Overture
mendelssohn-spring-song: Lieder ohne Worte op. 62 Nr. 6 „Frühlingslied“ | Songs Without Words, Op. 62 No. 6 “Spring Song”
mendelssohn-op16-2: Scherzo e-Moll op. 16 Nr. 2 | Scherzo in E minor, Op. 16 No. 2
strauss-radetzky: Radetzky-Marsch op. 228 | Radetzky March, Op. 228
elgar-salut: Salut d'amour, Op. 12 | Salut d'amour (Love's Greeting), Op. 12
elgar-pomp-1: Pomp and Circumstance March No. 1, Op. 39 | Pomp and Circumstance March No. 1, Op. 39
wagner-bridal: Lohengrin: Treulich geführt (Brautchor) | Lohengrin: Bridal Chorus
wagner-valkyrie: Die Walküre: Walkürenritt | Die Walküre: Ride of the Valkyries
rossini-tell: Guillaume Tell : Ouverture | William Tell: Overture
rossini-seville: Il barbiere di Siviglia: Sinfonia | The Barber of Seville: Overture
puccini-nessun-dorma: Turandot: Nessun dorma | Turandot: Nessun dorma (None Shall Sleep)
puccini-o-mio-babbino: Gianni Schicchi: O mio babbino caro | Gianni Schicchi: O mio babbino caro (Oh My Dear Papa)
ravel-pavane: Pavane pour une infante défunte, M. 19 | Pavane for a Dead Princess, M. 19
ravel-bolero: Boléro, M. 81 | Boléro, M. 81
gastoldi-lo-spensierato: Lo spensierato | The Carefree One
sibelius-finlandia: Finlandia, op. 26 | Finlandia, Op. 26
smetana-moldau: Má vlast: Vltava | My Homeland: The Moldau
borodin-polovtsian: Князь Игорь: Половецкие пляски | Prince Igor: Polovtsian Dances
rimsky-bumblebee: Сказка о царе Салтане: Полёт шмеля | The Tale of Tsar Saltan: Flight of the Bumblebee
rimsky-scheherazade: Шехеразада, соч. 35 | Scheherazade, Op. 35
saint-saens-swan: Le carnaval des animaux : Le cygne | The Carnival of the Animals: The Swan
saint-saens-macabre: Danse macabre, op. 40 | Danse macabre, Op. 40
bizet-habanera: Carmen : L'amour est un oiseau rebelle (Habanera) | Carmen: Habanera
bizet-toreador: Carmen : Votre toast, je peux vous le rendre (Chanson du toréador) | Carmen: Toreador Song
bizet-arlesienne-minuet: L'Arlésienne : Menuet | L'Arlésienne: Minuet
dvorak-humoresque: Humoreska Ges dur, op. 101 č. 7 | Humoresque in G-flat major, Op. 101 No. 7
dvorak-sym9-1: Symfonie č. 9 e moll „Z nového světa“, op. 95, 1. věta | Symphony No. 9 in E minor, Op. 95 “From the New World”, 1st movement
dvorak-largo: Symfonie č. 9 e moll „Z nového světa“, op. 95, 2. věta: Largo | Symphony No. 9 in E minor, Op. 95 “From the New World”, 2nd movement: Largo
dvorak-sym9-3: Symfonie č. 9 e moll „Z nového světa“, op. 95, 3. věta | Symphony No. 9 in E minor, Op. 95 “From the New World”, 3rd movement
dvorak-sym9-4: Symfonie č. 9 e moll „Z nového světa“, op. 95, 4. věta | Symphony No. 9 in E minor, Op. 95 “From the New World”, 4th movement
tchaikovsky-swanlake-2-10: Лебединое озеро, соч. 20: № 10. Сцена | Swan Lake, Op. 20: No. 10 Scene
tchaikovsky-waltz-flowers: Щелкунчик, соч. 71: Вальс цветов | The Nutcracker, Op. 71: Waltz of the Flowers
tchaikovsky-sugarplum: Щелкунчик, соч. 71: Танец феи Драже | The Nutcracker, Op. 71: Dance of the Sugar Plum Fairy
tchaikovsky-piano-concerto-1: Концерт для фортепиано с оркестром № 1, соч. 23 | Piano Concerto No. 1 in B-flat minor, Op. 23
tchaikovsky-trepak: Щелкунчик, соч. 71: Трепак | The Nutcracker, Op. 71: Trepak (Russian Dance)
tchaikovsky-nutcracker-march: Щелкунчик, соч. 71: Марш | The Nutcracker, Op. 71: March
tchaikovsky-sleeping-waltz: Спящая красавица, соч. 66: Вальс | The Sleeping Beauty, Op. 66: Waltz
liszt-liebestraum-3: Liebesträume S. 541: Notturno Nr. 3 | Liebestraum (Dream of Love) No. 3, S. 541
liszt-hungarian-rhapsody-2: Rhapsodie hongroise n° 2, S. 244 | Hungarian Rhapsody No. 2, S. 244
liszt-campanella: Grandes études de Paganini, S. 141 : n° 3 La campanella | Grandes études de Paganini, S. 141: No. 3 La campanella (The Little Bell)
grieg-morning: Peer Gynt-suite nr. 1, op. 46: 1. Morgenstemning | Peer Gynt Suite No. 1, Op. 46: I. Morning Mood
grieg-solveig: Peer Gynt-suite nr. 2, op. 55: 4. Solveigs sang | Peer Gynt Suite No. 2, Op. 55: IV. Solveig's Song
grieg-mountain-king: Peer Gynt-suite nr. 1, op. 46: 4. I Dovregubbens hall | Peer Gynt Suite No. 1, Op. 46: IV. In the Hall of the Mountain King
handel-hallelujah: Messiah, HWV 56: Hallelujah | Messiah, HWV 56: Hallelujah
handel-conquering-hero: Judas Maccabaeus, HWV 63: See, the Conqu'ring Hero Comes | Judas Maccabaeus, HWV 63: See, the Conquering Hero Comes
handel-sarabande: Suite de pièces en ré mineur, HWV 437 : Sarabande | Keyboard Suite in D minor, HWV 437: Sarabande
handel-ombra: Serse, HWV 40: Ombra mai fu | Xerxes, HWV 40: Ombra mai fu (Handel's Largo)
vivaldi-spring: Le quattro stagioni: La primavera, RV 269, 1° movimento | The Four Seasons: Spring, RV 269, 1st movement
vivaldi-winter: Le quattro stagioni: L'inverno, RV 297, 1° movimento | The Four Seasons: Winter, RV 297, 1st movement
haru-no-umi: 春の海 | Haru no Umi (The Sea in Spring)
clarinet-polka: Clarinet Polka | Clarinet Polka
clarinet-polka-2: Clarinet Polka | Clarinet Polka
clarinet-polka-3: Clarinet Polka | Clarinet Polka
greensleeves: Greensleeves | Greensleeves
pachelbel-canon: Canon à 3 mit Generalbass D-Dur | Canon in D major
petzold-minuet: Menuet G-Dur, BWV Anh. 114 | Minuet in G major, BWV Anh. 114
jingle-bells: The One Horse Open Sleigh | Jingle Bells (The One Horse Open Sleigh)
jingle-bells-2: Jingle Bells | Jingle Bells
'''
ONE = {k: tuple(x.strip() for x in v.split(' | ')) for k, v in (l.split(': ', 1) for l in ONE.strip().split('\n'))}

# ---- 曲集の各曲の題。「原題 = 英語」を ; で区切る (順は曲の番号。- は番号を飛ばす)
def pairs(text): return [tuple(y.strip() for y in x.split('=')) if '=' in x else (x.strip(),) * 2 for x in text.strip().replace('\n', ' ').split(';')]
CYCLES = {  # id の先頭: (原題の前半, 英語の前半, 各曲)
    'schubert-winterreise-': ('Winterreise D 911: {n}. ', 'Winter Journey, D 911: No. {n} ', pairs('''Gute Nacht = Good Night; Die Wetterfahne = The Weathervane; Gefrorne Tränen = Frozen Tears; Erstarrung = Numbness;
        Der Lindenbaum = The Linden Tree; Wasserflut = Flood; Auf dem Flusse = On the River; Rückblick = Looking Back; Irrlicht = Will-o'-the-Wisp; Rast = Rest; Frühlingstraum = Dream of Spring; Einsamkeit = Loneliness;
        Die Post = The Post; Der greise Kopf = The Grey Head; Die Krähe = The Crow; Letzte Hoffnung = Last Hope; Im Dorfe = In the Village; Der stürmische Morgen = The Stormy Morning; Täuschung = Illusion;
        Der Wegweiser = The Signpost; Das Wirtshaus = The Inn; Mut = Courage; Die Nebensonnen = The Phantom Suns; Der Leiermann = The Hurdy-Gurdy Man''')),
    'schumann-op15-': ('Kinderszenen op. 15: {n}. ', 'Scenes from Childhood, Op. 15: No. {n} ', pairs('''Von fremden Ländern und Menschen = Of Foreign Lands and Peoples; Kuriose Geschichte = A Curious Story; Hasche-Mann = Blind Man's Bluff;
        Bittendes Kind = Pleading Child; Glückes genug = Happy Enough; Wichtige Begebenheit = An Important Event; Träumerei = Dreaming; Am Kamin = At the Fireside; Ritter vom Steckenpferd = Knight of the Hobbyhorse;
        Fast zu ernst = Almost Too Serious; Fürchtenmachen = Frightening; Kind im Einschlummern = Child Falling Asleep; Der Dichter spricht = The Poet Speaks''')),
    'schumann-op16-': ('Kreisleriana op. 16: Nr. {n}', 'Kreisleriana, Op. 16: No. {n}', [('', '')] * 8),
    'schumann-op68-': ('Album für die Jugend op. 68: {n}. ', 'Album for the Young, Op. 68: No. {n} ', pairs('''Melodie = Melody; Soldatenmarsch = Soldiers' March; Trällerliedchen = Humming Song; Ein Choral = A Chorale; Stückchen = A Little Piece;
        Armes Waisenkind = The Poor Orphan; Jägerliedchen = Hunting Song; Wilder Reiter = The Wild Horseman; Volksliedchen = Folk Song; -; Sizilianisch = Sicilienne; Knecht Ruprecht; Mai, lieber Mai = May, Sweet May; Kleine Studie = Little Study; -;
        Erster Verlust = First Loss; -; Schnitterliedchen = The Reaper's Song; -; -; -; -; -; -; Nachklänge aus dem Theater = Echoes from the Theatre; * * *; -; -; -; -; -; Scheherazade; -; -; -; Lied italienischer Marinari = Italian Sailors' Song''')),
    'debussy-prelude1-': ('Préludes, Livre I : {n}. ', 'Préludes, Book I: No. {n} ', pairs('''Danseuses de Delphes = Dancers of Delphi; Voiles = Veils (Sails); Le vent dans la plaine = The Wind in the Plain;
        « Les sons et les parfums tournent dans l'air du soir » = “Sounds and Scents Mingle in the Evening Air”; Les collines d'Anacapri = The Hills of Anacapri; Des pas sur la neige = Footsteps in the Snow;
        Ce qu'a vu le vent d'ouest = What the West Wind Saw; La fille aux cheveux de lin = The Girl with the Flaxen Hair; La sérénade interrompue = The Interrupted Serenade; La cathédrale engloutie = The Sunken Cathedral;
        La danse de Puck = Puck's Dance; Minstrels''')),
    'debussy-prelude2-': ('Préludes, Livre II : {n}. ', 'Préludes, Book II: No. {n} ', pairs('''Brouillards = Mists; Feuilles mortes = Dead Leaves; La puerta del Vino = The Wine Gate; « Les fées sont d'exquises danseuses » = “Fairies Are Exquisite Dancers”;
        Bruyères = Heather; « Général Lavine » – excentrique = “General Lavine” – Eccentric; La terrasse des audiences du clair de lune = The Terrace of Moonlit Audiences; Ondine; Hommage à S. Pickwick Esq. P.P.M.P.C. = Homage to S. Pickwick Esq. P.P.M.P.C.;
        Canope = Canopic Jar; Les tierces alternées = Alternating Thirds; Feux d'artifice = Fireworks''')),
    'debussy-bergamasque-': ('Suite bergamasque, L. 75 : {n}. ', 'Suite bergamasque, L. 75: No. {n} ', pairs('Prélude = Prelude; Menuet = Minuet; Clair de lune = Clair de lune (Moonlight); Passepied')),
    'debussy-children-': ("Children's Corner, L. 113 : {n}. ", "Children's Corner, L. 113: No. {n} ", pairs('''Doctor Gradus ad Parnassum; Jimbo's Lullaby; Serenade for the Doll; The Snow Is Dancing; The Little Shepherd; Golliwogg's Cakewalk''')),
    'debussy-pour-le-piano-': ('Pour le piano, L. 95 : {n}. ', 'Pour le piano (For the Piano), L. 95: No. {n} ', pairs('Prélude = Prelude; Sarabande; Toccata')),
    'debussy-estampes-': ('Estampes, L. 100 : {n}. ', 'Estampes (Prints), L. 100: No. {n} ', pairs('Pagodes = Pagodas; La soirée dans Grenade = Evening in Granada; Jardins sous la pluie = Gardens in the Rain')),
    'debussy-images1-': ('Images, 1re série, L. 110 : {n}. ', 'Images, Series 1, L. 110: No. {n} ', pairs("Reflets dans l'eau = Reflections in the Water; Hommage à Rameau = Homage to Rameau; Mouvement = Movement")),
    'debussy-images2-': ('Images, 2e série, L. 111 : {n}. ', 'Images, Series 2, L. 111: No. {n} ', pairs("Cloches à travers les feuilles = Bells through the Leaves; Et la lune descend sur le temple qui fut = And the Moon Descends on the Temple That Was; Poissons d'or = Goldfish")),
    'ravel-tombeau-orch-': ('Le tombeau de Couperin (orchestre) : {n}. ', 'Le tombeau de Couperin (orchestral version): No. {n} ', pairs('Prélude = Prelude; Forlane; Menuet = Minuet; Rigaudon')),
    'ravel-tombeau-': ('Le tombeau de Couperin, M. 68 : {n}. ', 'Le tombeau de Couperin, M. 68: No. {n} ', pairs('Prélude = Prelude; Fugue; Forlane; Rigaudon; Menuet = Minuet; Toccata')),
    'mendelssohn-msnd-': ('Ein Sommernachtstraum ', "A Midsummer Night's Dream, ", pairs('''op. 21: Ouvertüre = Op. 21: Overture; op. 61: 1. Scherzo = Op. 61: No. 1 Scherzo; op. 61: 2. Melodram und Elfenmarsch = Op. 61: No. 2 Melodrama and Fairy March;
        op. 61: 3. Lied mit Chor „Bunte Schlangen, zweigezüngt“ = Op. 61: No. 3 Song with Chorus “Ye Spotted Snakes”; op. 61: 4. Melodram (Andante) = Op. 61: No. 4 Melodrama (Andante); op. 61: 5. Intermezzo = Op. 61: No. 5 Intermezzo;
        op. 61: 6. Melodram (Allegro) = Op. 61: No. 6 Melodrama (Allegro); op. 61: 7. Notturno = Op. 61: No. 7 Nocturne; op. 61: 8. Melodram = Op. 61: No. 8 Melodrama; op. 61: 9. Hochzeitsmarsch = Op. 61: No. 9 Wedding March;
        op. 61: 10. Marcia funebre = Op. 61: No. 10 Funeral March; op. 61: 11. Ein Tanz von Rüpeln = Op. 61: No. 11 Dance of the Clowns; op. 61: 12. Melodram = Op. 61: No. 12 Melodrama; op. 61: 13. Finale = Op. 61: No. 13 Finale''')),
}
# 無言歌集の英語の通称 (第 1 巻から順に 6 曲ずつ) と、作曲者が付けた題
SONGS_WITHOUT_WORDS = '''Sweet Remembrance;Regrets;Hunting Song;Confidence;Restlessness;Venetian Boat Song No. 1;Contemplation;Without Repose;Consolation;The Wanderer;The Brook;Venetian Boat Song No. 2;
The Evening Star;Lost Happiness;The Poet's Harp;Hope;Passion;Duetto;On the Seashore;The Fleecy Cloud;Agitation;Sadness of Soul;Folk Song;Song of Triumph;May Breezes;The Departure;Funeral March;Morning Song;Venetian Boat Song No. 3;Spring Song;
Meditation;Lost Illusions;Song of the Pilgrim;Spinning Song;The Shepherd's Complaint;Lullaby;Reverie;The Adieu;Delirium;Elegy;The Return;Song of the Traveller;Homeless;Retrospection;Tarantella;The Sighing Wind;The Joyous Peasant;Faith'''.replace('\n', '').split(';')
OWN_TITLES = {'op19-6': 'Venetianisches Gondellied', 'op30-6': 'Venetianisches Gondellied', 'op38-6': 'Duetto', 'op53-5': 'Volkslied', 'op62-5': 'Venetianisches Gondellied', 'op62-6': 'Frühlingslied'}
# ショパンのワルツの作品番号・整理番号と、題・通称
WALTZES = ['op. 18|Grande valse brillante', 'op. 34 n° 1', 'op. 34 n° 2', 'op. 34 n° 3', 'op. 42', 'op. 64 n° 1||Minute Waltz', 'op. 64 n° 2', 'op. 64 n° 3', "op. posth. 69 n° 1||L'Adieu", 'op. posth. 69 n° 2',
           'op. posth. 70 n° 1', 'op. posth. 70 n° 2', 'op. posth. 70 n° 3'] + ['œuvre posthume'] * 6
ETUDES = {'op10-3': 'Tristesse', 'op10-5': 'Black Keys', 'op10-12': 'Revolutionary', 'op25-1': 'Aeolian Harp', 'op25-6': 'Thirds', 'op25-8': 'Sixths', 'op25-9': 'Butterfly', 'op25-10': 'Octave', 'op25-11': 'Winter Wind', 'op25-12': 'Ocean'}
def fr_to_en(op): return op.replace('œuvre posthume', 'posthumous').replace('op.', 'Op.').replace('n°', 'No.')

def title(id, name):
    """曲の id (ファイル名) と日本語の曲名から (原題, 英語) を決める。決められなければ None"""
    if id in ONE: return ONE[id]
    if m := re.match(r'mozart-k331-1-var(\d)', id):
        return (f'Klaviersonate Nr. 11 A-Dur KV 331, 1. Satz: Variation {m[1]}', f'Piano Sonata No. 11 in A major, K. 331, 1st movement: Variation {m[1]}')
    if id.startswith('bach-'): return bach(id, name)
    if m := re.match(r'mozart-k(\d+)-s\d', id):
        if m[1] != '525':
            n, mv = after(name, '番'), after(name, '楽章')
            more = ': Alla Turca' if id == 'mozart-k331-s3' else ''
            return (join(f'Klaviersonate Nr. {n} {key(name, "de")} KV {m[1]}', movement(mv, 'de')) + more, join(f'Piano Sonata No. {n} {key(name, "en")}, K. {m[1]}', movement(mv, 'en')) + (': Turkish March' if more else ''))
    if m := re.match(r'schubert-d(899|935)-(\d)', id):
        op = {'899': 90, '935': 142}[m[1]]
        return (f'Impromptu {key(name, "de")} D {m[1]} Nr. {m[2]} (op. {op} Nr. {m[2]})', f'Impromptu {key(name, "en")}, D {m[1]} No. {m[2]} (Op. {op} No. {m[2]})')
    if m := re.match(r'mendelssohn-(op(\d+)-(\d))$', id):
        book = [19, 30, 38, 53, 62, 67, 85, 102].index(int(m[2]))
        own = OWN_TITLES.get(m[1])
        return (spaced(f'Lieder ohne Worte op. {m[2]} Nr. {m[3]} {key(name, "de")}', own and f'„{own}“'), f'Songs Without Words, Op. {m[2]} No. {m[3]} {key(name, "en")} “{SONGS_WITHOUT_WORDS[book * 6 + int(m[3]) - 1]}”')
    if m := re.match(r'chopin-waltz-(\d+)', id):
        i = int(m[1]); op, own, nick = (WALTZES[i - 1] + '||').split('|')[:3]
        return (join(f'{own or "Valse"} {key(name, "fr")}', op), spaced(join(f'{own or "Waltz"} {key(name, "en")}', fr_to_en(op)), nick and f'“{nick}”'))
    if m := re.match(r'chopin-op(\d+)-(\d+)', id):
        n = int(m[2]); nick = ETUDES.get(f'op{m[1]}-{n}')
        return (f'Étude {key(name, "fr")}, op. {m[1]} n° {n}', spaced(f'Étude {key(name, "en")}, Op. {m[1]} No. {n}', nick and f'“{nick}”'))
    if m := re.match(r'chopin-3ne-(\d)', id):
        return (f'Trois nouvelles études : n° {m[1]} {key(name, "fr")}', f'Three New Études: No. {m[1]} {key(name, "en")}')
    for k, (a, b, items) in CYCLES.items():
        if (m := re.match(re.escape(k) + r'(\d+)$', id)):
            n = int(m[1]); de, en = items[n - 1]
            if de == '-': return None
            return ((a.replace('{n}', str(n)) + de).strip(), (b.replace('{n}', str(n)) + en).strip())
    for lang, table in (('de', SERIES), ('fr', SERIES_FR)):
        for k, a, b in table:
            if id.startswith(k):
                n = None if re.search(r', 4\. Satz', a) else after(name, '楽章')
                return (join(a, n and movement(n, lang)), join(b, n and movement(n, 'en')))
    return None

# アプリに組み込んだ民謡・賛美歌 (src/Songs/index.json)
BUILTIN = {
    'きらきら星 (フランス民謡)': ('Ah ! vous dirai-je, maman', 'Twinkle, Twinkle, Little Star'), 'さくらさくら (日本古謡)': ('さくらさくら', 'Sakura Sakura (Cherry Blossoms)'),
    '聖者の行進 (アメリカ民謡)': ('When the Saints Go Marching In',) * 2, 'アメイジング・グレイス (賛美歌)': ('Amazing Grace',) * 2,
    'Row, Row, Row Your Boat (アメリカ民謡・輪唱)': ('Row, Row, Row Your Boat',) * 2, 'きよしこの夜 (グルーバー)': ('Stille Nacht, heilige Nacht', 'Silent Night'),
}

if __name__ == '__main__':
    songs, missing = {}, []
    for e in json.load(open('songs/index.json', encoding='utf8')):
        if e['composer'] == 'オリジナル・テスト': continue
        t = title(e['file'][:-4], e['name'])
        if not t or not all(t) or e['composer'] not in COMPOSERS: missing.append(e['file'] + ' ' + e['name']); continue
        songs[e['name']] = t
    songs.update(BUILTIN)
    if missing: raise SystemExit('題名を決められない曲:\n' + '\n'.join(missing))
    # 1 曲 1 行にして、直したときに差が見やすいようにする
    line = lambda d: ',\n'.join(json.dumps(k, ensure_ascii=False) + ':' + json.dumps(list(v), ensure_ascii=False, separators=(',', ':')) for k, v in d.items())
    open('songs/titles.json', 'w', encoding='utf8').write('{"composers":{\n' + line(COMPOSERS) + '\n},"songs":{\n' + line(songs) + '\n}}\n')
    print(len(songs), '曲')
