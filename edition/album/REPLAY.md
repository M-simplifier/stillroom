# 『海の見える席』の譜面を開く

Aya 0.4.0 の「開く」から、聴きたい曲のファイルを選びます。音はすべて Aya の楽器で作りました。外部のサンプルやプラグインは使っていません。車輪や波の音は Stillroom で窓を開けたときに加わります。

| Aya の曲 | 作曲原稿 | 聴き比べてみるところ |
| --- | --- | --- |
| [01　水のひかり](01.aya) | [習作の確定譜](01.score.json) | ピアノのペダルを浅くすると、低音が右手にどこまで重なるか。 |
| [02　橋の下で](02.aya) | [Bridge.hs](Bridge.hs) | 「電気ピアノ・金属棒」と「電気ピアノ・胴」を交互に消す。最初の打音と、長く歌う音を聴く。 |
| [03　白いシャツの午後](03.aya) | [Shirt.hs](Shirt.hs) | 5小節目で「ブラシ」を消すと、どの楽器のどこに拍が残るか。 |
| [04　夜の渡し](04.aya) | [Ferry.hs](Ferry.hs) | 1小節目と17小節目の右手を聴く。ファがファ♯に、ドがド♯に変わる。 |
| [05　海の見える席](05.aya) | [Seat.hs](Seat.hs) | 17小節目と25小節目。ラ、ファ♯、ミが低いところから一オクターブ上に戻る。 |

## 原稿から全曲を書き出す

Windows x64、GHC 9.14.1、Python 3.14、Aya 0.4.0 で確認しました。Python は標準ライブラリーだけで動きます。Aya のソースと同じ版の実行ファイルを使います。

PowerShell で `stillroom-2` と `aya-next` が並ぶフォルダーを開きます。新しい作業フォルダーに演奏と編集用の譜面を書き出します。

```powershell
$book = (Resolve-Path .\stillroom-2\edition\album).Path
$aya = (Resolve-Path .\aya-next).Path
$work = New-Item -ItemType Directory -Path ".\scratch\shiomachi-album\replay-$(Get-Date -Format yyyyMMdd-HHmmss)" -ErrorAction Stop
Push-Location -LiteralPath $work.FullName
try {
    python -u "$book\Press.py" $aya
    if ($LASTEXITCODE) { throw 'Press failed' }
    foreach ($id in '01','02','03','04','05') {
        $published = (Get-FileHash "$book\..\music\$id.wav").Hash
        if ((Get-FileHash "$id.wav").Hash -ne $published) { throw "$id.wav differs" }
    }
} finally { Pop-Location }
```

一曲だけを弾き直すなら、作業フォルダーで `python -u "$book\Press.py" $aya 05` のように番号を付けます。作業フォルダーの同名ファイルは置き換わります。Aya で手を入れた譜面は別名で保存しておいてください。

[Album.hs](Album.hs) が新曲の原稿を集め、[Playing.hs](Playing.hs) が `Aya.Time` を使って指の入りと離れを一緒に伸び縮みさせます。たとえば [Bridge.hs](Bridge.hs) の `reflect` にある `3.04` を `1.54` に替えると、水に映ったピアノが一拍半早く追いつきます。

[Press.py](Press.py) が音色と残響を決め、`aya-next/dist/Aya/aya-score.exe` の `build` と `render` に渡します。末尾が `.master.wav` のファイルは48 kHz・24ビットの演奏です。Stillroom 用の `01.wav` から `05.wav` は24 kHz・16ビットのステレオで、音量は全曲およそ −25 dBFS RMS です。

「水のひかり」は習作と同じく、余韻を冒頭に重ねて48秒の輪にしました。続く4曲は最後の音が消えてから次の曲へ移る間を含めています。順番に続けて流せます。

## 風と波、車輪

新しい作業フォルダーで `python "$book\Shore.py" "$aya\dist\Aya\aya-score.exe"` を実行します。Aya Field が `coast.json` の風と砕け波を描き、後からレールの継ぎ目を通る二つの車輪の音を重ねます。結果は24秒の `shore.wav` です。
