# Stillroom 3 の曲『灯りを返す』

ファからレ♭へ跳んで、ド、シ♭と下りる。16秒ほどすると、別の低音の上に同じ四音が戻ってきます。ピアノがひと息ついたところで、今度は内声が答えます。

## Aya で冒頭を弾き直す

[Aya 0.5.0](https://github.com/M-simplifier/aya-daw/releases/tag/v0.5.0) で [Opening.aya](Opening.aya) を開きます。「右手」と「左手」だけにすると、最初のファの下にある低音が、二度目にはソ♭からシ♭に替わったことがよく聞こえます。「内声」「返事」「帆」「窓」を戻すと、指を離したあとの空間に何が残るでしょう。

[Opening.hs](Opening.hs) で最初の二ページの音符を取り出し、[Opening.py](Opening.py) で編集用の譜面にしました。音の高さ、弾き始め、指を離す時刻はゲームの譜面から取っています。Aya では一音ごとに楽器を鳴らし直し、各パートの強弱をこの演奏用に整えています。

## ゲームと同じ音で録音する

ソースの `edition` で次のコマンドを実行します。出力先には新しい名前を指定してください。車輪や波、アプリの音量、再開時のフェードを含まない、48 kHz・16ビットのステレオ録音です。

```powershell
cabal run recital -- ride 0 0 64 site.wav
cabal run recital -- ride 93 54 26 moon.wav
cabal run recital -- desk 93 54 26 still.wav
cabal run recital -- check
```

`ride` は列車が走り、`desk` は景色が止まります。三つの数は、順に曲の開始位置、列車の開始位置、録音の長さです。すべて秒で指定します。下の二つの録音はどちらも曲の93秒目、旅の54秒目から26秒間。窓を閉じたときも、曲の時間は同じ速さで進みます。`check` で、細かく分けて計算した音と一度に計算した音が一致するか、夜・雨・緑それぞれの変化が音に届くかを試せます。

[Writing.hs](../src/Stillroom/Score/Writing.hs) の `opening` が冒頭の八小節です。次のページからは、二小節ずつ歌の折り返しや着地先を選び、旋律に近づきすぎた内声を休ませます。六ページを一区切りに、五度圏で隣り合う調へ移ります。ページの境目も少しずつ動きます。曲の途中を指定すると、直前の打鍵の余韻も含めてその場所から計算できます。

[Score.hs](../src/Stillroom/Score.hs) は夜にピアノの返事を、雨に窓のベルを、緑の中では弓とガラスの響きを近づけます。気候が変わっても、すでに弾いた音を途中で別の音に切り替えることはありません。

## 四つの楽器を作る

[柔らかい鍵盤](linen.aya)、[芯のある鍵盤](sun.aya)、[弓とガラス](sail.aya)、[ベルとピアノ](bead.aya) はすべて Aya の内蔵楽器で作りました。[Keys.py](Keys.py) が七秒おきに一つずつ鳴らし、余韻を含む六秒を [instrument](../instrument) 用に並べます。録音した鍵盤のうち近い高さを選び、鳴らす速さと指を離す時刻を演奏中に変えます。

Windows x64、Python 3.14 の標準ライブラリー、GHC 9.14.1、Aya 0.5.0 で確認しました。`edition` で実行します。`$aya` は展開した Aya の場所に合わせてください。

```powershell
$aya = 'C:\Tools\Aya\aya-score.exe'
$work = New-Item -ItemType Directory -Path ".work\keys-$(Get-Date -Format yyyyMMdd-HHmmss)" -ErrorAction Stop
python .\recital\Keys.py $aya $work.FullName
python .\recital\Opening.py $aya $work.FullName
```

`$work` に四つの楽器の WAV と、各楽器と冒頭の曲を編集するための `.score.json` と `.aya` ができます。`edition\instrument` のファイルはそのまま残ります。
