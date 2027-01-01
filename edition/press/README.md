# 島を一つ先まで描く

固定した [4つのライブラリー](../package/README.md) を用意して、Windows x64 の `edition` で実行します。制作には GHC 9.14.1 と Cabal 3.18.2.0 を使いました。

```powershell
cabal run --project-file=local.project stillroom:exe:printmaker -- .work/plates
```

- `sky.png` は夕空、雲、遠くの山、海の下地です。太陽と月は実行中に描きます。
- `atlas.png` は、最初の灯台と港を起動前に描いたものです。次の島からは同じ `island` 関数を実行中に呼びます。
- `village.png` は遠くの集落、渡し船、三両の列車です。別々の速度で読み出します。
- `reeds.png` は手前の草です。最後の40ピクセルを次の一枚に重ねます。

[Islands.hs](Islands.hs) には、灯台、漁港、石橋、風車、松島、天文台、海の社、造船所、鐘楼、滝、温室、大樹があります。番号を12で割った余りが題材、商が地形や植物の種を決めます。[Route.hs](../src/Stillroom/Route.hs) がこの番号と島の位置を決め、[Print.hs](../src/Stillroom/Print.hs) は次の一島を先に描きます。通過した島をファイルに書き足すことはありません。

[Light.hs](../src/Stillroom/Light.hs) が四つのテクスチャから一枚の絵を作ります。集落と草は読み込み時に一枚にまとめ、残る三枠は空と左右の島に使います。水に映る景色は島の下側を折り返し、波に合わせて読む位置をずらします。

## サイト用の車窓を収録する

[Reel.hs](Reel.hs) は実際の描画器で、旅の開始から0秒、119秒、326秒、716秒の場面をそれぞれ10秒ずつ描きます。出力は1280×720、24 fps、RGBA のバイト列です。以下はバイナリのパイプに対応した PowerShell 7.4 以降と FFmpeg を使う例です。公式サイトでは場面の境目を1秒ずつ重ねました。

```powershell
cabal build --project-file=local.project stillroom:exe:reel
$film = cabal list-bin --project-file=local.project stillroom:exe:reel
& $film | ffmpeg -f rawvideo -pixel_format rgba -video_size 1280x720 -framerate 24 -i pipe:0 -an -pix_fmt yuv420p -movflags +faststart coast.mp4
```

[冒頭の演奏](../recital/README.md) と [車輪の音](../field/README.md) は映像と別に録音します。
