# Stillroom 3.1.0 の Windows x64 配布 ZIP を作る

ZIP を展開し、`Stillroom-3.1.0` フォルダー内の `Stillroom.exe` を開きます。実行ファイルと、絵、音、アイコンなどが同じフォルダーに入っています。操作は同梱の `Guide.txt` にあります。

## ビルドする

Windows x64 で GHC 9.14.1 の公式バイナリ配布、Cabal 3.18.2.0、PowerShell 7.4 以降、Zstandard 対応の `tar.exe` を使います。Stillroom の隣に次の四つのチェックアウトを置きます。ソース取得元とコミットは [`cabal.project`](../cabal.project) で確認できます。

| フォルダー | 版 | コミット |
| --- | --- | --- |
| `haskell-game-io` | `0.4.4.0` | `247c22cbd92687cbe0b88d48ff6222f5d7762969` |
| `ametsuchi` | `0.3.2.0` | `5f35be7bf421333901037de7ab09f4a756b3e18e` |
| `itonami` | `0.1.3.0` | `479b8b183b1a87df98cf1b359d2a7bbc1b8c8e60` |
| `utsuroi` | `0.2.4.0` | `65e961fdd0a4d9d527c28d6b7c9b982da47543f4` |

別の場所に置いた場合は `-GameIORoot`、`-AmetsuchiRoot`、`-ItonamiRoot`、`-UtsuroiRoot` で指定できます。GHC 同梱の LLVM ツールへ渡す `-WorkDirectory` には、書き込み可能な ASCII パスを使います。

Stillroom のリポジトリルートで実行します。

```powershell
pwsh -NoProfile -File .\edition\package\Package.ps1 `
  -WorkDirectory (Join-Path ([IO.Path]::GetTempPath()) 'stillroom-package')
```

GMP のバイナリと対応ソースは、Game IO の `.work/package/` にあれば再利用します。スクリプトが使うファイル名、取得先、SHA-256 は Game IO の `licenses/windows/gmp-package.json` にあります。オフラインでビルドするときは、その二つのアーカイブを用意して `-GmpBinaryArchive` と `-GmpSourceArchive` に渡せます。

## 展開した ZIP を確かめる

スクリプトは x64 PE のアイコン、版情報、Per-Monitor V2 マニフェスト、DLL のインポート、GMP の呼び出し先を確認します。実行ファイルの Cabal 依存をたどり、組み込んだライブラリーのライセンスを収めます。最後に ZIP を日本語と空白を含むパスへ展開し、作業ディレクトリと `PATH` を切り離して `Stillroom.exe --verify` を起動します。実機検査には Vulkan と音声デバイスを使える Windows が必要です。成功すると、`Stillroom-3.1.0-Windows-x64.zip`、SHA-256 ファイル、検査結果の `check.txt` のパスが表示されます。`check.txt` の最終行は `OK` です。

CI の `Windows build and laws` ジョブは `-RunChecks -SkipRuntimeCheck` を指定します。一つの Cabal ビルド先で配布用の実行ファイル、制作時の確認ツール、法則テストをコンパイルし、法則テスト、楽譜の分割再生と気候の検査、梱包の検査を実行します。`main` の CI が成功すると、Website ワークフローが同じコミットの `docs` を GitHub Pages に配備します。

実機検査を別に行う場合は、展開先の実行ファイルを空の検査用フォルダーへの絶対パス付きで起動します。

```powershell
$checkDirectory = New-Item -ItemType Directory -Path (Join-Path ([IO.Path]::GetTempPath()) ([guid]::NewGuid()))
$run = Start-Process -Wait -PassThru -FilePath .\Stillroom.exe `
  -ArgumentList '--verify', ('"{0}"' -f $checkDirectory.FullName)
Get-Content -LiteralPath (Join-Path $checkDirectory.FullName 'check.txt') -Tail 1
$run.ExitCode
```

ZIP 内の `BUILD-INFO.json` でコンパイラー、DLL のインポート、Haskell の依存とライセンス、同梱した素材の SHA-256 を確認できます。`prints` の4枚の絵、`instrument` の4つの楽器音、`music/shore.wav` と `resources/stillroom.ico` が実行時に使う素材です。GMP を差し替える手順は同梱の `THIRD-PARTY-NOTICES.txt` にあります。
