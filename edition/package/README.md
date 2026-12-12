# Stillroom 2.0 の Windows x64 配布 ZIP を作る

Stillroom のチェックアウトから、実行ファイルと絵、音楽、フォントを一つの ZIP にまとめます。ZIP を展開すると、`Stillroom-2.0.0` フォルダ内の `Stillroom.exe` から起動できます。

## ビルドする

Windows x64 で GHC 9.14.1 の公式バイナリ配布、Cabal 3.18.2.0、PowerShell 7.4 以降、および Zstandard 対応の `tar.exe` を使います。Game IO 0.3 のソースは Stillroom の隣に置くか、`-GameIORoot` でチェックアウトの場所を指定します。この版は Game IO のコミット `023f5629d4ac90f4734756729f66da65a19a2980` を使っています。Cabal の作業先には、GHC 同梱の LLVM ツールへ渡せる書き込み可能な ASCII パスを指定してください。

Stillroom のリポジトリルートで実行します。

```powershell
pwsh -NoProfile -File .\edition\package\Package.ps1 `
  -WorkDirectory (Join-Path ([IO.Path]::GetTempPath()) 'stillroom-package')
```

GMP のバイナリと対応ソースは、Game IO の `.work/package/` にあれば再利用します。スクリプトが使うファイル名、取得先、SHA-256 は Game IO の `licenses/windows/gmp-package.json` にあります。オフラインでビルドするときは、その二つのアーカイブを用意して `-GmpBinaryArchive` と `-GmpSourceArchive` に渡せます。

## 展開した ZIP を確かめる

スクリプトは x64 PE のアイコンと Per-Monitor V2 マニフェスト、DLL のインポート、GMP の呼び出し先を確認します。最後に ZIP を日本語と空白を含むパスへ展開し、作業ディレクトリと `PATH` を切り離して `Stillroom.exe --verify` を起動します。実機検査には Vulkan と音声デバイスを使える Windows が必要です。成功すると、`Stillroom-2.0.0-Windows-x64.zip`、SHA-256 ファイル、検査結果の `check.txt` のパスが表示されます。`check.txt` の最終行は `OK` です。

GPU が使えない CI では `-SkipRuntimeCheck` を指定すると、実機起動の手前まで検査できます。実機検査を別に行う場合は、展開先の実行ファイルを空の検査用フォルダへの絶対パス付きで起動します。

```powershell
$checkDirectory = New-Item -ItemType Directory -Path (Join-Path ([IO.Path]::GetTempPath()) ([guid]::NewGuid()))
$run = Start-Process -Wait -PassThru -FilePath .\Stillroom.exe `
  -ArgumentList '--verify', ('"{0}"' -f $checkDirectory.FullName)
Get-Content -LiteralPath (Join-Path $checkDirectory.FullName 'check.txt') -Tail 1
$run.ExitCode
```

ZIP 内の `BUILD-INFO.json` でコンパイラ、DLL のインポート、ライセンスの内訳を確認できます。GMP を差し替える手順は同梱の `THIRD-PARTY-NOTICES.txt` にあります。
