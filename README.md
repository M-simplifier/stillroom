# Stillroom 2.0

Music for work. A railway window for breaks.

[Download for Windows x64](https://github.com/M-simplifier/stillroom/releases/download/v2.0.0/Stillroom-2.0.0-Windows-x64.zip) · [Try the window](https://m-simplifier.github.io/stillroom/) · [日本語](https://m-simplifier.github.io/stillroom/ja.html) · [Controls](edition/Guide.txt)

![A train window overlooking a lighthouse and the sea](docs/media/sun.webp)

Unzip the folder and open **Stillroom.exe**. Five original pieces play on a loop. The controls fade away, leaving a still picture. Click anywhere on the picture to watch the train travel down the coast. Click again to keep the view and return to work. The music continues. The train waits for you.

The Windows x64 app works offline. A Vulkan driver is required. The executable is unsigned. If you need custom media, walking or the older scenes, keep [0.13.0](https://github.com/M-simplifier/stillroom/releases/tag/v0.13.0) alongside it. Version 2 stores its bookmark and volume separately. It has no account, analytics or online services.

## How the window works

[Window](edition/src/Stillroom/Window.hs) counts time spent travelling. [Route](edition/src/Stillroom/Route.hs) scores light, motion and wind over that clock. A click freezes the view immediately, even though the foreground takes 420 ms to fade. [Light](edition/src/Stillroom/Light.hs) is a fragment shader written in Haskell. [Listening](edition/src/Stillroom/Listening.hs) feeds one continuous album stream and mixes in a separate environmental voice.

[The four plates](edition/press/README.md) are drawn by Haskell and shipped pre-rendered. [The album](edition/album/README.md) was written for [Aya 0.4](https://github.com/M-simplifier/aya-daw). Open its five scores, or [render them again](edition/album/REPLAY.md). The website uses compressed copies and a shorter browser arrangement of the ride.

## Reproduce a build

On Windows x64 use GHC 9.14.1, Cabal 3.18.2.0, PowerShell 7.4+ and an ASCII build path. From the root of this checkout, place [Haskell Game IO 0.3](https://github.com/M-simplifier/haskell-game-io) in a sibling folder.

```powershell
git clone https://github.com/M-simplifier/haskell-game-io.git ../haskell-game-io
git -C ../haskell-game-io checkout --detach 023f5629d4ac90f4734756729f66da65a19a2980
Set-Location edition
cabal test --offline --project-file=local.project stillroom:test:laws
cabal build --offline --project-file=local.project stillroom:exe:stillroom
Set-Location ..
./edition/package/Package.ps1 -WorkDirectory C:/build/stillroom
```

Use the [packaging instructions](edition/package/README.md) to build the standalone ZIP, including the icon, runtime, audio, plates and notices. A bare Cabal executable needs the three sibling folders `music`, `prints` and `resources`. The packager verifies a newly unpacked build on a machine with Vulkan and a sound device. To repeat the checks from the extracted folder use fresh output directories.

```powershell
./Stillroom.exe --verify C:/build/trace
./Stillroom.exe --proof C:/build/frames
```

The first check runs a hidden, muted ride. See `check.txt` for the audio counters and the final `OK`. The second renders the native scene in several lights and aspect ratios. Neither opens your saved journey.

Code, original illustrations and original recordings are under [MIT](LICENSE). Noto Sans JP uses [OFL 1.1](edition/resources/OFL.txt). See the [third-party notices](edition/package/THIRD-PARTY-NOTICES.txt) and the licenses and corresponding GMP source included in the ZIP.
