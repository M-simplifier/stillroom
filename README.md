# Stillroom

A piano for work and a railway window for breaks. Free and offline on Windows x64.

[Download Stillroom 3.1 for Windows](https://github.com/M-simplifier/stillroom/releases/download/v3.1.0/Stillroom-3.1.0-Windows-x64.zip) · [Try the window](https://m-simplifier.github.io/stillroom/) · [日本語](https://m-simplifier.github.io/stillroom/ja.html) · [Controls](edition/Guide.txt)

![The coastal line, just before sunset](docs/media/desk.webp)

Extract the whole folder and open **Stillroom.exe**. The piano starts. The controls fade, leaving a still picture. Click the picture to take the train along the coast. Click again to keep the view. The wheels and wind fall away while the music continues. Close Stillroom and both the journey and the score wait for you.

Move to the bottom edge for volume and full screen. The wheel changes the volume. Press M to mute or F11 to toggle full screen.

**Upgrading from 3.0?** Close it first, then extract 3.1 to a new folder. Both versions share your place in the music and the journey, your volume and your mute setting. Only run one at a time. If you are coming from 2.0, version 3 copies only your volume and mute settings and starts a separate bookmark.

Requires a Vulkan 1.3 GPU and driver. The app is unsigned. It has no account, analytics or online services.

## How the window works

[Desk](edition/src/Stillroom/Desk.hs) places the controls and defines their hit areas. [Ink](edition/src/Stillroom/Ink.hs) draws the marks directly on the water. [Room](edition/src/Stillroom/Room.hs) checks that a control was visible in the last frame and is still active when you click. After your first ride, Stillroom reopens on the picture alone unless the sound is muted, at zero or unavailable.

[Window](edition/src/Stillroom/Window.hs) counts only the time spent travelling. [Route](edition/src/Stillroom/Route.hs) positions the islands and the ferry and computes daylight and weather. [Print](edition/src/Stillroom/Print.hs) keeps two shores in view and paints the next one in memory. [Light](edition/src/Stillroom/Light.hs) folds the coast into the water in a Haskell fragment shader. When the controls have faded and the window is still, the desktop waits for input.

[Writing](edition/src/Stillroom/Score/Writing.hs) composes *The Answering Window* in small phrases. [Score](edition/src/Stillroom/Score.hs) plays them on four instruments made in [Aya 0.5.0](https://github.com/M-simplifier/aya-daw/releases/tag/v0.5.0). [Listening](edition/src/Stillroom/Listening.hs) streams the score and mixes a separate track for the train and sea. The music bookmark counts frames mixed for output, excluding the synthesis queue. Hardware output latency remains.

[Draw the coast](edition/press/README.md) · [Play the opening in Aya](edition/recital/README.md) · [Rebuild the waves and wheels](edition/field/README.md) · [Read the design notes](https://m-simplifier.github.io/stillroom/developers.html)

## Build and check

The [Windows packaging guide](edition/package/README.md) lists the exact Haskell Game IO, Ametsuchi, Itonami and Utsuroi revisions. Use GHC 9.14.1, Cabal 3.18.2.0, PowerShell 7.4+ and an ASCII build path. From the root with the four checkouts alongside this one, run

```powershell
./edition/package/Package.ps1 -WorkDirectory C:/build/stillroom -RunChecks
```

The packager checks the laws, the score and a hidden, muted ride from a freshly extracted archive. A bare executable needs the folders `music`, `instrument`, `prints` and `resources`. To repeat the native checks, run these commands in the extracted directory using fresh output folders.

```powershell
./Stillroom.exe --verify C:/build/trace
./Stillroom.exe --proof C:/build/frames
```

See `check.txt` for the audio counters and final `OK`. The second command renders several lights, stops and aspect ratios. Neither command opens your saved journey.

## Previous editions and licenses

[Version 2](https://github.com/M-simplifier/stillroom/releases/tag/v2.0.0) has the original five-track [album](https://github.com/M-simplifier/stillroom/tree/v2.0.0/edition/album) and the three light presets. [Version 0.13](https://github.com/M-simplifier/stillroom/releases/tag/v0.13.0) supports personal music, images and walking.

Code, original illustrations and original recordings are under [MIT](LICENSE). See the [third-party notices](edition/package/THIRD-PARTY-NOTICES.txt) and the licenses and corresponding GMP source included in the ZIP.
