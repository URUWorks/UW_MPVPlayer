# Tests

`tests/run.sh` generates the test videos (ffmpeg) in `tests/media`, builds and runs:

* `core/coretest`: `TMPVCore` without the LCL (console): StartOptions, events, playback, seeks, tracks, filters, black bars and, when `ENABLE_EXT_EQUALIZER` is on in `MPVPlayer.inc`, the equalizer.
* `gui/guitest`: `TMPVPlayer`: the form streaming of `Core`, the bitmap helper, one OpenGL and one embedded player, and two of each at once. `MPV_GUI_SECTIONS` picks the sections (`form,bitmap,ext,gl1,emb1,gl,emb`). The players run with `ao=null`, and the embedded ones with `gpu-sw=yes`: without an audio server mpv falls back to `ao=sdl`, and on Xvfb (only llvmpipe, which mpv rejects for `vo=gpu`) to `vo=x11`/`sdl`, and two SDL players starting at once in one process crash inside libSDL2. `LCL_WS=gtk3` (or `qt5`) builds it with another widgetset.
* `tools/scenedetect-bench` on a video with a known cut.
* `tools/migrate-2.7`: `tests/migrate/input` migrated must give `tests/migrate/expected` (line ends included), and a second run must change nothing.

Without a display the programs run in `xvfb-run`. The CI (`.github/workflows/make.yml`, job `tests`) runs them on Ubuntu: GTK2 with the defines as they are and with the optional ones on, GTK3 and Qt5.

## Optional renderers

`MPV_OPTIONAL=bgl,sdl,sdlmain bash tests/run.sh` also builds and runs:

* `optional/bgltest`: `TMPVPlayer.OnDraw` (`BGLCONTROLS`), set while playing. Needs the BGLControls package of [BGRABitmap](https://github.com/bgrabitmap/bgrabitmap) registered in lazbuild (`lazbuild --add-package-link bgrabitmap/bgrabitmappack.lpk` and `bglcontrols/bglcontrols.lpk`).
* `optional/sdltest`: two `rmSDL2` players. `optional/sdl2lib.pas` stands in for pl_SDL2's `sdl2lib` (only what the renderer uses, linked to the system's libSDL2), so the real pl_SDL2 is not tested. `sdlmain` is the same test with `MPVSDL_MAINTHREAD` (SDL in the GUI thread, the macOS path).

Both are built from the sources with `-dBGLCONTROLS` / `-dSDL2`, without changing `MPVPlayer.inc` or the package.
