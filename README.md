[![License: MPL 2.0](https://img.shields.io/badge/License-MPL_2.0-brightgreen.svg)](https://opensource.org/licenses/MPL-2.0)
[![discord](https://img.shields.io/badge/Discord-blue)](https://discord.gg/EqzXEa8pHK)
[![ko-fi](https://img.shields.io/badge/Ko--fi-F16061?logo=ko-fi&logoColor=white)](https://ko-fi.com/uruworks)
[![Donate](https://img.shields.io/badge/Donate-PayPal-blue.svg)](https://www.paypal.com/cgi-bin/webscr?cmd=_donations&business=uruworks@gmail.com&lc=US&item_name=URUWorks+Tero+Subtitler&no_note=0&cn=&currency_code=USD&amount=10&tax=0&bn=PP-DonationsBF:btn_donateCC_LG.gif:NonHosted)
[![Github-Sponsors](https://img.shields.io/badge/Sponsor-30363D?&logo=GitHub-Sponsors)](https://github.com/sponsors/URUWorks)

###  A [libmpv](https://mpv.io/) media player control for Lazarus

Powerful multimedia playback engine. 
It supports a wide variety of media file formats, audio and video codecs, and subtitle types.

## Units

* `MPVPlayer.Core`: `TMPVCore`, the mpv player without visual units (no LCL). It can be used alone, e.g. in a console program or a service: create it, assign its events and call `Play`. Outside an LCL application, call `CheckSynchronize` in the main loop so the events arrive.
* `MPVPlayer`: `TMPVPlayer`, the visual control (embedding, OpenGL or SDL2 renderer). Its core is the subcomponent `Core`: the options and events are in the Object Inspector under `Core`, and the methods are called as `MPVPlayer1.Core.Play(...)`.
* `MPVPlayer.Extended`, `MPVPlayer.Filters`, `MPVPlayer.SceneDetect`: helpers over `TMPVCore`.

Optional defines (`MPVPlayer.inc`):

* `BGLCONTROLS`: `TMPVPlayer.OnDraw` draws over the video with `BGLCanvas` (rmOpenGL). Add the BGLControls package (BGRABitmap) to the package's requirements. It runs in the render thread (GTK3/Qt: in the GUI thread, in the paint event) and can be changed while playing.
* `SDL2`: `rmSDL2`, mpv's software renderer shown with SDL2. Add the pl_SDL2 package (`sdl2lib`). SDL draws from its own thread; on macOS, where SDL's video only works in the main thread, it draws in the GUI thread (`MPVSDL_MAINTHREAD`, set for Darwin in `MPVPlayer.inc`). rmOpenGL or rmEmbedding are faster there.

## Threads

`TMPVCore` and `TMPVPlayer` are used from the main thread only: create them, call their methods and free them there. mpv's events arrive in the main thread too (queued with `TThread.Queue`): in an LCL application nothing else is needed; in a console program or a service, call `CheckSynchronize` in the main loop. Several players (and several cores) can run at once.

## API

`Player.Core` (`TMPVCore`) is the player; `TMPVPlayer` adds the window and the renderer. Times are in milliseconds unless the name says otherwise; with `SMPTEMode` they are divided by 1.001.

**Options and state** (published: in the Object Inspector under `Core`)

| | |
|---|---|
| `AutoStartPlayback` | `Play` starts playing (otherwise paused) |
| `AutoLoadSubtitle` | off: mpv doesn't load the subtitle files next to the video nor selects a subtitle track |
| `UseHWDec` | hardware decoding (`hwdec`) |
| `StartOptions` | mpv options of the user (`name=value`), over `MPV_DEFAULT_OPTIONS`. `AddOption`, `RemoveOption` (also a default), `GetEffectiveOptions` (the full list) |
| `LogLevel`, `MPVFileName`, `YTDLPFileName` | log messages of mpv (`OnLogMessage`), the libmpv file, the yt-dlp file |
| `Initialized`, `FileName`, `Error`, `ErrorString`, `VersionString` | |

**Playback**

| | |
|---|---|
| `Play(FileName, StartMs)`, `Play(FromMs)`, `Pause`, `Resume`, `TogglePause`, `Stop`, `Close` | `Close(False)` lets mpv quit by itself |
| `Loop(StartMs, EndMs, Count)` | A-B loop; `Loop(0, 0)` removes it |
| `GetMediaPosInMs`, `SetMediaPosInMs`, `GetMediaLenInMs`, `GetMediaPosInSecs`, `GetMediaLenInSecs` | |
| `SeekInMs`, `SeekInSecs`, `SeekInFrames`, `SeekInPercent`, `SeekTo(Value, 'exact'/'keyframes')` | relative when `SeekAbsolute` is False |
| `NextFrame`, `PreviousFrame`, `GetCurrentFrame`, `GetMediaLenInFrames` | |
| `IsMediaLoaded`, `IsPlaying`, `IsPaused` | |
| `SetPlaybackSpeed(1.0)`, `SetPlaybackRate(percent)`, `Get/SetAudioVolume`, `Get/SetAudioMute` | |
| `ObservedTimePos`, `ObservedDuration`, `ObservedPause` | the last values of mpv's events, without asking mpv |

**Video, tracks, text**

| | |
|---|---|
| `GetVideoWidth`, `GetVideoHeight`, `GetVideoFPS`, `GetVideoTotalFrames`, `HasVideoTrack` | |
| `GetTracks` → `TrackList`; `SetTrack(Kind, ID)`, `SetTrack(Index)`, `LoadTrack`, `RemoveTrack`, `ReloadTrack` | `OnTracksChanged` |
| `GetScreenshotRaw` (BGR0 pixels), `ScreenshotToFile`; `GetScreenshotToBitmap`, `ScreenshotToClipboard` (unit `MPVPlayer`) | |
| `DetectVideoCrop` → `VideoCrop` (black bars), `SetVideoCrop` | |
| `ShowText`, `ShowOverlayText`, `SetTextColor/Size/Font/HAlign/VAlign`, `SetSubtitleColor/Size/Font` | |

**Filters and audio**

| | |
|---|---|
| `SetVideoFilters`, `SetAudioFilters` (sets of `MPVPlayer.Filters`), `ClearVideoFilters`, `ClearAudioFilters` | |
| `SetVideoFilterEntry(Label, Filter)`, `SetAudioFilterEntry` | a labeled filter kept with the others; `''` removes it |
| `EnableEqualizer`, `SetEqualizerBand`, `SetEqualizerPreset`, `SetPreamp`, `ResetEqualizer` | `ENABLE_EXT_EQUALIZER`; the bands change live |

**mpv directly**: `mpv_command_`, `mpv_command_node_`, `mpv_get/set_property_string_/boolean/double/int64` (async with `reply_userdata` > 0: `OnGetReplyEvent`...), `mpv_set_option_string_`, `mpv_handle`. Options and properties that mpv renamed (`sub-border-color` → `sub-outline-color` in 0.39, `sub-ass-shaper` → `sub-shaper` in 0.40...) work with either name on any mpv version: when mpv doesn't know one, the core retries with the other (`MPVOtherOptionName`). This covers `StartOptions` too.

**Events**: `OnStartFile`, `OnFileLoaded`, `OnEndFile`, `OnPlay`, `OnPause`, `OnStop`, `OnSeek`, `OnPlaybackRestart`, `OnTimeChanged` (ms, when the position changes), `OnBuffering`, `OnVideoReconfig`, `OnAudioReconfig`, `OnTracksChanged`, `OnLogMessage`, `OnEventReceived` (every mpv event), `OnGetReplyEvent`, `OnSetReplyEvent`, `OnCommandReplyEvent`; `OnVideoResize` (`ENABLE_EXT_EVENTS`), `Status`/`OnStatusChange` (`ENABLE_EXT_STATUS`).

**TMPVPlayer**: `RendererMode` (`rmEmbedding`, `rmOpenGL`, `rmSDL2`), `RenderFailAction`, `KeepAspect`, `AspectRatio`/`CycleVideoAspectRatio`, `NoAudioDisplay`, `FontSize`, `SafeZoneEnabled`/`SafeMarginPercent`, `BackImage` (`ENABLE_BACKIMAGE`), `OnDraw` (`BGLCONTROLS`), `InitializePlayer` (called by `Core.Play`).

**Other units**: `MPVPlayer.Extended` (subtitle style, video equalizer, deinterlace, cache, stream info, audio devices), `MPVPlayer.SceneDetect` (`TMPVSceneDetector`: shot changes in a thread).

## Upgrading to 2.7

2.7 removed the methods and properties that `TMPVPlayer` repeated from its core. To adapt a project:

1. Close the project in the IDE.
2. Build `tools/migrate-2.7/migrate27.lpi` in Lazarus (or `fpc migrate27.lpr`) and run it with the folder of the project (or a file in it, such as the `.lpr`): `migrate27 C:\MyProject` in a console, or from Lazarus with the folder in Run > Run Parameters. It changes the `.lfm` files (`OnFileLoaded = ...` -> `Core.OnFileLoaded = ...`) and the `.pas` files (`Player.Play(...)` -> `Player.Core.Play(...)`, `MPVPlayer.Core` added to `uses`), and keeps a `.bak` copy of each file it changes. It reads every unit and `.inc`, also the ones that only use the player through the form (`frmMain.MPV.Play(...)`), and keeps the line ends and encoding of each file. Running it again changes nothing.
3. Code inside `with Player do` / `with frmMain.Player do` blocks is listed but not changed: fix it by hand (`with Player.Core do` when the block only uses core members, or `Core.` before each core member).

The event handlers in the form don't change.

## libmpv

* Windows: `libmpv-2.dll` is not in the repository (it's 87 MB). Download a build of libmpv for Windows (e.g. the `mpv-dev-x86_64-*.7z` files of https://github.com/shinchiro/mpv-winbuild-cmake/releases, or https://sourceforge.net/projects/mpv-player-windows/files/libmpv/) and copy `libmpv-2.dll` next to the executable (for the demo, to `demo/`).
* Linux: install the `libmpv2` (or `libmpv1`/`mpv-libs`) package of the distribution.
* macOS: `brew install mpv`, or ship `libmpv.2.dylib` in the application bundle and set `MPVFileName`.
* Linux, several players in one program: when mpv finds no audio server it falls back to `ao=sdl`, and without a usable GPU (e.g. a VM with only llvmpipe) to `vo=x11`/`sdl`. Two SDL players starting at the same time crash inside libSDL2. On such machines add `ao=null` (or `ao=pipewire,pulse,alsa`) and, for embedded players, `gpu-sw=yes` with `Core.AddOption` before playing.

## Donations

We appreciate any donation, no matter how small, to help cover the costs of developing the software that URUWorks maintains. Not only will you help them continue to be free and improved, but it implies to the members of URUWorks that their work is valued and appreciated, thus encouraging the investment of time and resources as part of our mission to provide all user bases with better apps and support.
 
[![PayPal](https://img.shields.io/badge/PayPal-00457C?style=for-the-badge&logo=paypal&logoColor=white)](https://www.paypal.com/cgi-bin/webscr?cmd=_donations&business=uruworks@gmail.com&lc=US&item_name=Donate+to+URUWorks+Tero+Subtitler&no_note=0&cn=&curency_code=USD&bn=PP-DonationsBF:btn_donateCC_LG.gif:NonHosted)
[![Ko-Fi](https://img.shields.io/badge/Ko--fi-F16061?style=for-the-badge&logo=ko-fi&logoColor=white)](https://ko-fi.com/uruworks)
