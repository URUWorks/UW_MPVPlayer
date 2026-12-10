#!/usr/bin/env bash
# URUWorks MPVPlayer - runs the tests (Linux; macOS without Xvfb).
#
#   tests/run.sh             core + GUI (form, bitmap, OpenGL) + scene detection
#   MPV_GUI_SECTIONS=form,bitmap,ext,gl1,emb1,gl,emb tests/run.sh
#   MPV_OPTIONAL=bgl,sdl tests/run.sh   (the optional renderers, see below)
#   LCL_WS=gtk3 tests/run.sh   (the GUI test with another widgetset)
#
# Needs: fpc, lazbuild, ffmpeg, libmpv (libmpv.so.2) and, without a
# display, xvfb-run. The media files are generated in tests/media.
set -u
cd "$(dirname "$0")"
ROOT=$(cd .. && pwd)
MEDIA=$PWD/media
FAILED=0

need() { command -v "$1" >/dev/null || { echo "missing: $1"; exit 2; }; }
need fpc; need lazbuild; need ffmpeg

RUN=()
if [ -z "${DISPLAY:-}" ] && [ "$(uname)" != "Darwin" ]; then
  need xvfb-run
  RUN=(xvfb-run -a -s "-screen 0 1280x1024x24")
fi

# --- media
mkdir -p "$MEDIA"
ff() { ffmpeg -loglevel error -y "$@"; }
[ -f "$MEDIA/t.mkv" ] || ff -f lavfi -i "testsrc=size=320x240:rate=24:duration=20" \
  -f lavfi -i "sine=frequency=440:duration=20" -c:v libx264 -g 24 -c:a aac "$MEDIA/t.mkv"
# 640x272 picture with black bars of 44 px in 640x360
[ -f "$MEDIA/lb.mkv" ] || ff -f lavfi -i "testsrc=size=640x272:rate=24:duration=5" \
  -vf "pad=640:360:0:44:black" -c:v libx264 "$MEDIA/lb.mkv"
[ -f "$MEDIA/ext.srt" ] || printf "1\n00:00:01,000 --> 00:00:05,000\nHello\n" > "$MEDIA/ext.srt"
# next to t.mkv: mpv must not load it with AutoLoadSubtitle off
cp "$MEDIA/ext.srt" "$MEDIA/t.srt"
# a cut at 4 s
if [ ! -f "$MEDIA/cut.mkv" ]; then
  ff -f lavfi -i "testsrc=size=320x240:rate=25:duration=4" -f lavfi -i "mandelbrot=size=320x240:rate=25" \
    -filter_complex "[1]trim=duration=4,setpts=PTS-STARTPTS[b];[0][b]concat=n=2:v=1[v]" -map "[v]" -c:v libx264 "$MEDIA/cut.mkv"
  printf "4.0\n" > "$MEDIA/cut.txt"
  printf "cut.mkv|cut.txt\n" > "$MEDIA/list.txt"
fi

result() { # name, exit code
  if [ "$2" -eq 0 ]; then echo "== $1: OK"; else echo "== $1: FAILED ($2)"; FAILED=1; fi
}

# --- core, without the LCL
mkdir -p core/lib
if fpc -B -MObjFPC -Scghi -gh -gl -Fi"$ROOT" -Fu"$ROOT" -Fu"$PWD/common" -FUcore/lib -ocore/coretest core/coretest.lpr >core/lib/build.log 2>&1; then
  "${RUN[@]}" ./core/coretest "$MEDIA" "${MPV_CORE_SECTIONS:-}" 2>&1 | grep -E '^(OK|FAIL|---|FAILS)'
  result "core" "${PIPESTATUS[0]}"
else
  cat core/lib/build.log; result "core (build)" 1
fi

# --- GUI (LCL)
WS=()
[ -n "${LCL_WS:-}" ] && WS=(--ws="$LCL_WS")
if lazbuild -B "${WS[@]}" gui/guitest.lpi >gui/build.log 2>&1; then
  # a process per section: an X error in one doesn't hide the others
  for sec in $(echo "${MPV_GUI_SECTIONS:-form,bitmap,ext,gl1,emb1,gl,emb}" | tr ',' ' '); do
    "${RUN[@]}" ./gui/guitest "$MEDIA" "$sec" 2>&1 | grep -E '^(OK|FAIL|---)'
    result "gui $sec" "${PIPESTATUS[0]}"
  done
else
  tail -30 gui/build.log; result "gui (build)" 1
fi

# --- optional renderers (MPV_OPTIONAL=bgl,sdl,sdlmain): built from the sources with
# -dBGLCONTROLS / -dSDL2. bgl needs the BGLControls package (BGRABitmap)
# registered in lazbuild; sdl uses tests/optional/sdl2lib.pas instead of pl_SDL2
for opt in $(echo "${MPV_OPTIONAL:-}" | tr ',' ' '); do
  case "$opt" in
    bgl) prog=bgltest ;;
    sdl) prog=sdltest ;;
    sdlmain) prog=sdltest-main ;; # SDL in the GUI thread, as on macOS
    *) echo "unknown MPV_OPTIONAL: $opt"; FAILED=1; continue ;;
  esac
  if lazbuild -B "${WS[@]}" "optional/$prog.lpi" >"optional/build-$prog.log" 2>&1; then
    "${RUN[@]}" "./optional/$prog" "$MEDIA" 2>&1 | grep -E '^(OK|FAIL|---)'
    result "$opt" "${PIPESTATUS[0]}"
  else
    tail -30 "optional/build-$prog.log"; result "$opt (build)" 1
  fi
done

# --- migrate27: input/ migrated must be expected/, and a second run changes nothing
MIG=$ROOT/tools/migrate-2.7
if lazbuild -B "$MIG/migrate27.lpi" >migrate/build.log 2>&1; then
  tmp=$(mktemp -d)
  cp -r migrate/input/. "$tmp"
  "$MIG/migrate27" "$tmp" >/dev/null && rm -f "${tmp:?}"/*.bak && diff -r "$tmp" migrate/expected &&
    "$MIG/migrate27" "$tmp" | grep -q '^0 file(s) changed'
  result "migrate27" $?
  rm -r "${tmp:?}"
else
  tail -30 migrate/build.log; result "migrate27 (build)" 1
fi

# --- scene detection
BENCH=$ROOT/tools/scenedetect-bench
if lazbuild -B "$BENCH/scenedetect_bench.lpi" >"$BENCH/build.log" 2>&1; then
  all=$("${RUN[@]}" "$BENCH/scenedetect_bench" "$MEDIA/list.txt" 2>&1)
  out=$(echo "$all" | grep '^TOTAL')
  echo "$out"
  echo "$out" | grep -q 'F1 1.000'
  rc=$?
  # failed: all it said (the reason goes to stderr)
  [ $rc -ne 0 ] && echo "$all" | tail -30
  result "scenedetect" $rc
else
  tail -30 "$BENCH/build.log"; result "scenedetect (build)" 1
fi

exit $FAILED
