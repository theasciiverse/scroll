#!/bin/sh
# Builds Scroll for the Asciiverse catalog into stage/: one scroll binary
# with the licences and readme.
#
# Linux: one static binary that needs no Haskell, curses, gmp or other
# library on the player's machine. Needs GHC (9.8 or newer), cabal, and the
# static libraries of ncursesw, panelw, tinfo, gmp, ffi and numa (Debian and
# Ubuntu: libncurses-dev libgmp-dev libffi-dev libnuma-dev). glibc is linked
# in too; it only warns about the user and group lookups the unix package
# carries, which the game never makes. Terminfo comes from the player's
# system at run time, as for any curses program.
#
# macOS: linked against the system's own ncurses and panel libraries,
# which every Mac has, and nothing from Homebrew.
#
# The ncurses binding is built from vendor/ncurses (cabal.project, and
# cabal.project.static for the Linux build).
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
jobs=${JOBS:-4}
case "$(uname -s)" in
  Linux)
    cabal build -j"$jobs" --builddir=dist-static \
      --project-file=cabal.project.static exe:scroll
    bin=$(cabal list-bin --builddir=dist-static \
      --project-file=cabal.project.static exe:scroll)
    ;;
  Darwin)
    cabal build -j"$jobs" --builddir=dist-static exe:scroll
    bin=$(cabal list-bin --builddir=dist-static exe:scroll)
    ;;
  MINGW*|MSYS*)
    # Windows x64: MSYS2's ncurses (NCURSES_PREFIX, its ucrt64 folder),
    # whose console driver draws in the Windows console; only its static
    # libraries are handed to the linker
    nc=$(cygpath -m "$NCURSES_PREFIX")
    lib="$root/dist-static/nclib"
    mkdir -p "$lib"
    cp "$nc/lib/libncursesw.a" "$nc/lib/libpanelw.a" "$lib/"
    lib=$(cygpath -m "$lib")
    set -- --builddir=dist-static -f-unix \
      --extra-include-dirs="$nc/include" --extra-lib-dirs="$lib"
    cabal build -j"$jobs" "$@" exe:scroll
    bin=$(cabal list-bin "$@" exe:scroll)
    exe=.exe
    ;;
  *)
    echo "build.sh: no build for $(uname -s)" >&2
    exit 1
    ;;
esac
rm -rf stage
mkdir -p stage
cp "$bin" "stage/scroll${exe:-}"
strip "stage/scroll${exe:-}"
cp asciiverse/COPYING stage/COPYING
cp vendor/ncurses/license.txt stage/COPYING.ncurses-binding
cp README.md stage/README.md
cp CHANGELOG stage/CHANGELOG
file "stage/scroll${exe:-}" || true
if [ "$(uname -s)" = Darwin ]; then
  otool -L stage/scroll
  if otool -L stage/scroll | tail -n +2 | grep -v -E '^\s*/(usr/lib|System)/'; then
    echo "build.sh: links a library outside the system" >&2
    exit 1
  fi
fi
ls -l stage
