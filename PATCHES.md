# Changes from upstream

This is the Asciiverse packaging of [Scroll](https://joeyh.name/code/scroll/)
by Joey Hess (GPL-2.0-or-later: `GPL.hs`, the help screen and the 2015
changelog say "GPL2+"; `scroll.cabal` says `GPL-2`), built from upstream's
tag `1.20250228.2` (28 February 2025). Upstream is the `upstream` remote
(https://git.joeyh.name/git/scroll.git); the `asciiverse` branch carries
the changes below, one commit each. `UPSTREAM.md` is the same list written
for Joey.

The game, its texts, keys and screen are upstream's, unchanged. Scroll
writes no files at all (no saves, settings, scores or logs), so nothing
needed moving to the state folder.

## The ncurses binding

Scroll is written against John Millikin's Haskell binding to GNU ncurses,
[ncurses 0.2.16](https://hackage.haskell.org/package/ncurses-0.2.16)
(GPL-3.0), the last release, which no longer builds against current
ncurses and c2hs. Joey's `TODO` describes the first problem. So the
binding is carried in `vendor/ncurses`, and `cabal.project` builds the
game with it:

- **The binding as released** (`vendor/ncurses`): Hackage's
  `ncurses-0.2.16.tar.gz` unpacked unchanged, committed as John Millikin's
  (sha256 `e50fb7b1f700d6fa60b4040623b7e0249ae6af2ef2729801fb2917e8b1f25e3f`).
- **No KEY_EVENT** (`lib/UI/NCurses/Enums.chs`): current ncurses defines
  it only when built with wgetch events. The line is dropped, as in the
  patch in Joey's `TODO`; nothing uses it.
- **bool for c2hs** (`cbits/mavericks-c2hs-workaround.h`): c2hs 0.28
  wants C wrappers for curses functions that take or return `bool`, which
  it writes to a file the build never compiles, so the link failed
  (`__c2hs_wrapped__keypad` and others). The header c2hs reads first now
  declares `bool` as `unsigned char` for c2hs only (same size, 0 or 1
  either way).
- **Current macOS SDKs** (`cbits/mavericks-c2hs-workaround.h`): the
  binding's OS X 10.9 workaround defined `__AVAILABILITY__` and
  `_ANSI_SOURCE` so c2hs could read Mavericks' `<string.h>`; on current
  SDKs that hides the availability macros and c2hs stops on
  `__API_AVAILABLE(...)` in `<_time.h>`. The workaround is dropped.
- **cabal.project**: the game and `vendor/ncurses`, so a plain
  `cabal build` uses the fixed binding.

- **Windows** (the binding, `vendor/ncurses`, each part Windows-only):
  `NCURSES_STATIC` and `stdbool.h` for MSYS2's header;
  `hsncurses_wget_wch()` calls `wget_wch()` directly, as Windows has no
  alarm signals to block; `cbits/hsncurses-win.c` supplies what MSYS2's
  ncurses expects from a newer MinGW runtime than GHC 9.8.2's
  (`__stack_chk_*`, `__chk_fail`, `stat64()`, `fstat64()`). The game,
  `Term/Curses.hs`: `TERM` is unset before curses starts on Windows,
  since ncurses uses its console driver only without one; and there
  (since v1.20250228.2-av.4) a cursor that cannot be hidden is not fatal,
  as under a pseudo console (ConPTY) `curs_set()` returns ERR.

## Packaging

- `asciiverse/build.sh`: the release build into `stage/`. Linux: one
  static binary (glibc, ncursesw, panelw, gmp and the rest linked in,
  through `cabal.project.static` and `asciiverse/cc-static.sh`), so
  players install nothing; terminfo comes from the player's system. macOS:
  linked only against the system's own ncurses and panel, checked with
  `otool -L`. Windows x64: `scroll.exe`, against MSYS2's ncurses
  (`NCURSES_PREFIX`), with only its static libraries handed to the
  linker, and the `unix` flag off (the portable pager). With the binary: `COPYING` (GPL-2.0), the binding's
  `COPYING.ncurses-binding` (GPL-3.0), `README.md` and `CHANGELOG`.
- `.github/workflows/asciiverse-release.yml`: Linux x86-64 and ARM64 on
  Ubuntu 22.04, macOS ARM64 and x86-64 on macos-15 and macos-15-intel,
  GHC 9.8.2; smoke-tests each binary and attaches archives and SHA256SUMS
  to the release. Windows x64 (from v1.20250228.2-av.3): MSYS2's GNU
  ncurses, whose own console driver draws in the Windows console, linked
  statically into GHC's build; not smoke-tested there (the test drives a
  Unix terminal). No Windows ARM64: GHC has no Windows ARM64 build.
- `asciiverse/smoke.py`: the smoke test (80x24, empty HOME, scratch
  `XDG_STATE_HOME`; checks the tutorial is drawn, the game quits on `Q`
  `y`, and no file is written anywhere).
- `asciiverse/record-preview.py`: records the 100x30 preview.
- `asciiverse/scroll.toml`, `.md`, `.cast`: the catalog manifest, store
  page and preview, drafts for `hub/catalog`.
- `README.md`: the package's readme. `.gitignore`: build folders.

## Not changed

- No session log: the game has no files, and a log would mean threading
  a handle through its game monad, which is game code, not packaging.
- After "Bye!", the game closes on the next key, as upstream.

- **macOS archives carried over.** The macOS archives in v1.20250228.2-av.4
  are the ones from v1.20250228.2-av.3, unchanged: that release changed
  only Windows code, and GitHub's Mac runners were oversubscribed. The
  two Mac matrix entries are commented out and `macos-carry` downloads
  them instead; uncomment them to build them again.
