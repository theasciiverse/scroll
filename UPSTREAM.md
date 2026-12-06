# For upstream

Hi Joey. Nothing on this branch changes Scroll itself; the useful part
for you is getting it to build again on a current system.

## The ncurses binding

As your `TODO` says, Hackage's ncurses 0.2.16 fails on Debian because of
`KEY_EVENT`. On current Ubuntu (ncurses 6.6, GCC 15) it fails a second
way: c2hs 0.28 asks for C wrappers for every curses function that takes or
returns `bool` (`keypad`, `meta`, `has_colors`, ...) and the build never
compiles them, so the link fails with `__c2hs_wrapped__keypad` and
friends. The binding is in `vendor/ncurses` here with two small commits:
the `KEY_EVENT` line dropped, and a few lines in
`cbits/mavericks-c2hs-workaround.h` that declare `bool` as
`unsigned char` to c2hs only. A third drops the binding's old OS X 10.9
workaround, which breaks c2hs on current macOS SDKs; with it gone the game
builds on macOS against the system's own ncurses. `cabal.project` points at it, so `cabal
build` works from a fresh checkout with GHC 9.8 and 9.10. Carrying the
binding like this might be a lighter step than moving off ncurses.

## The static build

`asciiverse/build.sh` makes one fully static Linux binary
(`cabal.project.static`: `-pgml asciiverse/cc-static.sh -optl-static
-optl-pthread`, where the wrapper repeats `-lpanelw -lncursesw -ltinfo` at
the end of the link line, as a static link needs). It runs on any Linux
with nothing installed. On macOS the binding links the system's own
ncurses, so a plain build there needs nothing from Homebrew.

## Licence note

`scroll.cabal` says `License: GPL-2`, while `GPL.hs`'s level, the help
screen and the 1.20151219 changelog say GPL2+. We list it as
GPL-2.0-or-later.
