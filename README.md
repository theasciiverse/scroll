<p align="center"><a href="https://asciiverse.sh"><img src="https://asciiverse.sh/img/logo.png" alt="Asciiverse: where text comes alive" width="396"></a></p>

> Part of [Asciiverse](https://asciiverse.sh), a free collection of over 400 terminal games and programs, old and new, installed and launched by one small client, [av](https://asciiverse.sh/get-av.html). To play this one: `av install scroll`

# Scroll

**You've always been a bookworm. Now you're stuck on a scroll.**

Joey Hess's 7DRL 2015 roguelike, in the Asciiverse catalog. You are the
`@` at the head of a worm on a scroll that someone is reading: the top
keeps rolling up, crushingly tight, and the only way out is down, through
the words. Slip between them, swallow letters, cast spells made of the
letters you swallow, and dive through the holes in the old parchment to
the other side, where a different text is waiting.

Three scrolls, back to back: a tutorial that runs into the GPL with
Coleridge behind it; the Ancient Mariner and Kubla Khan with Beowulf
behind them; Beowulf with the end of Joyce's Ulysses behind it. And
`scroll FILE` turns any text file into a scroll: it is a working pager.

## Keys

- `h j k l` or the arrow keys: crawl; move into a letter to swallow it
- `d`: dive to the other side of the scroll (and choose a scroll on the
  first screen)
- `.`: wait; type a spell's letters to cast it
- `i`: spell inventory; `?`: help; Tab: redraw; `Q`, `y`: quit

Options: `scroll FILE` pages a file (or what is piped in), `-r SEED`
fixes the shuffle (`0` keeps the texts in order), `-t SECONDS` quits
after that long without a key.

## Credits

Scroll is by Joey Hess, https://joeyh.name/code/scroll/ , GPL-2.0 or
later (`GPL.hs`, `COPYING` in the release). The Haskell ncurses binding in
`vendor/ncurses` is John Millikin's, GPL-3.0. The texts are Samuel Taylor
Coleridge's, Beowulf in John Lesslie Hall's translation, James Joyce's, and
the Free Software Foundation's GPL.

## Building

This is the Asciiverse packaging; what changed from Joey's tree is in
`PATCHES.md`. With GHC 9.8 or newer and cabal:

    cabal build                 # a normal build, with vendor/ncurses
    sh asciiverse/build.sh      # the release build into stage/
    python3 asciiverse/smoke.py stage/scroll

On Linux the release build is one static binary; it needs the static
libraries of ncursesw, panelw, tinfo, gmp, ffi and numa (Debian and
Ubuntu: `libncurses-dev libgmp-dev libffi-dev libnuma-dev`). On macOS it
links only the system's own ncurses.
