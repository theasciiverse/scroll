#!/bin/sh
# The C compiler GHC links through for the static Linux release build: the
# same cc, with panelw, ncursesw and tinfo named once more at the end of the
# command, as a static link needs them after the ncurses binding (some
# distributions keep curses functions such as define_key in libtinfo).
exec "${CC:-cc}" "$@" -lpanelw -lncursesw -ltinfo
