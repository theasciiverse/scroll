#ifndef HASKELL_NCURSES_MAVERICKS_C2HS_WORKAROUND_H
#define HASKELL_NCURSES_MAVERICKS_C2HS_WORKAROUND_H

/**
 * OS X 10.9 (Mavericks) had some fancy macros in its <string.h> that
 * stopped c2hs from parsing it, so they were once defined away here. On
 * current macOS SDKs that hides the availability macros instead
 * (__API_AVAILABLE(...) in <_time.h> is left as a syntax error), and
 * c2hs's C parser reads the real ones, so nothing is defined.
**/

/**
 * Current c2hs reads the curses functions that take or return a bool
 * (_Bool, or the C23 keyword) as needing C wrappers, which it writes to a
 * file the build never compiles, so the link fails. To c2hs, bool is
 * declared here as the unsigned char it is passed as: same size, and 0 or 1
 * either way. This header is read by c2hs only, never compiled into C.
**/

#if !defined(__cplusplus)
#define NCURSES_ENABLE_STDBOOL_H 0
#undef bool
#define bool unsigned char
#endif

#include <string.h>

#endif
