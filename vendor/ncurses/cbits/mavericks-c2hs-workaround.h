#ifndef HASKELL_NCURSES_MAVERICKS_C2HS_WORKAROUND_H
#define HASKELL_NCURSES_MAVERICKS_C2HS_WORKAROUND_H

/**
 * OS X 10.9 (Mavericks) has some fancy macros in its <string.h> that prevent
 * c2hs from parsing it. If we define those macros early to have no effect,
 * c2hs is able to proceed.
**/

#ifdef __APPLE__
#define _ANSI_SOURCE
#define __AVAILABILITY__
#define __OSX_AVAILABLE_STARTING(_mac, _iphone)
#define __OSX_AVAILABLE_BUT_DEPRECATED(_macIntro, _macDep, _iphoneIntro, _iphoneDep)
#endif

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
