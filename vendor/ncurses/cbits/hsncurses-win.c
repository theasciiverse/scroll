/*
 * Asciiverse: links MSYS2's static ncurses into GHC's Windows toolchain,
 * whose MinGW runtime is older than MSYS2's: ncurses was built with
 * _FORTIFY_SOURCE and the stack protector, and against a runtime where
 * stat64() and fstat64() are functions. Windows only.
 */
#ifdef _WIN32
#include <stdlib.h>
#include <sys/stat.h>

void *__stack_chk_guard = (void *) 0x2f8a5c7e3b91d046ULL;
void __stack_chk_fail(void) { abort(); }
void __chk_fail(void) { abort(); }

/* this runtime makes them macros for _stat64() and _fstat64() */
#undef stat64
#undef fstat64
int stat64(const char *path, struct _stat64 *buf) { return _stat64(path, buf); }
int fstat64(int fd, struct _stat64 *buf) { return _fstat64(fd, buf); }
#endif
