/* MicroHs 0.16's Windows runtime configuration targets MSVC. Supply the
   POSIX names required by eval.c when using the MinGW C toolchain. */
#include <dirent.h>
#include <io.h>
#include <stdlib.h>
#include <sys/stat.h>
#define WANT_ERRNO 1
#define MKDIR(p, mode) _mkdir(p)
#define strerror_r(e,p,n) strerror_s(p,n,e)
static inline int setenv(const char *name, const char *value, int overwrite) {
  if (!overwrite && getenv(name)) return 0;
  return _putenv_s(name, value);
}
static inline int unsetenv(const char *name) { return _putenv_s(name, ""); }
static inline int get_permissions(const char *path) {
  struct _stat st;
  return _stat(path, &st) ? -1 : st.st_mode;
}
#define set_permissions(p,mode) _chmod(p,mode)
