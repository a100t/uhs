/* Host process adapters, included once from the runtime. Only systemPrim
   uses a shell. The raw interfaces preserve argument boundaries, including
   empty strings. No moving heap addresses cross an OS call. */
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#else
#include <fcntl.h>
#include <dirent.h>
#include <sys/stat.h>
#include <time.h>
#include <spawn.h>
#include <unistd.h>
#include <sys/wait.h>
extern char **environ;
#endif

static void uhs_free_vector(char **v) {
  if (!v) return;
  for (size_t i = 0; v[i]; ++i) free(v[i]);
  free(v);
}

static char **uhs_string_vector(UhsRT *rt, W xs) {
  UhsRoot root;
  size_t used = 0, cap = 8;
  char **v = calloc(cap,sizeof *v);
  if (!v) uhs_die("out of memory (process arguments)");
  uhs_push_root(rt,&root,&xs);
  for (;;) {
    xs = uhs_eval(rt,xs);
    if (uhs_info_at((W *)xs)->tag == 3) break;
    if (used + 1 == cap) {
      if (cap > SIZE_MAX / 2 / sizeof *v) uhs_die("too many process arguments");
      cap *= 2;
      v = realloc(v,cap * sizeof *v);
      if (!v) uhs_die("out of memory (process arguments)");
    }
    UhsBuf item = {0};
    uhs_buf_str(&item,"");
    uhs_b_string_bytes(rt,((W *)xs)[1],&item,0);
    v[used++] = item.data;
    v[used] = NULL;
    if (item.size != strlen(item.data)) { uhs_free_vector(v); v = NULL; break; }
    xs = ((W *)xs)[2];
  }
  uhs_pop_root(rt,&root);
  return v;
}

static void uhs_close_child_pipes(UhsChild *child) {
  for (int i = 0; i < 3; ++i) {
    if (child->pipes[i]) fclose(child->pipes[i]);
    child->pipes[i] = NULL;
  }
}

#ifdef _WIN32
static wchar_t *uhs_wide(const char *s, int len) {
  int n = MultiByteToWideChar(CP_UTF8,MB_ERR_INVALID_CHARS,s,len,NULL,0);
  if (n <= 0) return NULL;
  wchar_t *w = malloc((size_t)n * sizeof *w);
  if (!w) uhs_die("out of memory (Windows string)");
  if (!MultiByteToWideChar(CP_UTF8,MB_ERR_INVALID_CHARS,s,len,w,n)) { free(w); return NULL; }
  return w;
}

static W uhs_wide_string(UhsRT *rt, const wchar_t *w) {
  int n = WideCharToMultiByte(CP_UTF8,0,w,-1,NULL,0,NULL,NULL);
  if (n <= 0) uhs_die("invalid Windows string");
  char *s = malloc((size_t)n);
  if (!s) uhs_die("out of memory (Windows string)");
  WideCharToMultiByte(CP_UTF8,0,w,-1,s,n,NULL,NULL);
  W result = uhs_utf8_list(rt,(const unsigned char *)s,(size_t)n-1);
  free(s);
  return result;
}

/* Microsoft C argv rules: double backslashes only before a quote or the
   closing delimiter. No cmd.exe escaping is appropriate here. */
static void uhs_quote_argument(UhsBuf *line, const char *s) {
  if (line->size) uhs_buf_char(line,' ');
  uhs_buf_char(line,'"');
  for (;;) {
    size_t slashes = 0;
    while (*s == '\\') { ++slashes; ++s; }
    if (!*s || *s == '"') slashes *= 2;
    while (slashes--) uhs_buf_char(line,'\\');
    if (!*s) break;
    if (*s == '"') uhs_buf_char(line,'\\');
    uhs_buf_char(line,*s++);
  }
  uhs_buf_char(line,'"');
}

static int uhs_spawn(UhsChild *child, char **argv, char **env, int mask) {
  UhsBuf cmd = {0}, block = {0};
  for (size_t i = 0; argv[i]; ++i) uhs_quote_argument(&cmd,argv[i]);
  wchar_t *line = uhs_wide(cmd.data,-1), *environment = NULL;
  free(cmd.data);
  if (!line) return EINVAL;
  if (env) {
    for (size_t i = 0; env[i]; ++i) uhs_buf_data(&block,env[i],strlen(env[i])+1);
    uhs_buf_char(&block,0);
    if (block.size < INT_MAX) environment = uhs_wide(block.data,(int)block.size+1);
    free(block.data);
    if (!environment) { free(line); return EINVAL; }
  }
  PROCESS_INFORMATION pi = {0};
  STARTUPINFOEXW si = {0};
  SECURITY_ATTRIBUTES sa = {sizeof sa,NULL,TRUE};
  HANDLE ends[3] = {NULL,NULL,NULL};
  HANDLE self = GetCurrentProcess();
  int err = EIO, initialized = 0;
  for (int i = 0; i < 3; ++i) {
    if (mask & (1 << i)) {
      HANDLE parent;
      if (!CreatePipe(i ? &parent : &ends[i],i ? &ends[i] : &parent,&sa,0)) goto done;
      if (!SetHandleInformation(parent,HANDLE_FLAG_INHERIT,0)) { CloseHandle(parent); goto done; }
      int fd = _open_osfhandle((intptr_t)parent,_O_TEXT | _O_NOINHERIT | (i ? _O_RDONLY : _O_WRONLY));
      if (fd < 0) { CloseHandle(parent); goto done; }
      child->pipes[i] = _fdopen(fd,i ? "r" : "w");
      if (!child->pipes[i]) { _close(fd); goto done; }
    } else {
      HANDLE std = GetStdHandle(i == 0 ? STD_INPUT_HANDLE : i == 1 ? STD_OUTPUT_HANDLE : STD_ERROR_HANDLE);
      if (!std || std == INVALID_HANDLE_VALUE) {
        ends[i] = CreateFileW(L"NUL",i ? GENERIC_WRITE : GENERIC_READ,
          FILE_SHARE_READ|FILE_SHARE_WRITE,&sa,OPEN_EXISTING,0,NULL);
        if (ends[i] == INVALID_HANDLE_VALUE) goto done;
      } else if (!DuplicateHandle(self,std,self,&ends[i],0,TRUE,DUPLICATE_SAME_ACCESS)) goto done;
    }
  }
  /* Inherit precisely the three child ends. Leaking a parent writer into a
     child would keep a redirected input alive after the caller's hClose. */
  SIZE_T bytes = 0;
  InitializeProcThreadAttributeList(NULL,1,0,&bytes);
  si.lpAttributeList = malloc(bytes);
  if (!si.lpAttributeList || !InitializeProcThreadAttributeList(si.lpAttributeList,1,0,&bytes)) goto done;
  initialized = 1;
  if (!UpdateProcThreadAttribute(si.lpAttributeList,0,PROC_THREAD_ATTRIBUTE_HANDLE_LIST,
      ends,sizeof ends,NULL,NULL)) goto done;
  si.StartupInfo.cb = sizeof si;
  si.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
  si.StartupInfo.hStdInput = ends[0];
  si.StartupInfo.hStdOutput = ends[1];
  si.StartupInfo.hStdError = ends[2];
  if (CreateProcessW(NULL,line,NULL,NULL,TRUE,EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT,
                     environment,NULL,&si.StartupInfo,&pi)) {
    CloseHandle(pi.hThread);
    child->process = (uintptr_t)pi.hProcess;
    err = 0;
  } else {
    DWORD code = GetLastError();
    if (code == ERROR_FILE_NOT_FOUND || code == ERROR_PATH_NOT_FOUND) err = ENOENT;
    if (code == ERROR_ACCESS_DENIED) err = EACCES;
  }
done:
  if (initialized) DeleteProcThreadAttributeList(si.lpAttributeList);
  free(si.lpAttributeList);
  for (int i = 0; i < 3; ++i) if (ends[i] && ends[i] != INVALID_HANDLE_VALUE) CloseHandle(ends[i]);
  free(line);
  free(environment);
  return err;
}

static int uhs_wait_child(UhsChild *child) {
  HANDLE handle = (HANDLE)child->process;
  DWORD code;
  if (WaitForSingleObject(handle,INFINITE) != WAIT_OBJECT_0 || !GetExitCodeProcess(handle,&code)) return EIO;
  CloseHandle(handle);
  child->status = (int)code;
  child->done = 1;
  return 0;
}

static int uhs_release_child(UhsChild *child) {
  uhs_close_child_pipes(child);
  if (!child->done) CloseHandle((HANDLE)child->process);
  return 1;
}

static W uhs_executable_path(UhsRT *rt) {
  wchar_t *path = malloc(32768 * sizeof *path);
  if (!path) uhs_die("out of memory (executable path)");
  DWORD n = GetModuleFileNameW(NULL,path,32768);
  W result = n && n < 32768 ? uhs_wide_string(rt,path) : uhs_file_failure(rt,EIO);
  free(path);
  return result;
}

static W uhs_environment(UhsRT *rt) {
  wchar_t *block = GetEnvironmentStringsW();
  if (!block) return uhs_file_failure(rt,EIO);
  W xs = UHS_NIL;
  UhsRoot root;
  uhs_push_root(rt,&root,&xs);
  for (wchar_t *s = block; *s; s += wcslen(s)+1) {
    if (*s == L'=') continue; /* Windows per-drive current directories */
    W item = uhs_wide_string(rt,s);
    xs = uhs_mk_cons(rt,item,xs);
  }
  uhs_pop_root(rt,&root);
  FreeEnvironmentStringsW(block);
  return xs;
}
#else
static int uhs_spawn(UhsChild *child, char **argv, char **env, int mask) {
  posix_spawn_file_actions_t actions;
  int err = posix_spawn_file_actions_init(&actions);
  if (err) return err;
  int ends[3] = {-1,-1,-1};
  for (int i = 0; i < 3; ++i) if (mask & (1 << i)) {
    int fd[2];
    if (pipe(fd)) { err = errno; goto done; }
    ends[i] = fd[i != 0];
    int parent = fd[i == 0];
    if (fcntl(parent,F_SETFD,FD_CLOEXEC) || fcntl(ends[i],F_SETFD,FD_CLOEXEC)) {
      err = errno; close(parent); goto done;
    }
    child->pipes[i] = fdopen(parent,i ? "r" : "w");
    if (!child->pipes[i]) { err = errno; close(parent); goto done; }
    err = posix_spawn_file_actions_adddup2(&actions,ends[i],i);
    if (err) goto done;
  }
  pid_t pid;
  err = posix_spawnp(&pid,argv[0],&actions,NULL,argv,env ? env : environ);
  if (!err) child->process = (uintptr_t)pid;
done:
  posix_spawn_file_actions_destroy(&actions);
  for (int i = 0; i < 3; ++i) if (ends[i] >= 0) close(ends[i]);
  return err;
}

static int uhs_exit_status(int status) {
  return WIFEXITED(status) ? WEXITSTATUS(status) : -WTERMSIG(status);
}

static int uhs_wait_child(UhsChild *child) {
  int status;
  while (waitpid((pid_t)child->process,&status,0) < 0) if (errno != EINTR) return errno;
  child->status = uhs_exit_status(status);
  child->done = 1;
  return 0;
}

static int uhs_release_child(UhsChild *child) {
  uhs_close_child_pipes(child);
  if (child->done) return 1;
  /* Never block the collector. Retry orphaned live children at the next GC. */
  pid_t r = waitpid((pid_t)child->process,NULL,WNOHANG);
  return r > 0 || (r < 0 && errno == ECHILD);
}

static W uhs_executable_path(UhsRT *rt) {
  char *s = NULL;
  for (size_t cap = 256; ; cap *= 2) {
    s = realloc(s,cap);
    if (!s) uhs_die("out of memory (executable path)");
    ssize_t n = readlink("/proc/self/exe",s,cap);
    if (n < 0) { int err = errno; free(s); return uhs_file_failure(rt,err); }
    if ((size_t)n < cap) {
      W path = uhs_utf8_list(rt,(const unsigned char *)s,(size_t)n);
      free(s);
      return path;
    }
    if (cap > SIZE_MAX/2) uhs_die("executable path too long");
  }
}

static W uhs_environment(UhsRT *rt) {
  W xs = UHS_NIL;
  UhsRoot root;
  uhs_push_root(rt,&root,&xs);
  for (char **s = environ; s && *s; ++s) {
    W item = uhs_utf8_list(rt,(const unsigned char *)*s,strlen(*s));
    xs = uhs_mk_cons(rt,item,xs);
  }
  uhs_pop_root(rt,&root);
  return xs;
}
#endif

/* File timestamps cross the heap boundary as checked Unix nanoseconds.
   Keep all OS handles and directory iteration state outside the moving GC. */
#ifdef _WIN32
static int uhs_win_error(void) {
  switch (GetLastError()) {
    case ERROR_FILE_NOT_FOUND: case ERROR_PATH_NOT_FOUND: return ENOENT;
    case ERROR_ALREADY_EXISTS: case ERROR_FILE_EXISTS: return EEXIST;
    case ERROR_ACCESS_DENIED: case ERROR_SHARING_VIOLATION: return EACCES;
    case ERROR_DIR_NOT_EMPTY: return ENOTEMPTY;
    default: return EIO;
  }
}

#define UHS_UNIX_EPOCH INT64_C(116444736000000000)
static W uhs_file_time(UhsRT *rt, FILETIME ft) {
  uint64_t ticks = ((uint64_t)ft.dwHighDateTime << 32) | ft.dwLowDateTime;
  if (ticks > (uint64_t)(UHS_UNIX_EPOCH + INT64_MAX/100) ||
      ticks < (uint64_t)(UHS_UNIX_EPOCH + INT64_MIN/100)) return uhs_file_failure(rt,ERANGE);
  return uhs_mk_int(rt,((int64_t)ticks-UHS_UNIX_EPOCH)*100);
}

static int uhs_create_dir(wchar_t *path, int parents) {
  if (CreateDirectoryW(path,NULL)) return 0;
  int err = uhs_win_error();
  if (err == ENOENT && parents) {
    size_t n = wcslen(path);
    while (n && (path[n-1] == L'/' || path[n-1] == L'\\')) --n;
    while (n && path[n-1] != L'/' && path[n-1] != L'\\') --n;
    if (n <= 1 || (n == 3 && path[1] == L':')) return err;
    wchar_t sep = path[n-1];
    path[n-1] = 0;
    err = uhs_create_dir(path,1);
    path[n-1] = sep;
    if (err || CreateDirectoryW(path,NULL)) return err;
    err = uhs_win_error();
  }
  if (err == EEXIST) {
    DWORD attr = GetFileAttributesW(path);
    if (attr != INVALID_FILE_ATTRIBUTES && (attr & FILE_ATTRIBUTE_DIRECTORY)) return 0;
  }
  return err;
}

static W uhs_dir_entries(UhsRT *rt, wchar_t *path) {
  size_t n = wcslen(path);
  wchar_t *pattern = malloc((n+3)*sizeof *pattern);
  if (!pattern) uhs_die("out of memory (directory)");
  wcscpy(pattern,path);
  wcscat(pattern,L"\\*");
  WIN32_FIND_DATAW item;
  HANDLE find = FindFirstFileW(pattern,&item);
  int err = find == INVALID_HANDLE_VALUE ? uhs_win_error() : 0;
  free(pattern);
  if (err) return uhs_file_failure(rt,err);
  W xs = UHS_NIL;
  UhsRoot root;
  uhs_push_root(rt,&root,&xs);
  do {
    W name = uhs_wide_string(rt,item.cFileName);
    xs = uhs_mk_cons(rt,name,xs);
  } while (FindNextFileW(find,&item));
  if (GetLastError() != ERROR_NO_MORE_FILES) err = uhs_win_error();
  FindClose(find);
  uhs_pop_root(rt,&root);
  return err ? uhs_file_failure(rt,err) : xs;
}

static W uhs_windows_file(UhsRT *rt, int op, wchar_t *path, int64_t arg) {
  int err = 0;
  if (op == L_CANONICAL) {
    wchar_t *full = malloc(32768*sizeof *full);
    if (!full) uhs_die("out of memory (full path)");
    DWORD n = GetFullPathNameW(path,32768,full,NULL);
    HANDLE h = CreateFileW(path,0,FILE_SHARE_READ|FILE_SHARE_WRITE|FILE_SHARE_DELETE,NULL,
                           OPEN_EXISTING,FILE_FLAG_BACKUP_SEMANTICS,NULL);
    if (h != INVALID_HANDLE_VALUE) {
      n = GetFinalPathNameByHandleW(h,full,32768,FILE_NAME_NORMALIZED);
      CloseHandle(h);
    }
    W result;
    if (!n || n >= 32768) result = uhs_file_failure(rt,EINVAL);
    else if (!wcsncmp(full,L"\\\\?\\UNC\\",8)) {
      full[6] = L'\\';
      result = uhs_wide_string(rt,full+6);
    } else result = uhs_wide_string(rt,!wcsncmp(full,L"\\\\?\\",4) ? full+4 : full);
    free(full);
    return result;
  }
  if (op == L_LIST_DIR) return uhs_dir_entries(rt,path);
  if (op == L_MAKE_DIR) err = uhs_create_dir(path,(int)arg);
  else if (op == L_REMOVE_FILE) { if (!DeleteFileW(path)) err = uhs_win_error(); }
  else if (op == L_REMOVE_DIR) { if (!RemoveDirectoryW(path)) err = uhs_win_error(); }
  else if (op == L_CHANGE_DIR) { if (!SetCurrentDirectoryW(path)) err = uhs_win_error(); }
  else if (op == L_SET_MTIME_NS) {
    HANDLE h = CreateFileW(path,FILE_WRITE_ATTRIBUTES,FILE_SHARE_READ|FILE_SHARE_WRITE|FILE_SHARE_DELETE,
                           NULL,OPEN_EXISTING,FILE_FLAG_BACKUP_SEMANTICS,NULL);
    if (h == INVALID_HANDLE_VALUE) return uhs_file_failure(rt,uhs_win_error());
    uint64_t ticks = (uint64_t)(arg/100 + UHS_UNIX_EPOCH);
    FILETIME ft = {(DWORD)ticks,(DWORD)(ticks >> 32)};
    if (!SetFileTime(h,NULL,NULL,&ft)) err = uhs_win_error();
    CloseHandle(h);
  } else {
    WIN32_FILE_ATTRIBUTE_DATA data;
    int ok = GetFileAttributesExW(path,GetFileExInfoStandard,&data);
    if (op == L_EXISTS_FILE || op == L_EXISTS_DIR)
      return uhs_bool(ok && ((data.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) != 0) == (op == L_EXISTS_DIR));
    if (!ok) return uhs_file_failure(rt,uhs_win_error());
    if (op == L_MTIME_NS) return uhs_file_time(rt,data.ftLastWriteTime);
    if (data.nFileSizeHigh > INT32_MAX) return uhs_file_failure(rt,ERANGE);
    return uhs_mk_int(rt,(int64_t)data.nFileSizeHigh * INT64_C(4294967296) + data.nFileSizeLow);
  }
  return err ? uhs_file_failure(rt,err) : UHS_UNIT;
}
#else
static W uhs_file_time(UhsRT *rt, struct timespec t) {
  if (t.tv_sec > (INT64_MAX-t.tv_nsec)/1000000000 || t.tv_sec < INT64_MIN/1000000000)
    return uhs_file_failure(rt,ERANGE);
  return uhs_mk_int(rt,(int64_t)t.tv_sec*1000000000 + t.tv_nsec);
}

static int uhs_create_dir(char *path, int parents) {
  if (!mkdir(path,0777)) return 0;
  int err = errno;
  if (err == ENOENT && parents) {
    size_t n = strlen(path);
    while (n && path[n-1] == '/') --n;
    while (n && path[n-1] != '/') --n;
    if (n <= 1) return err;
    path[n-1] = 0;
    err = uhs_create_dir(path,1);
    path[n-1] = '/';
    if (err || !mkdir(path,0777)) return err;
    err = errno;
  }
  struct stat st;
  return err == EEXIST && !stat(path,&st) && S_ISDIR(st.st_mode) ? 0 : err;
}

static W uhs_unix_file(UhsRT *rt, int op, char *path, int64_t arg) {
  int err = 0;
  if (op == L_CANONICAL) {
    char *full = realpath(path,NULL);
    if (!full) return uhs_file_failure(rt,errno);
    W result = uhs_utf8_list(rt,(const unsigned char *)full,strlen(full));
    free(full);
    return result;
  }
  if (op == L_LIST_DIR) {
    DIR *dir = opendir(path);
    if (!dir) return uhs_file_failure(rt,errno);
    W xs = UHS_NIL;
    UhsRoot root;
    uhs_push_root(rt,&root,&xs);
    for (;;) {
      errno = 0;
      struct dirent *entry = readdir(dir);
      if (!entry) { err = errno; break; }
      W item = uhs_utf8_list(rt,(const unsigned char *)entry->d_name,strlen(entry->d_name));
      xs = uhs_mk_cons(rt,item,xs);
    }
    uhs_pop_root(rt,&root);
    closedir(dir);
    return err ? uhs_file_failure(rt,err) : xs;
  }
  if (op == L_MAKE_DIR) err = uhs_create_dir(path,(int)arg);
  else if (op == L_REMOVE_FILE) { if (unlink(path)) err = errno; }
  else if (op == L_REMOVE_DIR) { if (rmdir(path)) err = errno; }
  else if (op == L_CHANGE_DIR) { if (chdir(path)) err = errno; }
  else if (op == L_SET_MTIME_NS) {
    struct timespec ts[2] = {{0,UTIME_OMIT},{(time_t)(arg/1000000000),(long)(arg%1000000000)}};
    if (ts[1].tv_nsec < 0) { --ts[1].tv_sec; ts[1].tv_nsec += 1000000000; }
    if (utimensat(AT_FDCWD,path,ts,0)) err = errno;
  } else {
    struct stat st;
    int ok = !stat(path,&st);
    if (op == L_EXISTS_FILE || op == L_EXISTS_DIR) return uhs_bool(ok && !!S_ISDIR(st.st_mode) == (op == L_EXISTS_DIR));
    if (!ok) return uhs_file_failure(rt,errno);
    if (op == L_FILE_SIZE) return uhs_mk_int(rt,st.st_size);
#ifdef __APPLE__
    return uhs_file_time(rt,st.st_mtimespec);
#else
    return uhs_file_time(rt,st.st_mtim);
#endif
  }
  return err ? uhs_file_failure(rt,err) : UHS_UNIT;
}
#endif

static int uhs_copy_metadata(const char *src, const char *dst) {
#ifdef _WIN32
  wchar_t *s = uhs_wide(src,-1), *d = uhs_wide(dst,-1);
  int err = !s || !d ? EINVAL : CopyFileW(s,d,FALSE) ? 0 : uhs_win_error();
  free(s);
  free(d);
  return err;
#else
  int in = open(src,O_RDONLY), out = -1, err = 0;
  struct stat before, after;
  if (in < 0) return errno;
  if (fstat(in,&before)) { err = errno; goto done; }
  if (!S_ISREG(before.st_mode)) { err = EINVAL; goto done; }
  out = open(dst,O_CREAT|O_WRONLY,0600);
  if (out < 0 || fstat(out,&after)) { err = errno; goto done; }
  if (!S_ISREG(after.st_mode) || (before.st_dev == after.st_dev && before.st_ino == after.st_ino)) {
    err = EINVAL; goto done;
  }
  if (ftruncate(out,0)) { err = errno; goto done; }
  for (;;) {
    char buf[16384];
    ssize_t n = read(in,buf,sizeof buf);
    if (!n) break;
    if (n < 0) { if (errno == EINTR) continue; err = errno; goto done; }
    for (ssize_t i = 0; i < n; ) {
      ssize_t m = write(out,buf+i,(size_t)(n-i));
      if (m < 0 && errno == EINTR) continue;
      if (m <= 0) { err = m < 0 ? errno : EIO; goto done; }
      i += m;
    }
  }
#ifdef __APPLE__
  struct timespec times[2] = {before.st_atimespec,before.st_mtimespec};
#else
  struct timespec times[2] = {before.st_atim,before.st_mtim};
#endif
  if (fchmod(out,before.st_mode & 0777) || futimens(out,times)) err = errno;
done:
  if (out >= 0 && close(out) && !err) err = errno;
  close(in);
  return err;
#endif
}

static W uhs_directory_io(UhsRT *rt, int op, W *a, W *b) {
  if (op == L_NOW_NS) {
#ifdef _WIN32
    FILETIME now;
    GetSystemTimeAsFileTime(&now);
#else
    struct timespec now;
    if (clock_gettime(CLOCK_REALTIME,&now)) return uhs_file_failure(rt,errno);
#endif
    return uhs_file_time(rt,now);
  }
  int64_t arg = op == L_SET_MTIME_NS || op == L_MAKE_DIR ? uhs_expect_int(rt,*b) : 0;
  UhsBuf buf = {0};
  uhs_b_string_bytes(rt,*a,&buf,0);
  if (!buf.size || strlen(buf.data) != buf.size) {
    free(buf.data);
    return op == L_EXISTS_FILE || op == L_EXISTS_DIR ? UHS_FALSE : uhs_file_failure(rt,EINVAL);
  }
  if (op == L_COPY_FILE) {
    UhsBuf dest = {0};
    uhs_b_string_bytes(rt,*b,&dest,0);
    int err = !dest.size || strlen(dest.data) != dest.size ? EINVAL : uhs_copy_metadata(buf.data,dest.data);
    free(dest.data);
    free(buf.data);
    return err ? uhs_file_failure(rt,err) : UHS_UNIT;
  }
#ifdef _WIN32
  wchar_t *name = uhs_wide(buf.data,-1);
  W result = name ? uhs_windows_file(rt,op,name,arg) : uhs_file_failure(rt,EINVAL);
  free(name);
#else
  W result = uhs_unix_file(rt,op,buf.data,arg);
#endif
  free(buf.data);
  return result;
}

static W uhs_platform_io(UhsRT *rt, int op, W *a, W *b, W *c) {
  if (op >= L_NOW_NS) return uhs_directory_io(rt,op,a,b);
  if (op == L_EXEC_PATH) return uhs_executable_path(rt);
  if (op == L_ENVIRONMENT) return uhs_environment(rt);
  if (op == L_SYSTEM) {
    UhsBuf buf = {0};
    uhs_b_string_bytes(rt,*a,&buf,0);
    if (!buf.size || strlen(buf.data) != buf.size) { free(buf.data); return uhs_file_failure(rt,EINVAL); }
    int code = system(buf.data), err = errno;
    free(buf.data);
    if (code == -1) return uhs_file_failure(rt,err);
#ifndef _WIN32
    code = uhs_exit_status(code);
#endif
    return uhs_mk_int(rt,code);
  }
  if (op == L_SPAWN) {
    int mask = (int)uhs_expect_int(rt,*c);
    char **argv = uhs_string_vector(rt,*a);
    *b = uhs_eval(rt,*b);
    int replace = uhs_info_at((W *)*b)->tag != 3;
    char **env = replace ? uhs_string_vector(rt,((W *)*b)[1]) : NULL;
    UhsChild *child = calloc(1,sizeof *child);
    if (!child) uhs_die("out of memory (child process)");
    int err = (!argv || !argv[0] || !*argv[0] || (replace && !env)) ? EINVAL : uhs_spawn(child,argv,env,mask);
    uhs_free_vector(argv);
    uhs_free_vector(env);
    if (err) { uhs_close_child_pipes(child); free(child); return uhs_file_failure(rt,err); }
    W *node = (W *)uhs_alloc(rt,2);
    child->next = uhs_children;
    uhs_children = child;
    node[0] = (W)&uhs_info_child;
    node[1] = (W)child;
    return (W)node;
  }
  *a = uhs_eval(rt,*a);
  if (UHS_ISIMM(*a) || uhs_info_at((W *)*a) != &uhs_info_child) uhs_die("expected ProcessHandle");
  UhsChild *child = (UhsChild *)((W *)*a)[1];
  if (op == L_CHILD_PIPE) {
    int64_t i = uhs_expect_int(rt,*b);
    if (i < 0 || i > 2 || !child->pipes[i]) return uhs_file_failure(rt,EBADF);
    FILE *file = child->pipes[i];
    child->pipes[i] = NULL;
    return uhs_adopt_stream(rt,file,i == 0,0);
  }
  int err = child->done ? 0 : uhs_wait_child(child);
  return err ? uhs_file_failure(rt,err) : uhs_mk_int(rt,child->status);
}
