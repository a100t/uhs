/* cc -std=c99 build.c -o build && ./build
   The shipped C file is the entire compiler. Only maintenance commands
   need the source tree. Run from the repository root. */
#include <errno.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#ifdef _WIN32
#include <direct.h>
#include <windows.h>
#define MKDIR(p) _mkdir(p)
#define EXE ".exe"
#define CC "gcc"
#define LIBS ""
#define STACK "-Wl,--stack,1073741824"
#define RUN ".\\"
#define BIN "bin\\"
#else
#include <sys/stat.h>
#if defined(__unix__) || defined(__APPLE__)
#include <sys/resource.h>
#endif
#define MKDIR(p) mkdir(p,0777)
#define EXE ""
#define CC "cc"
#define LIBS "-lm"
#define STACK ""
#define RUN "./"
#define BIN "bin/"
#endif
#define SEED "bootstrap/uhs.c"
#define ROOT "uhs" EXE
#define DATA "bin/generated/Uhs/Runtime.hs"
#define COUNT(a) (sizeof(a)/sizeof((a)[0]))

static void die(const char *what) {
  fprintf(stderr,"build: %s\n",what);
  exit(EXIT_FAILURE);
}

static const char *setting(const char *name, const char *fallback) {
  const char *s = getenv(name);
  return s ? s : fallback;
}

/* Commands are fixed here. CC and flags are trusted local build settings. */
static int verbose = 1;
static void run(const char *fmt, ...) {
  char cmd[4096];
  va_list ap;
  va_start(ap,fmt);
  int n = vsnprintf(cmd,sizeof cmd,fmt,ap);
  va_end(ap);
  if (n < 0 || (size_t)n >= sizeof cmd) die("command too long");
  if (verbose) puts(cmd);
  fflush(stdout);
  time_t start = time(NULL);
  if (system(cmd) != 0) die(cmd);
  if (verbose) printf("  %.0fs\n",difftime(time(NULL),start));
}

static void compile(const char *files, const char *out) {
  run("%s %s %s %s -o %s %s",setting("CC",CC),
      setting("CFLAGS","-std=c99 -Os -s"),setting("STACK_FLAGS",STACK),
      files,out,setting("LDLIBS",LIBS));
}

static FILE *open_file(const char *name, const char *mode) {
  FILE *f = fopen(name,mode);
  if (!f) { perror(name); exit(EXIT_FAILURE); }
  return f;
}

static void finish(FILE *f) {
  if (ferror(f) || fclose(f)) die("file I/O error");
}

static void directory(const char *path) {
  if (MKDIR(path) && errno != EEXIST) { perror(path); exit(EXIT_FAILURE); }
}

/* Read text as bytes. Normalize CRLF, preserving lone CR and EOF. */
static int next(FILE *f) {
  int c = getc(f);
  if (c != '\r') return c;
  c = getc(f);
  if (c == '\n') return c;
  if (c != EOF && ungetc(c,f) == EOF) die("cannot unread byte");
  return '\r';
}

static int same(const char *x, const char *y) {
  FILE *a = open_file(x,"rb"), *b = open_file(y,"rb");
  int i, j;
  do { i = next(a); j = next(b); } while (i == j && i != EOF);
  finish(a);
  finish(b);
  return i == j;
}

/* The only generated Haskell is data. The manifest fixes module order on
   every host and keeps untracked files out of a release. */
static void embed(FILE *out, const char *path) {
  FILE *in = open_file(path,"rb");
  int c, n = 0;
  fputs("concat [\"",out);
  while ((c = next(in)) != EOF) {
    if (n == 512) { fputs("\",\n    \"",out); n = 0; }
    ++n;
    if (c == '\n') fputs("\\n",out);
    else if (c == '\t') fputs("\\t",out);
    else if (c < 32 || c > 126) die("use ASCII escapes in embedded sources");
    else {
      if (c == '"' || c == '\\') putc('\\',out);
      putc(c,out);
    }
  }
  fputs("\"]",out);
  finish(in);
}

static void sources(void) {
  static const char *const modules[] = {
    "Control.Concurrent.Async", "Control.Concurrent.QSem", "Control.Monad",
    "Control.Monad.Reader", "Control.Monad.State", "Control.Monad.State.Strict",
    "Control.Monad.Writer", "Data.Function", "Data.Hashable", "Data.IntMap",
    "Data.IntMap.Strict", "Data.IntSet", "Data.Map", "Data.Map.Internal",
    "Data.Map.Strict", "Data.Ord", "Data.Set", "System.Console.GetOpt",
    "Text.Parsec", "Text.Parsec.Error", "Text.Parsec.Pos", "Text.Parsec.Prim",
    "Text.Parsec.String", "Uhs.Base", "Uhs.Ratio", "Uhs.Tree"
  };
  static const char *const rt[][2] = {
    {"runtimeHeader","rt/uhs.h"}, {"runtimeImplementation","rt/rt.c"},
    {"runtimeUnicode","rt/unicode.h"}, {"runtimePlatform","rt/platform.h"}
  };
  directory("bin/generated");
  directory("bin/generated/Uhs");
  FILE *out = open_file(DATA,"wb");
  fputs("-- Generated data; edit rt/ or lib/base/ instead.\nmodule Uhs.Runtime where\n",out);
  for (size_t i = 0; i < COUNT(rt); ++i) {
    fprintf(out,"\n%s :: String\n%s = ",rt[i][0],rt[i][0]);
    embed(out,rt[i][1]);
    putc('\n',out);
  }
  fputs("\nlibrarySources :: [(String,String)]\nlibrarySources = [ ",out);
  for (size_t i = 0; i < COUNT(modules); ++i) {
    char path[256] = "lib/base/";
    size_t k = strlen(path);
    for (const char *s = modules[i]; *s; ++s) {
      if (k >= sizeof path - 4) die("module path too long");
      path[k++] = *s == '.' ? '/' : *s;
    }
    strcpy(path+k,".hs");
    fprintf(out,"%s(\"%s\", ",i ? "\n  , " : "",modules[i]);
    embed(out,path);
    putc(')',out);
  }
  fputs(" ]\n",out);
  finish(out);
}

/* A fixed point alone can reproduce the same miscompilation. Exercise a
   standalone program, then separate compilation in both optimization modes. */
static void smoke(const char *compiler) {
  run(RUN "%s --emit-c test/e2e/Hello.hs -o bin/smoke.c",compiler);
  compile("bin/smoke.c","bin/smoke" EXE);
  run(RUN BIN "smoke" EXE " > bin/smoke.out");
  if (!same("bin/smoke.out","test/e2e/Hello.expected")) die("Hello output mismatch");
}

static void check(const char *compiler) {
  static const char *const tests[] = {"e2e/Patterns","e2e/Classes","e2e/ModuleGraph","e2e/Features",
    "e2e/Overflow","e2e/ScalarEdges","e2e/BigInt","e2e/IntLoop","e2e/IntTree","e2e/MapSum",
    "e2e/Fusion","parity/GraphRules","parity/FusionFamilies","parity/KernelEquations"};
  smoke(compiler);
  compile("-DUHS_DEBUG_GC -DUHS_HEAP_WORDS=128 -DUHS_NO_INVOKE_FALLBACK -c rt/rt.c","bin/check.o");
  verbose = 0;
  for (size_t i = 0; i < COUNT(tests); ++i) {
    const char *name = tests[i];
    puts(name);
    char expected[128];
    snprintf(expected,sizeof expected,"test/%s.expected",name);
    for (int mode = 0; mode < 2; ++mode) {
      if (mode && !strcmp(name,"e2e/Fusion")) continue; /* 2^64 elements */
      run(RUN "%s %s--emit-module test/%s.hs -o bin/check.c",compiler,mode ? "--no-opt " : "",name);
      compile("bin/check.c bin/check.o","bin/check" EXE);
      run(RUN BIN "check" EXE " > bin/check.out");
      if (!same("bin/check.out",expected)) die(expected);
    }
  }
  /* A crash is not a successful rejection. Require the exact diagnostic. */
  char reject[256];
  snprintf(reject,sizeof reject,RUN "%s --emit-c test/errors/TypeMismatch.hs -o bin/reject.c > bin/reject.err 2>&1",compiler);
  if (system(reject) == 0 || !same("bin/reject.err","test/errors/TypeMismatch.expected"))
    die("expected a type error with the recorded diagnostic");
  verbose = 1;
  puts("Compiler checks passed.");
}

static void publish(const char *candidate) {
  FILE *src = open_file(candidate,"rb"), *dst = open_file(SEED ".tmp","wb");
  int c;
  while ((c = next(src)) != EOF) putc(c,dst);
  finish(src);
  finish(dst);
  if (!same(candidate,SEED ".tmp")) die("incomplete seed copy");
#ifdef _WIN32
  if (!MoveFileExA(SEED ".tmp",SEED,MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH))
    die("cannot replace seed");
#else
  if (rename(SEED ".tmp",SEED)) die("cannot replace seed");
#endif
  puts("Published " SEED);
}

static void bootstrap(int upgrade) {
  static const char *const stages[] = {SEED,"bin/stage1.c","bin/stage2.c","bin/stage3.c"};
  const char *compiler = BIN "candidate" EXE;
  if (*setting("UHS_HOME","")) die("unset UHS_HOME for reproducible bootstrap");
#ifdef RLIMIT_STACK
  /* A large whole-program job may exceed the shell's default stack. */
  struct rlimit limit;
  if (!getrlimit(RLIMIT_STACK,&limit)) {
    rlim_t goal = 1024u*1024u*1024u;
    if (limit.rlim_max != RLIM_INFINITY && limit.rlim_max < goal) goal = limit.rlim_max;
    if (limit.rlim_cur != RLIM_INFINITY && limit.rlim_cur < goal) {
      limit.rlim_cur = goal;
      if (setrlimit(RLIMIT_STACK,&limit)) perror("stack limit");
    }
  }
#endif
  sources();
  for (size_t i = 0; i < COUNT(stages)-1; ++i) {
    compile(stages[i],compiler);
    run(RUN "%s --emit-c -ibin/generated src/Main.hs -o %s",compiler,stages[i+1]);
    if (!upgrade && !same(SEED,stages[i+1])) die("stale seed; use build regen");
    if (i && same(stages[i],stages[i+1])) {
      puts("Fixed point verified.");
      check(compiler);
      if (upgrade && !same(SEED,stages[i])) publish(stages[i]);
      return;
    }
  }
  die("bootstrap did not converge; seed unchanged");
}

int main(int argc, char **argv) {
  const char *cmd = argc == 1 ? "build" : argv[1];
  if (argc > 2) die("expected one command");
  if (!strcmp(cmd,"build")) { compile(SEED,ROOT); return 0; }
  directory("bin");
  if (!strcmp(cmd,"sources")) sources();
  else if (!strcmp(cmd,"verify")) bootstrap(0);
  else if (!strcmp(cmd,"regen")) bootstrap(1);
  else if (!strcmp(cmd,"runtime")) compile("-DUHS_NO_INVOKE_FALLBACK -c rt/rt.c","uhs-rt.o");
  else if (!strcmp(cmd,"smoke")) smoke(ROOT);
  else if (!strcmp(cmd,"check")) check(ROOT);
  else die("usage: build [build|sources|verify|regen|runtime|smoke|check]");
  return 0;
}
