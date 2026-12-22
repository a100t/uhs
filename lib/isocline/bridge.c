/* Synchronous callbacks. A Haskell CompletionEnv is an invocation number,
   never a C pointer: retaining one after a callback cannot access a stale
   stack frame or a later completion session. */
#include <isocline.h>
#include <limits.h>
#include <stdint.h>
#include <string.h>

extern int uhs_callback_string(int, const char *);

static ic_completion_env_t *completion;
static ic_highlight_env_t *highlight;
static const char *original;
static int generation, current;
static char *line;

static void on_complete(ic_completion_env_t *env, const char *prefix) {
  if (generation == INT_MAX) return;
  ic_completion_env_t *prev = completion;
  int saved = current;
  current = ++generation;
  completion = env;
  uhs_callback_string(*(int *)ic_completion_arg(env),prefix);
  completion = prev;
  current = saved;
}

static void on_highlight(ic_highlight_env_t *env, const char *input, void *arg) {
  ic_highlight_env_t *prev = highlight;
  const char *saved = original;
  highlight = env;
  original = input;
  uhs_callback_string(*(int *)arg,input);
  highlight = prev;
  original = saved;
}

int uhs_ic_current(void) { return current; }
void uhs_ic_highlight(const char *fmt) {
  if (highlight) ic_highlight_formatted(highlight,original,fmt);
}

int uhs_ic_add(int id, const char *prefix, const char *text, const char *display, const char *help) {
  if (!completion || id != current || strlen(prefix) > LONG_MAX) return 0;
  return ic_add_completion_prim(completion,text,*display ? display : NULL,*help ? help : NULL,(long)strlen(prefix),0);
}

void uhs_ic_filename(int id, const char *input, int sep, const char *roots, const char *ext) {
  if (completion && id == current)
    ic_complete_filename(completion,input,(char)sep,*roots ? roots : NULL,*ext ? ext : NULL);
}

void uhs_ic_history(const char *path, int entries) { ic_set_history(*path ? path : NULL,entries); }
int uhs_ic_autotab(int enable) { return ic_enable_auto_tab(enable != 0); }

/* The FFI copies a returned CString before the next foreign call. Release
   reports whether the line existed, distinguishing EOF from "". */
const char *uhs_ic_read(const char *prompt, int complete, int color) {
  if (line) { ic_free(line); line = NULL; }
  line = ic_readline_ex(prompt,complete ? on_complete : NULL,&complete,color ? on_highlight : NULL,&color);
  return line ? line : "";
}

int uhs_ic_release(void) {
  if (!line) return 0;
  ic_free(line);
  line = NULL;
  return 1;
}
