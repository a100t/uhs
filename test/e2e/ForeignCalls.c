#include <string.h>

static int state;
static char label[] = "item 0";
void test_set(int n) { state = n; label[5] = (char)('0'+n); }
int test_get(void) { return state; }
const char *test_name(void) { return label; }
double test_measure(const char *s, double k) { return strlen(s) * k; }
