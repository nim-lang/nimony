#include <string.h>

struct inner { char c; };
struct storage { char c; char a[4]; struct inner n; char *p; const char *s; };
union overlay { char c; int i; };

static char storage_buf[2] = {(char)0xff, 0};
static char storage_global = (char)0xff;

static struct storage make_storage(void) {
  struct storage r;
  memset(&r, 0xff, sizeof r);
  r.p = storage_buf;
  r.s = storage_buf;
  return r;
}

static union overlay make_overlay(void) {
  union overlay r;
  memset(&r, 0xff, sizeof r);
  return r;
}

static char make_char(void) { return (char)0xff; }
