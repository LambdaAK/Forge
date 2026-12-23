/* Forge compiler runtime — linked with clang-generated executables. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <sys/resource.h>
#include <pthread.h>
#include <signal.h>
#include <unistd.h>
#include <errno.h>
#include <spawn.h>
#include <sys/wait.h>
#include <sys/time.h>
#include <dirent.h>
#define GC_THREADS
#include <gc.h>

/* Memory is managed by the Boehm-Demers-Weiser conservative garbage
   collector: it finds pointers on the stack, in registers and in globals
   without help from the compiler. Strings are allocated "atomic" (their
   bytes are never scanned for pointers). */

/** With FORGE_RUNTIME_STATS set, print the peak memory use on exit
    (ru_maxrss is in bytes on macOS and in kilobytes on Linux). */
static void ls_report_stats(void) {
  struct rusage u;
  if (getrusage(RUSAGE_SELF, &u) == 0) {
#ifdef __APPLE__
    long kb = (long)(u.ru_maxrss / 1024);
#else
    long kb = (long)u.ru_maxrss;
#endif
    fprintf(stderr, "forge: max_rss_kb=%ld\n", kb);
  }
}

__attribute__((constructor)) static void ls_runtime_init(void) {
  GC_INIT();
  if (getenv("FORGE_RUNTIME_STATS"))
    atexit(ls_report_stats);
}

/* The program runs on a thread with a large stack (1 GiB by default,
   FORGE_STACK_MB to change it; the memory is only used as needed), so that
   non-tail recursion over long lists works. Running off its end is reported
   as a run-time error instead of a silent segmentation fault. */

int ls_program_main(void);

static char *ls_stack_lo, *ls_stack_hi;

static void ls_fault(int sig, siginfo_t *info, void *ctx) {
  (void)ctx;
  char *a = (char *)info->si_addr;
  if (ls_stack_lo && a >= ls_stack_lo - (1 << 20) && a < ls_stack_hi) {
    static const char msg[] =
        "error: runtime error: stack overflow (too deep a recursion; FORGE_STACK_MB sets the stack size)\n";
    fflush(stdout);
    if (write(2, msg, sizeof msg - 1) < 0) {}
    _exit(1);
  }
  signal(sig, SIG_DFL);
  raise(sig);
}

static void *ls_main_thread(void *arg) {
  size_t size = *(size_t *)arg;
  char here;
  ls_stack_hi = &here + 4096;
  ls_stack_lo = &here - size;
  static char alt[64 * 1024];
  stack_t ss = {0};
  ss.ss_sp = alt;
  ss.ss_size = sizeof alt;
  sigaltstack(&ss, NULL);
  struct sigaction sa = {0};
  sa.sa_sigaction = ls_fault;
  sa.sa_flags = SA_SIGINFO | SA_ONSTACK;
  sigemptyset(&sa.sa_mask);
  sigaction(SIGSEGV, &sa, NULL);
  sigaction(SIGBUS, &sa, NULL);
  int code = ls_program_main();
  fflush(stdout);
  exit(code);
  return NULL;
}

static int ls_argc;
static char **ls_argv;

int main(int argc, char **argv) {
  ls_argc = argc;
  ls_argv = argv;
  size_t size = (size_t)1 << 30;
  const char *mb = getenv("FORGE_STACK_MB");
  if (mb && atol(mb) > 0)
    size = (size_t)atol(mb) << 20;
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_t t;
  if (pthread_attr_setstacksize(&attr, size) != 0 || pthread_create(&t, &attr, ls_main_thread, &size) != 0)
    return ls_program_main();
  pthread_join(t, NULL);
  return 0;
}

/** Report a run-time error (like the interpreter: message on stderr, exit
    status 1) after flushing the program's output. */
static void ls_runtime_error(const char *msg) {
  fflush(stdout);
  fprintf(stderr, "error: runtime error: %s\n", msg);
  exit(1);
}

/** Strings are length-prefixed, so they can hold any byte, zero included.
    The final zero byte is not counted. The compiler emits literals with this
    layout. */
typedef struct {
  int64_t len;
  char bytes[];
} ls_str;

/** Called when a native [case] (or a refutable [let] pattern) matches no
    branch. [msg] is the whole message, with the place in the source. */
void ls_abort(const ls_str *msg) {
  fflush(stdout);
  fprintf(stderr, "error: %s\n", msg->bytes);
  exit(1);
}

/** Integer division and remainder with OCaml semantics: truncation toward
    zero, division by zero is a run-time error, INT64_MIN / -1 wraps. [msg]: what to
    report if [b] is zero. */
int64_t ls_idiv(int64_t a, int64_t b, const ls_str *msg) {
  if (b == 0)
    ls_abort(msg);
  if (b == -1)
    return (int64_t)(0 - (uint64_t)a);
  return a / b;
}

int64_t ls_imod(int64_t a, int64_t b, const ls_str *msg) {
  if (b == 0)
    ls_abort(msg);
  if (b == -1)
    return 0;
  return a % b;
}

static ls_str *ls_str_new(int64_t len) {
  ls_str *p = GC_MALLOC_ATOMIC(sizeof(ls_str) + (size_t)len + 1);
  if (!p)
    ls_runtime_error("out of memory");
  p->len = len;
  p->bytes[len] = 0;
  return p;
}

static ls_str *ls_str_of(const char *bytes, size_t len) {
  ls_str *p = ls_str_new((int64_t)len);
  memcpy(p->bytes, bytes, len);
  return p;
}

void ls_print(const ls_str *s) { fwrite(s->bytes, 1, (size_t)s->len, stdout); }

/** Byte by byte, then the shorter string first. */
int32_t ls_str_cmp(const ls_str *a, const ls_str *b) {
  int c = memcmp(a->bytes, b->bytes, (size_t)(a->len < b->len ? a->len : b->len));
  if (c != 0)
    return c < 0 ? -1 : 1;
  return (a->len > b->len) - (a->len < b->len);
}

void *ls_malloc(size_t n) {
  if (n == 0)
    n = 1;
  return GC_MALLOC(n);
}

/** Tagged sum type: discriminant + optional heap payload pointer. */
typedef struct {
  int64_t tag;
  void *payload;
} ls_variant;

void *ls_variant_mk(int64_t tag, void *payload) {
  ls_variant *p = (ls_variant *)GC_MALLOC(sizeof(ls_variant));
  if (!p)
    return NULL;
  p->tag = tag;
  p->payload = payload;
  return (void *)p;
}

int64_t ls_variant_tag(void *v) {
  if (!v)
    return -1;
  return ((ls_variant *)v)->tag;
}

void *ls_variant_payload(void *v) {
  if (!v)
    return NULL;
  return ((ls_variant *)v)->payload;
}

/** A new array: [n], then [n] copies of the [size] bytes at [first]. The
    collector looks for pointers in it only if it may have them. */
void *ls_array_make(int64_t n, const void *first, int64_t size, int64_t pointers) {
  if (n < 0) {
    fflush(stdout);
    fprintf(stderr, "error: runtime error: an array cannot have the length %lld\n", (long long)n);
    exit(1);
  }
  if (size > 0 && n > (INT64_MAX - 8) / size)
    ls_runtime_error("out of memory");
  size_t bytes = 8 + (size_t)n * (size_t)size;
  char *a = pointers ? GC_MALLOC(bytes) : GC_MALLOC_ATOMIC(bytes);
  if (!a)
    ls_runtime_error("out of memory");
  *(int64_t *)a = n;
  if (size == 8) {
    int64_t x, *to = (int64_t *)(a + 8);
    memcpy(&x, first, 8);
    for (int64_t i = 0; i < n; i++)
      to[i] = x;
  } else if (size > 0)
    for (int64_t i = 0; i < n; i++)
      memcpy(a + 8 + i * size, first, (size_t)size);
  return a;
}

/** [where] is as in [Loc.where]: "file:line", "in `f`" or "". */
void ls_array_no_index(int64_t i, int64_t n, const ls_str *where) {
  int inside = strncmp(where->bytes, "in ", 3) == 0;
  int before = where->len > 0 && !inside;
  fflush(stdout);
  fprintf(stderr, "error: %s%sruntime error: no index %lld in an array of length %lld%s%s\n",
          before ? where->bytes : "", before ? ": " : "", (long long)i, (long long)n, inside ? " " : "",
          inside ? where->bytes : "");
  exit(1);
}

void *ls_mkclos(void *code, void *env) {
  struct ls_clos {
    void *code;
    void *env;
  };
  struct ls_clos *p = (struct ls_clos *)GC_MALLOC(sizeof(struct ls_clos));
  if (!p)
    return NULL;
  p->code = code;
  p->env = env;
  return (void *)p;
}

ls_str *ls_int_to_str(int64_t x) {
  char buf[32];
  int n = snprintf(buf, sizeof buf, "%lld", (long long)x);
  return ls_str_of(buf, (size_t)n);
}

/* --- Forge Eq / Ord builtins (native compiler) --- */

/** Three-way comparison of floats (structural ==, <, … on Float). A NaN is
    unordered and gives 1; the compiler only tests == 0, < 0 and <= 0, and
    swaps the operands for > and >=, so those are all false on a NaN. */
int64_t ls_cmp_float(double a, double b) { return (a < b) ? -1 : (a == b) ? 0 : 1; }

/** The total order of [compare]: a NaN equals itself and is below every
    other float (as in the interpreter). */
int64_t ls_compare_float(double a, double b) {
  if (a != a || b != b)
    return (b != b) - (a != a);
  return (a > b) - (a < b);
}

/** Comparing function values is a run-time error (as in the interpreter). */
void ls_compare_functions(void) { ls_runtime_error("cannot compare functions"); }

int32_t ls_float_eq(double a, double b) { return (a == b) ? 1 : 0; }

void *ls_ordering_int32(int64_t a, int64_t b) {
  int64_t tag = (a < b) ? 0 : (a > b) ? 2 : 1;
  return ls_variant_mk(tag, NULL);
}

void *ls_ordering_char(int64_t a, int64_t b) {
  return ls_ordering_int32(a, b);
}

void *ls_ordering_str(const ls_str *a, const ls_str *b) {
  int c = ls_str_cmp(a, b);
  int64_t tag = (c < 0) ? 0 : (c > 0) ? 2 : 1;
  return ls_variant_mk(tag, NULL);
}

void *ls_ordering_bool(int8_t xa, int8_t xb) {
  int64_t a = xa ? 1 : 0;
  int64_t b = xb ? 1 : 0;
  return ls_ordering_int32(a, b);
}

void *ls_ordering_float(double a, double b) {
  int64_t tag;
  if (a < b)
    tag = 0;
  else if (a > b)
    tag = 2;
  else
    tag = 1;
  return ls_variant_mk(tag, NULL);
}

ls_str *ls_str_concat(const ls_str *a, const ls_str *b) {
  ls_str *p = ls_str_new(a->len + b->len);
  memcpy(p->bytes, a->bytes, (size_t)a->len);
  memcpy(p->bytes + a->len, b->bytes, (size_t)b->len);
  return p;
}

/* --- String and conversion builtins (native compiler) --- */

int64_t ls_str_length(const ls_str *s) { return s->len; }

/** [str_slice s start len], clamped to the string like the interpreter. */
ls_str *ls_str_slice(const ls_str *s, int64_t start, int64_t len) {
  int64_t n = s->len;
  if (start < 0)
    start = 0;
  if (start > n)
    start = n;
  if (len < 0)
    len = 0;
  if (len > n - start)
    len = n - start;
  return ls_str_of(s->bytes + start, (size_t)len);
}

/** List cell for a [List<Char>] (layout matches the compiler's
    [{ i64, i8* }] cons cells). */
typedef struct ls_char_cell {
  int64_t head;
  struct ls_char_cell *tail;
} ls_char_cell;

void *ls_string_to_list(const ls_str *s) {
  ls_char_cell *head = NULL;
  for (int64_t i = s->len - 1; i >= 0; i--) {
    ls_char_cell *c = GC_MALLOC(sizeof(ls_char_cell));
    if (!c)
      return NULL;
    c->head = (unsigned char)s->bytes[i];
    c->tail = head;
    head = c;
  }
  return head;
}

/** [string_of_list]: the string of a list of characters. */
ls_str *ls_list_to_string(ls_char_cell *l) {
  int64_t n = 0;
  for (ls_char_cell *c = l; c; c = c->tail)
    n++;
  ls_str *p = ls_str_new(n);
  int64_t i = 0;
  for (ls_char_cell *c = l; c; c = c->tail)
    p->bytes[i++] = (char)c->head;
  return p;
}

/** [int_to_char]: a character code (0 to 255) as a character. */
int64_t ls_int_to_char(int64_t x) {
  if (x < 0 || x > 255)
    ls_runtime_error("int_to_char: character code out of range");
  return x;
}

double ls_int_to_float(int64_t x) { return (double)x; }

/* Float arithmetic ([+.] [-.] [*.] [/.]) and [sqrt], [exp], [log]: IEEE
   doubles, like the interpreter's OCaml floats. */
double ls_fadd(double a, double b) { return a + b; }
double ls_fsub(double a, double b) { return a - b; }
double ls_fmul(double a, double b) { return a * b; }
double ls_fdiv(double a, double b) { return a / b; }
double ls_sqrt(double x) { return sqrt(x); }
double ls_exp(double x) { return exp(x); }
double ls_log(double x) { return log(x); }

/** Truncation toward zero (like OCaml's int_of_float for finite values). */
int64_t ls_float_to_int(double f) {
  if (f != f)
    return 0;
  if (f >= 9.2233720368547758e18)
    return INT64_MAX;
  if (f <= -9.2233720368547758e18)
    return INT64_MIN;
  return (int64_t)f;
}

/** [float_to_str]: the shortest %g form that reads back as the same double,
    with ".0" added to integral values (same strings as the interpreter). */
ls_str *ls_float_to_str(double f) {
  char buf[64];
  if (f != f)
    snprintf(buf, sizeof buf, "nan");
  else if (f == 1.0 / 0.0)
    snprintf(buf, sizeof buf, "inf");
  else if (f == -1.0 / 0.0)
    snprintf(buf, sizeof buf, "-inf");
  else {
    /* At least as many digits as the integer part has (-10.0, not -1e+01). */
    int start = 1;
    double a = f < 0 ? -f : f;
    if (a >= 1 && a < 1e16)
      for (; a >= 10; a /= 10)
        start++;
    for (int p = start; p <= 17; p++) {
      snprintf(buf, sizeof buf, "%.*g", p, f);
      if (strtod(buf, NULL) == f)
        break;
    }
    if (!strpbrk(buf, ".e"))
      strcat(buf, ".0");
  }
  return ls_str_of(buf, strlen(buf));
}

ls_str *ls_char_to_str(int64_t c) {
  char b = (char)c;
  return ls_str_of(&b, 1);
}

/** Ordering (LT | EQ | GT) from a three-way comparison result. */
void *ls_ordering_of_cmp(int64_t c) {
  return ls_variant_mk(c < 0 ? 0 : (c > 0 ? 2 : 1), NULL);
}

/* ------------------------------------------------------------------------ */
/* Input, files and arguments                                               */
/* ------------------------------------------------------------------------ */

/** A cell of a [List<String>]. */
typedef struct ls_string_cell {
  ls_str *head;
  struct ls_string_cell *tail;
} ls_string_cell;

static ls_string_cell *ls_cons_string(ls_str *head, ls_string_cell *tail) {
  ls_string_cell *c = GC_MALLOC(sizeof *c);
  if (!c)
    ls_runtime_error("out of memory");
  c->head = head;
  c->tail = tail;
  return c;
}

void *ls_args(void) {
  ls_string_cell *l = NULL;
  for (int i = ls_argc - 1; i > 0; i--)
    l = ls_cons_string(ls_str_of(ls_argv[i], strlen(ls_argv[i])), l);
  return l;
}

int64_t ls_eprint(const ls_str *s) {
  fflush(stdout);
  fwrite(s->bytes, 1, (size_t)s->len, stderr);
  return 0;
}

int64_t ls_exit(int64_t code) {
  fflush(stdout);
  exit((int)(code & 255));
}

/** All of [f] up to its end or, if [line], to a newline (left out). NULL if
    there is nothing to read ([line]) or on an error. */
static ls_str *ls_read(FILE *f, int line) {
  size_t cap = 256, n = 0;
  char *buf = malloc(cap);
  int c = EOF;
  if (!buf)
    ls_runtime_error("out of memory");
  while ((c = getc(f)) != EOF && !(line && c == '\n')) {
    if (n == cap && !(buf = realloc(buf, cap *= 2)))
      ls_runtime_error("out of memory");
    buf[n++] = (char)c;
  }
  ls_str *s = ferror(f) || (line && c == EOF && n == 0) ? NULL : ls_str_of(buf, n);
  free(buf);
  return s;
}

/** One line of the standard input, in a list; [] at the end. */
void *ls_read_line(void) {
  fflush(stdout);
  ls_str *s = ls_read(stdin, 1);
  return s ? ls_cons_string(s, NULL) : NULL;
}

/** The contents of a file, in a list; [] if it cannot be read. */
void *ls_read_file(const ls_str *path) {
  FILE *f = strlen(path->bytes) == (size_t)path->len ? fopen(path->bytes, "rb") : NULL;
  if (!f)
    return NULL;
  ls_str *s = ls_read(f, 0);
  fclose(f);
  return s ? ls_cons_string(s, NULL) : NULL;
}

static int64_t ls_write(const ls_str *path, const ls_str *s, const char *mode) {
  FILE *f = strlen(path->bytes) == (size_t)path->len ? fopen(path->bytes, mode) : NULL;
  if (!f)
    return 0;
  int ok = fwrite(s->bytes, 1, (size_t)s->len, f) == (size_t)s->len;
  return fclose(f) == 0 && ok;
}

int64_t ls_write_file(const ls_str *path, const ls_str *s) { return ls_write(path, s, "wb"); }
int64_t ls_append_file(const ls_str *path, const ls_str *s) { return ls_write(path, s, "ab"); }

/** The names in a folder, sorted, in a list; [] if it cannot be read. */
static int ls_by_name(const void *a, const void *b) { return ls_str_cmp(*(ls_str *const *)a, *(ls_str *const *)b); }

void *ls_list_dir(const ls_str *path) {
  DIR *d = strlen(path->bytes) == (size_t)path->len ? opendir(path->bytes) : NULL;
  if (!d)
    return NULL;
  size_t n = 0, room = 16;
  ls_str **names = GC_MALLOC(room * sizeof *names);
  for (struct dirent *e; names && (e = readdir(d));) {
    if (strcmp(e->d_name, ".") == 0 || strcmp(e->d_name, "..") == 0)
      continue;
    if (n == room)
      names = GC_REALLOC(names, (room *= 2) * sizeof *names);
    if (names)
      names[n++] = ls_str_of(e->d_name, strlen(e->d_name));
  }
  closedir(d);
  if (!names)
    ls_runtime_error("out of memory");
  qsort(names, n, sizeof *names, ls_by_name);
  ls_string_cell *l = NULL;
  while (n > 0)
    l = ls_cons_string(names[--n], l);
  return ls_cons_string((ls_str *)l, NULL); /* a list of one list */
}

/** The value of an environment variable, in a list; [] if there is none. */
void *ls_get_env(const ls_str *name) {
  int valid = strlen(name->bytes) == (size_t)name->len && !strchr(name->bytes, '=');
  const char *v = valid ? getenv(name->bytes) : NULL;
  return v ? ls_cons_string(ls_str_of(v, strlen(v)), NULL) : NULL;
}

/** Seconds since 1970. */
double ls_now(void) {
  struct timeval t;
  gettimeofday(&t, NULL);
  return (double)t.tv_sec + (double)t.tv_usec / 1e6;
}

/* Random numbers: SplitMix64, as in the interpreter, so that a seed gives the
   same numbers in both. */
static uint64_t ls_random_state;
static int ls_random_ready;

static uint64_t ls_random_bits(void) {
  if (!ls_random_ready) {
    double t = ls_now();
    memcpy(&ls_random_state, &t, sizeof t);
    ls_random_state ^= (uint64_t)getpid() << 32;
    ls_random_ready = 1;
  }
  uint64_t z = ls_random_state += 0x9E3779B97F4A7C15u;
  z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9u;
  z = (z ^ (z >> 27)) * 0x94D049BB133111EBu;
  return z ^ (z >> 31);
}

int64_t ls_random_seed(int64_t n) {
  ls_random_state = (uint64_t)n;
  ls_random_ready = 1;
  return 0;
}

/** From 0 to n - 1, each as likely as the others. */
int64_t ls_random_int(int64_t n) {
  if (n < 1) {
    fflush(stdout);
    fprintf(stderr, "error: runtime error: Random.int needs a number above 0, not %lld\n", (long long)n);
    exit(1);
  }
  int64_t limit = INT64_MAX - INT64_MAX % n, x;
  do
    x = (int64_t)(ls_random_bits() >> 1);
  while (x >= limit);
  return x % n;
}

/** From 0 to 1, without 1. */
double ls_random_float(void) { return (double)(ls_random_bits() >> 11) * 0x1p-53; }

extern char **environ;

/** Run a program, found on the PATH, and wait for it. Its exit status: 127 if
    it cannot be started, and 128 more than the signal that stopped it. */
int64_t ls_run_command(const ls_str *program, const ls_string_cell *args) {
  size_t n = 1;
  int valid = program->len > 0 && strlen(program->bytes) == (size_t)program->len;
  for (const ls_string_cell *a = args; a; a = a->tail, n++)
    valid = valid && strlen(a->head->bytes) == (size_t)a->head->len;
  fflush(stdout);
  if (!valid)
    return 127;
  char **argv = GC_MALLOC((n + 1) * sizeof *argv);
  if (!argv)
    ls_runtime_error("out of memory");
  argv[0] = (char *)program->bytes;
  n = 1;
  for (const ls_string_cell *a = args; a; a = a->tail)
    argv[n++] = (char *)a->head->bytes;
  argv[n] = NULL;
  pid_t pid;
  int status;
  if (posix_spawnp(&pid, program->bytes, NULL, NULL, argv, environ) != 0)
    return 127;
  while (waitpid(pid, &status, 0) < 0)
    if (errno != EINTR)
      return 127;
  return WIFSIGNALED(status) ? 128 + WTERMSIG(status) : WEXITSTATUS(status);
}

typedef struct ls_float_cell {
  double head;
  struct ls_float_cell *tail;
} ls_float_cell;

static const char *ls_digits(const char *p) {
  while (*p >= '0' && *p <= '9')
    p++;
  return p;
}

/** [-]digits[.digits][e[+-]digits] as a float, in a list; [] for anything
    else. */
void *ls_str_to_float(const ls_str *s) {
  const char *start = s->bytes + (s->bytes[0] == '-'), *p = ls_digits(start);
  if (p == start)
    return NULL;
  if (*p == '.')
    p = ls_digits(p + 1);
  if (*p == 'e' || *p == 'E') {
    const char *e = p + 1 + (p[1] == '+' || p[1] == '-'), *q = ls_digits(e);
    if (q > e)
      p = q;
  }
  if (p != s->bytes + s->len)
    return NULL;
  ls_float_cell *c = GC_MALLOC(sizeof *c);
  if (!c)
    ls_runtime_error("out of memory");
  c->head = strtod(s->bytes, NULL);
  c->tail = NULL;
  return c;
}
