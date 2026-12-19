/* Issue #96 reproducer: freopen and fdopen assign FILE structs from &__fc_fopen
 * (Eva garbled mix) and freopen's return contract contradicts ISO C / POSIX
 * for standard streams such as stdin.
 */
#include <stdio.h>

int test_freopen_fopen(void) {
  FILE *f = fopen("/dev/null", "r");
  if (!f) return 1;
  FILE *g = freopen("/dev/null", "r", f);
  if (!g) return 2;
  int c = getc(g);
  fclose(g);
  return c;
}

int test_freopen_stdin(void) {
  FILE *f = freopen("/dev/null", "r", stdin);
  if (f != NULL) {
    /*@ check eq_stdin: f == stdin; */
    if (f == stdin) {
      /*@ check branch_reached: \true; */
      return getc(f);
    }
  }
  return 1;
}

int test_fdopen(void) {
  FILE *f = fdopen(3, "r");
  if (!f) return 1;
  int c = getc(f);
  fclose(f);
  return c;
}

volatile int nondet;

int main(void) {
  if (nondet) return test_freopen_fopen();
  if (nondet) return test_freopen_stdin();
  return test_fdopen();
}
