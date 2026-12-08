/* Issue #31: Memexec overwrite/reuse leaves caller array bounds referencing
 * callee-modified global g stale on second cached call to inc().
 * Concretely a[3] == 7 is true. Native multidim marks r == 7 Dead/Invalid. */
int a[10];
int g;
volatile int nd;

void inc(void) { g++; }

int main(void) {
  g = 3;
  a[g] = 7;
  if (nd) {
    inc();
  } else {
    inc();
    int r = a[3];
    /*@ assert r == 7; */
    return r;
  }
  return a[3];
}
