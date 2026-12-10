/* Intentionally demonstrates C99 6.5p2 unsequenced write-write UB via &s.x
 * that Undefined_sequence.check_sequences silently misses because it checks
 * only v.vaddrof and ignores field f.faddrof. */
struct S { int x; int y; };

int main(void) {
  struct S s = {0, 0};
  int *p = &s.x;
  return (s.x = 1) + (*p = 2);
}
