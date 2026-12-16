/* Smoke test for -eva-verified-termination -eva-termination-emit-variants + -wp.
   Includes an increasing bounded loop, a countdown loop, and a nested bounded loop,
   each with minimal WP loop invariants (no hand-written loop variant; the plugin
   emits verified ACSL loop variants automatically before WP runs). */

/*@ ensures \result == 45;
    assigns \nothing; */
int sum_up_to_10(void) {
  int s = 0;
  /*@ loop invariant 0 <= i <= 10;
      loop invariant s == i * (i - 1) / 2;
      loop assigns i, s; */
  for (int i = 0; i < 10; i++) {
    s += i;
  }
  return s;
}

/*@ ensures \result == 55;
    assigns \nothing; */
int sum_countdown_10(void) {
  int s = 0;
  /*@ loop invariant 0 <= i <= 10;
      loop invariant s == (10 - i) * (11 + i) / 2;
      loop assigns i, s; */
  for (int i = 10; i > 0; i--) {
    s += i;
  }
  return s;
}

/*@ ensures \result == 12;
    assigns \nothing; */
int nested_grid(void) {
  int acc = 0;
  /*@ loop invariant 0 <= i <= 3;
      loop invariant acc == i * 4;
      loop assigns i, acc; */
  for (int i = 0; i < 3; i++) {
    /*@ loop invariant 0 <= j <= 4;
        loop invariant acc == i * 4 + j;
        loop assigns j, acc; */
    for (int j = 0; j < 4; j++) {
      acc += 1;
    }
  }
  return acc;
}

int main(void) {
  int a = sum_up_to_10();
  int b = sum_countdown_10();
  int c = nested_grid();
  return a + b + c;
}
