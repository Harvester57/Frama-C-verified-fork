int y;
/*@ requires 0 <= c <= 1;
    assigns y;
    behavior B:
      assumes c == 1;
    behavior O:
      assumes c != 1;
    complete behaviors;
    disjoint behaviors;
*/
void f(int c) {
  y = 0;
  int i;
  /*@ loop invariant 0 <= i <= 10;
      for B: loop assigns i;
      loop variant 10 - i;
  */
  for (i = 0; i < 10; i++) { if (c != 1) y = 1; }
  //@ assert A: y == 0;
}
int main(void) { f(0); return y; }
