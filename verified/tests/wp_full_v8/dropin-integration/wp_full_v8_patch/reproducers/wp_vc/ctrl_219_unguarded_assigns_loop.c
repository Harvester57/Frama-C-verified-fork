int y;
/*@ assigns y; */
void f(void) {
  y = 0; int i;
  /*@ loop invariant 0 <= i <= 10; loop assigns i; loop variant 10 - i; */
  for (i = 0; i < 10; i++) {}
  //@ assert A: y == 0;
}
