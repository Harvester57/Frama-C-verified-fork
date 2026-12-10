volatile int nondet;

/*@ behavior never:
      assumes a != b;
*/
int f(int a, int b) {
  int r = a - b;
  //@ assert a != b ==> a == 7;
  return r;
}

int main(void) {
  int a = nondet % 2;
  int b = a;
  return f(a, b);
}
