volatile int nondet;
/*@ assigns \result \from a, b;
    behavior never:
      assumes a != b;
      requires a == 5;
      ensures \result == 1; */
int f(int a, int b);

int main(void) {
  int a = nondet % 2;
  int b = a;
  return f(a, b);
}
