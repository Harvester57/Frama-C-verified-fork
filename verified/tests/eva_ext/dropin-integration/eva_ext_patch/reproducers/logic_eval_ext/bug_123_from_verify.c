volatile int nondet;
int a, b, g;

/*@ assigns *p \from \nothing; */
void f(int *p) {
  *p = g;
}

int main(void) {
  g = nondet;
  int *p = nondet ? &a : &b;
  f(p);
  return 0;
}
