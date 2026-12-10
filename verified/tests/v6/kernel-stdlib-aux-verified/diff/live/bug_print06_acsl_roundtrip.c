void f(int a, int b, int x) {
  /*@ assert (a | b) \in { (a | b) }; */
  /*@ assert "123": x == x; */
  (void)a;
  (void)b;
  (void)x;
}

int main(void) {
  f(3, 5, 7);
  return 0;
}
