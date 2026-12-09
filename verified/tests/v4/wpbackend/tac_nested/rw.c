/*@ axiomatic A { logic integer h(integer a); logic integer g(integer a); predicate P(integer a); } */
/*@ assigns \nothing; ensures h(\result) == g(a); */ int k(int a);
/*@ requires P(g(y));
    ensures P(h(\result)); */
int f(int x, int y, int z) {
  int r = z;
  if (x > 0) r = k(y);
  return r;
}
