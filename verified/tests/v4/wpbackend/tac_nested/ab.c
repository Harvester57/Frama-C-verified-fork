/*@ axiomatic A { logic integer h(integer a); logic integer g(integer a); } */
/*@ assigns \nothing; exits \true; ensures h(a) < 6; */ int k(int a);
/*@ requires h(y) > 2*g(y) && g(y) > 3;
    exits \true;
    ensures \false; */
int f(int x, int y) {
  if (x > 0) k(y);
  return 0;
}
