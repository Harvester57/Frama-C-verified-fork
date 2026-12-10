union U { const int a; int b; };
union U u = { 42 };
int main(void) {
  int r = u.b;
  /*@ assert r == 42; */
  return r;
}
