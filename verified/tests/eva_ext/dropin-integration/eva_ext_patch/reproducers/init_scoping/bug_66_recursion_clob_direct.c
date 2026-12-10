int res = 0;
void f(int n, int *px, int **pp) {
  int x = n;
  int *p = 0;
  if (n == 2) {
    f(1, &x, &p);
    res = *p;
    /*@ assert res == 2; */
  } else if (n == 1) {
    *pp = px;
  }
}
int main(void) { f(2, 0, 0); return res; }
