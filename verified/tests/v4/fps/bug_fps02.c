int x, y, a, b;
/*@ assigns x \from b;
    assigns *p \from a; */
void f(int *p);
int main(int c) {
  int *p = c ? &x : &y;
  f(p);
  return x;
}
