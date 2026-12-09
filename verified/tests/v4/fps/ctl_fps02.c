int x, y, a, b;
/*@ assigns x \from b;
    assigns y \from a; */
void f(void);
int main(void) {
  f();
  return x + y;
}
