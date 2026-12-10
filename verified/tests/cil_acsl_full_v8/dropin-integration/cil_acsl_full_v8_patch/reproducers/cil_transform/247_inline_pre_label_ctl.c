/* Control for #247: when g == 5 at both caller and callee entry, \at(g, Pre) == 5 is valid. */
int g = 5;
void f(void)
{
  /*@ assert \at(g, Pre) == 5; */
  g++;
}
int main(void)
{
  f();
  return g;
}
