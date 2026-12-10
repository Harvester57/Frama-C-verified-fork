/* Issue #247: -inline-calls f keeps \at(g, Pre) referring to main's Pre (g == 0)
   instead of f's call-site Pre (g == 5). */
int g = 0;
void f(void)
{
  /*@ assert \at(g, Pre) == 0; */
  g++;
}
int main(void)
{
  g = 5;
  f();
  return g;
}
