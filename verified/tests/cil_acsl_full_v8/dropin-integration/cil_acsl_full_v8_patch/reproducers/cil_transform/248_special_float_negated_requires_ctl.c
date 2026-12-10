/* Control for #248: valid call f(2.0) satisfies the non-NaN behavior precondition. */
/*@ assigns \result \from x;
    behavior nan:
      assumes x < 0;
      requires x > -10;
      ensures \is_NaN(\result);
    behavior ok:
      assumes x >= 0;
      ensures \result == x; */
double f(double x);

int main(void)
{
  double r = f(2.0);
  (void)r;
  return 0;
}
