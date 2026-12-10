/* Issue #248: contract_special_float negates requires || assumes instead of !assumes,
   hiding the violated call f(-20.0) under default -warn-special-float non-finite. */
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
  double r = f(-20.0);
  (void)r;
  return 0;
}
