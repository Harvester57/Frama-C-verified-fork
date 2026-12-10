/* Issue #249: contract_special_float merge overwrites default assigns \nothing
   with ok's assigns g, allowing WP to prove a function that writes global g. */
int g;
/*@ assigns \nothing;
    behavior nan:
      assumes x < 0;
      ensures \is_NaN(\result);
    behavior ok:
      assumes x >= 0;
      assigns g;
      ensures \result == x;
    complete behaviors nan, ok;
    disjoint behaviors nan, ok; */
double f(double x)
{
  g = 1;
  return x;
}
