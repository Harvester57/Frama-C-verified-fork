/* Control for #249: function obeying default assigns \nothing is proved by WP. */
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
  return x;
}
