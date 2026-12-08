/* Control for verified-sign (no live defect is catalogued for the sign
   domain itself; #117 belongs to Hcexprs and is replayed with
   verified-equality). Exercises assignments, calls with arguments, a loop
   and a comparison reduction. Concretely: p = -12, then p = 12; s = 285.
   Every assertion holds in every execution. */
static int sq(int a) { return a * a; }

int main(void)
{
  int x = 3, y = -4, s = 0;
  int i;
  for (i = 0; i < 10; i++) s = s + sq(i);
  int p = x * y;
  /*@ assert p < 0; */
  /*@ assert s >= 0; */
  if (s > 0) p = -p;
  /*@ assert p != 0; */
  return p;
}
