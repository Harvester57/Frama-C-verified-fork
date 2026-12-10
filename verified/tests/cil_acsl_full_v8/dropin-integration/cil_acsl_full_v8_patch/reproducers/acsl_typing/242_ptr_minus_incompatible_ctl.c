/* Control for #242: compatible pointer subtraction (modulo qualifiers, arrays)
   is accepted cleanly. */
void f(const int *p, int *q, int a[4])
{
  /*@ assert p - q == 0 || p - a >= 0; */
}
int main(void) { return 0; }
