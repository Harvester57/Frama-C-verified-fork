/* Issue #242: pointer subtraction p - q between incompatible pointee types
   (int * - char *) must be rejected instead of silently casting q. */
void f(int *p, char *q)
{
  /*@ assert p - q == 1; */
}
int main(void) { return 0; }
