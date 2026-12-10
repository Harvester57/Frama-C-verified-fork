void *g;
/*@ assigns g \from p;
    assigns \result \from p; */
unsigned long my_offset(void *p);
void helper(void) {
  int local = 42;
  (void)my_offset(&local);
}
int main(void) {
  helper();
  void *q = g;
  return q != 0;
}
