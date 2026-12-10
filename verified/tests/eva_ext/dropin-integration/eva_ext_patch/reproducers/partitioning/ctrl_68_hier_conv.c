int g = 0;
void f(void) {
  for (int i = 0; i < 200; i++)
    for (int j = 0; j < 200; j++)
      if (i == 0) g = 42;
}
int main(void) {
  g = 0;
  f();
  g = 99;
  f();
  /*@ assert g == 99; */
  return 0;
}
