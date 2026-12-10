volatile int nd;
int main(void) {
  int c = 0;
  for (int i = 0; i < 3; i++)
    if (nd) c++;
  return c;
}
