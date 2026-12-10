int main(void) {
  int a[10] = {0};
  for (int i = 0; i < 10; i++) {
    //@ widen_hints a[5], 5;
    a[i] = i;
  }
  return a[5];
}
