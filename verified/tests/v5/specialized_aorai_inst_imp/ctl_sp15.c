int main(void) {
  int sum = 0;
  for (int i = 0; i < 10; i++) {
    if (i == 5) continue;
    sum += i;
  }
  //@ assert sum == 40;
  return sum;
}
