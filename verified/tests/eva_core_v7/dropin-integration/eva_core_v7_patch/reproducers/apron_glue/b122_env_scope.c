int main(void) {
  int sum = 0;
  for (int i = 0; i < 3; i++) {
    int local_v = i + 1;
    sum = sum + local_v;
  }
  /*@ assert sum == 6; */
  return sum;
}
