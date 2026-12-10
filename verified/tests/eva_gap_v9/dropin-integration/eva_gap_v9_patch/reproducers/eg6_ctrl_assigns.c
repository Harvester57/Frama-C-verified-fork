/*@ requires n >= 0;
    assigns \nothing; */
int rec(int n) {
  if (n == 5) return rec(4);
  if (n == 4) return rec(3);
  return rec(n - 10);
}

int main(void) {
  return rec(5);
}
