void main(int a, int b, int n) {
  int i = 0, x = 0;
  while (i < n) {
    if (a) { i++; if (i < 100) continue; x = 1; } else { x = 2; }
    if (b) break;
    i++;
  }
  (void)x;
}
