int g_x;
void main(int a, int b, int n) {
  int i = 0, x = 0, k = (a == 0);
  while (i < n) {
    /*@ split k; */
    if (b) { x = 1; } else { if (k == 0) x = 2; else x = 3; }
    if (i == 0) break;
    i++;
  }
  g_x = x;
}
