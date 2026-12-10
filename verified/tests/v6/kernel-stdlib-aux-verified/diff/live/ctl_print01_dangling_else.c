static int classify(int a, int n, int d) {
  int x = 0;
  if (a) {
    while (n > 0) {
      if (d) break;
      n--;
    }
  } else {
    x = 2;
  }
  return x;
}

int main(void) {
  return classify(0, 0, 0);
}
