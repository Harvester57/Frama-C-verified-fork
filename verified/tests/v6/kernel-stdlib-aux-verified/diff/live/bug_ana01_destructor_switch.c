int f(int n, int x) {
  int r = 0;
  {
    int vla[n];
    vla[0] = 42;
    switch (x) {
      case 1: r = vla[0]; break;
      default: goto out;
    }
    r += 1;
  }
out:
  return r;
}

int main(void) {
  int res = f(4, 0);
  /*@ assert bug_skipped_default: res == 1; */
  return res;
}
