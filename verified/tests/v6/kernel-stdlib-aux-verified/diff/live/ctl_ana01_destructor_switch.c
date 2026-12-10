int f(int x) {
  int r = 0;
  {
    int arr[4];
    arr[0] = 42;
    switch (x) {
      case 1: r = arr[0]; break;
      default: goto out;
    }
    r += 1;
  }
out:
  return r;
}

int main(void) {
  int res = f(0);
  /*@ assert ctl_false_eq_1: res == 1; */
  return res;
}
