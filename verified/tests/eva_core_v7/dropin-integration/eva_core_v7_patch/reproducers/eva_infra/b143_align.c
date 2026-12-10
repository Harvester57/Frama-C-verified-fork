int main(void) {
  char buf[8] = {0};
  char *cp = &buf[1];
  int *ip;
  ip = (int *)cp;
  return 0;
}
