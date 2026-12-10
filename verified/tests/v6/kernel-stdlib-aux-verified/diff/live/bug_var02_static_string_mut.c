#include <stdio.h>

char fmt1[10] = "abcd";
char fmt2[10] = "abcd";

int main(void) {
  int x = 1;
  int n = 0;
  fmt1[0] = '%';
  fmt1[1] = 'd';
  fmt1[2] = '\0';
  sscanf("42", fmt1, &x);
  /*@ assert bug_mut_x: x == 1; */
  fmt2[2] = '%';
  fmt2[3] = 'n';
  fmt2[4] = '\0';
  printf(fmt2, &n);
  /*@ assert bug_mut_n: n == 0; */
  return x + n;
}
