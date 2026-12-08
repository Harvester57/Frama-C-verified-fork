/* Crash 1 (MultidimGlue_core): index containing pointer difference p - b
 * aborts native multidim in Cell_oracle (exit 4); verified-multidim stays sound. */
int b[10];

int main(void) {
  int a[10] = {0};
  int *p = &b[3];
  int i = 2;
  a[i + (p - b)] = 7;
  i = 1;
  /*@ assert a[5] == 7; */
  return a[5];
}
