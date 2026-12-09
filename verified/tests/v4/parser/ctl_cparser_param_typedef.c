typedef int T;
int main(void) {
  int x = _Generic((void (*)(int (*)(T)))0,
                   void (*)(int (*)(int)): 1,
                   void (*)(int): 2);
  /*@ assert right_match: x == 1; */
  return x;
}
