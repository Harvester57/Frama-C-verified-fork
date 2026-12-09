typedef int T;
int main(void) {
  int x = _Generic((void (*)(int (T)))0,
                   void (*)(int (*)(int)): 1,
                   void (*)(int): 2);
  /*@ assert wrong_match: x == 2; */
  return x;
}
