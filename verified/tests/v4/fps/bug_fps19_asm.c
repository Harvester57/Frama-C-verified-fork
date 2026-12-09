int main(int x) {
  /*@ assert A_pre: x > 0; */
  __asm__("" : "=r"(x));
  /*@ assert A_post: x > 0; */
  return x;
}
