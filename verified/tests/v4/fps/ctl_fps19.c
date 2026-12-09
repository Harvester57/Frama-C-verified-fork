int main(int x) {
  /*@ assert A_pre: x > 0; */
  x = x - 10;
  /*@ assert A_post: x > 0; */
  return x;
}
