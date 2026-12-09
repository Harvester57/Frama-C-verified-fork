int main(void) {
  int x = 0;
  __asm__ goto ("jmp %l0" : : : : target);
  x = 1;
target:
  //@ assert A: x == 1;
  return x;
}
