int y;
/*@ assigns y; */
void f(int c) {
  y = 0;
  /*@ behavior X:
        assumes c == 1;
        assigns \nothing;
  */
  __asm__ volatile ("movl $1, %0" : "=m"(y));
  //@ assert A: y == 0;
}
int main(void) { f(0); return y; }
