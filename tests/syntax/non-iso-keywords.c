/* run.config
   STDOPT:
*/

int f1(int *restrict a, int *restrict b);
int f1(int *__restrict a, int *__restrict__ b);
int f2(const int *a, const int *b);
int f2(__const int *a, __const__ int *b);
int f3(volatile int *a, volatile int *b);
int f3(__volatile int *a, __volatile__ int *b);
inline __inline __inline__ signed int f4(__signed a, __signed__  b) {
  asm("foo");
  __asm__("foo");
  typeof(int) c;
  return a + b;
}
int g1 __attribute__((unused));
int g2 __attribute((unused));

int main() {
  int a = 1, b = 2;
  f4(f1(&a, &b), f2(&b, &a) + f3(&a, &a));
}
