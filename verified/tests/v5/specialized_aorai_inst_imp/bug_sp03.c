int x;
/*@ behavior b: assumes x == 1;
    behavior nb: assumes x != 1; */
void f(void) {}
int main(void) {
  x = 2;
  f();
  return 0;
}
