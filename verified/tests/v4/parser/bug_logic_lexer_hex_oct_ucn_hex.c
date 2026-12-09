/*@ ensures \result == '\x041'; */
int f(void) { return 1025; }
int main(void) {
  /*@ assert hex_041: '\x041' == 1025; */
  /*@ assert wide_1234: L'\x1234' == 77309411380; */
  return f();
}
