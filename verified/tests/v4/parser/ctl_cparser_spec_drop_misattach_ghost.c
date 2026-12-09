int main(void) {
  //@ ghost int g = 0;
  /*@ assigns g; ensures g == 1; */
  /*@ ghost { g = 1; g = 2; } */
  return 0;
}
