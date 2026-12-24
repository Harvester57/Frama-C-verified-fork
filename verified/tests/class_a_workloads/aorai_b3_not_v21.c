int flag = 0;

/*@ assigns flag; */
int step(void) {
  flag++;
  return flag;
}

/*@ assigns flag;
    behavior foo:
      assigns flag; */
int main(void) {
  /*@ assigns flag; */
  flag++;
  /*@ assigns flag; */
  step();
  return flag;
}
