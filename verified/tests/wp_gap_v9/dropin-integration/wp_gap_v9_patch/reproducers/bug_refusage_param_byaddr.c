int x;
int *gp;

/*@ requires &p != \null;
  @ assigns gp \from p;
  @ ensures gp == p;
  @*/
void store_ptr(int *p) {
  gp = p;
}

/*@ assigns *gp; */
void write_gp(void) {
  *gp = 2;
}

int main(void) {
  store_ptr(&x);
  x = 1;
  write_gp();
  //@ assert A: x == 1;
  return 0;
}
