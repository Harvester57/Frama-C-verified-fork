int x;
int *gp;

/*@ assigns gp \from \nothing; */
void init(void) {
  gp = &x;
}

/*@ assigns *gp \from \nothing; */
void set(void) {
  *gp = 2;
}

int main(void) {
  init();
  x = 1;
  set();
  //@ assert A: x == 1;
  return 0;
}
