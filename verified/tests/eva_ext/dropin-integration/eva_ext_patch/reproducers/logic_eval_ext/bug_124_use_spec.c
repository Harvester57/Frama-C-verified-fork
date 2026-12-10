int g;

/*@ assigns \nothing;
    ensures g == \old(g); */
void f(void) {
  g++;
}

int main(void) {
  g = 0;
  f();
  return g;
}
