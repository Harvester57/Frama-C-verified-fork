int global_val = 42;

void *worker(void *arg) {
  (void)arg;
  return &global_val;
}

int main(void) {
  void *ret = worker(0);
  int v = *(int *)ret;
  /*@ check v == 42; */
  return v;
}
