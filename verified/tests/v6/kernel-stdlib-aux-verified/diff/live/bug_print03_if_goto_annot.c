int f(int c) {
  int x = 0;
  if (c) {
    x = 1;
  } else {
    /*@ requires \false;
        ensures \true; */
    goto done;
  }
done:
  return x;
}

int main(void) { return f(1); }
