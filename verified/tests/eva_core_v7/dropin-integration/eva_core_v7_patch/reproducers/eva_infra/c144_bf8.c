int main(void) {
  int __attribute__((FRAMA_C_BITFIELD_SIZE(8))) x = 0;
  return x + 1;
}
