struct Empty {};
union U { int a; struct Empty e; };

int main(void) {
  union U u = { 1 };
  struct Empty *p = (struct Empty *)((char *)&u + sizeof(u));
  struct Empty e2 = *p;
  (void)e2;
  return 0;
}
