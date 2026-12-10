struct Empty {};
union U2 { struct Empty e; int a; };

int main(void) {
  union U2 u = { {} };
  struct Empty *p = (struct Empty *)((char *)&u + sizeof(u));
  struct Empty e2 = *p;
  (void)e2;
  return 0;
}
