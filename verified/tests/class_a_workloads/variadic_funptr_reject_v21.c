extern void Frama_C_show_each_warning(char const *, ...);

int main(void) {
  Frama_C_show_each_warning("Test warning");
  void (*p)(char const *, ...) = &Frama_C_show_each_warning;
  p("Reject funptr to variadic builtin");
  return 0;
}
