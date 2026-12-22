/* Genuine C99 workload with nested constructor attributes printed by
   cil_printer.ml (ACons(s, al) -> Kernel_stdlib_aux_core_rocq.api_print_attrparam).

   Target CLI:
     frama-c -no-unicode -print printer_attrparam.c
*/

int __attribute__((tag_meta(pair(1, 2)))) tagged_global = 42;

int __attribute__((section_info(triple(10, 20, 30)))) compute_tagged(int x) {
  return x + tagged_global;
}

int main(void) {
  return compute_tagged(1);
}
