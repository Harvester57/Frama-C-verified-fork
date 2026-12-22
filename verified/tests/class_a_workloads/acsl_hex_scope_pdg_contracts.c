/* Genuine C99 + ACSL workload exercising:
     - Parser_core_rocq.api_lex_acsl_hex_escape (ACSL string literal "\x41")
     - Kernel_stdlib_aux_core_rocq.api_ana_resolve_contract_label (\at(..., Pre/Post))
     - Model_core_rocq.api_bo_is_included (PDG LocInfo.is_included over non-equal loop states)
     - Model_core_rocq.api_bo_find_iset (Scope datascope -eva-remove-redundant-alarms)

   Target CLI:
     frama-c -no-unicode -eva -deps -pdg -sparecode-analysis acsl_hex_scope_pdg_contracts.c
     frama-c -no-unicode -eva -eva-remove-redundant-alarms acsl_hex_scope_pdg_contracts.c
*/

volatile int nondet_ctrl;
int g_acc;

struct pair_state {
  int left;
  int right;
};

/*@
  predicate has_hex_str = ("\x41\x42"[0] == 65);
*/

/*@
  requires x >= 0 && x <= 100;
  assigns g_acc \from g_acc, x;
  ensures \at(g_acc, Post) == \at(g_acc, Pre) + x;
*/
void accumulate_contract(int x) {
  /*@
    assigns g_acc \from g_acc, x;
    ensures \at(g_acc, Post) == \at(g_acc, Pre) + x;
  */
  {
    g_acc += x;
  }
  /*@ assert g_acc >= 1; */
}

int pdg_loop_pair(int n) {
  struct pair_state st = { 1, 2 };
  for (int i = 0; i < n && i < 10; i++) {
    if (i == 0) {
      st.left += 1;
    } else if (nondet_ctrl) {
      st.right += i;
    } else {
      st.left += st.right;
    }
  }
  return st.left + st.right;
}

int redundant_deref_scope(int *p, int flag) {
  int a = *p;
  int b = 0;
  if (flag) {
    b = *p;
  } else {
    b = *p + 1;
  }
  return a + b;
}

int main(void) {
  int buf[2] = { 10, 20 };
  /* Out-of-bounds candidate &buf[2] emits duplicate \valid_read(p) alarms so
     -eva-remove-redundant-alarms exercises Scope Datascope LM.find */
  int *p = nondet_ctrl ? &buf[0] : &buf[2];
  int x = nondet_ctrl ? 3 : 7;
  g_acc = 1;
  accumulate_contract(x);
  int s1 = pdg_loop_pair(x);
  int s2 = redundant_deref_scope(p, nondet_ctrl);
  return g_acc + s1 + s2;
}
