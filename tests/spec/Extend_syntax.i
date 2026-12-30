/* run.config
  MODULE: @PTEST_NAME@
  OPT: -kernel-warn-key=annot-error=warning -print
*/

/*@ \test::bhv_bar y;
    \test::bhv_foo B {foo:}
    bhv_bar x,x; */
int f(int x);

/*@ behavior test:
  \test::bhv_bar y;
  \test::bhv_foo A {}
  \test::bhv_bar x,x;
*/
int g(int x);


int f(int x) {
  int s = 0;
  /*@ loop \test::nl_bar y;
      loop \test::nl_foo A {bar x,x;}
      loop \test::nl_bar x,x; */
  for (int i = 0; i < x; i++) s+=g(i);
  /*@ \test::ca_foo A {foo:} */
  /*@ \test::ca_bar x,x; */
  return s;
}

int k(int z) {
  int x = z;
  int y = 0;
  /*@ \test::ns_foo C {invariant \true;} */
  /*@ \test::ns_bar x,x; */
  y = x++;
  return y;
}

/*@ \test::gl_foo A {
    foo:
    jazz B {
      bar x,x;}
    }
  \test::gl_bar x,x; */

/*@ bhv_foo2 A {predicate p = \true;} */
int f2(int x);

/*@ behavior test:
  bhv_foo2 A { jazz B {foo:}}
*/
int g2(int x);


int f2(int x) {
  int s = 0;
  /*@ loop nl_foo2 A {test_bar (x == 1):} */
  for (int i = 0; i < x; i++) s+=g(i);
  /*@ ca_foo2 A { bar z; pmodel int:p;} */
  return s;
}

int k2(int z) {
  int x = z;
  int y = 0;
  /*@ ns_foo2 A {logic Point pt reads \nothing;} */
  y = x++;
  return y;
}

/*@ gl_foo2 A {admit \true; test_foo A:} */

/*@ gl_print print {
  gl_control (\true == \true) {}
  admit \true;
  test_bar (x == 1):
  logic Point pt reads \nothing;
  predicate p = \true;
  jazz J {
    bar x, x;
    foo:
    test_foo A:
  }
  invariant \true;
  test_fun int test{L1, L2}(int x, int y) = x + y;
  test_fun int test2{L3}<Q, P>(int x, int y);
  test_pred testpred(int x, int y) = x + y;
  test_pred testpred2(int x, int y);
  test_type A = int;
}
\test::gl_bar3 x,x; */

/*@ gl_control (\true==\true) {
  admit \true;
  test_foo A:
  test_fun int test(int x, int y) = x + y;
  test_fun int test2(int x, int y);
  test_pred test_pred(int x, int y) = x + y;
  test_pred tt<L>;
  test_type B = int;
}
\test::gl_bar2 x,x; */

/*@ gl_fun int fun_scope(int x, int y)  = x + y; */

/*@ gl_pred pred_scope(int x, int y) = x + y;
\test::gl_bar4 c,x; */

/*@ gl_typedef AA = int; */
