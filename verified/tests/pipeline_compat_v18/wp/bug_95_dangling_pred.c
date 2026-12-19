/* Bug #95: LogicCompiler compiles predicate and inductive bodies with
   `Positive polarity instead of `NoPolarity, turning unsupported predicates
   (\dangling, \allocable) into false hypotheses that prove \false. */
/*@
  predicate non_escaping_like{L}(void *s, integer n) =
    \forall integer i; 0 <= i < n ==> !\dangling((char *)s + i);

  predicate is_alloc(void *p) = \allocable(p);

  predicate not_alloc(void *p) = !\allocable(p);

  inductive ind_alloc(void *p) {
    case c_alloc: \forall void *p; \allocable(p) ==> ind_alloc(p);
  }
*/

/*@
  requires n > 0;
  requires non_escaping_like(s, n);
  assigns \nothing;
  ensures \false;
*/
void f_dangling_req(void *s, int n) {}

/*@
  requires is_alloc(p);
  assigns \nothing;
  ensures \false;
*/
void f_alloc_req(void *p) {}

/*@
  assigns \nothing;
  ensures !not_alloc(p);
*/
void f_not_alloc_ens(void *p) {}

/*@
  assigns \nothing;
  ensures ind_alloc(p);
*/
void f_ind_ens(void *p) {}
