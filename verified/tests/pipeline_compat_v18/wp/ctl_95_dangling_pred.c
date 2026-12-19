/* Control #95: well-supported predicates compile cleanly and prove valid
   postconditions without turning unsupported ones into \false. */
/*@
  predicate pos_val(integer x) = x > 0;
  predicate in_range(integer x, integer lo, integer hi) = lo <= x <= hi;
*/

/*@
  requires pos_val(x);
  requires in_range(x, 1, 10);
  assigns \nothing;
  ensures x >= 1 && x <= 10;
*/
void f_good_pred(int x) {}
