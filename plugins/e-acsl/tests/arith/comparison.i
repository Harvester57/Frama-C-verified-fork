/* run.config
   COMMENT: comparison operators
   STDOPT:
   STDOPT: #"-e-acsl-O-gmp-only"
*/
/* run.config_dev
   EXECNOW: LOG @EACSL_ERR@ @EACSL_EXEC@
   MACRO: ROOT_EACSL_GCC_OPTS_EXT --gmp
*/

int main(void) {
  int x = 0, y = 1;
  /*@ assert x < y; */
  /*@ assert y > x; */
  /*@ assert x <= 0; */
  /*@ assert y >= 1; */
  /*@ assert x == y || x != y; */  // pathological case of issue #331
  char *s = "toto";
  /*@ assert s == s; */
  // waiting for clarification of semantics of ACSL's literal strings
  //  /*@ assert "toto" != "titi"; */
  /*@ assert 5 < 18; */
  /*@ assert 32 > 3; */
  /*@ assert 12 <= 13; */
  /*@ assert 123 >= 12; */
  /*@ assert 0xff == 0xff; */
  /*@ assert 1 != 2; */

  /*@ assert -5 < 18; */
  /*@ assert 32 > -3; */
  /*@ assert -12 <= 13; */
  /*@ assert 123 >= -12; */
  /*@ assert -0xff == -(+0xff); */
  /*@ assert +1 != -2; */

  /* Frama-C issue #1800: */
  int u = -1;
  unsigned v = 1;
  /*@ assert u < v; */

  return 0;
}
