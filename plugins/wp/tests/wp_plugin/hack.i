/* run.config
  DONTRUN:
*/

/* run.config_qualif
  MODULE: @PTEST_NAME@
  OPT: -wp-driver %{dep:@PTEST_DIR@/hack.drv} -wp-msg-key driver
*/

//@ ghost unsigned world;

/*@
  axiomatic Observer {
    type index;
    logic index   Add(index m, int *p, integer v) reads \nothing;
    logic integer Get(index m, int *p)            reads \nothing;
    logic index   Current{A}                      reads world;
  }
  */


/*@
  terminates \true;
  assigns world;
  exits \false;
  ensures Current == Add( Current{Pre}, p, v );
  */
void update(int *p, int v);

int A,B,C;

/*@
  ensures Get(Current,&A) == Get(Current{Pre},&A) + 1;
  ensures Get(Current,&B) == Get(Current{Pre},&B) + 2;
  ensures Get(Current,&C) == Get(Current{Pre},&C);
  assigns world;
  */
void job(int e)
{
  update(&A,1);
  update(&B,2);
}
