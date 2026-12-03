/* { dg-do compile { target rv64 } } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-O3" "-O[sgz]" "-flto" } } */
/* { dg-options "-O2 -march=rv64imac_xtheadmempair -mabi=lp64 -mtune=xt-c9501fdvt -mno-save-restore -fomit-frame-pointer -fno-shrink-wrap" } */

/* With XTheadMemPair, IRA should keep the default cost even on a tune
   with load/store pair fusion.  This makes it cheaper to spill x.  */

extern void call (void);
volatile float sink;

void
reuse_pair (float x)
{
  call ();
  sink = x;
}

/* { dg-final { scan-assembler {\tsw\t[^\n]*\(sp\)} } } */
/* { dg-final { scan-assembler {\tlwu?\t[^\n]*\(sp\)} } } */
