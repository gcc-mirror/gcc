/* { dg-do compile { target rv64 } } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-O3" "-O[sgz]" "-flto" } } */
/* { dg-options "-O2 -march=rv64imac -mabi=lp64 -mtune=xt-c9501fdvt -mno-save-restore -fomit-frame-pointer -fno-shrink-wrap -fno-asynchronous-unwind-tables -fno-unwind-tables" } */

/* The soft-float ABI passes x in a GPR.  It is live across the call.  */

extern void call (void);
volatile float sink;

void
reuse_pair (float x)
{
  call ();
  sink = x;
}

/* Check that the two saves and the two restores can fuse.  */
/* { dg-final { scan-assembler {\tsd\tra,8\(sp\)\n\tsd\ts[0-9]+,0\(sp\)} } } */
/* { dg-final { scan-assembler {\tld\tra,8\(sp\)\n\tld\ts[0-9]+,0\(sp\)} } } */
/* { dg-final { scan-assembler-not {\t(lwu?|sw)\t[^\n]*\(sp\)} } } */
