/* { dg-do compile } */
/* { dg-options "-O2 -march=armv8.2-a" } */

/* The thunk of an SVE ABI virtual function uses the SVE ABI too.  It is
   compiled with the command-line target options, not with those of the
   function, and its .variant_pcs directive must still be output.  */

#include <arm_sve.h>

struct A { virtual int fa () { return 1; } };
struct B { virtual svbool_t fb (svbool_t p) = 0; };
struct C : A, B
{
  __attribute__((target ("+sve")))
  svbool_t fb (svbool_t p) override { return svnot_z (p, p); }
};

B *make_c () { return new C; }

/* { dg-final { scan-assembler {\t\.variant_pcs\t_ZN1C2fbEu10__SVBool_t\n} } } */
/* { dg-final { scan-assembler {\t\.variant_pcs\t_ZThn[0-9]+_N1C2fbEu10__SVBool_t\n} } } */
