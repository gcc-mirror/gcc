/* { dg-do compile } */
/* { dg-require-alias "" } */
/* { dg-options "-O2 -march=armv8.2-a" } */

/* The .variant_pcs directives for an alias of an SVE ABI function and for
   an undefined SVE ABI function are output outside any function, with the
   command-line target options in effect.  The ABI of a function type does
   not depend on those options.  */

#include <arm_sve.h>

svbool_t sve_callee (svbool_t);

__attribute__((target ("+sve")))
svbool_t
sve_def (svbool_t p)
{
  return svnot_z (p, p);
}

svbool_t sve_alias (svbool_t) __attribute__((alias ("sve_def")));

__attribute__((target ("+sve")))
svbool_t
sve_caller (svbool_t p)
{
  return sve_callee (p);
}

/* { dg-final { scan-assembler {\t\.variant_pcs\tsve_def\n} } } */
/* { dg-final { scan-assembler {\t\.variant_pcs\tsve_alias\n} } } */
/* { dg-final { scan-assembler {\t\.variant_pcs\tsve_callee\n} } } */
