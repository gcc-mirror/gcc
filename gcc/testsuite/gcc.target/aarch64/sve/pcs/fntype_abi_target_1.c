/* { dg-do compile } */
/* { dg-options "-O2 -march=armv8.2-a" } */

/* Check that calls to a function with an SVE register ABI are compiled
   in the same way, whether SVE is enabled by a pragma or by an attribute
   and whatever other extensions are enabled with it.  The ABI of a
   function type does not depend on the target options.
   Under the SVE ABI, p4-p15 are preserved by calls, so the predicates
   that live across the calls below are held in them and are never
   spilled.  */

#include <arm_sve.h>

svbool_t sve_callee (svbool_t);
svbool_t (*sve_fn) (svbool_t);
svint32x2_t tuple_callee (svint32x2_t);
int scalar_callee (int, int *);

int
scalar_caller (int *x)
{
  return scalar_callee (x[0], x) + scalar_callee (x[1], x);
}

__attribute__((target ("+sve")))
svint32x2_t
tuple_caller (svint32x2_t x)
{
  return tuple_callee (tuple_callee (x));
}

#pragma GCC push_options
#pragma GCC target "+sve"
svbool_t
pragma_sve (svbool_t p)
{
  svbool_t q = sve_callee (p);
  return svand_z (p, q, sve_callee (q));
}
#pragma GCC pop_options

#pragma GCC push_options
#pragma GCC target "+sve2"
svbool_t
pragma_sve2 (svbool_t p)
{
  svbool_t q = sve_callee (p);
  return svand_z (p, q, sve_callee (q));
}
#pragma GCC pop_options

__attribute__((target ("+sve")))
svbool_t
attribute_sve (svbool_t p)
{
  svbool_t q = sve_callee (p);
  return svand_z (p, q, sve_callee (q));
}

__attribute__((target ("+sve2")))
svbool_t
attribute_sve2 (svbool_t p)
{
  svbool_t q = sve_callee (p);
  return svand_z (p, q, sve_callee (q));
}

__attribute__((target ("+sve2")))
svbool_t
indirect_sve2 (svbool_t p)
{
  svbool_t q = sve_fn (p);
  return svand_z (p, q, sve_fn (q));
}

/* { dg-final { scan-assembler {\t\.variant_pcs\tsve_callee\n} } } */
/* { dg-final { scan-assembler {\t\.variant_pcs\ttuple_callee\n} } } */
/* { dg-final { scan-assembler-not {\t\.variant_pcs\tscalar_callee\n} } } */
/* { dg-final { scan-assembler-times {\tmov\tp(?:[4-9]|1[0-5])\.b, p0\.b\n} 10 } } */
/* { dg-final { scan-assembler-not {\tstr\tp[0-3],} } } */
