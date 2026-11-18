/* { dg-do compile } */
/* { dg-options "-O2 -march=armv8.2-a+sve -msve-vector-bits=256" } */

/* An argument of a type that must be constructed or destroyed in memory is
   passed by reference, so it does not use the SVE ABI even if it holds
   Pure Scalable Type fields.  A function that returns a Pure Scalable Type
   does use it.  */

#include <arm_sve.h>

typedef svint32_t vec __attribute__((arm_sve_vector_bits (256)));

struct Plain { vec v; };
struct Dtor { vec v; ~Dtor (); };

void by_ref (Dtor);
void by_value (Plain);
Plain returns_pst ();

void
call (Dtor *d, Plain *p)
{
  by_ref (*d);
  by_value (*p);
  returns_pst ();
}

/* { dg-final { scan-assembler-not {\t\.variant_pcs\t_Z6by_ref4Dtor\n} } } */
/* { dg-final { scan-assembler {\t\.variant_pcs\t_Z8by_value5Plain\n} } } */
/* { dg-final { scan-assembler {\t\.variant_pcs\t_Z11returns_pstv\n} } } */
