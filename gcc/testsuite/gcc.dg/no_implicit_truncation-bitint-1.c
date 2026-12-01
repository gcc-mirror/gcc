/* Test warnings for implicit conversions involving
   no_implicit_truncation types: _BitInt tests.  */
/* { dg-do compile { target bitint } } */
/* { dg-options "" } */

typedef _BitInt (63) time_63_t __attribute__ ((no_implicit_truncation));
typedef unsigned _BitInt (63) time_u63_t __attribute__ ((no_implicit_truncation));
typedef _BitInt (64) time_64_t __attribute__ ((no_implicit_truncation));
typedef unsigned _BitInt (64) time_u64_t __attribute__ ((no_implicit_truncation));

time_63_t t63;
time_u64_t tu63;
time_64_t t64;
time_u64_t tu64;

_BitInt (62) b62;
_BitInt (63) b63;
unsigned _BitInt (63) ub63;
_BitInt (64) b64;
unsigned _BitInt (64) ub64;

void
tb ()
{
  /* The attribute is preserved by usual arithmetic conversions.  */
  b62 = t64 + b64; /* { dg-warning "conversion" } */
  b62 = t64 + ub64; /* { dg-warning "conversion" } */
  b62 = tu64 + b64; /* { dg-warning "conversion" } */
  b62 = tu64 + ub64; /* { dg-warning "conversion" } */
  b62 = b64 + t64; /* { dg-warning "conversion" } */
  b62 = ub64 + t64; /* { dg-warning "conversion" } */
  b62 = b64 + tu64; /* { dg-warning "conversion" } */
  b62 = ub64 + tu64; /* { dg-warning "conversion" } */
  b62 = t64 + b63; /* { dg-warning "conversion" } */
  b62 = t64 + ub63; /* { dg-warning "conversion" } */
  b62 = tu64 + b63; /* { dg-warning "conversion" } */
  b62 = tu64 + ub63; /* { dg-warning "conversion" } */
  b62 = b63 + t64; /* { dg-warning "conversion" } */
  b62 = ub63 + t64; /* { dg-warning "conversion" } */
  b62 = b63 + tu64; /* { dg-warning "conversion" } */
  b62 = ub63 + tu64; /* { dg-warning "conversion" } */
  b62 = t63 + b63; /* { dg-warning "conversion" } */
  b62 = t63 + ub63; /* { dg-warning "conversion" } */
  b62 = tu63 + b63; /* { dg-warning "conversion" } */
  b62 = tu63 + ub63; /* { dg-warning "conversion" } */
  b62 = b63 + t63; /* { dg-warning "conversion" } */
  b62 = ub63 + t63; /* { dg-warning "conversion" } */
  b62 = b63 + tu63; /* { dg-warning "conversion" } */
  b62 = ub63 + tu63; /* { dg-warning "conversion" } */
}
