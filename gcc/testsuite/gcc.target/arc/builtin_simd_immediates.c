/* { dg-do compile } */
/* { dg-skip-if "" { ! { clmcpu } } } */
/* { dg-options "-O2 -mcpu=arc700 -msimd" } */

/* PR target/79870 - i18n: combine structurally identical diagnostics.
   Check the out-of-range immediate diagnostics for ARC SIMD builtins.
   The 'K' (3-bit) case is not tested: builtins using it are rejected
   earlier by a dedicated check in arc_expand_builtin.  */

typedef short __attribute__((vector_size (16))) v8hi_t;

v8hi_t
test_6bit (v8hi_t a)
{
  /* Constraint 'L': 6-bit unsigned immediate (0..63).  */
  return __builtin_arc_vasrrwi (a, 100);
  /* { dg-error "should be a 6 bit unsigned immediate" "" { target *-*-* } .-1 } */
}

v8hi_t
test_8bit (int a)
{
  /* Constraint 'P': 8-bit unsigned immediate (0..255).  */
  return __builtin_arc_vmovw (a, 300);
  /* { dg-error "should be a 8 bit unsigned immediate" "" { target *-*-* } .-1 } */
}
