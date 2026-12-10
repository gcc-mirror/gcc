/* { dg-do compile } */
/* { dg-options "-fgimple" } */

void __GIMPLE
bad_arity (void)
{
  .COND_VEC_CMP (); /* { dg-error "wrong number of arguments" } */
  return;
}

void __GIMPLE
bad_code (void)
{
  .COND_VEC_CMP (-1, 0, 0, 0); /* { dg-error "invalid comparison code" } */
  /* Zero is ERROR_MARK, which has class tcc_exceptional.  */
  .COND_VEC_CMP (0, 0, 0, 0); /* { dg-error "invalid comparison code" } */
  return;
}

void __GIMPLE
nonconstant_code (int code)
{
  .COND_LEN_VEC_CMP (code, 0, 0, 0, 4, 0); /* { dg-error "invalid comparison code" } */
  return;
}
