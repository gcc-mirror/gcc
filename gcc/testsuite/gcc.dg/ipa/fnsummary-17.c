/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-fnsummary-details --param logical-op-non-short-circuit=1" } */

extern void work (int);
extern void work_else (int);

/* Boolean BIT_AND_EXPR: both true and De Morgan false branches.  */
void
test_and (int a, int b)
{
  if (a != 0 && b != 32)
    work (a);
  else
    work_else (a);
}

/* Boolean BIT_IOR_EXPR: both true and De Morgan false branches.  */
void
test_or (int a, int b)
{
  if (a == 0 || b == 32)
    work (a);
  else
    work_else (a);
}

/* Non-boolean integral BIT_IOR_EXPR: exact in both directions.  */
void
test_bitwise_or_zero (int a, int b)
{
  if ((a | b) == 0)
    work (a);
  else
    work_else (a);
}

/* Non-boolean integral BIT_AND_EXPR: sound for WANT_TRUE only.  */
void
test_bitwise_and (int a, int b)
{
  if ((a & b) != 0)
    work (a);
  else
    work_else (a);
}

/* Direct _Bool parameter default-def leaf.  */
void
test_bool_param_and (_Bool flag, int a)
{
  if (flag && a > 0)
    work (a);
}

/* Widening integral cast (CONVERT_EXPR_CODE_P) inside BIT_IOR_EXPR.  */
void
test_cast_or (_Bool flag, int a)
{
  if (((int) flag | a) == 0)
    work (a);
}

/* 1-bit BIT_NOT_EXPR nested inside BIT_IOR_EXPR.  */
void
test_not_nested (int a, int b, int c)
{
  _Bool ab = (a != 0) & (b != 32);
  if ((!ab) | (c > 5))
    work (c);
}

/* BIT_XOR_EXPR with 1 on a widened [0..1] int (ssa_name_has_boolean_range).  */
void
test_xor1_int (int a, int b, int c)
{
  int ab = (a != 0) & (b != 32);
  if (((ab ^ 1) | c) == 0)
    work (c);
}

/* Folded boolean NE_EXPR (from (a != 0) ^ (b != 32)).  */
void
test_xor (int a, int b)
{
  if ((a != 0) ^ (b != 32))
    work (a);
}

/* Folded boolean EQ_EXPR (XNOR).  */
void
test_bool_eq (int a, int b)
{
  if ((a != 0) == (b != 32))
    work (a);
}

/* Nested boolean BIT_XOR_EXPR inside BIT_AND_EXPR.  */
void
test_nested_xor (int a, int b, int c)
{
  if (((a != 0) ^ (b != 32)) & (c > 0))
    work (c);
}

/* strchr non-NULL leaf inside BIT_AND_EXPR; NULL branch stays unpredicated.  */
void
test_strchr_and (int a, const char *p)
{
  if ((a != 0) & (__builtin_strchr (p, ' ') != 0))
    work (a);
  else
    work_else (*p);
}

/* { dg-final { scan-ipa-dump "\\(op1 != 32\\) && \\(op0 != 0\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0 == 0 \\|\\| op1 == 32" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op1 == 0\\) && \\(op0 == 0\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0 != 0 \\|\\| op1 != 0" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op1 != 0\\) && \\(op0 != 0\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "op0 == 0 \\|\\| op1 == 0" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op0 != 0\\) && \\(op1 > 0\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op0 == 0 \\|\\| op1 == 32 \\|\\| op2 > 5\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op2 == 0\\) && \\(op1 != 32\\) && \\(op0 != 0\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op0 == 0 \\|\\| op1 == 32\\) && \\(op0 != 0 \\|\\| op1 != 32\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op0 != 0 \\|\\| op1 == 32\\) && \\(op0 == 0 \\|\\| op1 != 32\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op0 == 0 \\|\\| op1 == 32\\) && \\(op0 != 0 \\|\\| op1 != 32\\) && \\(op2 > 0\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "\\(op1\\\[ref \[^\n\]*unknown_offset\\\] == 32\\) && \\(op0 != 0\\)" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "unknown_offset\\\] != 32" "fnsummary" } } */
