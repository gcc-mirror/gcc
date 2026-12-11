/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-pre-details" } */

int foo (int i, int b)
{
  int mask, k;
  if (b) { mask = -2; k = 1; } else { mask = 0; k = 2; }
  int result = i + k;
  result = result & mask;
  return result;
}

/* We should insert i + k into the if (b) path as well as the simplified
   i + k & -2 expression.  And do replacement with two PHI temps.  */

/* { dg-final { scan-tree-dump-times "with prephitmp" 2 "pre" } } */
