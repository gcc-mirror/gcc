/* PR tree-optimization/128872 */
/* { dg-do compile } */
/* { dg-options "-O2" } */
/* { dg-require-effective-target int128 } */

typedef __UINTPTR_TYPE__ uintptr_t;

/* The pointer operands must not be matched as an unsigned saturating
   subtraction.  */
unsigned __int128
f (char *p, char *q)
{
  return p >= q ? (unsigned __int128) ((uintptr_t) p - (uintptr_t) q) : 0;
}
