/* PR target/130000 */
/* { dg-do compile } */
/* { dg-options "-O2 -fgimple -mno-sse -masm=att" } */

#ifdef __SIZEOF_INT128__
typedef __int128 S;
#else
typedef long long S;
#endif

/* Only the store is volatile.  */

void __GIMPLE (ssa, startwith ("expand"))
foo (S *p)
{
  S _1;
  S _2;

  __BB(2):
  _1 = __MEM <S> (p_3(D));
  _2 = -_1;
  __MEM <volatile S> (p_3(D)) = _2;
  return;
}

/* Each half is written once.  */
/* { dg-final { scan-assembler-times {(?n)^\t.*[\t ]\(%[er](?![bs]p)\w+\)$} 1 } } */
/* { dg-final { scan-assembler-times {(?n)^\t.*[\t ][48]\(%[er](?![bs]p)\w+\)$} 1 } } */
