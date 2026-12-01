/* Call sites in a lexical block of the out-of-line instance of a function
   that is also inlined belong to the concrete block, not the abstract one.  */
/* { dg-do compile } */
/* { dg-options "-O2 -gdwarf-5 -dA" } */
/* { dg-final { scan-assembler-not {[^(]DW_AT_inline\n(?:(?!DW_TAG_subprogram).)*DIE \(0x[0-9a-f]+\) DW_TAG_call_site} } } */
/* { dg-final { scan-assembler {DW_TAG_subprogram\)\n[^\n]*DW_AT_abstract_origin\n(?:(?!DW_TAG_subprogram).)*DIE \(0x[0-9a-f]+\) DW_TAG_call_site} } } */

void g (int);
int v;

__attribute__((always_inline)) inline void
f (int n)
{
  for (int i = 0; i < n; i++)
    {
      int j = i * v;
      g (j);
    }
}

extern void f (int);

void
h (int n)
{
  f (n);
}
