/* PR tree-optimization/126666 */
/* { dg-do compile } */

typedef signed char v2i8 __attribute__((vector_size(2)));
typedef unsigned char v2u8 __attribute__((vector_size(2)));

_Bool g3;

__attribute__((cold))
void
f12 (void *x, v2u8 bc6, _Bool c10, _Bool c11)
{
  unsigned char v17;
  goto lbl_br25;

lbl_sw10:
  bc6 = (v2u8) ((v2i8) bc6 * (v2i8) bc6);

  if (c11)
    __builtin_unreachable ();

  bc6 = (v2u8) (unsigned short) ~(unsigned short) bc6;
  bc6 = ~bc6;
  g3 = v17;

lbl_br25:
  v17 = bc6[c10];

  if (c11)
    __builtin_memset (x, 0, 3);

  bc6 = (v2u8) (bc6 > (v2u8) { 0 });
  goto lbl_sw10;
}
