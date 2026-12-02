/* PR target/128242 */
/* { dg-do compile } */
/* { dg-options "-march=rv32gcv_zvbb -mabi=ilp32d -O2" } */

/* The shift amount is the low part of a DImode register, and is used
   both to compute the scalar mask and by the vwsll.  This failed RTL
   sharing verification with an earlier version of the fix.  */

typedef unsigned char u8;
typedef unsigned short u16;
typedef unsigned int u32;
typedef u8 v8qi __attribute__ ((vector_size (8)));
typedef u16 v8hi __attribute__ ((vector_size (16)));
typedef u32 v8si __attribute__ ((vector_size (32)));

v8hi
g1 (v8qi a, volatile long long *p)
{
  u32 s = *p;
  return __builtin_convertvector (__builtin_convertvector (a, v8si) << s,
				  v8hi);
}

/* { dg-final { scan-assembler-times {\msltiu\M} 1 } } */
/* { dg-final { scan-assembler-times {\mvand\.vx\M} 1 } } */
/* { dg-final { scan-assembler-times {\mvwsll\.vx\M} 1 } } */
