/* PR target/129479 */
/* { dg-do assemble { target { apxf && { { ! ia32 } && { ! *-*-darwin* } } } } } */
/* { dg-require-effective-target tls } */
/* { dg-options "-O2 -mapxf -ffixed-rbx -ffixed-rbp" } */

/* EVEX insns with a memory operand and an imm32 must not exceed 15 bytes
   with a segment override.  NDD memory alternatives are only enabled when
   optimizing for size, hence the cold functions.  rbx and rbp are fixed
   so that a base register live across a call is r12.  */

#define COLD __attribute__ ((cold))

__thread int a[32];
__thread long b[32];
__thread unsigned __int128 d[64];
extern __thread int c[4096];
extern void foo (long);
extern void bar (void);

/* Local-exec TLS: %fs:sym@tpoff+disp32 without base.  */

int
ccmp_si (void)
{
  return (a[16] == 100000) & (a[17] == 100000);
}

int
ccmp_di (void)
{
  return (b[16] == 100000) & (b[17] == 100000);
}

unsigned long
mul_zext_nf (void)
{
  return (unsigned) (a[17] * 100000);
}

#define FOO(TYPE, ARR, NAME, OP, IMM)		\
COLD TYPE					\
foo_##NAME##_##TYPE (void)			\
{						\
  TYPE x = ARR[17] OP IMM;			\
  if (x == 0)					\
    foo (x);					\
  return x;					\
}

FOO (int, a, add, +, 100000)
FOO (long, b, add, +, 100000)
FOO (int, a, sub, -, 100000)
FOO (long, b, sub, -, 100000)
FOO (int, a, and, &, 0x12345)
FOO (long, b, and, &, 0x12345)

COLD unsigned long
add_zext (void)
{
  unsigned int x = a[17] + 100000;
  if (x == 0)
    foo (x);
  return x;
}

COLD int
addv_si (int *r)
{
  return __builtin_add_overflow (a[17], 100000, r);
}

COLD int
subv_si (int *r)
{
  return __builtin_sub_overflow (a[17], 100000, r);
}

COLD int
addv_di (long *r)
{
  return __builtin_add_overflow (b[17], 100000L, r);
}

/* Initial-exec TLS: %fs:disp32(base,index).  */

int
ie_ccmp (long i)
{
  return (c[i + 1000] == 100000) & (c[i + 2000] == 100000);
}

COLD int
ie_add (long i)
{
  return c[i + 1000] + 100000;
}

COLD int
ie_add_cc (long i)
{
  int x = c[i + 1000] + 100000;
  if (x == 0)
    foo (x);
  return x;
}

/* Named address space: %gs:disp32(base,index).  */

int
seg_ccmp (__seg_gs int *p, long i)
{
  return (p[i + 1000] == 100000) & (p[i + 2000] == 100000);
}

COLD int
seg_add (__seg_gs int *p, long i)
{
  return p[i + 1000] + 100000;
}

COLD int
seg_add_cc (__seg_gs int *p, long i)
{
  int x = p[i + 1000] + 100000;
  if (x == 0)
    foo (x);
  return x;
}

/* Base register r12 needs SIB: %gs:disp32(%r12).  */

COLD int
r12_add (__seg_gs int *p)
{
  bar ();
  return p[1000] + 100000;
}

int
r12_ccmp (__seg_gs int *p)
{
  bar ();
  return (p[1000] == 100000) & (p[1001] == 100000);
}

/* Doubleword: both halves must satisfy the APX EVEX memory check.  */

COLD unsigned __int128
dw_add (__seg_gs unsigned __int128 *p, long i)
{
  return p[i + 1000] + 100000;
}

COLD int
dw_addv (__seg_gs __int128 *p, long i, __int128 *r)
{
  return __builtin_add_overflow (p[i + 1000], (__int128) 100000, r);
}

COLD unsigned __int128
dw_add_imm8 (void)
{
  return d[33] + 7;
}

COLD int
dw_addv_imm8 (unsigned __int128 *r)
{
  return __builtin_add_overflow (d[33], (unsigned __int128) 7, r);
}

COLD unsigned __int128
dw_and_imm8 (void)
{
  return d[33] & 7;
}

COLD unsigned __int128
dw_ior_imm8 (void)
{
  return d[33] | 7;
}

COLD unsigned __int128
dw_xor_imm8 (void)
{
  return d[33] ^ 7;
}
