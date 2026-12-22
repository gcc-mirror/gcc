/* { dg-do compile } */
/* { dg-options "-O2 -fno-pic -masm=att" } */

volatile unsigned int vol_a, vol_b;
volatile unsigned long long vol_c, vol_d;
volatile unsigned long vol_e, vol_f;
unsigned long lo;

int
add32 (void)
{
  unsigned int x = vol_a;
  unsigned int y = vol_b;
  unsigned int r;
  int o = __builtin_add_overflow (x, y, &r);
  vol_a = r;
  return o;
}

int
sub32 (void)
{
  unsigned int x = vol_a;
  unsigned int y = vol_b;
  unsigned int r;
  int o = __builtin_sub_overflow (x, y, &r);
  vol_a = r;
  return o;
}

int
add64 (void)
{
  unsigned long long x = vol_c;
  unsigned long long y = vol_d;
  unsigned long long r;
  int o = __builtin_add_overflow (x, y, &r);
  vol_c = r;
  return o;
}

int
sub64 (void)
{
  unsigned long long x = vol_c;
  unsigned long long y = vol_d;
  unsigned long long r;
  int o = __builtin_sub_overflow (x, y, &r);
  vol_c = r;
  return o;
}

void
sbb (unsigned long p, unsigned long q)
{
  unsigned long c = __builtin_sub_overflow (p, q, &lo);
  unsigned long x = vol_e;
  unsigned long y = vol_f;
  vol_e = x - y - c;
}

unsigned long
subc (unsigned long p, unsigned long q)
{
  unsigned long c = __builtin_sub_overflow (p, q, &lo);
  unsigned long x = vol_e;
  unsigned long y = vol_f;
  vol_e = __builtin_subcl (x, y, c, &c);
  return c;
}

/* vol_a, vol_c and vol_e must be read before vol_b, vol_d and vol_f, so
   the arithmetic cannot be done in place in vol_a, vol_c or vol_e.  */
/* { dg-final { scan-assembler-not "(?:add|sub|adc|sbb)\[lq\]\[ \t\]+\[^\n\]*, _?vol_\[ace\]" } } */
