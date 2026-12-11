/* PR middle-end/79619 */
/* As pr79619-1.c, but the null pointer into __seg_fs is loaded from
   memory that holds a 0 from a zero initializer, memset, a union member
   or memcpy, or comes from a vector lane, a double or a generic null
   pointer.  */
/* { dg-do compile } */
/* { dg-options "-O2 -masm=att" } */

void
zero_init (int i)
{
  char * __seg_fs *a[4] = {};
  **a[i] = 1;
}

void
zero_init_large (int i)
{
  char * __seg_fs *a[64] = {};
  **a[i] = 2;
}

void
zero_memset (int i)
{
  char * __seg_fs *a[4];
  __builtin_memset (a, 0, sizeof a);
  **a[i] = 3;
}

union u
{
  __UINTPTR_TYPE__ i;
  char * __seg_fs *p;
};

void
zero_union (int i)
{
  union u x[2];
  x[i].i = 0;
  **x[i].p = 4;
}

void
zero_memcpy (__SIZE_TYPE__ n)
{
  __UINTPTR_TYPE__ z = 0;
  char * __seg_fs *p;
  __builtin_memcpy (&p, &z, n);
  **p = 5;
}

typedef long v2di __attribute__ ((vector_size (16)));

union v
{
  v2di v;
  char * __seg_fs *p[2];
};

void
zero_vector_lane (int i)
{
  v2di buf[2];
  long *lp = (long *) buf;
  for (unsigned k = 0; k < sizeof buf / sizeof (long); k++)
    lp[k] = 0;
  union v x;
  x.v = buf[i & 1];
  **x.p[1] = 6;
}

union d
{
  double d;
  char * __seg_fs *p;
};

void
zero_double (int i)
{
  double buf[2];
  __builtin_memset (buf, 0, sizeof buf);
  union d x;
  x.d = buf[i & 1];
  **x.p = 7;
}

void
zero_generic (int i)
{
  char **a[4] = {};
  **(char * __seg_fs *) a[i] = 8; /* { dg-warning "disjoint" } */
}

/* { dg-final { scan-assembler "movb\[ \t\]+\\\$1, \\(%" } } */
/* { dg-final { scan-assembler "movb\[ \t\]+\\\$2, \\(%" } } */
/* { dg-final { scan-assembler "movb\[ \t\]+\\\$3, \\(%" } } */
/* { dg-final { scan-assembler "movb\[ \t\]+\\\$4, \\(%" } } */
/* { dg-final { scan-assembler "movb\[ \t\]+\\\$5, \\(%" } } */
/* { dg-final { scan-assembler "movb\[ \t\]+\\\$6, \\(%" } } */
/* { dg-final { scan-assembler "movb\[ \t\]+\\\$7, \\(%" } } */
/* { dg-final { scan-assembler "movb\[ \t\]+\\\$8, \\(%" } } */
