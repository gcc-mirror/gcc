/* Check that SRA does not hold data copied in between aggregates in x87
   registers for arrays, complex types, nested structs, scalar writes, chains
   of candidates and return values.  */
/* { dg-do run } */
/* { dg-options "-O2 -mfpmath=387 -mno-sse -fdump-tree-esra-details" } */

struct F { float a, b, c, d; };
struct F5 { float a, b, c, d, e; };
struct AF { float a[4]; };
struct AD { double a[2]; };
struct Inner { float a, b; };
struct Nested { struct Inner in1; struct Inner in2; };
struct CF { _Complex float c; };
struct CD { _Complex double c; };

/* 1. Array of floats inside struct.  */
__attribute__((noipa)) void
copy_af (struct AF *dst, const struct AF *src)
{
  struct AF saf = *src;
  *dst = saf;
}

/* 2. Array of doubles inside struct.  */
__attribute__((noipa)) void
copy_ad (struct AD *dst, const struct AD *src)
{
  struct AD sad = *src;
  *dst = sad;
}

/* 3. Nested structs with float members.  */
__attribute__((noipa)) void
copy_nested (struct Nested *dst, const struct Nested *src)
{
  struct Nested sn = *src;
  *dst = sn;
}

/* 4. Complex float inside struct.  */
__attribute__((noipa)) void
copy_cf (struct CF *dst, const struct CF *src)
{
  struct CF scf = *src;
  *dst = scf;
}

/* 5. Complex double inside struct.  */
__attribute__((noipa)) void
copy_cd (struct CD *dst, const struct CD *src)
{
  struct CD scd = *src;
  *dst = scd;
}

/* 6. Scalar write combined with aggregate copy: SW.A is overwritten,
   while SW.B, SW.C, SW.D must preserve signaling NaNs.  */
__attribute__((noipa)) void
copy_and_write_f (struct F *dst, const struct F *src)
{
  struct F sw = *src;
  sw.a = 0.0f;
  *dst = sw;
}

/* 7. Chain of copies between local candidates across assignment links.  */
__attribute__((noipa)) void
copy_chain_f (struct F *dst, const struct F *src)
{
  struct F ca = *src;
  struct F cb = ca;
  *dst = cb;
}

/* 8. Returning struct by value.  F5 is used so that it is returned in
   memory also for -m64, where returning floats in SSE registers would be
   an error with -mno-sse.  */
__attribute__((noipa)) struct F5
copy_ret_f5 (const struct F5 *src)
{
  struct F5 s = *src;
  return s;
}

static void
check (const void *p, const void *q, int n)
{
  if (__builtin_memcmp (p, q, n) != 0)
    __builtin_abort ();
}

int
main ()
{
  union { struct AF s; unsigned int i[4]; } afsrc, afdst;
  union { struct AD s; unsigned long long l[2]; } adsrc, addst;
  union { struct Nested s; unsigned int i[4]; } nsrc, ndst;
  union { struct CF s; unsigned int i[2]; } cfsrc, cfdst;
  union { struct CD s; unsigned long long l[2]; } cdsrc, cddst;
  union { struct F s; unsigned int i[4]; } fsrc, fdst;
  union { struct F5 s; unsigned int i[5]; } f5src, f5dst;

  for (int i = 0; i < 4; i++)
    {
      afsrc.i[i] = 0x7f800001u;
      nsrc.i[i] = 0x7f800001u;
      fsrc.i[i] = 0x7f800001u;
      f5src.i[i] = 0x7f800001u;
    }
  f5src.i[4] = 0x7f800001u;
  for (int i = 0; i < 2; i++)
    {
      adsrc.l[i] = 0x7ff0000000000001ull;
      cdsrc.l[i] = 0x7ff0000000000001ull;
    }
  cfsrc.i[0] = 0x7f800001u;
  cfsrc.i[1] = 0x7f800002u;

  /* 1. Array of floats.  */
  copy_af (&afdst.s, &afsrc.s);
  check (&afdst, &afsrc, sizeof afsrc);

  /* 2. Array of doubles.  */
  copy_ad (&addst.s, &adsrc.s);
  check (&addst, &adsrc, sizeof adsrc);

  /* 3. Nested structs.  */
  copy_nested (&ndst.s, &nsrc.s);
  check (&ndst, &nsrc, sizeof nsrc);

  /* 4. Complex float.  */
  copy_cf (&cfdst.s, &cfsrc.s);
  check (&cfdst, &cfsrc, sizeof cfsrc);

  /* 5. Complex double.  */
  copy_cd (&cddst.s, &cdsrc.s);
  check (&cddst, &cdsrc, sizeof cdsrc);

  /* 6. Scalar write + aggregate copy.  */
  copy_and_write_f (&fdst.s, &fsrc.s);
  if (fdst.i[0] != 0)
    __builtin_abort ();
  check (&fdst.i[1], &fsrc.i[1], 12);

  /* 7. Candidate copy chain.  */
  copy_chain_f (&fdst.s, &fsrc.s);
  check (&fdst, &fsrc, sizeof fsrc);

  /* 8. Return struct by value.  */
  f5dst.s = copy_ret_f5 (&f5src.s);
  check (&f5dst, &f5src, sizeof f5src);

  return 0;
}

/* { dg-final { scan-tree-dump-times "replacement for saf offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for sad offset: \[0-9\]+, size: 64  to a bitwise type" 2 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for sn offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for scf offset: 0, size: 64  to a bitwise type" 1 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for scd offset: 0, size: 128  to a bitwise type" 1 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for sw offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for cb offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-not "Not creating a replacement" "esra" } } */
