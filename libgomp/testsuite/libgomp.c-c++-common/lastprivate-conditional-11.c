/* { dg-do run } */

/* lastprivate(conditional:) on simd loops that safelen(1), simdlen(1) or
   if(0) limit to a single lane, so that they are never vectorised.  If no
   iteration assigns the list item, the original list item must keep its
   value; otherwise it gets the value of the sequentially last iteration that
   assigns it.  */

#define N 6
#define M 8

int sel[N * M], x;

#define DO_PRAGMA(X) _Pragma (#X)

#define TEST(NAME, CLAUSE)						\
__attribute__((noipa)) void						\
NAME (void)								\
{									\
  DO_PRAGMA (omp simd lastprivate (conditional: x) CLAUSE)		\
  for (int i = 0; i < N * M; i++)					\
    if (sel[i])								\
      x = i;								\
}									\
									\
__attribute__((noipa)) void						\
NAME##_collapse (void)							\
{									\
  DO_PRAGMA (omp simd collapse(2) lastprivate (conditional: x) CLAUSE)	\
  for (int i = 0; i < N; i++)						\
    for (int j = 0; j < M; j++)						\
      if (sel[i * M + j])						\
	x = i * M + j;							\
}

TEST (f_safelen, safelen (1))
TEST (f_simdlen, simdlen (1))
TEST (f_if0, if (0))

/* Select the iterations in SET (-1 terminated) and return the value X must
   have after the loop: the last selected iteration, or ORIG if none.  */

static int
select_iters (const int *set, int orig)
{
  int want = orig;
  for (int i = 0; i < N * M; i++)
    sel[i] = 0;
  for (; *set >= 0; set++)
    sel[*set] = 1, want = *set;
  return want;
}

#define CHECK(F)							\
  do									\
    {									\
      x = orig;								\
      F ();								\
      if (x != want)							\
	__builtin_abort ();						\
    }									\
  while (0)

int
main ()
{
  /* None, the first, a middle one, the last, several, first and last.  */
  static const int sets[][4] = {
    { -1 }, { 0, -1 }, { 13, -1 }, { N * M - 1, -1 }, { 3, 17, 29, -1 },
    { 0, N * M - 1, -1 }
  };
  for (unsigned p = 0; p < sizeof sets / sizeof sets[0]; p++)
    {
      int orig = 77 + (int) p;
      int want = select_iters (sets[p], orig);
      CHECK (f_safelen);
      CHECK (f_safelen_collapse);
      CHECK (f_simdlen);
      CHECK (f_simdlen_collapse);
      CHECK (f_if0);
      CHECK (f_if0_collapse);
    }
  return 0;
}
