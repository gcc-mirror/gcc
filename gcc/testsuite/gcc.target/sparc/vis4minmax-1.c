/* PR target/130196 */
/* { dg-do compile } */
/* { dg-options "-O3 -mvis4" } */

#define N 1024

#define TEST(NAME, TYPE, OP)					\
void								\
NAME (TYPE *restrict d, TYPE *restrict a, TYPE *restrict b)	\
{								\
  for (int i = 0; i < N; i++)					\
    d[i] = a[i] OP b[i] ? a[i] : b[i];				\
}

TEST (min8, signed char, <)
TEST (min16, short, <)
TEST (min32, int, <)
TEST (minu8, unsigned char, <)
TEST (minu16, unsigned short, <)
TEST (minu32, unsigned int, <)
TEST (max8, signed char, >)
TEST (max16, short, >)
TEST (max32, int, >)
TEST (maxu8, unsigned char, >)
TEST (maxu16, unsigned short, >)
TEST (maxu32, unsigned int, >)

/* { dg-final { scan-assembler "fpmin8\t%" } } */
/* { dg-final { scan-assembler "fpmin16\t%" } } */
/* { dg-final { scan-assembler "fpmin32\t%" } } */
/* { dg-final { scan-assembler "fpminu8\t%" } } */
/* { dg-final { scan-assembler "fpminu16\t%" } } */
/* { dg-final { scan-assembler "fpminu32\t%" } } */
/* { dg-final { scan-assembler "fpmax8\t%" } } */
/* { dg-final { scan-assembler "fpmax16\t%" } } */
/* { dg-final { scan-assembler "fpmax32\t%" } } */
/* { dg-final { scan-assembler "fpmaxu8\t%" } } */
/* { dg-final { scan-assembler "fpmaxu16\t%" } } */
/* { dg-final { scan-assembler "fpmaxu32\t%" } } */
