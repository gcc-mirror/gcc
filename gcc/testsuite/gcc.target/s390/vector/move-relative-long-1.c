/* { dg-do compile } */
/* { dg-options "-O2 -march=z13" } */

/* { dg-final { scan-assembler-times {\tlrl\t%r[0-9]+,\.LC[0-9]+\n} 2 } } */
/* { dg-final { scan-assembler-times {\tlgrl\t%r[0-9]+,\.LC[0-9]+\n} 2 } } */
/* { dg-final { scan-assembler-not {\tlarl\t%r5,} } } */

/* Constant pool loads into GPRs via the relative-long alternatives of the
   V_32 and V_64 move patterns must stay PC-relative and must not be
   rewritten into base register (%r13) literal pool accesses.  */

typedef short v2hi __attribute__ ((vector_size (4)));
typedef int   v1si __attribute__ ((vector_size (4)));
typedef int   v2si __attribute__ ((vector_size (8)));
typedef long long v1di __attribute__ ((vector_size (8)));

v1si g_32_a;
v2hi g_32_b;
v2si g_64_a;
v1di g_64_b;

void test_32_a (void) { g_32_a = (v1si){ 0x12345678 }; }
void test_32_b (void) { g_32_b = (v2hi){ 0x1234, 0x5678 }; }
void test_64_a (void) { g_64_a = (v2si){ 0x12345678, 0x7654321 }; }
void test_64_b (void) { g_64_b = (v1di){ 0x123456789abcdefLL }; }
