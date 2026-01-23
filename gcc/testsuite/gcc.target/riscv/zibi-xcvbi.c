/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-flto" } } */
/* { dg-options "-march=rv32i_zibi_xcvbi -mabi=ilp32" } */

/* XCVBI disables the Zibi branch pattern, so no Zibi immediate.  */

extern void foo (void);

void f_5 (int x) { if (x == 5) foo (); }
void f_16 (int x) { if (x == 16) foo (); }
void f_31 (int x) { if (x != 31) foo (); }

/* { dg-final { scan-assembler-times "\tcv\\.b(eq|ne)imm\t" 1 } } */
/* { dg-final { scan-assembler-not "\tb(eq|ne)i\t" } } */
