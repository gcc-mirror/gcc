/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-flto" } } */
/* { dg-options "-march=rv32gc_zibi -mabi=ilp32d" } */

extern void foo (void);

void f_int (int x) { if (x == 5) foo (); }
void f_int_m1 (int x) { if (x != -1) foo (); }
void f_unsigned (unsigned x) { if (x == 31) foo (); }
void f_short (short x) { if (x == 7) foo (); }
void f_schar (signed char x) { if (x == -1) foo (); }
void f_uchar (unsigned char x) { if (x == 3) foo (); }

/* x is zero-extended, so 255 cannot be encoded as -1.  */
void f_uchar_255 (unsigned char x) { if (x == 255) foo (); }

void f_m2 (long x) { if (x == -2) foo (); }
void f_32 (long x) { if (x == 32) foo (); }
void f_lt (long x) { if (x < 5) foo (); }

/* { dg-final { scan-assembler-times "\tb(eq|ne)i\t" 6 } } */
/* { dg-final { scan-assembler-not "\tb(eq|ne)i\t\[^\n\]*,255" } } */
