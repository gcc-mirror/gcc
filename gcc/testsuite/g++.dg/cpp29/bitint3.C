// P3666R5 - Bit-precise integers
// { dg-do compile }
// { dg-options "" }
// { dg-require-effective-target bitint }

int a = 123wb;
unsigned b = 234uwb;
_BitInt(1) c;
unsigned _BitInt(1) d;
_BitInt(1) signed e;
