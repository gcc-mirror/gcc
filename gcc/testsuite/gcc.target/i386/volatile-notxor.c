/* { dg-do compile } */
/* { dg-options "-O2 -fno-pic -masm=att" } */
/* { dg-additional-options "-mregparm=3" { target ia32 } } */

volatile unsigned char vc;
volatile unsigned short vs;
volatile unsigned int vi;
volatile unsigned long long vl;

void f1 (unsigned char a) { unsigned char t = vc; vc = ~(t ^ a); }
void f2 (unsigned short a) { unsigned short t = vs; vs = ~(t ^ a); }
void f3 (unsigned int a) { vi ^= ~a; }
void f4 (unsigned long long a) { vl ^= ~a; }

/* The source reads and writes each object once, so the xor and the not
   cannot both be done in memory.  */
/* { dg-final { scan-assembler-not "not\[bwlq\]\[ \t\]+_?v\[csil\]" } } */
