/* { dg-do compile } */
/* { dg-options "-O2" } */

/* The switch has a case for every value of its index, so its jump table
   needs no range check and nothing reaches the default.  */

extern unsigned char x;
void op (int);
void dead_default (void);

#define C(N) case N: op (N); break;
#define C4(N) C (N) C (N + 1) C (N + 2) C (N + 3)
#define C16(N) C4 (N) C4 (N + 4) C4 (N + 8) C4 (N + 12)
#define C64(N) C16 (N) C16 (N + 16) C16 (N + 32) C16 (N + 48)

void
f (void)
{
  switch (x)
    {
      C64 (0) C64 (64) C64 (128) C64 (192)
    default:
      dead_default ();
    }
}

/* { dg-final { scan-assembler-not {(?:call|jmp)[ \t]+[^\n]*dead_default} } } */
