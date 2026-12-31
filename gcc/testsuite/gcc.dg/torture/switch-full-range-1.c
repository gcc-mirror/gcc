/* { dg-do run } */

/* An interpreter whose switch has a case for every value of its unsigned
   char index, and a default.  A jump table needs no range check here, so
   no jump goes to the default, and the dispatch block must not keep an
   edge to it.  */

unsigned int sum, steps;

__attribute__((noipa)) void
op (int n)
{
  sum = sum * 31 + n;
}

#define C(N) case N: op (N); break;
#define C4(N) C (N) C (N + 1) C (N + 2) C (N + 3)
#define C16(N) C4 (N) C4 (N + 4) C4 (N + 8) C4 (N + 12)
#define C64(N) C16 (N) C16 (N + 16) C16 (N + 32) C16 (N + 48)

__attribute__((noipa)) int
interp (const unsigned char *pc)
{
  unsigned char opcode;

  for (;;)
    {
      opcode = *pc++;
      steps++;
    again:
      switch (opcode)
	{
	  C64 (0) C64 (64) C64 (128) C16 (192) C16 (208) C16 (224)
	  C4 (240) C4 (244) C4 (248) C (252) C (253)
	case 254:
	  return *pc;
	case 255:
	  /* A prefix: the next byte is dispatched without a new step.  */
	  opcode = *pc++;
	  if (opcode == 255)
	    return -1;
	  goto again;
	default:
	  break;
	}
      sum ^= steps;
    }
}

int
main (void)
{
  unsigned char prog[600];
  unsigned int expect = 0, n = 0, len = 0;

  /* Every opcode once, each second one behind a prefix.  */
  for (int i = 0; i < 254; i++)
    {
      if (i & 1)
	prog[len++] = 255;
      prog[len++] = i;
      expect = (expect * 31 + i) ^ ++n;
    }
  prog[len++] = 254;
  prog[len++] = 42;

  if (interp (prog) != 42 || sum != expect || steps != n + 1)
    __builtin_abort ();

  prog[0] = 255;
  prog[1] = 255;
  if (interp (prog) != -1)
    __builtin_abort ();
  return 0;
}
