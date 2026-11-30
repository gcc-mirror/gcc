/* PR target/113065: the range check of a jump table on an __int128
   index compares by parts instead of calling a TImode compare
   libcall.  */
/* { dg-do compile } */
/* { dg-require-effective-target int128 } */
/* { dg-options "-O2" } */

int q (int);

int
f (unsigned __int128 x)
{
  switch (x)
    {
    case 0: return q (0);
    case 1: return q (1);
    case 2: return q (2);
    case 3: return q (3);
    case 4: return q (4);
    case 5: return q (5);
    case 6: return q (6);
    case 7: return q (7);
    case 8: return q (8);
    case 9: return q (9);
    case 10: return q (10);
    case 11: return q (11);
    case 12: return q (12);
    case 13: return q (13);
    case 14: return q (14);
    case 15: return q (15);
    case 16: return q (16);
    case 17: return q (17);
    case 18: return q (18);
    case 19: return q (19);
    case 20: return q (20);
    case 21: return q (21);
    case 22: return q (22);
    case 23: return q (23);
    default: return 0;
    }
}

int
g (__int128 x)
{
  switch (x)
    {
    case -12: return q (0);
    case -11: return q (1);
    case -10: return q (2);
    case -9: return q (3);
    case -8: return q (4);
    case -7: return q (5);
    case -6: return q (6);
    case -5: return q (7);
    case -4: return q (8);
    case -3: return q (9);
    case -2: return q (10);
    case -1: return q (11);
    case 0: return q (12);
    case 1: return q (13);
    case 2: return q (14);
    case 3: return q (15);
    case 4: return q (16);
    case 5: return q (17);
    case 6: return q (18);
    case 7: return q (19);
    case 8: return q (20);
    case 9: return q (21);
    case 10: return q (22);
    case 11: return q (23);
    default: return 0;
    }
}

/* { dg-final { scan-assembler-times {\tbr\t} 2 } } */
/* { dg-final { scan-assembler-not {__u?cmpti2} } } */
