/* { dg-do compile } */
/* { dg-options "-O2" } */

/* struct s28 contains 2^29 scalar fields.  Querying the ABI of a function
   type must take time linear in the nesting depth of the argument types,
   not in the number of scalar fields.  */

struct s0 { char a, b; };
#define NEST(N, M) struct s##N { struct s##M a, b; };
NEST (1, 0) NEST (2, 1) NEST (3, 2) NEST (4, 3) NEST (5, 4) NEST (6, 5)
NEST (7, 6) NEST (8, 7) NEST (9, 8) NEST (10, 9) NEST (11, 10) NEST (12, 11)
NEST (13, 12) NEST (14, 13) NEST (15, 14) NEST (16, 15) NEST (17, 16)
NEST (18, 17) NEST (19, 18) NEST (20, 19) NEST (21, 20) NEST (22, 21)
NEST (23, 22) NEST (24, 23) NEST (25, 24) NEST (26, 25) NEST (27, 26)
NEST (28, 27)

void f (struct s28);

void
g (struct s28 *p)
{
  f (*p);
  f (*p);
}
