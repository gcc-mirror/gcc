/* { dg-do compile } */
/* { dg-options "-O2" } */

extern void print_gt (void);
extern void print_lt (void);
extern void print_eq (void);

void
foo (long a, long b)
{
  long diff = a - b;

  if (diff == 0)
    print_eq ();
  else if (diff > 0)
    print_gt ();
  else
    print_lt ();
}

void
bar (long a, long b)
{
  long diff = a - b;

  if (diff == 0)
    print_eq ();
  else if (diff <= 0)
    print_lt ();
  else
    print_gt ();
}

void
baz (unsigned int a, unsigned int b)
{
  int diff = a - b;

  if (diff == 0)
    print_eq ();
  else if (diff > 0)
    print_gt ();
  else
    print_lt ();
}

/* { dg-final { scan-assembler-not "\ttest\[lq\]\t" } } */
/* { dg-final { scan-assembler-times "\tjs\t" 3 } } */
