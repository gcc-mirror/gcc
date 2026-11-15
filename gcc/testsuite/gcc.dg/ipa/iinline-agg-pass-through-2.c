/* { dg-do run } */
/* { dg-options "-O2 -fno-early-inlining -fno-semantic-interposition -fno-speculatively-call-stored-functions" } */

/* Verify that indirect inlining does not treat a narrower non-function-pointer
   constant store at offset 0 as a known call target and redirect a live
   indirect call to __builtin_unreachable ().  */

union U
{
  int (*fn) (int);
  unsigned char bytes[sizeof (int (*) (int))];
};

static int __attribute__ ((aligned (256)))
target (int x)
{
  return x + 7;
}

static void __attribute__ ((noipa))
init_fn (union U *u)
{
  u->fn = target;
}

int
call_it (const union U *u, int x)
{
  return u->fn (x);
}

static __attribute__ ((noinline)) int
outer (const union U *u, int x)
{
  return call_it (u, x);
}

int
main (void)
{
  union U u;
  init_fn (&u);
  if (u.bytes[0] == 0)
    {
      u.bytes[0] = 0;
      if (outer (&u, 5) != 12)
	__builtin_abort ();
    }
  return 0;
}
