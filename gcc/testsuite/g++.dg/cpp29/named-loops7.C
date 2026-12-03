// P3568R4 - break label; and continue label;
// { dg-do run { target c++29 } }
// { dg-options "" }

extern "C" void abort ();

void
foo (int x)
{
 l1: l1: l2: l5:
  for (int i = 0; i < 2; ++i)
    {
      if (i == 1 && (x == 3 || x == 7))
	abort ();
     l1: l3: l5: l5:
      for (int j = 0; j < 2; ++j)
	{
	  if (j == 1)
	    switch (x)
	      {
	      case 0:
	      case 1:
	      case 2:
	      case 6:
	      case 7:
	      case 8:
		break;
	      default:
		abort ();
	      }
	 l3: l4:
	  switch (x)
	    {
	    case 0:
	      break l4;
	    case 1:
	      break l3;
	    case 2:
	      continue l5;
	    case 3:
	      break l2;
	    case 4:
	      continue l2;
	    case 5:
	      break l1;
	    case 6:
	      continue l1;
	    case 7:
	    case 8:
	      break;
	    default:
	      abort ();
	    }
	  switch (x)
	    {
	    case 0:
	    case 1:
	    case 7:
	    case 8:
	      break;
	    default:
	      abort ();
	    }
	}
      switch (x)
	{
	case 3:
	case 4:
	  abort ();
	case 7:
	  break l1;
	case 8:
	  continue l1;
	default:
	  break;
	}
      switch (x)
	{
	case 7:
	case 8:
	  abort ();
	default:
	  break;
	}
    }
}

void
bar (int x)
{
 outer:
  for (int i = 0; i < 2; ++i)
    {
      if (i == 1 && x == 1)
	abort ();
     inner:
      for (int j = 0; j < 2; ++j)
	{
	  if (j == 1 && x != 2)
	    abort ();
	  switch (x)
	    {
	    case 0:
	      break inner;
	    case 1:
	      break outer;
	    case 2:
	      continue inner;
	    case 3:
	      continue outer;
	    default:
	      abort ();
	    }
	  abort ();
	}
      if (x == 1 || x == 3)
	abort ();
    }
 outer:
  for (int i = 0; i < 2; ++i)
    {
      if (i == 1 && x == 2)
	abort ();
     inner:
      for (int j = 0; j < 2; ++j)
	{
	  if (j == 1 && x != 1)
	    abort ();
	  switch (x)
	    {
	    case 3:
	      break inner;
	    case 2:
	      break outer;
	    case 1:
	      continue inner;
	    case 0:
	      continue outer;
	    default:
	      abort ();
	    }
	  abort ();
	}
      if (x == 0 || x == 2)
	abort ();
    }
}

template <typename T>
void
baz (T x)
{
 l1: l1: l2: l5:
  for (T i = 0; i < 2; ++i)
    {
      if (i == 1 && (x == 3 || x == 7))
	abort ();
     l1: l3: l5: l5:
      for (T j = 0; j < 2; ++j)
	{
	  if (j == 1)
	    switch (x)
	      {
	      case 0:
	      case 1:
	      case 2:
	      case 6:
	      case 7:
	      case 8:
		break;
	      default:
		abort ();
	      }
	 l3: l4:
	  switch (x)
	    {
	    case 0:
	      break l4;
	    case 1:
	      break l3;
	    case 2:
	      continue l5;
	    case 3:
	      break l2;
	    case 4:
	      continue l2;
	    case 5:
	      break l1;
	    case 6:
	      continue l1;
	    case 7:
	    case 8:
	      break;
	    default:
	      abort ();
	    }
	  switch (x)
	    {
	    case 0:
	    case 1:
	    case 7:
	    case 8:
	      break;
	    default:
	      abort ();
	    }
	}
      switch (x)
	{
	case 3:
	case 4:
	  abort ();
	case 7:
	  break l1;
	case 8:
	  continue l1;
	default:
	  break;
	}
      switch (x)
	{
	case 7:
	case 8:
	  abort ();
	default:
	  break;
	}
    }
}

template <typename T>
void
qux (T x)
{
 outer:
  for (T i = 0; i < 2; ++i)
    {
      if (i == 1 && x == 1)
	abort ();
     inner:
      for (T j = 0; j < 2; ++j)
	{
	  if (j == 1 && x != 2)
	    abort ();
	  switch (x)
	    {
	    case 0:
	      break inner;
	    case 1:
	      break outer;
	    case 2:
	      continue inner;
	    case 3:
	      continue outer;
	    default:
	      abort ();
	    }
	  abort ();
	}
      if (x == 1 || x == 3)
	abort ();
    }
 outer:
  for (T i = 0; i < 2; ++i)
    {
      if (i == 1 && x == 2)
	abort ();
     inner:
      for (T j = 0; j < 2; ++j)
	{
	  if (j == 1 && x != 1)
	    abort ();
	  switch (x)
	    {
	    case 3:
	      break inner;
	    case 2:
	      break outer;
	    case 1:
	      continue inner;
	    case 0:
	      continue outer;
	    default:
	      abort ();
	    }
	  abort ();
	}
      if (x == 0 || x == 2)
	abort ();
    }
}

int
main ()
{
  for (int n = 0; n <= 8; ++n)
    foo (n);
  for (int n = 0; n <= 3; ++n)
    bar (n);
  for (int n = 0; n <= 8; ++n)
    baz ((long) n);
  for (int n = 0; n <= 3; ++n)
    qux (n);
}
