// P3568R4 - break label; and continue label;
// { dg-do compile }
// { dg-options "" }

void
foo (int w)
{
  d: e: f:;
  a: b: c:
  for (int x = 0; x < 32; ++x)
    {
      if (x == 0)
	continue a;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (x == 1)
	continue b;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (x == 2)
	continue c;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (x == 31)
	break b;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    }
  int y = 0;
  g: h:
  #pragma GCC unroll 2
  while (y < 16)
    {
      ++y;
      if (y == 12)
	continue g;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (y == 13)
	continue h;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (y == 14)
	break g;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    }
  i: j:;
  k: l:
  switch (y)
    {
    case 6:
      break;
    case 7:
      break k;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    case 8:
      break l;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    }
  m: n: o: p:
  for (int x = 0; x < 2; ++x)
    q: r: s: t:
    switch (x)
      {
      case 0:
	u: v:
      case 3:
	w: x:
	for (int y = 0; y < 2; ++y)
	  y: z:
	  for (int z = 0; z < 2; ++z)
	    aa: ab: ac:
	    for (int a = 0; a < 2; ++a)
	      ad: ae: af:
	      switch (a)
		{
		case 0:
		  if (w == 0)
		    break ae;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 1)
		    break ab;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 2)
		    break z;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 3)
		    break v;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 4)
		    break s;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 5)
		    break p;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 6)
		    break;
		  else if (w == 7)
		    continue aa;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 8)
		    continue y;		// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 9)
		    continue x;		// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 10)
		    continue m;		// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  ag: ah:
		  do
		    {
		      if (w == 11)
			break ag;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		      else
			continue ah;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		    }
		  while (0);
		  break;
		default:
		  break;
		}
	break;
      default:
	break;
      }
#if __cplusplus >= 201103L
  [[]] [[]] ai:
  [[]] [[]] aj:
  [[]] [[]] ak:
  [[]] [[]] [[]]
  for (int x = 0; x < 32; ++x)
    if (x == 31)
      break ak;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    else if (x == 30)
      break aj;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    else if (x == 29)
      continue ai;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
  al:
  [[]] am:
  [[]]
  do
    {
      if (w == 42)
	continue am;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 41)
	break al;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  while (1);
  an:
  [[]] ao:
  [[]] [[]]
  while (w)
    {
      if (w == 40)
	break ao;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 39)
	continue an;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  [[]] ap:
  [[]] aq:
  [[]]
  switch (w)
    {
    case 42:
      break ap;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    default:
      break aq;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  ar: [[likely]]
  for (int i = 0; i < 2; ++i)
    {
      if (w == 44)
	break ar;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 45)
	continue ar;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  as: [[unlikely]]
  for (int i = 0; i < 2; ++i)
    {
      if (w == 46)
	break as;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 47)
	continue as;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
#endif
}

template <int N>
void
bar (int w)
{
  d: e: f:;
  a: b: c:
  for (int x = 0; x < 32; ++x)
    {
      if (x == 0)
	continue a;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (x == 1)
	continue b;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (x == 2)
	continue c;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (x == 31)
	break b;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    }
  int y = 0;
  g: h:
  #pragma GCC unroll 2
  while (y < 16)
    {
      ++y;
      if (y == 12)
	continue g;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (y == 13)
	continue h;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
      else if (y == 14)
	break g;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    }
  i: j:;
  k: l:
  switch (y)
    {
    case 6:
      break;
    case 7:
      break k;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    case 8:
      break l;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
    }
  m: n: o: p:
  for (int x = 0; x < 2; ++x)
    q: r: s: t:
    switch (x)
      {
      case 0:
	u: v:
      case 3:
	w: x:
	for (int y = 0; y < 2; ++y)
	  y: z:
	  for (int z = 0; z < 2; ++z)
	    aa: ab: ac:
	    for (int a = 0; a < 2; ++a)
	      ad: ae: af:
	      switch (a)
		{
		case 0:
		  if (w == 0)
		    break ae;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 1)
		    break ab;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 2)
		    break z;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 3)
		    break v;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 4)
		    break s;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 5)
		    break p;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 6)
		    break;
		  else if (w == 7)
		    continue aa;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 8)
		    continue y;		// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 9)
		    continue x;		// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (w == 10)
		    continue m;		// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  ag: ah:
		  do
		    {
		      if (w == 11)
			break ag;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		      else
			continue ah;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		    }
		  while (0);
		  break;
		default:
		  break;
		}
	break;
      default:
	break;
      }
#if __cplusplus >= 201103L
  [[]] [[]] ai:
  [[]] [[]] aj:
  [[]] [[]] ak:
  [[]] [[]] [[]]
  for (int x = 0; x < 32; ++x)
    if (x == 31)
      break ak;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    else if (x == 30)
      break aj;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    else if (x == 29)
      continue ai;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
  al:
  [[]] am:
  [[]]
  do
    {
      if (w == 42)
	continue am;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 41)
	break al;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  while (1);
  an:
  [[]] ao:
  [[]] [[]]
  while (w)
    {
      if (w == 40)
	break ao;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 39)
	continue an;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  [[]] ap:
  [[]] aq:
  [[]]
  switch (w)
    {
    case 42:
      break ap;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    default:
      break aq;				// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  ar: [[likely]]
  for (int i = 0; i < 2; ++i)
    {
      if (w == 44)
	break ar;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 45)
	continue ar;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
  as: [[unlikely]]
  for (int i = 0; i < 2; ++i)
    {
      if (w == 46)
	break as;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      else if (w == 47)
	continue as;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
    }
#endif
}

void
baz (int w)
{
  bar <42> (w);
}
