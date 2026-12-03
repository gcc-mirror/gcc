// P3568R4 - break label; and continue label;
// { dg-do compile { target c++23 } }
// { dg-options "" }

constexpr bool
foo (int x)
{
  int i = 0, j = 0, k = 0, l = 0, m = 0;
 label1:
  for (i = 0; i < 2; ++i)
    {
      if (i == 1)
	{
	  if (x != 11)
	    return false;
	  return true;
	}
     label2:
      switch (i)
	{
	 label3:
	case 0:
	  for (j = 0; j < 2; ++j)
	    {
	      if (j == 1)
		{
		  if (x != 8)
		    return false;
		  return true;
		}
	     label4:
	      for (k = 0; k < 2; ++k)
		{
		  if (k == 1)
		    {
		      if (x != 6)
			return false;
		      return true;
		    }
		  l = 0;
		 label5:
		  while (l < 2)
		    {
		      if (l == 1)
			{
			  if (x != 4)
			    return false;
			  return true;
			}
		      ++l;
		      m = 0;
		     label6:
		      do
			{
			  if (m == 1)
			    {
			      if (x != 2)
				return false;
			      return true;
			    }
			  ++m;
			 label7:
			  switch (x)
			    {
			    case 0:
			      break label7;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 1:
			      break label6;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 2:
			      continue label6;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 3:
			      break label5;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 4:
			      continue label5;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 5:
			      break label4;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 6:
			      continue label4;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 7:
			      break label3;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 8:
			      continue label3;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 9:
			      break label2;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 10:
			      break label1;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 11:
			      continue label1;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    default:
			      return false;
			    }
			  if (x)
			    return false;
			  return true;
			}
		      while (m < 2);
		      if (x != 1 || m != 1)
			return false;
		      return true;
		    }
		  if (x != 3 || l != 1 || m != 1)
		    return false;
		  return true;
		}
	      if (x != 5 || k != 0 || l != 1 || m != 1)
		return false;
	      return true;
	    }
	  if (x != 7 || j != 0 || k != 0 || l != 1 || m != 1)
	    return false;
	  return true;
	}
      if (x != 9 || j != 0 || k != 0 || l != 1 || m != 1)
	return false;
      return true;
    }
  if (x != 10 || i != 0 || j != 0 || k != 0 || l != 1 || m != 1)
    return false;
#if __cplusplus >= 201103L
  int a[] = { 1, 2, 3, 4 };
  int b[] = { 4, 5, 6, 7, 8 };
 label8: label9:
  for (auto n : a)
    {
     label10: label11:
      for (auto o : b)
	{
	  if (o == 4)
	    continue label10;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  else if (o == 6 && n == 1)
	    break label11;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  else if (o == 7 && n == 2)
	    continue label8;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  else if (o == 8 && n == 3)
	    break label9;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  ++x;
	}
      x += 10;
    }
  if (x != 26)
    return false;
#endif
  return true;
}

constexpr bool
bar (int x)
{
  int i = 0, j = 0;
 label1:
  for (i = 0; i < 2; ++i)
    {
      if (i == 1)
	{
	  if (x != 1)
	    return false;
	  return true;
	}
      for (j = 0; j < 2; ++j)
	if (j == 1)
	  return false;
	else if (x == 0)
	  break label1;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	else if (x == 1)
	  continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	else
	  return false;
      return false;
    }
  if (x != 0)
    return false;
  return true;
}

template <typename T>
constexpr bool
baz (T x)
{
  T i = 0, j = 0, k = 0, l = 0, m = 0;
 label1:
  for (i = 0; i < 2; ++i)
    {
      if (i == 1)
	{
	  if (x != 11)
	    return false;
	  return true;
	}
     label2:
      switch (i)
	{
	 label3:
	case 0:
	  for (j = 0; j < 2; ++j)
	    {
	      if (j == 1)
		{
		  if (x != 8)
		    return false;
		  return true;
		}
	     label4:
	      for (k = 0; k < 2; ++k)
		{
		  if (k == 1)
		    {
		      if (x != 6)
			return false;
		      return true;
		    }
		  l = 0;
		 label5:
		  while (l < 2)
		    {
		      if (l == 1)
			{
			  if (x != 4)
			    return false;
			  return true;
			}
		      ++l;
		      m = 0;
		     label6:
		      do
			{
			  if (m == 1)
			    {
			      if (x != 2)
				return false;
			      return true;
			    }
			  ++m;
			 label7:
			  switch (x)
			    {
			    case 0:
			      break label7;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 1:
			      break label6;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 2:
			      continue label6;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 3:
			      break label5;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 4:
			      continue label5;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 5:
			      break label4;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 6:
			      continue label4;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 7:
			      break label3;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 8:
			      continue label3;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    case 9:
			      break label2;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 10:
			      break label1;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
			    case 11:
			      continue label1;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
			    default:
			      return false;
			    }
			  if (x)
			    return false;
			  return true;
			}
		      while (m < 2);
		      if (x != 1 || m != 1)
			return false;
		      return true;
		    }
		  if (x != 3 || l != 1 || m != 1)
		    return false;
		  return true;
		}
	      if (x != 5 || k != 0 || l != 1 || m != 1)
		return false;
	      return true;
	    }
	  if (x != 7 || j != 0 || k != 0 || l != 1 || m != 1)
	    return false;
	  return true;
	}
      if (x != 9 || j != 0 || k != 0 || l != 1 || m != 1)
	return false;
      return true;
    }
  if (x != 10 || i != 0 || j != 0 || k != 0 || l != 1 || m != 1)
    return false;
#if __cplusplus >= 201103L
  T a[] = { 1, 2, 3, 4 };
  T b[] = { 4, 5, 6, 7, 8 };
 label8: label9:
  for (auto n : a)
    {
     label10: label11:
      for (auto o : b)
	{
	  if (o == 4)
	    continue label10;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  else if (o == 6 && n == 1)
	    break label11;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  else if (o == 7 && n == 2)
	    continue label8;			// { dg-warning "'continue' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  else if (o == 8 && n == 3)
	    break label9;			// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
	  ++x;
	}
      x += 10;
    }
  if (x != 26)
    return false;
#endif
  return true;
}

template <typename T>
constexpr bool
qux (T x)
{
  T i = 0, j = 0;
 label1:
  for (i = 0; i < 2; ++i)
    {
      if (i == 1)
	{
	  if (x != 1)
	    return false;
	  return true;
	}
      for (j = 0; j < 2; ++j)
	if (j == 1)
	  return false;
	else if (x == 0)
	  break label1;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	else if (x == 1)
	  continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	else
	  return false;
      return false;
    }
  if (x != 0)
    return false;
  return true;
}

constexpr bool
waldo ()
{
  for (int n = 0; n <= 11; ++n)
    if (!foo (n))
      return false;
  if (!bar (0) || !bar (1))
    return false;
  for (int n = 0; n <= 11; ++n)
    if (!baz (n))
      return false;
  if (!qux (0) || !qux (1))
    return false;
  return true;
}

static_assert (waldo ());
