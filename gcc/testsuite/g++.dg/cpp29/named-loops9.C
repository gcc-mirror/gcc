// P3568R4 - break label; and continue label;
// { dg-do compile { target c++23 } }
// { dg-options "" }

constexpr bool
foo (int x)
{
  int a[] = { 2, 4, 6, 8, 10 };
  int b[] = { 1, 3, 5, 7, 9 };
  int i, j, k = 0;
 label1:
  for (i = 0; i < 2; ++i)
    {
     label2:
      switch (i)
	{
	 label3:
	case 0:
	 label4:
	  template for (const int &w : a)		// { dg-warning "'template for' only available with" "" { target c++23_down } }
	    {
	      if (w >= 4)
		switch (x)
		  {
		  case 3:
		  case 4:
		  case 5:
		  case 6:
		  case 9:
		  case 11:
		  case 12:
		  case 13:
		  case 14:
		  case 16:
		  case 17:
		  case 18:
		  case 19:
		  case 20:
		  case 22:
		  case 26:
		    return false;
		  default:
		    break;
		  }
	      for (j = 0; j < 2; ++j)
		if (x == 0)
		  continue;
		else if (x == 1)
		  break;
		else if (x == 2)
		  continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 3)
		  break label4;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 4)
		  break label2;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 5)
		  continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 6)
		  break label1;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		else
		  ++k;
	      switch (x)
		{
		case 2:
		case 3:
		case 4:
		case 5:
		case 6:
		  return false;
		default:
		  break;
		}
	      k += 4;
	      switch (x)
		{
		case 7:
		  break;
		case 8:
		case 9:
		  switch (x)
		    {
		    case 8:
		      continue label4;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		    case 9:
		      break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		    default:
		      break;
		    }
		  break;
		case 10:
		  continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		case 11:
		  break label4;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		case 12:
		  break label2;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		case 13:
		  continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		case 14:
		  break label1;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		default:
		  break;
		}
	      switch (x)
		{
		case 8:
		case 9:
		case 10:
		case 11:
		case 12:
		case 13:
		case 14:
		  return false;
		default:
		  break;
		}
	      do
		{
		  if (x == 15)
		    continue label4;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 16)
		    break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 17)
		    continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 18)
		    break label2;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 19)
		    break label1;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		}
	      while (0);
	      switch (x)
		{
		case 15:
		case 16:
		case 17:
		case 18:
		case 19:
		  return false;
		default:
		  break;
		}
	      while (1)
		{
		  if (x == 20)
		    break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 21)
		    continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 22)
		    break label1;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  break;
		}
	      switch (x)
		{
		case 20:
		case 21:
		case 22:
		  return false;
		default:
		  break;
		}
	      template for (const int &y : b)		// { dg-warning "'template for' only available with" "" { target c++23_down } }
		{
		  if (x == 23)
		    break;
		  else if (x == 24)
		    continue;
		  ++k;
		  if (x == 25)
		    continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 26)
		    break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  ++k;
		}
	      switch (x)
		{
		case 25:
		case 26:
		  return false;
		default:
		  break;
		}
	    }
	  switch (x)
	    {
	    case 4:
	    case 5:
	    case 6:
	    case 12:
	    case 13:
	    case 14:
	    case 17:
	    case 18:
	    case 19:
	    case 22:
	      return false;
	    default:
	      break;
	    }
	  break;
	case 1:
	  k += 32;
	  switch (x)
	    {
	    case 6:
	    case 14:
	    case 19:
	    case 22:
	      return false;
	    case 5:
	    case 13:
	    case 17:
	      continue;
	    default:
	      break;
	    }
	  break;
	}
      switch (x)
	{
	case 5:
	case 6:
	case 13:
	case 14:
	case 17:
	case 19:
	case 22:
	  return false;
	default:
	  break;
	}
    }
  int e[] = { 102, 102, 32, 32, 32, 32, 0, 112, 62, 38, 62, 38, 38, 38, 6, 62,
	      38, 38, 38, 6, 38, 62, 6, 62, 62, 67, 39 };
  if (k != e[x])
    return false;
  return true;
}

template <typename T>
constexpr bool
bar (T x)
{
  T a[] = { 2, 4, 6, 8, 10 };
  T b[] = { 1, 3, 5, 7, 9 };
  T i, j, k = 0;
 label1:
  for (i = 0; i < 2; ++i)
    {
     label2:
      switch (i)
	{
	 label3:
	case 0:
	 label4:
	  template for (const T &w : a)		// { dg-warning "'template for' only available with" "" { target c++23_down } }
	    {
	      if (w >= 4)
		switch (x)
		  {
		  case 3:
		  case 4:
		  case 5:
		  case 6:
		  case 9:
		  case 11:
		  case 12:
		  case 13:
		  case 14:
		  case 16:
		  case 17:
		  case 18:
		  case 19:
		  case 20:
		  case 22:
		  case 26:
		    return false;
		  default:
		    break;
		  }
	      for (j = 0; j < 2; ++j)
		if (x == 0)
		  continue;
		else if (x == 1)
		  break;
		else if (x == 2)
		  continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 3)
		  break label4;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 4)
		  break label2;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 5)
		  continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		else if (x == 6)
		  break label1;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		else
		  ++k;
	      switch (x)
		{
		case 2:
		case 3:
		case 4:
		case 5:
		case 6:
		  return false;
		default:
		  break;
		}
	      k += 4;
	      switch (x)
		{
		case 7:
		  break;
		case 8:
		case 9:
		  switch (x)
		    {
		    case 8:
		      continue label4;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		    case 9:
		      break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		    default:
		      break;
		    }
		  break;
		case 10:
		  continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		case 11:
		  break label4;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		case 12:
		  break label2;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		case 13:
		  continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		case 14:
		  break label1;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		default:
		  break;
		}
	      switch (x)
		{
		case 8:
		case 9:
		case 10:
		case 11:
		case 12:
		case 13:
		case 14:
		  return false;
		default:
		  break;
		}
	      do
		{
		  if (x == 15)
		    continue label4;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 16)
		    break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 17)
		    continue label1;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 18)
		    break label2;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 19)
		    break label1;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		}
	      while (0);
	      switch (x)
		{
		case 15:
		case 16:
		case 17:
		case 18:
		case 19:
		  return false;
		default:
		  break;
		}
	      while (1)
		{
		  if (x == 20)
		    break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 21)
		    continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 22)
		    break label1;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  break;
		}
	      switch (x)
		{
		case 20:
		case 21:
		case 22:
		  return false;
		default:
		  break;
		}
	      template for (const T &y : b)		// { dg-warning "'template for' only available with" "" { target c++23_down } }
		{
		  if (x == 23)
		    break;
		  else if (x == 24)
		    continue;
		  ++k;
		  if (x == 25)
		    continue label3;			// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
		  else if (x == 26)
		    break label3;			// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
		  ++k;
		}
	      switch (x)
		{
		case 25:
		case 26:
		  return false;
		default:
		  break;
		}
	    }
	  switch (x)
	    {
	    case 4:
	    case 5:
	    case 6:
	    case 12:
	    case 13:
	    case 14:
	    case 17:
	    case 18:
	    case 19:
	    case 22:
	      return false;
	    default:
	      break;
	    }
	  break;
	case 1:
	  k += 32;
	  switch (x)
	    {
	    case 6:
	    case 14:
	    case 19:
	    case 22:
	      return false;
	    case 5:
	    case 13:
	    case 17:
	      continue;
	    default:
	      break;
	    }
	  break;
	}
      switch (x)
	{
	case 5:
	case 6:
	case 13:
	case 14:
	case 17:
	case 19:
	case 22:
	  return false;
	default:
	  break;
	}
    }
  T e[] = { 102, 102, 32, 32, 32, 32, 0, 112, 62, 38, 62, 38, 38, 38, 6, 62,
	    38, 38, 38, 6, 38, 62, 6, 62, 62, 67, 39 };
  if (k != e[x])
    return false;
  return true;
}

constexpr bool
baz ()
{
  for (int n = 0; n <= 26; ++n)
    if (!foo (n))
      return false;
  for (int n = 0; n <= 26; ++n)
    if (!bar ((long) n))
      return false;
  return true;
}

static_assert (baz ());
