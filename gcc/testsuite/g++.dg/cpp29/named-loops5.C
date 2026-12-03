// P3568R4 - break label; and continue label;
// { dg-do compile }
// { dg-options "" }

void
foo ()
{
 a: b: c:
 c:				// { dg-error "duplicate label 'c'" "" { target c++26_down } }
 b:				// { dg-error "duplicate label 'b'" "" { target c++26_down } }
 a:;				// { dg-error "duplicate label 'a'" "" { target c++26_down } }
}

void
bar (int x)
{
  if (x == 1)
    goto a;			// { dg-error "reference to an ambiguous label 'a'" "" { target c++29 } }
  if (x == 4)
    goto a;
  a: b: c:			// { dg-message "definition of the first label" "" { target c++29 } }
  c:				// { dg-error "duplicate label 'c'" "" { target c++26_down } }
  b:				// { dg-error "duplicate label 'b'" "" { target c++26_down } }
  a:;				// { dg-error "duplicate label 'a'" "" { target c++26_down } }
				// { dg-message "definition of the second label" "" { target c++29 } .-1 }
  if (x == 2)
    goto a;			// { dg-error "reference to an ambiguous label 'a'" "" { target c++29 } }
  if (x == 3)
    goto b;			// { dg-error "reference to an ambiguous label 'b'" "" { target c++29 } }
  if (x == 5)
    goto a;			// { dg-error "reference to an ambiguous label 'a'" "" { target c++29 } }
}

void
baz (int x)
{
 l1: l1: l2: l4:		// { dg-error "duplicate label 'l1'" "" { target c++26_down } }
  for (int i = 0; i < 2; ++i)
   l2: l3: l5:			// { dg-error "duplicate label 'l2'" "" { target c++26_down } }
    for (int j = 0; j < 2; ++j)
     l3: l6: l7:		// { dg-error "duplicate label 'l3'" "" { target c++26_down } }
      for (int k = 0; k < 2; ++k)
       l6: l8:			// { dg-error "duplicate label 'l6'" "" { target c++26_down } }
	switch (x)
	  {
	  case 0:
	    break l1;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 1:
	    break l2;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 2:
	    break l3;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 3:
	    break l4;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 4:
	    break l5;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 5:
	    break l6;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 6:
	    break l7;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 7:
	    break l8;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	  case 8:
	    continue l1;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	  case 9:
	    continue l2;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	  case 10:
	    continue l3;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	  case 11:
	    continue l4;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	  case 12:
	    continue l5;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	  case 13:
	    continue l6;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
				// { dg-error "'continue' statement operand 'l6' refers to a named 'switch'" "" { target c++29 } .-1 }
	  case 14:
	    continue l7;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
	  }
}
