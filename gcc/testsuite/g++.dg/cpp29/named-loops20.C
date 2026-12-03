// P3568R4 - break label; and continue label;
// { dg-do compile { target c++23 } }
// { dg-options "" }

void
foo (int x)
{
 l0:
  while (true)
    switch (x)
      {
      l1:
      case ({ l2: while (true) break l2; 1; }):	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
	while (true)
	  break l1;				// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
      }
}
