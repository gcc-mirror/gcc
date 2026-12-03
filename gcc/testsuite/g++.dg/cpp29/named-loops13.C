// P3568R4 - break label; and continue label;
// { dg-do compile { target c++29 } }

void
foo (int x)
{
 l0:
  while (true)
   l1:					// { dg-message "refers to label 'l1' labeling some other statement" }
    {
     l2:
      while (true)
	{
	  if (x)
	   l3:
	    while (true) { break l1; }	// { dg-error "'break' statement operand 'l1' does not refer to a containing named loop or 'switch'" }
	  else
	   break l1;			// { dg-error "'break' statement operand 'l1' does not refer to a containing named loop or 'switch'" }
	}
    }
}
