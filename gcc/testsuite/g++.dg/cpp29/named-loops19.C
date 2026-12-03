// P3568R4 - break label; and continue label;
// { dg-do compile { target c++11 } }
// { dg-options "" }

void
foo ()
{
 l1:
  while (true)
    {
      auto g = [] (int x = ({ while (true) break l1; 0; })) {};	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
      g ();							// { dg-error "'break' statement operand 'l1' does not refer to a containing named loop or 'switch'" "" { target *-*-* } .-1 }
    }
}
